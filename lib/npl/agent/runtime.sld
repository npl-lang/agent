;; (npl agent runtime) — Native NPL OpenAI-compatible Agent Harness.
;;
;; Combines:
;;   - OpenAI /v1/chat/completions ReAct loop with prefix-cache-safe context injection
;;   - Composable Pi-agent-style extensions (`agent-use!` + lifecycle & LLM hooks)
;;   - Concurrent virtual-thread tool execution & sub-agent orchestration
;;   - Cooperative cancellation (`agent-cancel!` / `agent-cancelled?`)
;;   - Delimited-continuation (shift/reset) HITL interrupt & resume
;;   - NPL-object-native session memory & persistent Code-Mode bindings
;;   - Checkpoints, session forking, and portable cross-machine image dump/load
(define-library (npl agent runtime)
  (export make-agent agent?
          agent-id agent-config agent-set-config! agent-system-prompt
          agent-messages agent-set-messages!
          agent-memory agent-tools agent-scheduler agent-bus
          agent-code-bindings agent-step-count agent-max-steps agent-set-max-steps!
          agent-checkpoints agent-last-response
          agent-extensions agent-use!
          agent-add-llm-hook! agent-llm-complete! agent-build-request-messages
          agent-cancel! agent-reset-cancel! agent-cancelled?
          agent-cancelled-error? agent-cancelled-agent-id
          make-agent-extension agent-extension? agent-extension-name
          with-code-bindings-context
          agent-register-tool! agent-add-message! agent-eval!
          agent-interrupt? agent-interrupt-call-id
          agent-interrupt-tool-name agent-interrupt-tool-args
          agent-interrupt-resume
          agent-run! agent-step!
          agent-checkpoint! agent-restore-checkpoint! agent-fork
          agent-snapshot-image agent-dump-image agent-dump-image-string
          agent-load-image agent-load-image-string
          agent-spawn-subagent
          make-subagent-tool
          agent-peers
          agent-send-message! agent-broadcast-message!
          agent-try-recv-message! agent-recv-message!
          make-messaging-tools with-agent-messaging)
  (import (scheme base)
          (scheme case-lambda)
          (scheme time)
          (scheme write)
          (npl atomic)
          (npl control shift-reset)
          (npl thread virtual)
          (npl json)
          (npl agent memory)
          (npl agent openai)
          (npl agent tools)
          (npl agent scheduler)
          (npl agent image))
  (begin
    (define *next-agent-seq* (make-atomic-box 0))

    (define (gen-agent-id)
      (let loop ()
        (let* ((old (atomic-box-ref *next-agent-seq* (memory-order acquire)))
               (new (+ old 1))
               (cur (atomic-box-compare-and-swap!
                      *next-agent-seq* old new (memory-order acquire-release))))
          (if (eqv? cur old)
              (string-append "agent-" (number->string new))
              (loop)))))

    (define (atomic-box-set! box val)
      (let loop ()
        (let* ((old (atomic-box-ref box (memory-order acquire)))
               (cur (atomic-box-compare-and-swap!
                      box old val (memory-order acquire-release))))
          (unless (eq? cur old) (loop)))))

    (define-record-type <agent-cancelled-error>
      (make-agent-cancelled-error agent-id)
      agent-cancelled-error?
      (agent-id agent-cancelled-agent-id))

    (define-record-type <agent-interrupt>
      (make-agent-interrupt call-id tool-name tool-args resume)
      agent-interrupt?
      (call-id agent-interrupt-call-id)
      (tool-name agent-interrupt-tool-name)
      (tool-args agent-interrupt-tool-args)
      (resume agent-interrupt-resume))

    (define-record-type <agent-extension>
      (%make-agent-extension name on-attach static-context-provider
                             dynamic-context-provider
                             before-turn after-turn before-tool after-tool)
      agent-extension?
      (name agent-extension-name)
      (on-attach agent-extension-on-attach)
      (static-context-provider agent-extension-static-context-provider)
      (dynamic-context-provider agent-extension-dynamic-context-provider)
      (before-turn agent-extension-before-turn)
      (after-turn agent-extension-after-turn)
      (before-tool agent-extension-before-tool)
      (after-tool agent-extension-after-tool))

    ;; 7-arg form treats `context-provider` as dynamic (tail-injected, prefix-cache safe).
    ;; 8-arg form separates `static-context-provider` (system prompt) and
    ;; `dynamic-context-provider` (tail-injected runtime context).
    ;; Hook signatures:
    ;;   before-turn : (lambda (ag) ...)
    ;;   after-turn  : (lambda (ag resp) ...)
    ;;   before-tool : (lambda (ag call-id name args) ...)
    ;;   after-tool  : (lambda (ag call-id name args result ok?) ...)
    (define make-agent-extension
      (case-lambda
        ((name on-attach dynamic-context-provider before-turn after-turn before-tool after-tool)
         (make-agent-extension name on-attach #f dynamic-context-provider
                               before-turn after-turn before-tool after-tool))
        ((name on-attach static-context-provider dynamic-context-provider
               before-turn after-turn before-tool after-tool)
         (unless (and (string? name) (> (string-length name) 0))
           (error "make-agent-extension: name must be a non-empty string" name))
         (%make-agent-extension name on-attach static-context-provider
                                dynamic-context-provider
                                before-turn after-turn before-tool after-tool))))

    (define-record-type <agent>
      (%make-agent id config system-prompt messages memory tools
                   scheduler bus code-bindings-box step-count max-steps
                   checkpoints extensions llm-hooks last-response
                   cancelled-box parent-cancel-fn)
      agent?
      (id agent-id)
      (config agent-config agent-config-set!)
      (system-prompt agent-system-prompt agent-system-prompt-set!)
      (messages agent-messages agent-messages-set!)
      (memory agent-memory)
      (tools agent-tools)
      (scheduler agent-scheduler)
      (bus agent-bus)
      (code-bindings-box agent-code-bindings-box)
      (step-count agent-step-count agent-step-count-set!)
      (max-steps agent-max-steps agent-max-steps-set!)
      (checkpoints agent-checkpoints agent-checkpoints-set!)
      (extensions agent-extensions agent-extensions-set!)
      (llm-hooks agent-llm-hooks agent-llm-hooks-set!)
      (last-response agent-last-response agent-last-response-set!)
      (cancelled-box agent-cancelled-box)
      (parent-cancel-fn agent-parent-cancel-fn))

    (define (agent-set-config! ag cfg)
      (unless (agent? ag)
        (error "agent-set-config!: expected an agent" ag))
      (unless (openai-config? cfg)
        (error "agent-set-config!: expected an openai-config" cfg))
      (agent-config-set! ag cfg)
      ag)

    (define (agent-set-max-steps! ag max-steps)
      (unless (agent? ag)
        (error "agent-set-max-steps!: expected an agent" ag))
      (unless (and (exact-integer? max-steps) (> max-steps 0))
        (error "agent-set-max-steps!: max-steps must be a positive integer" max-steps))
      (agent-max-steps-set! ag max-steps)
      ag)

    (define (agent-set-messages! ag msgs)
      (unless (agent? ag)
        (error "agent-set-messages!: expected an agent" ag))
      (unless (list? msgs)
        (error "agent-set-messages!: expected a list of messages" msgs))
      (agent-messages-set! ag msgs)
      ag)

    (define (agent-code-bindings ag)
      (vector-ref (agent-code-bindings-box ag) 0))

    (define (agent-code-bindings-set! ag bindings)
      (vector-set! (agent-code-bindings-box ag) 0 bindings))

    (define (agent-cancel! ag)
      (unless (agent? ag)
        (error "agent-cancel!: expected an agent" ag))
      (atomic-box-set! (agent-cancelled-box ag) #t)
      ag)

    (define (agent-reset-cancel! ag)
      (unless (agent? ag)
        (error "agent-reset-cancel!: expected an agent" ag))
      (atomic-box-set! (agent-cancelled-box ag) #f)
      ag)

    (define (agent-cancelled? ag)
      (or (atomic-box-ref (agent-cancelled-box ag) (memory-order acquire))
          (let ((pf (agent-parent-cancel-fn ag)))
            (and (procedure? pf) (pf)))))

    (define (check-cancelled! ag)
      (when (agent-cancelled? ag)
        (raise (make-agent-cancelled-error (agent-id ag)))))

    (define make-agent
      (case-lambda
        ((config)
         (make-agent config "You are a helpful NPL-native autonomous agent."
                     (make-standard-tool-registry) (make-agent-scheduler)
                     (make-agent-memory) 16))
        ((config system-prompt)
         (make-agent config system-prompt (make-standard-tool-registry)
                     (make-agent-scheduler) (make-agent-memory) 16))
        ((config system-prompt tools)
         (make-agent config system-prompt tools (make-agent-scheduler)
                     (make-agent-memory) 16))
        ((config system-prompt tools scheduler)
         (make-agent config system-prompt tools scheduler
                     (make-agent-memory) 16))
        ((config system-prompt tools scheduler memory)
         (make-agent config system-prompt tools scheduler memory 16))
        ((config system-prompt tools scheduler memory max-steps)
         (unless (openai-config? config)
           (error "make-agent: expected an openai-config" config))
         (unless (string? system-prompt)
           (error "make-agent: system-prompt must be a string" system-prompt))
         (unless (tool-registry? tools)
           (error "make-agent: expected a tool-registry" tools))
         (unless (agent-scheduler? scheduler)
           (error "make-agent: expected an agent-scheduler" scheduler))
         (unless (agent-memory? memory)
           (error "make-agent: expected an agent-memory" memory))
         (unless (and (exact-integer? max-steps) (> max-steps 0))
           (error "make-agent: max-steps must be a positive integer" max-steps))
         (let ((aid (gen-agent-id))
               (bus (make-agent-bus)))
           (bus-register! bus aid)
           (%make-agent aid config system-prompt '() memory tools
                        scheduler bus (vector '()) 0 max-steps '() '() '() #f
                        (make-atomic-box #f) #f)))))

    (define (agent-use! ag ext)
      (unless (agent? ag)
        (error "agent-use!: expected an agent" ag))
      (unless (agent-extension? ext)
        (error "agent-use!: expected an agent-extension" ext))
      (agent-extensions-set! ag (append (agent-extensions ag) (list ext)))
      (let ((on-attach (agent-extension-on-attach ext)))
        (when (procedure? on-attach)
          (on-attach ag)))
      ag)

    ;; Register LLM-request-level hooks:
    ;;   before-llm : (lambda (ag msgs schemas) ...)
    ;;   after-llm  : (lambda (ag msgs schemas resp) ...)
    ;; Invoked for every model completion made by the agent, including auxiliary
    ;; calls such as LLM-mode compaction.
    (define (agent-add-llm-hook! ag before-llm after-llm)
      (unless (agent? ag)
        (error "agent-add-llm-hook!: expected an agent" ag))
      (agent-llm-hooks-set! ag
        (append (agent-llm-hooks ag) (list (cons before-llm after-llm))))
      ag)

    ;; Dynamic extension: injects persistent Code Mode signatures into the
    ;; trailing runtime context block so Message 0 (system) stays cache-stable.
    (define (with-code-bindings-context)
      (make-agent-extension
        "code-bindings-context"
        #f
        (lambda (ag)
          (code-bindings->context-string (agent-code-bindings ag)))
        #f #f #f #f))

    (define (agent-register-tool! ag t)
      (tool-registry-register! (agent-tools ag) t)
      ag)

    (define (agent-add-message! ag msg)
      (agent-messages-set! ag (append (agent-messages ag) (list msg)))
      ag)

    (define (agent-eval! ag code)
      (unless (agent? ag)
        (error "agent-eval!: expected an agent" ag))
      (call-with-values
        (lambda () (npl-code-eval code (agent-code-bindings ag)))
        (lambda (result new-bindings)
          (agent-code-bindings-set! ag new-bindings)
          result)))

    ;; ---- Internal Helpers ----

    (define (format-exception exn)
      (cond
        ((error-object? exn)
         (let ((irritants (error-object-irritants exn)))
           (if (null? irritants)
               (error-object-message exn)
               (let ((out (open-output-string)))
                 (write-string (error-object-message exn) out)
                 (write-string ": " out)
                 (write irritants out)
                 (get-output-string out)))))
        ((openai-error? exn)
         (string-append "OpenAI error ("
                        (number->string (openai-error-status exn))
                        "): "
                        (openai-error-message exn)))
        ((string? exn) exn)
        (else
         (let ((out (open-output-string)))
           (write exn out)
           (get-output-string out)))))

    (define (join-non-empty-sections sections)
      (let ((out (open-output-string)))
        (let loop ((xs sections) (first #t))
          (unless (null? xs)
            (let ((s (car xs)))
              (if (and (string? s) (> (string-length s) 0))
                  (begin
                    (unless first (write-string "\n\n" out))
                    (write-string s out)
                    (loop (cdr xs) #f))
                  (loop (cdr xs) first)))))
        (get-output-string out)))

    ;; Appends a transient <runtime_context> suffix to a copy of the last
    ;; user or tool message so that:
    ;;   1. Message 0 (system prompt) is 100% immutable (preserves KV/prompt cache).
    ;;   2. All historical messages 1..N-1 are 100% immutable (full prefix hit).
    ;;   3. Role alternation remains valid for OpenAI, Mistral, Ollama, and MLX.
    ;; Returns #f for structured non-string content (e.g. content-part vectors)
    ;; so callers fall back to appending a separate user message.
    (define (append-content-to-msg msg suffix)
      (let ((role (or (message-role msg) ""))
            (raw-content (message-content msg)))
        (if (not (or (not raw-content) (string? raw-content)))
            #f
            (let* ((orig (or raw-content ""))
                   (combined (if (string=? orig "")
                                 suffix
                                 (string-append orig "\n\n" suffix))))
              (cond
                ((string=? role "user")
                 (make-user-message combined))
                ((string=? role "tool")
                 (let ((cid (message-tool-call-id msg))
                       (name (message-name msg)))
                   (if name
                       (make-tool-message cid name combined)
                       (make-tool-message cid combined))))
                (else #f))))))

    (define (attach-dynamic-context msgs dyn-text)
      (if (string=? dyn-text "")
          msgs
          (let ((block (string-append "<runtime_context>\n" dyn-text "\n</runtime_context>")))
            (if (null? msgs)
                (list (make-user-message block))
                (let ((rev (reverse msgs)))
                  (let ((patched (append-content-to-msg (car rev) block)))
                    (if patched
                        (reverse (cons patched (cdr rev)))
                        (append msgs (list (make-user-message block))))))))))

    (define (build-request-messages ag)
      (let* ((static-sections
               (map (lambda (ext)
                      (let ((prov (agent-extension-static-context-provider ext)))
                        (if (procedure? prov) (prov ag) "")))
                    (agent-extensions ag)))
             (sys-text (join-non-empty-sections
                         (cons (agent-system-prompt ag) static-sections)))
             (mem-ctx (memory->context-string (agent-memory ag)))
             (dyn-sections
               (map (lambda (ext)
                      (let ((prov (agent-extension-dynamic-context-provider ext)))
                        (if (procedure? prov) (prov ag) "")))
                    (agent-extensions ag)))
             (dyn-text (join-non-empty-sections (cons mem-ctx dyn-sections)))
             (body-msgs (attach-dynamic-context (agent-messages ag) dyn-text)))
        (cons (make-system-message sys-text) body-msgs)))

    (define (agent-build-request-messages ag)
      (unless (agent? ag)
        (error "agent-build-request-messages: expected an agent" ag))
      (build-request-messages ag))

    ;; Execute an OpenAI chat completion through the agent's LLM hooks
    ;; (such as budget enforcement and usage accounting).
    (define agent-llm-complete!
      (case-lambda
        ((ag msgs) (agent-llm-complete! ag msgs '()))
        ((ag msgs schemas)
         (unless (agent? ag)
           (error "agent-llm-complete!: expected an agent" ag))
         (check-cancelled! ag)
         (let ((ran-hooks '()))
           (guard (exn (else
                         (for-each
                           (lambda (h)
                             (let ((after (cdr h)))
                               (when (procedure? after)
                                 (guard (_e (else #f))
                                   (after ag msgs schemas #f)))))
                           ran-hooks)
                         (raise exn)))
             (for-each
               (lambda (h)
                 (let ((before (car h)))
                   (when (procedure? before) (before ag msgs schemas))
                   (set! ran-hooks (cons h ran-hooks))))
               (agent-llm-hooks ag))
             (let ((resp (openai-chat-completion (agent-config ag) msgs schemas)))
               (for-each
                 (lambda (h)
                   (let ((after (cdr h)))
                     (when (procedure? after) (after ag msgs schemas resp))))
                 (reverse ran-hooks))
               resp))))))

    (define (run-before-turn-hooks! ag)
      (for-each
        (lambda (ext)
          (let ((hook (agent-extension-before-turn ext)))
            (when (procedure? hook) (hook ag))))
        (agent-extensions ag)))

    (define (run-after-turn-hooks! ag resp)
      (for-each
        (lambda (ext)
          (let ((hook (agent-extension-after-turn ext)))
            (when (procedure? hook) (hook ag resp))))
        (agent-extensions ag)))

    (define (run-before-tool-hooks! ag call-id name args)
      (for-each
        (lambda (ext)
          (let ((hook (agent-extension-before-tool ext)))
            (when (procedure? hook) (hook ag call-id name args))))
        (agent-extensions ag)))

    (define (run-after-tool-hooks! ag call-id name args result ok?)
      (for-each
        (lambda (ext)
          (let ((hook (agent-extension-after-tool ext)))
            (when (procedure? hook) (hook ag call-id name args result ok?))))
        (agent-extensions ag)))

    (define (make-agent-tool-ctx ag)
      (make-tool-context
        (agent-memory ag)
        (agent-code-bindings-box ag)
        (agent-scheduler ag)
        (lambda (prompt)
          (task-join (agent-spawn-subagent ag prompt)))
        (agent-id ag)
        (agent-bus ag)
        (lambda () (agent-cancelled? ag))))

    (define (record-cancelled-tool-calls! ag tcs)
      (let ((cancel-json (json->string (list (cons 'cancelled #t)
                                             (cons 'error "cancelled")))))
        (for-each
          (lambda (tc)
            (agent-add-message! ag
              (make-tool-message (openai-tool-call-id tc)
                                 (openai-tool-call-name tc)
                                 cancel-json)))
          tcs)))

    (define (invoke-tool-safely ag call-id t args ctx)
      ;; Check cancellation at the invocation boundary outside the handler guard
      ;; so cancelled HITL approvals and queued concurrent tools never execute.
      (check-cancelled! ag)
      (let ((name (tool-name t)))
        (run-before-tool-hooks! ag call-id name args)
        (call-with-values
          (lambda ()
            (guard (exn
                     ((agent-cancelled-error? exn) (raise exn))
                     (else
                       (values
                         (json->string
                           (list (cons 'error (format-exception exn))))
                         #f)))
              (let ((res ((tool-handler t) (or args '()) ctx)))
                (values
                  (if (string? res)
                      res
                      (let ((out (open-output-string)))
                        (write res out)
                        (get-output-string out)))
                  #t))))
          (lambda (result ok?)
            (run-after-tool-hooks! ag call-id name args result ok?)
            result))))

    (define (any-requires-approval? ag tool-calls)
      (let loop ((xs tool-calls))
        (cond
          ((null? xs) #f)
          (else
           (let ((t (tool-registry-ref (agent-tools ag)
                                       (openai-tool-call-name (car xs)))))
             (if (and t (tool-requires-approval? t))
                 #t
                 (loop (cdr xs))))))))

    (define (execute-single-tool-with-hitl ag tc ctx remaining-tcs)
      (let* ((cid (openai-tool-call-id tc))
             (name (openai-tool-call-name tc))
             (args (openai-tool-call-arguments tc))
             (t (tool-registry-ref (agent-tools ag) name)))
        (cond
          ((not t)
           (let ((err-json (json->string (list (cons 'error (string-append "unknown tool: " name))))))
             (run-before-tool-hooks! ag cid name args)
             (run-after-tool-hooks! ag cid name args err-json #f)
             (make-tool-message cid name err-json)))
          ((tool-requires-approval? t)
           (let ((decision
                   (shift k
                     (make-agent-interrupt
                       cid name args
                       (lambda (dec)
                         (when (and (eq? dec 'approve) (agent-cancelled? ag))
                           (record-cancelled-tool-calls! ag remaining-tcs)
                           (check-cancelled! ag))
                         (reset (k dec)))))))
             (cond
               ((eq? decision 'approve)
                (if (agent-cancelled? ag)
                    'cancelled
                    (make-tool-message cid name (invoke-tool-safely ag cid t args ctx))))
               ((eq? decision 'deny)
                (let ((denied-json (json->string (list (cons 'denied #t)
                                                       (cons 'reason "denied by operator")))))
                  (run-before-tool-hooks! ag cid name args)
                  (run-after-tool-hooks! ag cid name args denied-json #f)
                  (make-tool-message cid name denied-json)))
               ((and (pair? decision) (eq? (car decision) 'override))
                (make-tool-message cid name
                  (if (string? (cdr decision))
                      (cdr decision)
                      (json->string (cdr decision)))))
               (else
                (error "agent-interrupt-resume: expected 'approve, 'deny, or '(override . value)"
                       decision)))))
          (else
           (make-tool-message cid name (invoke-tool-safely ag cid t args ctx))))))

    (define (execute-tool-calls! ag tool-calls)
      (let ((ctx (make-agent-tool-ctx ag)))
        (if (or (<= (length tool-calls) 1)
                (any-requires-approval? ag tool-calls))
            ;; Sequential in the agent's own continuation so shift/reset works.
            (let loop ((rest tool-calls))
              (unless (null? rest)
                (if (agent-cancelled? ag)
                    (begin
                      (record-cancelled-tool-calls! ag rest)
                      (check-cancelled! ag))
                    (let ((msg (execute-single-tool-with-hitl ag (car rest) ctx rest)))
                      (if (eq? msg 'cancelled)
                          (begin
                            (record-cancelled-tool-calls! ag rest)
                            (check-cancelled! ag))
                          (begin
                            (agent-add-message! ag msg)
                            (loop (cdr rest))))))))
            ;; Multiple non-HITL tool calls run concurrently on virtual threads.
            (let* ((thunks
                     (map (lambda (tc)
                            (let ((cid (openai-tool-call-id tc)))
                              (cons cid
                                    (lambda ()
                                      (let* ((name (openai-tool-call-name tc))
                                             (args (openai-tool-call-arguments tc))
                                             (t (tool-registry-ref (agent-tools ag) name)))
                                        (if t
                                            (invoke-tool-safely ag cid t args ctx)
                                            (let ((err-json
                                                    (json->string
                                                      (list (cons 'error
                                                                  (string-append "unknown tool: " name))))))
                                              (run-before-tool-hooks! ag cid name args)
                                              (run-after-tool-hooks! ag cid name args err-json #f)
                                              err-json)))))))
                          tool-calls))
                   (results (scheduler-run-tools (agent-scheduler ag) thunks)))
              (for-each
                (lambda (tc res-entry)
                  (let* ((outcome (cdr res-entry))
                         (body (cond
                                 ((eq? (car outcome) 'ok) (cdr outcome))
                                 ((agent-cancelled-error? (cdr outcome))
                                  (json->string (list (cons 'cancelled #t)
                                                      (cons 'error "cancelled"))))
                                 (else
                                  (json->string
                                    (list (cons 'error (format-exception (cdr outcome)))))))))
                    (agent-add-message! ag
                      (make-tool-message (openai-tool-call-id tc)
                                         (openai-tool-call-name tc)
                                         body))))
                tool-calls results)))))

    ;; ---- Single Step & ReAct Loop ----

    ;; Runs one LLM turn (+ any resulting tool executions).
    ;; Returns (values 'done content) or (values 'continue #f).
    (define (agent-step! ag)
      (unless (agent? ag)
        (error "agent-step!: expected an agent" ag))
      (check-cancelled! ag)
      (run-before-turn-hooks! ag)
      (check-cancelled! ag)
      (let* ((msgs (build-request-messages ag))
             (schemas (tool-registry->openai-schemas (agent-tools ag)))
             (resp (agent-llm-complete! ag msgs schemas))
             (content (openai-response-content resp))
             (tcs (openai-response-tool-calls resp)))
        (agent-last-response-set! ag resp)
        (agent-step-count-set! ag (+ (agent-step-count ag) 1))
        (run-after-turn-hooks! ag resp)
        (agent-add-message! ag (make-assistant-message content tcs))
        (when (agent-cancelled? ag)
          (unless (null? tcs)
            (record-cancelled-tool-calls! ag tcs))
          (check-cancelled! ag))
        (if (null? tcs)
            (values 'done (or content ""))
            (begin
              (execute-tool-calls! ag tcs)
              (check-cancelled! ag)
              (values 'continue #f)))))

    ;; Runs the agent on `user-prompt` (or continues from existing messages if
    ;; `user-prompt` is #f). Wrapped in `reset` so HITL tools can suspend via
    ;; `shift` and return an <agent-interrupt>.
    (define agent-run!
      (case-lambda
        ((ag) (agent-run! ag #f))
        ((ag user-prompt)
         (unless (agent? ag)
           (error "agent-run!: expected an agent" ag))
         (check-cancelled! ag)
         (when (string? user-prompt)
           (agent-add-message! ag (make-user-message user-prompt)))
         (reset
           (let loop ((turns 0))
             (check-cancelled! ag)
             (when (>= turns (agent-max-steps ag))
               (error "agent-run!: exceeded max-steps" (agent-max-steps ag)))
             (call-with-values
               (lambda () (agent-step! ag))
               (lambda (status result)
                 (if (eq? status 'done)
                     result
                     (loop (+ turns 1))))))))))

    ;; ---- Checkpointing, Forking, and Portable Image Migration ----

    (define (config->image-alist cfg)
      ;; Secret-safe: never serialize api-key into an image.
      (list (cons 'base-url (openai-config-base-url cfg))
            (cons 'api-key #f)
            (cons 'model (openai-config-model cfg))
            (cons 'temperature (openai-config-temperature cfg))
            (cons 'max-tokens (openai-config-max-tokens cfg))
            (cons 'extra-headers (openai-config-extra-headers cfg))))

    (define (image-alist->config alist api-key-override base-url-override)
      (define (ref k def)
        (let ((p (assq k alist))) (if p (cdr p) def)))
      (make-openai-config
        (or base-url-override (ref 'base-url "https://api.openai.com/v1"))
        api-key-override
        (ref 'model "gpt-4o-mini")
        (ref 'temperature #f)
        (ref 'max-tokens #f)
        (ref 'extra-headers '())))

    (define (deep-copy-datum x)
      (cond
        ((pair? x) (cons (deep-copy-datum (car x)) (deep-copy-datum (cdr x))))
        ((vector? x)
         (let* ((n (vector-length x))
                (v (make-vector n)))
           (let loop ((i 0))
             (if (= i n)
                 v
                 (begin
                   (vector-set! v i (deep-copy-datum (vector-ref x i)))
                   (loop (+ i 1)))))))
        ((bytevector? x) (bytevector-copy x))
        ((string? x) (string-copy x))
        (else x)))

    (define (agent-snapshot-image ag)
      (unless (agent? ag)
        (error "agent-snapshot-image: expected an agent" ag))
      (make-agent-image-datum
        (agent-id ag)
        (config->image-alist (agent-config ag))
        (agent-system-prompt ag)
        (deep-copy-datum (agent-messages ag))
        (memory->alist (agent-memory ag))
        (deep-copy-datum (agent-code-bindings ag))
        (agent-step-count ag)
        (agent-max-steps ag)
        (deep-copy-datum (agent-checkpoints ag))
        (tool-registry-names (agent-tools ag))))

    (define (agent-dump-image-string ag)
      (agent-image->string (agent-snapshot-image ag)))

    (define (agent-dump-image ag path)
      (agent-image-dump-file (agent-snapshot-image ag) path))

    (define (rehydrate-agent img api-key tools scheduler base-url-override)
      (let* ((cfg-alist (agent-image-ref img 'config '()))
             (cfg (image-alist->config cfg-alist api-key base-url-override))
             (sys (agent-image-ref img 'system-prompt ""))
             (msgs (deep-copy-datum (agent-image-ref img 'messages '())))
             (mem (make-agent-memory))
             (code-b (deep-copy-datum (agent-image-ref img 'code-bindings '())))
             (steps (agent-image-ref img 'step-count 0))
             (max-s (agent-image-ref img 'max-steps 16))
             (ckpts (deep-copy-datum (agent-image-ref img 'checkpoints '())))
             (aid (agent-image-ref img 'agent-id (gen-agent-id))))
        (let ((bus (make-agent-bus)))
          (memory-load-alist! mem (agent-image-ref img 'memory '()))
          (bus-register! bus aid)
          (%make-agent aid cfg sys msgs mem tools scheduler bus
                       (vector code-b) steps max-s ckpts '() '() #f
                       (make-atomic-box #f) #f))))

    (define agent-load-image-string
      (case-lambda
        ((img-str api-key)
         (agent-load-image-string img-str api-key (make-standard-tool-registry)
                                  (make-agent-scheduler) #f))
        ((img-str api-key tools)
         (agent-load-image-string img-str api-key tools (make-agent-scheduler) #f))
        ((img-str api-key tools scheduler)
         (agent-load-image-string img-str api-key tools scheduler #f))
        ((img-str api-key tools scheduler base-url-override)
         (rehydrate-agent (string->agent-image img-str)
                          api-key tools scheduler base-url-override))))

    (define agent-load-image
      (case-lambda
        ((path api-key)
         (agent-load-image path api-key (make-standard-tool-registry)
                           (make-agent-scheduler) #f))
        ((path api-key tools)
         (agent-load-image path api-key tools (make-agent-scheduler) #f))
        ((path api-key tools scheduler)
         (agent-load-image path api-key tools scheduler #f))
        ((path api-key tools scheduler base-url-override)
         (rehydrate-agent (agent-image-load-file path)
                          api-key tools scheduler base-url-override))))

    (define (agent-checkpoint! ag name)
      (unless (agent? ag)
        (error "agent-checkpoint!: expected an agent" ag))
      (let* ((key (if (symbol? name) name (string->symbol name)))
             (snap (make-agent-image-datum
                     (agent-id ag)
                     (config->image-alist (agent-config ag))
                     (agent-system-prompt ag)
                     (deep-copy-datum (agent-messages ag))
                     (memory->alist (agent-memory ag))
                     (deep-copy-datum (agent-code-bindings ag))
                     (agent-step-count ag)
                     (agent-max-steps ag)
                     '()
                     (tool-registry-names (agent-tools ag))))
             (prev (let loop ((xs (agent-checkpoints ag)) (acc '()))
                     (cond
                       ((null? xs) (reverse acc))
                       ((eq? (caar xs) key) (loop (cdr xs) acc))
                       (else (loop (cdr xs) (cons (car xs) acc)))))))
        (agent-checkpoints-set! ag (cons (cons key snap) prev))
        key))

    (define (agent-restore-checkpoint! ag name)
      (unless (agent? ag)
        (error "agent-restore-checkpoint!: expected an agent" ag))
      (let* ((key (if (symbol? name) name (string->symbol name)))
             (entry (assq key (agent-checkpoints ag))))
        (unless entry
          (error "agent-restore-checkpoint!: checkpoint not found" name))
        (let ((snap (cdr entry)))
          (agent-system-prompt-set! ag (agent-image-ref snap 'system-prompt ""))
          (agent-messages-set! ag (deep-copy-datum (agent-image-ref snap 'messages '())))
          (memory-load-alist! (agent-memory ag) (agent-image-ref snap 'memory '()))
          (agent-code-bindings-set! ag (deep-copy-datum (agent-image-ref snap 'code-bindings '())))
          (agent-step-count-set! ag (agent-image-ref snap 'step-count 0))
          ag)))

    (define (agent-fork ag)
      (unless (agent? ag)
        (error "agent-fork: expected an agent" ag))
      (let ((child-tools (make-tool-registry)))
        (for-each (lambda (t) (tool-registry-register! child-tools t))
                  (tool-registry-all (agent-tools ag)))
        (let ((cid (gen-agent-id))
              (shared-bus (agent-bus ag)))
          (bus-register! shared-bus cid)
          (%make-agent
            cid
            (agent-config ag)
            (agent-system-prompt ag)
            (deep-copy-datum (agent-messages ag))
            (agent-memory-copy (agent-memory ag))
            child-tools
            (agent-scheduler ag)
            shared-bus
            (vector (deep-copy-datum (agent-code-bindings ag)))
            (agent-step-count ag)
            (agent-max-steps ag)
            (deep-copy-datum (agent-checkpoints ag))
            (list-copy (agent-extensions ag))
            (list-copy (agent-llm-hooks ag))
            #f
            (make-atomic-box #f)
            (lambda () (agent-cancelled? ag))))))

    ;; ---- Sub-Agent Orchestration ----

    (define agent-spawn-subagent
      (case-lambda
        ((parent prompt)
         (agent-spawn-subagent parent prompt (agent-system-prompt parent)))
        ((parent prompt sub-system-prompt)
         (let ((child (agent-fork parent)))
           (agent-system-prompt-set! child sub-system-prompt)
           (agent-messages-set! child '())
           (agent-step-count-set! child 0)
           (scheduler-spawn (agent-scheduler parent)
             (string-append "subagent:" (agent-id child))
             (lambda ()
               (dynamic-wind
                 (lambda () (values))
                 (lambda () (agent-run! child prompt))
                 (lambda () (bus-unregister! (agent-bus child) (agent-id child))))))))))

    (define (make-subagent-tool)
      (make-tool
        "spawn_subagent"
        "Spawn an isolated child agent on a virtual thread with a snapshot of current NPL object memory and wait for its final response."
        (list (cons 'type "object")
              (cons 'properties
                    (list (cons 'prompt
                                (list (cons 'type "string")
                                      (cons 'description "Task instruction for the sub-agent.")))))
              (cons 'required (vector "prompt")))
        (lambda (args ctx)
          (let ((prompt (let ((p (assq 'prompt args))) (and p (cdr p)))))
            (unless (and (string? prompt) (> (string-length prompt) 0))
              (error "spawn_subagent: prompt must be a non-empty string"))
            ((tool-context-spawn-subagent ctx) prompt)))))
    ;; ---- Inter-Agent Mailbox Messaging (Actor IPC) ----

    (define (agent-peers ag)
      (unless (agent? ag)
        (error "agent-peers: expected an agent" ag))
      (let ((self (agent-id ag)))
        (let loop ((xs (bus-agents (agent-bus ag))) (acc '()))
          (cond
            ((null? xs) (reverse acc))
            ((string=? (car xs) self) (loop (cdr xs) acc))
            (else (loop (cdr xs) (cons (car xs) acc)))))))

    (define agent-send-message!
      (case-lambda
        ((ag to-id payload)
         (agent-send-message! ag to-id payload #f #f))
        ((ag to-id payload topic)
         (agent-send-message! ag to-id payload topic #f))
        ((ag to-id payload topic timeout-sec)
         (unless (agent? ag)
           (error "agent-send-message!: expected an agent" ag))
         (bus-send! (agent-bus ag) (agent-id ag) to-id payload topic timeout-sec))))

    (define agent-broadcast-message!
      (case-lambda
        ((ag payload) (agent-broadcast-message! ag payload #f))
        ((ag payload topic)
         (unless (agent? ag)
           (error "agent-broadcast-message!: expected an agent" ag))
         (bus-broadcast! (agent-bus ag) (agent-id ag) payload topic))))

    (define (agent-try-recv-message! ag)
      (unless (agent? ag)
        (error "agent-try-recv-message!: expected an agent" ag))
      (bus-try-recv! (agent-bus ag) (agent-id ag)))

    (define agent-recv-message!
      (case-lambda
        ((ag) (agent-recv-message! ag #f))
        ((ag timeout-sec)
         (unless (agent? ag)
           (error "agent-recv-message!: expected an agent" ag))
         (let ((deadline (and (number? timeout-sec)
                              (+ (current-second) timeout-sec))))
           (let loop ()
             (check-cancelled! ag)
             (let ((env (bus-try-recv! (agent-bus ag) (agent-id ag))))
               (cond
                 (env env)
                 ((and deadline (>= (current-second) deadline)) #f)
                 (else
                  (virtual-thread-sleep! 0.001)
                  (loop)))))))))

    (define (payload->json-value v)
      (cond
        ((or (string? v) (number? v) (boolean? v)) v)
        ((eq? v 'null) 'null)
        (else
         (let ((out (open-output-string)))
           (write v out)
           (get-output-string out)))))

    (define (envelope->json-alist env)
      (list (cons 'from (envelope-from env))
            (cons 'to (envelope-to env))
            (cons 'topic (or (envelope-topic env) 'null))
            (cons 'payload (payload->json-value (envelope-payload env)))
            (cons 'timestamp (envelope-timestamp env))))

    (define (make-messaging-tools)
      (list
        (make-tool
          "send_message"
          "Send a message to another active agent on the shared mailbox bus (use to='*' to broadcast to all peers)."
          (list (cons 'type "object")
                (cons 'properties
                      (list (cons 'to
                                  (list (cons 'type "string")
                                        (cons 'description "Recipient agent ID, or '*' to broadcast.")))
                            (cons 'payload
                                  (list (cons 'type "string")
                                        (cons 'description "Message content to deliver.")))
                            (cons 'topic
                                  (list (cons 'type "string")
                                        (cons 'description "Optional topic tag.")))))
                (cons 'required (vector "to" "payload")))
          (lambda (args ctx)
            (let ((bus (tool-context-bus ctx))
                  (self (tool-context-agent-id ctx))
                  (to (let ((p (assq 'to args))) (and p (cdr p))))
                  (payload (let ((p (assq 'payload args))) (and p (cdr p))))
                  (topic (let ((p (assq 'topic args))) (and p (cdr p)))))
              (unless (and bus self)
                (error "send_message: agent bus not available in tool context"))
              (unless (and (string? to) (> (string-length to) 0))
                (error "send_message: to must be a non-empty string"))
              (if (string=? to "*")
                  (let ((n (bus-broadcast! bus self payload topic)))
                    (json->string (list (cons 'broadcast #t) (cons 'delivered n))))
                  (let ((ok? (bus-send! bus self to payload topic 5.0)))
                    (json->string (list (cons 'sent ok?) (cons 'to to))))))))
        (make-tool
          "recv_message"
          "Receive the next message from this agent's mailbox. Non-blocking by default; pass timeout_ms (up to 30000) to wait cooperatively."
          (list (cons 'type "object")
                (cons 'properties
                      (list (cons 'timeout_ms
                                  (list (cons 'type "integer")
                                        (cons 'description "Optional wait timeout in milliseconds (0 = non-blocking, max 30000)."))))))
          (lambda (args ctx)
            (let* ((bus (tool-context-bus ctx))
                   (self (tool-context-agent-id ctx))
                   (raw-ms (let ((p (assq 'timeout_ms args))) (and p (cdr p))))
                   (ms (if (and (number? raw-ms) (> raw-ms 0))
                           (min 30000 raw-ms)
                           0)))
              (unless (and bus self)
                (error "recv_message: agent bus not available in tool context"))
              (if (= ms 0)
                  (let ((env (bus-try-recv! bus self)))
                    (if env
                        (json->string (list (cons 'received #t)
                                            (cons 'message (envelope->json-alist env))))
                        (json->string (list (cons 'received #f)))))
                  (let ((deadline (+ (current-second) (/ ms 1000.0))))
                    (let loop ()
                      (when (tool-context-cancelled? ctx)
                        (raise (make-agent-cancelled-error self)))
                      (let ((env (bus-try-recv! bus self)))
                        (cond
                          (env
                           (json->string (list (cons 'received #t)
                                               (cons 'message (envelope->json-alist env)))))
                          ((>= (current-second) deadline)
                           (json->string (list (cons 'received #f) (cons 'timeout #t))))
                          (else
                           (virtual-thread-sleep! 0.001)
                           (loop))))))))))
        (make-tool
          "list_agents"
          "List this agent's own ID and all peer agent IDs currently registered on the shared mailbox bus."
          (list (cons 'type "object")
                (cons 'properties '()))
          (lambda (_args ctx)
            (let ((bus (tool-context-bus ctx))
                  (self (tool-context-agent-id ctx)))
              (unless (and bus self)
                (error "list_agents: agent bus not available in tool context"))
              (let ((peers (let loop ((xs (bus-agents bus)) (acc '()))
                             (cond
                               ((null? xs) (reverse acc))
                               ((string=? (car xs) self) (loop (cdr xs) acc))
                               (else (loop (cdr xs) (cons (car xs) acc)))))))
                (json->string (list (cons 'self self)
                                    (cons 'peers (list->vector peers))
                                    (cons 'pending (bus-pending-count bus self))))))))))

    ;; Composable extension: registers send_message / recv_message / list_agents
    ;; and surfaces pending mailbox count via tail-injected dynamic context
    ;; (preserving Message 0 prompt-cache stability).
    (define (with-agent-messaging)
      (make-agent-extension
        "agent-messaging"
        (lambda (ag)
          (for-each (lambda (t) (agent-register-tool! ag t))
                    (make-messaging-tools)))
        #f
        (lambda (ag)
          (let ((n (bus-pending-count (agent-bus ag) (agent-id ag))))
            (if (> n 0)
                (string-append "Mailbox (" (agent-id ag) "): "
                               (number->string n)
                               " unread message(s). Call recv_message to read them.")
                "")))
        #f #f #f #f))
))
