;; Comprehensive end-to-end tests for (npl agent) — OpenAI-compatible native
;; NPL Agent Runtime with a local mock OpenAI HTTP/1.1 server.
(import (scheme base)
        (scheme cxr)
        (scheme write)
        (npl atomic)
        (npl fs)
        (npl http)
        (npl json)
        (npl process)
        (npl test)
        (npl thread virtual)
        (npl agent))

(test-begin "npl-agent")

;; ---- Helper: JSON lookup & Mock OpenAI HTTP/1.1 Server ----

(define (jref obj key default)
  (if (pair? obj)
      (let ((p (assq key obj)))
        (if p (cdr p) default))
      default))

(define (make-openai-ok-json content tool-calls)
  (let* ((msg (if (null? tool-calls)
                  (list (cons 'role "assistant")
                        (cons 'content content))
                  (list (cons 'role "assistant")
                        (cons 'content 'null)
                        (cons 'tool_calls (list->vector tool-calls)))))
         (choice (list (cons 'index 0)
                       (cons 'message msg)
                       (cons 'finish_reason (if (null? tool-calls) "stop" "tool_calls")))))
    (json->string
      (list (cons 'id "chatcmpl-mock-1")
            (cons 'object "chat.completion")
            (cons 'model "mock-gpt")
            (cons 'choices (vector choice))
            (cons 'usage (list (cons 'prompt_tokens 12)
                               (cons 'completion_tokens 8)
                               (cons 'total_tokens 20)))))))

(define (make-openai-ok-no-usage-json content tool-calls)
  (let* ((msg (if (null? tool-calls)
                  (list (cons 'role "assistant")
                        (cons 'content content))
                  (list (cons 'role "assistant")
                        (cons 'content 'null)
                        (cons 'tool_calls (list->vector tool-calls)))))
         (choice (list (cons 'index 0)
                       (cons 'message msg)
                       (cons 'finish_reason (if (null? tool-calls) "stop" "tool_calls")))))
    (json->string
      (list (cons 'id "chatcmpl-mock-nousage")
            (cons 'object "chat.completion")
            (cons 'model "mock-gpt")
            (cons 'choices (vector choice))))))

(define (make-mock-tool-call id name args-alist)
  (list (cons 'id id)
        (cons 'type "function")
        (cons 'function
              (list (cons 'name name)
                    (cons 'arguments (json->string args-alist))))))

(define (string-contains? haystack needle)
  (let ((hlen (string-length haystack))
        (nlen (string-length needle)))
    (let loop ((i 0))
      (cond
        ((> (+ i nlen) hlen) #f)
        ((string=? (substring haystack i (+ i nlen)) needle) #t)
        (else (loop (+ i 1)))))))

;; ---- 1. NPL-Object-Native Memory Store & Bounded Context Preview ----

(test-equal "agent-memory-rich-objects-and-concurrency"
  (list #t '(a (b . 2)) #(10 20 30) #u8(1 2 255) 2 '(plan) 8 #t)
  (let ((mem (make-agent-memory)))
    (memory-put! mem 'plan '(a (b . 2)) '(plan core))
    (memory-put! mem 'vec #(10 20 30) '(data))
    (memory-put! mem 'raw #u8(1 2 255) '(binary))
    (memory-put! mem 'plan '(a (b . 2)) '(plan))
    (memory-put! mem 'huge (make-string 500 #\x) '(big))
    (let* ((copy (agent-memory-copy mem))
           (_ (memory-put! copy 'only-in-copy 999))
           (ctx-str (memory->context-string mem))
           ;; Concurrent virtual-thread writes
           (sched (make-agent-scheduler 4))
           (cmem (make-agent-memory))
           (_ (scheduler-map sched
                (lambda (i)
                  (memory-put! cmem (string-append "k" (number->string i))
                               (list 'item i) '(concurrent)))
                '(0 1 2 3 4 5 6 7))))
      (list (not (memory-has? mem 'only-in-copy))
            (memory-get mem 'plan)
            (memory-get mem 'vec)
            (memory-get mem 'raw)
            (memory-entry-version (memory-ref-entry mem 'plan))
            (map memory-entry-key (memory-find-by-tag mem 'plan))
            (memory-size cmem)
            (string-contains? ctx-str "use memory_get for full datum")))))

;; ---- 2. Capability-Isolated NPL Code Mode: Safe Stdlib, PRNG & Stdout Isolation ----

(test-equal "npl-code-mode-stdlib-prng-and-isolation"
  (list '(4 9 16) 61 '(1 2 3 5 9) '(0 2 4 6) #t #t #t #t 123 "")
  (call-with-values
    (lambda ()
      (npl-code-eval "(define (sq x) (* x x)) (map sq '(2 3 4))" '()))
    (lambda (r1 b1)
      (call-with-values
        (lambda ()
          (npl-code-eval "(+ (sq 5) (sq 6))" b1))
        (lambda (r2 b2)
          (call-with-values
            (lambda ()
              (npl-code-eval "(list-sort < '(5 2 9 1 3))" b2))
            (lambda (sorted _b3)
              (call-with-values
                (lambda ()
                  (npl-code-eval "(list-tabulate 4 (lambda (i) (* i 2)))" b2))
                (lambda (tab _b4)
                  (call-with-values
                    (lambda ()
                      (npl-code-eval
                        "(random-seed! 12345) (let ((a (random 100)) (r (random-real))) (random-seed! 12345) (and (= a (random 100)) (>= r 0.0) (< r 1.0)))"
                        b2))
                    (lambda (prng-ok? _b5)
                      (let* ((outer-out (open-output-string))
                             (noisy-res
                               (parameterize ((current-output-port outer-out))
                                 (call-with-values
                                   (lambda () (npl-code-eval "(begin (display \"stdout-noise\") 123)" b2))
                                   (lambda (v _b) v))))
                             (leaked-stdout (get-output-string outer-out))
                             (import-err
                               (guard (exn ((error-object? exn) (error-object-message exn)))
                                 (npl-code-eval "(import (npl fs)) (fs-current-directory)" b2)
                                 ""))
                             (ctx-str (code-bindings->context-string b2))
                             (reg (make-standard-tool-registry))
                             (ctx (make-tool-context (make-agent-memory) (vector b2)
                                                     (make-agent-scheduler 2) (lambda (p) p)))
                             (eval-h (tool-handler (tool-registry-ref reg "npl_eval")))
                             (stored-msg (eval-h (list (cons 'code "(sq 7)")
                                                       (cons 'store_as "sq7"))
                                                 ctx)))
                        (list r1 r2 sorted tab prng-ok?
                              (string-contains? import-err "pre-loaded libraries")
                              (string-contains? ctx-str "- (sq x)")
                              (string-contains? stored-msg "stored in memory key 'sq7")
                              noisy-res
                              leaked-stdout)))))))))))))

;; ---- 3. Workspace-Scoped FS Tools & Path Traversal Guard ----

(test-equal "workspace-fs-tools-and-traversal-guard"
  (list "hello-npl-agent" #t #t #t)
  (let ((tmp (make-temporary-directory)))
    (dynamic-wind
      (lambda () (values))
      (lambda ()
        (let* ((reg (make-standard-tool-registry tmp))
               (ctx (make-tool-context (make-agent-memory) (vector '())
                                       (make-agent-scheduler 2) (lambda (p) p)))
               (w (tool-handler (tool-registry-ref reg "fs_write")))
               (r (tool-handler (tool-registry-ref reg "fs_read")))
               (ls (tool-handler (tool-registry-ref reg "fs_list"))))
          (w (list (cons 'path "note.txt") (cons 'content "hello-npl-agent")) ctx)
          (let ((read-back (r (list (cons 'path "note.txt")) ctx))
                (listed (ls '() ctx))
                (rel-blocked?
                  (guard (exn (else #t))
                    (r (list (cons 'path "../escape.txt")) ctx)
                    #f))
                (abs-blocked?
                  (guard (exn (else #t))
                    (r (list (cons 'path "/etc/passwd")) ctx)
                    #f)))
            (list read-back
                  (string-contains? listed "note.txt")
                  rel-blocked?
                  abs-blocked?))))
      (lambda () (delete-directory* tmp)))))

;; ---- 4. Virtual-Thread Scheduler: Bounded Concurrency, Map, Race ----

(test-equal "scheduler-bounded-concurrency-map-and-race"
  (list '(0 1 4 9 16 25 36 49) #t 'fast-win 8)
  (let* ((sched (make-agent-scheduler 2))
         (cur (make-atomic-box 0))
         (peak (make-atomic-box 0))
         (bump! (lambda (box delta)
                  (let loop ()
                    (let* ((o (atomic-box-ref box (memory-order acquire)))
                           (n (+ o delta))
                           (p (atomic-box-compare-and-swap!
                                box o n (memory-order acquire-release))))
                      (if (eqv? p o) n (loop))))))
         (record-peak! (lambda (val)
                         (let loop ()
                           (let ((p (atomic-box-ref peak (memory-order acquire))))
                             (when (> val p)
                               (let ((prev (atomic-box-compare-and-swap!
                                             peak p val (memory-order acquire-release))))
                                 (unless (eqv? prev p) (loop))))))))
         (mapped (scheduler-map sched
                   (lambda (i)
                     (let ((now (bump! cur 1)))
                       (record-peak! now)
                       (virtual-thread-sleep! 0.01)
                       (bump! cur -1)
                       (* i i)))
                   '(0 1 2 3 4 5 6 7)))
         (raced (scheduler-race (make-agent-scheduler 4)
                  (list (lambda () (virtual-thread-sleep! 0.08) 'slow)
                        (lambda () (error "boom"))
                        (lambda () (virtual-thread-sleep! 0.005) 'fast-win))))
         (stats (scheduler-stats sched)))
    (list mapped
          (<= (atomic-box-ref peak (memory-order acquire)) 2)
          raced
          (cdr (assq 'completed stats)))))

;; ---- 5. Deterministic Session Compaction (Tool Pairs + Repeated Summary Preservation) ----

(test-equal "session-compaction-preserves-tool-call-pairs-and-prior-summary"
  (list 3 4 #t "assistant" "tool" #t #t)
  (let ((msgs (list
                (make-user-message "turn 1 unique-fact-alpha")
                (make-assistant-message "reply 1 unique-fact-beta")
                (make-user-message "turn 2")
                (make-assistant-message #f (list (make-openai-tool-call "c1" "npl_eval" "{}" '())))
                (make-tool-message "c1" "npl_eval" "42")
                (make-assistant-message "reply 2"))))
    (call-with-values
      (lambda () (compact-messages msgs 2))
      (lambda (compacted dropped)
        ;; Add more turns and compact a second time; earlier summary bullets must survive!
        (let ((more (append compacted
                            (list (make-user-message "turn 3")
                                  (make-assistant-message "reply 3")))))
          (call-with-values
            (lambda () (compact-messages more 2))
            (lambda (compacted2 _dropped2)
              (let ((sum2 (message-content (car compacted2))))
                (list dropped
                      (length compacted)
                      (string-contains? (message-content (car compacted)) "[Compacted Session Summary")
                      (message-role (cadr compacted))
                      (message-role (caddr compacted))
                      (string-contains? sum2 "unique-fact-alpha")
                      (string-contains? sum2 "unique-fact-beta"))))))))))

;; ---- 6. AGENTS.md & .agents/skills Discovery & Progressive Loading ----

(test-equal "workspace-agents-md-and-skills-discovery"
  (list "Follow NPL-first engineering." '("alpha-skill") #t "Use alpha workflow.")
  (let ((tmp (make-temporary-directory)))
    (dynamic-wind
      (lambda () (values))
      (lambda ()
        (write-file-string (path-join tmp "AGENTS.md") "  Follow NPL-first engineering.\n")
        (make-directory* (path-join tmp ".agents/skills/alpha-skill"))
        (write-file-string
          (path-join tmp ".agents/skills/alpha-skill/SKILL.md")
          "---\nname: alpha-skill\ndescription: \"Run alpha checks\"\n---\nUse alpha workflow.\n")
        (let* ((agents-md (discover-agents-md tmp))
               (skills (discover-skills tmp))
               (cat (skills-catalog-string skills))
               (loader (make-load-skill-tool skills))
               (ctx (make-tool-context (make-agent-memory) (vector '())
                                       (make-agent-scheduler 1) (lambda (p) p)))
               (body ((tool-handler loader) (list (cons 'name "alpha-skill")) ctx)))
          (list agents-md
                (map skill-spec-name skills)
                (string-contains? cat "alpha-skill: Run alpha checks")
                body)))
      (lambda () (delete-directory* tmp)))))

;; ---- 7. Structured Non-String Message Content + Dynamic Context Fallback ----

(test-equal "structured-message-content-dynamic-context-fallback"
  (list 3 "user" #t)
  (let* ((cfg (make-openai-config "http://127.0.0.1:1/v1" "k" "mock-gpt"))
         (ag (make-agent cfg "Static sys."))
         (_ (memory-put! (agent-memory ag) 'k1 99 '(tag)))
         (_ (agent-add-message! ag
              (list (cons 'role "user")
                    (cons 'content (vector (list (cons 'type "text") (cons 'text "part1")))))))
         (req-msgs (agent-build-request-messages ag))
         (tail (car (reverse req-msgs))))
    (list (length req-msgs)
          (message-role tail)
          (string-contains? (message-content tail) "<runtime_context>"))))

;; ---- 8. End-to-End Mock OpenAI HTTP/1.1 Server Tests ----

(parameterize ((current-http-proxy #f))
  (let* ((auth-seen (make-atomic-box #f))
         (handler
           (lambda (req)
             (let* ((uri (http-request-uri req))
                    (auth (http-header-ref (http-request-headers req) "authorization"))
                    (body-str (utf8->string (http-request-body req))))
               (when (and auth (not (string=? auth "Bearer bad-key")))
                 (atomic-box-compare-and-swap! auth-seen #f auth (memory-order acquire-release)))
               (cond
                 ((not (string=? uri "/v1/chat/completions"))
                  (make-http-response 404 '(("Content-Type" . "application/json"))
                    "{\"error\":{\"message\":\"not found\"}}"))
                 ((and auth (string=? auth "Bearer bad-key"))
                  (make-http-response 401 '(("Content-Type" . "application/json"))
                    "{\"error\":{\"message\":\"invalid api key\"}}"))
                 (else
                  (let* ((payload (string->json body-str))
                         (msgs (vector->list (jref payload 'messages '#())))
                         (last-msg (car (reverse msgs)))
                         (last-role (jref last-msg 'role ""))
                         (last-content (or (jref last-msg 'content "") ""))
                         (sys-content (jref (car msgs) 'content "")))
                    (cond
                      ;; Scenario 0: LLM compaction summarizer request
                      ((string-contains? sys-content "Summarize the following earlier agent turns")
                       (make-http-response 200 '(("Content-Type" . "application/json"))
                         (make-openai-ok-json
                           (if (string-contains? last-content "artifact=/tmp/release-abc.zip")
                               "- Preserved artifact=/tmp/release-abc.zip"
                               "- Missing artifact path")
                           '())))

                      ;; Scenario 1: Code Mode + Object Memory + Code Bindings Context
                      ((and (string=? last-role "user")
                            (string-contains? last-content "CODE_MODE_TASK"))
                       (make-http-response 200 '(("Content-Type" . "application/json"))
                         (make-openai-ok-json #f
                           (list (make-mock-tool-call "call_cm_1" "npl_eval"
                                   (list (cons 'code "(define (sq x) (* x x)) (map sq '(2 3 4))")
                                         (cons 'store_as "squares")))))))
                      ((and (string=? last-role "tool")
                            (string=? (jref last-msg 'tool_call_id "") "call_cm_1"))
                       (if (and (not (string-contains? sys-content "NPL Object Memory:"))
                                (not (string-contains? sys-content "Persistent NPL Code Mode"))
                                (string-contains? last-content "<runtime_context>")
                                (string-contains? last-content "- squares (code-mode) = (4 9 16)")
                                (string-contains? last-content "- (sq x)"))
                           (make-http-response 200 '(("Content-Type" . "application/json"))
                             (make-openai-ok-json #f
                               (list (make-mock-tool-call "call_cm_2" "npl_eval"
                                       (list (cons 'code "(+ (sq 5) (sq 6))"))))))
                           (make-http-response 200 '(("Content-Type" . "application/json"))
                             (make-openai-ok-json "ERROR: memory or bindings context missing" '()))))
                      ((and (string=? last-role "tool")
                            (string=? (jref last-msg 'tool_call_id "") "call_cm_2"))
                       (let ((val-ok? (and (string-contains? last-content "61")
                                           (not (string-contains? sys-content "NPL Object Memory:")))))
                         (make-http-response 200 '(("Content-Type" . "application/json"))
                           (make-openai-ok-json (if val-ok? "sum=61" (string-append "bad:" last-content)) '()))))

                      ;; Scenario 2: Parallel tool calls in one turn
                      ((and (string=? last-role "user")
                            (string-contains? last-content "PARALLEL_TOOLS_TASK"))
                       (make-http-response 200 '(("Content-Type" . "application/json"))
                         (make-openai-ok-json #f
                           (list (make-mock-tool-call "p1" "slow_echo" (list (cons 'tag "A")))
                                 (make-mock-tool-call "p2" "slow_echo" (list (cons 'tag "B")))
                                 (make-mock-tool-call "p3" "slow_echo" (list (cons 'tag "C")))))))
                      ((and (string=? last-role "tool")
                            (string=? (jref last-msg 'tool_call_id "") "p3"))
                       (let* ((rev (reverse msgs))
                              (c3 (jref (car rev) 'content ""))
                              (c2 (jref (cadr rev) 'content ""))
                              (c1 (jref (caddr rev) 'content "")))
                         (make-http-response 200 '(("Content-Type" . "application/json"))
                           (make-openai-ok-json (string-append c1 "," c2 "," c3) '()))))

                      ;; Scenario 3: Sub-agent delegation
                      ((and (string=? last-role "user")
                            (string-contains? last-content "DELEGATE_TASK"))
                       (make-http-response 200 '(("Content-Type" . "application/json"))
                         (make-openai-ok-json #f
                           (list (make-mock-tool-call "sub1" "spawn_subagent"
                                   (list (cons 'prompt "CHILD_WORK")))))))
                      ((and (string=? last-role "user")
                            (string-contains? last-content "CHILD_WORK"))
                       (make-http-response 200 '(("Content-Type" . "application/json"))
                         (make-openai-ok-json
                           (if (and (not (string-contains? sys-content "NPL Object Memory:"))
                                    (string-contains? last-content "- shared-seed (seed) = 42"))
                               "child-ok:42"
                               "child-missing-seed")
                           '())))
                      ((and (string=? last-role "tool")
                            (string=? (jref last-msg 'tool_call_id "") "sub1"))
                       (make-http-response 200 '(("Content-Type" . "application/json"))
                         (make-openai-ok-json
                           (if (string-contains? last-content "child-ok:42")
                               "parent-got:child-ok:42"
                               (string-append "parent-got:" last-content))
                           '())))

                      ;; Scenario 4: HITL shift/reset interrupt & resume
                      ((and (string=? last-role "user")
                            (string-contains? last-content "DEPLOY_TASK"))
                       (make-http-response 200 '(("Content-Type" . "application/json"))
                         (make-openai-ok-json #f
                           (list (make-mock-tool-call "dep1" "deploy_release"
                                   (list (cons 'version "v1.2")))))))
                      ((and (string=? last-role "tool")
                            (string=? (jref last-msg 'tool_call_id "") "dep1"))
                       (let ((reply (if (string-contains? last-content "\"denied\":true")
                                        "deploy-aborted"
                                        (string-append "deploy-finished:" last-content))))
                         (make-http-response 200 '(("Content-Type" . "application/json"))
                           (make-openai-ok-json reply '()))))

                      ;; Scenario 5: Post-migration continuation using persisted Code Mode binding
                      ((and (string=? last-role "user")
                            (string-contains? last-content "AFTER_MIGRATION"))
                       (make-http-response 200 '(("Content-Type" . "application/json"))
                         (make-openai-ok-json #f
                           (list (make-mock-tool-call "mig1" "npl_eval"
                                   (list (cons 'code "(* factor 6)")))))))
                      ((and (string=? last-role "tool")
                            (string=? (jref last-msg 'tool_call_id "") "mig1"))
                       (let ((ok? (and (string-contains? last-content "42")
                                       (not (string-contains? sys-content "NPL Object Memory:"))
                                       (not (string-contains? sys-content "Persistent NPL Code Mode")))))
                         (make-http-response 200 '(("Content-Type" . "application/json"))
                           (make-openai-ok-json
                             (if ok? "migrated-result=42" (string-append "cache-broken:" sys-content)) '()))))

                      ;; Scenario 6: Composable workspace context (AGENTS.md + load_skill)
                      ((and (string=? last-role "user")
                            (string-contains? last-content "WORKSPACE_SKILL_TASK"))
                       (if (and (string-contains? sys-content "Project Instructions (AGENTS.md)")
                                (string-contains? sys-content "deploy-guide: Release checklist"))
                           (make-http-response 200 '(("Content-Type" . "application/json"))
                             (make-openai-ok-json #f
                               (list (make-mock-tool-call "sk1" "load_skill"
                                       (list (cons 'name "deploy-guide"))))))
                           (make-http-response 200 '(("Content-Type" . "application/json"))
                             (make-openai-ok-json "ERROR: workspace context missing" '()))))
                      ((and (string=? last-role "tool")
                            (string=? (jref last-msg 'tool_call_id "") "sk1"))
                       (make-http-response 200 '(("Content-Type" . "application/json"))
                         (make-openai-ok-json (string-append "skill-body:" last-content) '())))

                      ;; Scenario 7: Failed tool execution (disallowed import in npl_eval)
                      ((and (string=? last-role "user")
                            (string-contains? last-content "FAIL_TOOL_TASK"))
                       (make-http-response 200 '(("Content-Type" . "application/json"))
                         (make-openai-ok-json #f
                           (list (make-mock-tool-call "fail1" "npl_eval"
                                   (list (cons 'code "(import (npl fs)) 1")))))))
                      ((and (string=? last-role "tool")
                            (string=? (jref last-msg 'tool_call_id "") "fail1"))
                       (make-http-response 200 '(("Content-Type" . "application/json"))
                         (make-openai-ok-json "handled-tool-error" '())))

                      ;; Scenario 8: No-usage response with large tool call payload
                      ((and (string=? last-role "user")
                            (string-contains? last-content "NO_USAGE_LARGE_TC"))
                       (make-http-response 200 '(("Content-Type" . "application/json"))
                         (make-openai-ok-no-usage-json #f
                           (list (make-mock-tool-call "big1" "npl_eval"
                                   (list (cons 'code (string-append "(string-length \"" (make-string 1200 #\z) "\")"))))))))
                      ((and (string=? last-role "tool")
                            (string=? (jref last-msg 'tool_call_id "") "big1"))
                       (make-http-response 200 '(("Content-Type" . "application/json"))
                         (make-openai-ok-no-usage-json "done-big" '())))

                      ;; Scenario 9: Slow prompt for live ACP session/cancel test
                      ((and (string=? last-role "user")
                            (string-contains? last-content "SLOW_CANCEL_TASK"))
                       (virtual-thread-sleep! 0.08)
                       (make-http-response 200 '(("Content-Type" . "application/json"))
                         (make-openai-ok-json "too-late" '())))

                      (else
                       (make-http-response 200 '(("Content-Type" . "application/json"))
                         (make-openai-ok-json (string-append "echo:" last-content) '()))))))))))
         (srv (http-server-start "127.0.0.1" 0 handler))
         (port (http-server-port srv))
         (base-url (string-append "http://127.0.0.1:" (number->string port) "/v1")))
    (dynamic-wind
      (lambda () (values))
      (lambda ()
        ;; 8a. OpenAI error handling on 401
        (test-equal "openai-http-401-error"
          '(401 "invalid api key")
          (guard (exn
                   ((openai-error? exn)
                    (list (openai-error-status exn) (openai-error-message exn))))
            (let ((bad-cfg (make-openai-config base-url "bad-key" "mock-gpt")))
              (openai-chat-completion bad-cfg (list (make-user-message "hi")))
              'unexpected-success)))

        ;; 8b. Multi-turn Code Mode + NPL Object Memory + Code Bindings Context
        (test-equal "e2e-code-mode-and-memory"
          (list "sum=61" '(4 9 16) "Bearer test-secret-key" 3)
          (let* ((cfg (make-openai-config base-url "test-secret-key" "mock-gpt"))
                 (ag (agent-use! (make-agent cfg) (with-code-bindings-context)))
                 (ans (agent-run! ag "CODE_MODE_TASK")))
            (list ans
                  (memory-get (agent-memory ag) 'squares)
                  (atomic-box-ref auth-seen (memory-order acquire))
                  (agent-step-count ag))))

        ;; 8c. Concurrent tool execution on virtual threads
        (test-equal "e2e-parallel-tool-calls"
          "done:A,done:B,done:C"
          (let* ((cfg (make-openai-config base-url "test-secret-key" "mock-gpt"))
                 (tools (make-standard-tool-registry))
                 (_ (tool-registry-register! tools
                      (make-tool "slow_echo" "Echo after brief async sleep"
                        (list (cons 'type "object")
                              (cons 'properties (list (cons 'tag (list (cons 'type "string"))))))
                        (lambda (args ctx)
                          (virtual-thread-sleep! 0.01)
                          (string-append "done:" (cdr (assq 'tag args)))))))
                 (ag (make-agent cfg "You are a parallel test agent." tools)))
            (agent-run! ag "PARALLEL_TOOLS_TASK")))

        ;; 8d. Sub-agent delegation with memory snapshot inheritance
        (test-equal "e2e-subagent-delegation"
          "parent-got:child-ok:42"
          (let* ((cfg (make-openai-config base-url "test-secret-key" "mock-gpt"))
                 (tools (make-standard-tool-registry))
                 (_ (tool-registry-register! tools (make-subagent-tool)))
                 (ag (make-agent cfg "Parent agent." tools)))
            (memory-put! (agent-memory ag) 'shared-seed 42 '(seed))
            (agent-run! ag "DELEGATE_TASK")))

        ;; 8e. Delimited continuation HITL interrupt, deny, and approve
        (test-equal "e2e-hitl-shift-reset-interrupt"
          (list #t "deploy_release" "deploy-aborted" "deploy-finished:deployed-v1.2")
          (let* ((cfg (make-openai-config base-url "test-secret-key" "mock-gpt"))
                 (make-deploy-tools
                   (lambda ()
                     (let ((reg (make-standard-tool-registry)))
                       (tool-registry-register! reg
                         (make-tool "deploy_release" "Deploy a release version"
                           (list (cons 'type "object")
                                 (cons 'properties (list (cons 'version (list (cons 'type "string"))))))
                           (lambda (args ctx)
                             (string-append "deployed-" (cdr (assq 'version args))))
                           #t))
                       reg)))
                 ;; Deny path
                 (ag1 (make-agent cfg "Deploy agent." (make-deploy-tools)))
                 (intr1 (agent-run! ag1 "DEPLOY_TASK"))
                 (res-deny ((agent-interrupt-resume intr1) 'deny))
                 ;; Approve path
                 (ag2 (make-agent cfg "Deploy agent." (make-deploy-tools)))
                 (intr2 (agent-run! ag2 "DEPLOY_TASK"))
                 (res-approve ((agent-interrupt-resume intr2) 'approve)))
            (list (agent-interrupt? intr1)
                  (agent-interrupt-tool-name intr1)
                  res-deny
                  res-approve)))

        ;; 8f. Composable Budget Guard (Full Request + Tool-Call Fallback + LLM Compaction Accounting)
        (test-equal "e2e-composable-budget-compact-and-skills"
          (list "skill-body:Run npl --locked test first." 40 2 #t #t #t #t #t #t)
          (let ((tmp (make-temporary-directory)))
            (dynamic-wind
              (lambda () (values))
              (lambda ()
                (write-file-string (path-join tmp "AGENTS.md") "Always verify with npl test.")
                (make-directory* (path-join tmp ".agents/skills/deploy-guide"))
                (write-file-string
                  (path-join tmp ".agents/skills/deploy-guide/SKILL.md")
                  "---\nname: deploy-guide\ndescription: Release checklist\n---\nRun npl --locked test first.\n")
                (let* ((cfg (make-openai-config base-url "test-secret-key" "mock-gpt"))
                       ;; Budget allows 2 turns (20 tokens/turn = 40), blocks 3rd turn
                       (budget (make-agent-budget 40 #f #f))
                       (ag (make-agent cfg "Composable test agent.")))
                  (agent-use! ag (with-workspace-context tmp))
                  (agent-use! ag (with-budget-guard budget))
                  (agent-use! ag (with-auto-compact 15 2 'deterministic))
                  (let* ((ans (agent-run! ag "WORKSPACE_SKILL_TASK"))
                         (tot (budget-total-tokens budget))
                         (turns (budget-turns budget))
                         (exceeded?
                           (guard (exn ((budget-exceeded-error? exn) #t))
                             (agent-run! ag "SHOULD_EXCEED_BUDGET")
                             #f))
                         ;; Verify large system prompt triggers max-prompt-tokens cap
                         (sys-cap-blocked?
                           (let* ((b-sys (make-agent-budget #f 100 #f))
                                  (ag-sys (make-agent cfg (make-string 1200 #\s))))
                             (agent-use! ag-sys (with-budget-guard b-sys))
                             (guard (exn ((budget-exceeded-error? exn) #t))
                               (agent-run! ag-sys "hi")
                               #f)))
                         ;; Verify fallback completion usage counts large tool-call arguments (> 250 tokens)
                         (tc-fallback-ok?
                           (let* ((b-tc (make-agent-budget #f #f #f))
                                  (ag-tc (make-agent cfg "Tool fallback test.")))
                             (agent-use! ag-tc (with-budget-guard b-tc))
                             (agent-run! ag-tc "NO_USAGE_LARGE_TC")
                             (> (budget-completion-tokens b-tc) 250)))
                         ;; Verify LLM-mode compaction passes raw tool results AND records budget usage
                         (llm-compact-ok?
                           (let* ((b-cmp (make-agent-budget 1000 #f #f))
                                  (ag-cmp (make-agent cfg "LLM compact test.")))
                             (agent-use! ag-cmp (with-budget-guard b-cmp))
                             (agent-add-message! ag-cmp (make-user-message "build release"))
                             (agent-add-message! ag-cmp
                               (make-assistant-message #f (list (make-openai-tool-call "r1" "npl_eval" "{}" '()))))
                             (agent-add-message! ag-cmp (make-tool-message "r1" "npl_eval" "artifact=/tmp/release-abc.zip"))
                             (agent-add-message! ag-cmp (make-user-message "next"))
                             (agent-compact! ag-cmp 1 'llm)
                             (and (string-contains? (message-content (car (agent-messages ag-cmp)))
                                                    "artifact=/tmp/release-abc.zip")
                                  (= (budget-total-tokens b-cmp) 20))))
                         ;; Verify auto-compact works
                         (compacted?
                           (let ((ag2 (make-agent cfg "Compact test.")))
                             (agent-use! ag2 (with-auto-compact 20 2 'deterministic))
                             (agent-add-message! ag2 (make-user-message (make-string 120 #\a)))
                             (agent-add-message! ag2 (make-assistant-message (make-string 120 #\b)))
                             (agent-add-message! ag2 (make-user-message (make-string 120 #\c)))
                             (agent-add-message! ag2 (make-assistant-message (make-string 120 #\d)))
                             (agent-run! ag2 "ping")
                             (string-contains? (message-content (car (agent-messages ag2)))
                                               "[Compacted Session Summary"))))
                    (list ans tot turns exceeded? compacted?
                          sys-cap-blocked? tc-fallback-ok? llm-compact-ok?
                          ;; Verify exhausted budget also blocks LLM-mode compaction
                          (guard (exn ((budget-exceeded-error? exn) #t))
                            (agent-compact! ag 1 'llm)
                            #f)))))
              (lambda () (delete-directory* tmp)))))

        ;; 8g. Checkpoint/Rewind + Portable Image Dump & Cross-Session Migration
        (test-equal "e2e-checkpoint-and-image-migration"
          (list 'v1 #f #u8(1 2 3 4) #(alpha beta) "migrated-result=42")
          (let ((tmp (make-temporary-directory)))
            (dynamic-wind
              (lambda () (values))
              (lambda ()
                (let* ((cfg (make-openai-config base-url "super-secret-api-key" "mock-gpt"))
                       (ag (make-agent cfg))
                       (img-path (path-join tmp "session.nplimg")))
                  (memory-put! (agent-memory ag) 'stage 'v1 '(checkpoint))
                  (agent-checkpoint! ag 'before-mutation)
                  (memory-put! (agent-memory ag) 'stage 'corrupted '(checkpoint))
                  (agent-restore-checkpoint! ag 'before-mutation)
                  (let* ((restored-stage (memory-get (agent-memory ag) 'stage))
                         (ag2 (agent-use! (make-agent cfg) (with-code-bindings-context))))
                    (memory-put! (agent-memory ag2) 'blob #u8(1 2 3 4) '(bin))
                    (memory-put! (agent-memory ag2) 'tags #(alpha beta) '(meta))
                    (agent-eval! ag2 "(define factor 7)")
                    (agent-run! ag2 "CODE_MODE_TASK")
                    (agent-dump-image ag2 img-path)
                    (let* ((raw-text (read-file-string img-path))
                           (leaked-key? (string-contains? raw-text "super-secret-api-key"))
                           (ag3 (agent-load-image img-path "new-machine-key"
                                                  (make-standard-tool-registry)
                                                  (make-agent-scheduler 4)
                                                  base-url))
                           (_ (unless (= (agent-eval! ag3 "(sq 6)") 36)
                                (error "migrated code-mode binding sq failed")))
                           (final-ans (agent-run! ag3 "AFTER_MIGRATION")))
                      (list restored-stage
                            leaked-key?
                            (memory-get (agent-memory ag3) 'blob)
                            (memory-get (agent-memory ag3) 'tags)
                            final-ans)))))
              (lambda () (delete-directory* tmp)))))

        ;; 8h. Layered Config: Profiles, JSON String Keys, CLI -- Separator, Workspace Trust & Image Overrides
        (test-equal "config-layered-profiles-json-cli-trust-and-image-overrides"
          (list "acp" "local" "http://127.0.0.1:11434/v1" "override-model" 0.25 50000 #f "<redacted>"
                "http://localhost:11434/v1" 512
                "run" '("--help") #f
                "replacement-model" 2 0.7)
          (let ((tmp (make-temporary-directory))
                (tmp-json (make-temporary-directory))
                (tmp-img (make-temporary-directory)))
            (dynamic-wind
              (lambda () (values))
              (lambda ()
                (let ((cfg-file (path-join tmp ".npl-agent.scm"))
                      (json-file (path-join tmp-json ".npl-agent.json"))
                      (img-path (path-join tmp-img "saved.nplimg")))
                  (write-file-string cfg-file
                    "((default-profile . \"local\")
                      (profiles
                        (\"local\" . ((base-url . \"http://127.0.0.1:11434/v1\")
                                    (model . \"qwen3.5:9b-mlx\")
                                    (api-key . \"secret-local-key\")
                                    (temperature . 0.25))))
                      (budget (max-total-tokens . 50000)))")
                  (write-file-string json-file
                    "{\"base_url\":\"http://localhost:11434/v1\",\"max_tokens\":512}")
                  ;; Save an image with temperature=0.7, model="orig-model", max-steps=9
                  (let* ((orig-cfg (make-openai-config base-url "k" "orig-model" 0.7 #f))
                         (orig-ag (make-agent orig-cfg "sys" (make-standard-tool-registry)
                                              (make-agent-scheduler 2) (make-agent-memory) 9)))
                    (agent-dump-image orig-ag img-path))
                  (call-with-values
                    (lambda ()
                      (parse-cli-args
                        (list "acp" "--workspace" tmp "--model" "override-model" "--no-fs")))
                    (lambda (subcmd opts _pos)
                      (let* ((cfg (load-agent-app-config opts))
                             (al (app-config->alist cfg))
                             ;; JSON config with underscore keys
                             (jcfg (load-agent-app-config (list (cons 'workspace tmp-json))))
                             ;; CLI -- separator after subcommand
                             (run-parsed
                               (call-with-values
                                 (lambda () (parse-cli-args (list "run" "--" "--help")))
                                 (lambda (c o p) (list c p (if (assq 'help o) #t #f)))))
                             ;; Image load with explicit --model and --max-steps overrides
                             (load-cfg
                               (call-with-values
                                 (lambda ()
                                   (parse-cli-args
                                     (list "run" "--workspace" tmp-img "--load" img-path
                                           "--model" "replacement-model" "--max-steps" "2")))
                                 (lambda (_c o _p) (load-agent-app-config o)))))
                        (call-with-values
                          (lambda () (build-configured-agent load-cfg))
                          (lambda (loaded-ag _b)
                            (list subcmd
                                  (app-config-profile-name cfg)
                                  (app-config-base-url cfg)
                                  (app-config-model cfg)
                                  (app-config-temperature cfg)
                                  (app-config-budget-max-tokens cfg)
                                  (app-config-enable-fs? cfg)
                                  (cdr (assq 'api-key al))
                                  (app-config-base-url jcfg)
                                  (app-config-max-tokens jcfg)
                                  (car run-parsed)
                                  (cadr run-parsed)
                                  (caddr run-parsed)
                                  (openai-config-model (agent-config loaded-ag))
                                  (agent-max-steps loaded-ag)
                                  (openai-config-temperature (agent-config loaded-ag))))))))))
              (lambda ()
                (delete-directory* tmp)
                (delete-directory* tmp-json)
                (delete-directory* tmp-img)))))

        ;; 8i. End-to-End Agent Client Protocol (ACP v1) Server:
        ;;     initialize, session/new, session/prompt, failed tool status,
        ;;     session/load + non-colliding IDs, corrupt image recovery, live session/cancel
        (test-equal "e2e-acp-v1-initialize-session-prompt-load-and-cancel"
          (list 1 #t -32600 #t #t #t "end_turn" #t #t #t -32603 #t "cancelled")
          (let ((tmp (make-temporary-directory)))
            (dynamic-wind
              (lambda () (values))
              (lambda ()
                (let* ((sess-dir (path-join tmp "sessions"))
                       (app-cfg (make-agent-app-config
                                  base-url "test-secret-key" "mock-gpt" #f #f
                                  "ACP test agent." tmp sess-dir
                                  16 4 #f #f 12000 6 'deterministic
                                  #t #t #t #f #f #f))
                       (out1 (open-output-string))
                       (srv1 (make-acp-server app-cfg out1)))
                  ;; 1. initialize + invalid id:null + session/new
                  (acp-handle-line! srv1
                    "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{\"protocolVersion\":1}}")
                  (acp-handle-line! srv1
                    "{\"jsonrpc\":\"2.0\",\"id\":null,\"method\":\"session/new\",\"params\":{}}")
                  (acp-handle-line! srv1
                    (string-append "{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"session/new\",\"params\":{\"cwd\":\"" tmp "\"}}"))
                  (let* ((parse-lines
                           (lambda (s)
                             (let ((in (open-input-string s)))
                               (let loop ((acc '()))
                                 (let ((l (read-line in)))
                                   (if (eof-object? l) (reverse acc) (loop (cons (string->json l) acc))))))))
                         (lines1 (parse-lines (get-output-string out1)))
                         (init-res (jref (car lines1) 'result '()))
                         (err-res (jref (cadr lines1) 'error '()))
                         (new-res (jref (caddr lines1) 'result '()))
                         (sid (jref new-res 'sessionId ""))
                         ;; 2. session/prompt with tool calls (CODE_MODE_TASK)
                         (out2 (open-output-string)))
                    (acp-serve-ports! srv1
                      (open-input-string
                        (string-append
                          "{\"jsonrpc\":\"2.0\",\"id\":3,\"method\":\"session/prompt\",\"params\":{\"sessionId\":\""
                          sid
                          "\",\"prompt\":[{\"type\":\"text\",\"text\":\"CODE_MODE_TASK\"}]}}\n"))
                      out2)
                    (let* ((raw2 (get-output-string out2))
                           (has-tc? (string-contains? raw2 "\"sessionUpdate\":\"tool_call\""))
                           (has-tcu? (string-contains? raw2 "\"sessionUpdate\":\"tool_call_update\""))
                           (has-chunk? (string-contains? raw2 "sum=61"))
                           (lines2 (parse-lines raw2))
                           (prompt-res (jref (car (reverse lines2)) 'result '()))
                           ;; 2b. Failed tool execution emits "status":"failed"
                           (out-fail (open-output-string)))
                      (acp-serve-ports! srv1
                        (open-input-string
                          (string-append
                            "{\"jsonrpc\":\"2.0\",\"id\":4,\"method\":\"session/prompt\",\"params\":{\"sessionId\":\""
                            sid
                            "\",\"prompt\":[{\"type\":\"text\",\"text\":\"FAIL_TOOL_TASK\"}]}}\n"))
                        out-fail)
                      (let* ((raw-fail (get-output-string out-fail))
                             (has-failed-status? (string-contains? raw-fail "\"status\":\"failed\""))
                             ;; 3. Fresh ACP server reloads persisted sess_1, then allocates sess_2 (no collision!)
                             ;;    and survives loading a corrupt image file.
                             (_ (write-file-string (path-join sess-dir "corrupt.nplimg") "(not-an-image)"))
                             (out3 (open-output-string))
                             (srv2 (make-acp-server app-cfg out3)))
                        (acp-handle-line! srv2
                          (string-append
                            "{\"jsonrpc\":\"2.0\",\"id\":10,\"method\":\"session/load\",\"params\":{\"sessionId\":\""
                            sid "\",\"cwd\":\"" tmp "\"}}"))
                        (acp-handle-line! srv2
                          (string-append
                            "{\"jsonrpc\":\"2.0\",\"id\":11,\"method\":\"session/new\",\"params\":{\"cwd\":\""
                            tmp "\"}}"))
                        (acp-handle-line! srv2
                          (string-append
                            "{\"jsonrpc\":\"2.0\",\"id\":12,\"method\":\"session/load\",\"params\":{\"sessionId\":\"corrupt\",\"cwd\":\""
                            tmp "\"}}"))
                        (acp-handle-line! srv2
                          "{\"jsonrpc\":\"2.0\",\"id\":13,\"method\":\"authenticate\",\"params\":{}}")
                        (let* ((raw3 (get-output-string out3))
                               (lines3 (parse-lines raw3))
                               (find-by-id
                                 (lambda (tid)
                                   (let loop ((xs lines3))
                                     (cond
                                       ((null? xs) '())
                                       ((equal? (jref (car xs) 'id #f) tid) (car xs))
                                       (else (loop (cdr xs)))))))
                               (sid2 (jref (jref (find-by-id 11) 'result '()) 'sessionId ""))
                               (corrupt-code (jref (jref (find-by-id 12) 'error '()) 'code 0))
                               (still-alive? (if (assq 'result (find-by-id 13)) #t #f))
                               ;; 4. Live session/cancel interrupts running SLOW_CANCEL_TASK
                               (out4 (open-output-string)))
                          (acp-serve-ports! srv2
                            (open-input-string
                              (string-append
                                "{\"jsonrpc\":\"2.0\",\"id\":20,\"method\":\"session/prompt\",\"params\":{\"sessionId\":\""
                                sid2
                                "\",\"prompt\":[{\"type\":\"text\",\"text\":\"SLOW_CANCEL_TASK\"}]}}\n"
                                "{\"jsonrpc\":\"2.0\",\"method\":\"session/cancel\",\"params\":{\"sessionId\":\""
                                sid2 "\"}}\n"))
                            out4)
                          (let* ((lines4 (parse-lines (get-output-string out4)))
                                 (cancel-res (jref (car (reverse lines4)) 'result '())))
                            (list (jref init-res 'protocolVersion 0)
                                  (jref (jref init-res 'agentCapabilities '()) 'loadSession #f)
                                  (jref err-res 'code 0)
                                  has-tc?
                                  has-tcu?
                                  has-chunk?
                                  (jref prompt-res 'stopReason "")
                                  (and (string-contains? raw3 "\"sessionUpdate\":\"user_message_chunk\"")
                                       (string-contains? raw3 "sum=61"))
                                  has-failed-status?
                                  (not (string=? sid sid2))
                                  corrupt-code
                                  still-alive?
                                  (jref cancel-res 'stopReason "")))))))))
              (lambda () (delete-directory* tmp))))))
      (lambda () (http-server-stop srv)))))

(test-end "npl-agent")
(finish-tests "npl-agent")
