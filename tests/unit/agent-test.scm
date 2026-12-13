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

;; ---- 1. NPL-Object-Native Memory Store ----

(test-equal "agent-memory-rich-objects-and-concurrency"
  (list #t '(a (b . 2)) #(10 20 30) #u8(1 2 255) 2 '(plan) 8)
  (let ((mem (make-agent-memory)))
    (memory-put! mem 'plan '(a (b . 2)) '(plan core))
    (memory-put! mem 'vec #(10 20 30) '(data))
    (memory-put! mem 'raw #u8(1 2 255) '(binary))
    (memory-put! mem 'plan '(a (b . 2)) '(plan))
    (let* ((copy (agent-memory-copy mem))
           (_ (memory-put! copy 'only-in-copy 999))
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
            (memory-size cmem)))))

;; ---- 2. Capability-Isolated NPL Code Mode ----

(test-equal "npl-code-mode-persistence-and-isolation"
  (list '(4 9 16) 61 #t)
  (call-with-values
    (lambda ()
      (npl-code-eval "(define (sq x) (* x x)) (map sq '(2 3 4))" '()))
    (lambda (r1 b1)
      (call-with-values
        (lambda ()
          (npl-code-eval "(+ (sq 5) (sq 6))" b1))
        (lambda (r2 b2)
          (let ((blocked?
                  (guard (exn (else #t))
                    (npl-code-eval "(import (npl fs)) (fs-current-directory)" b2)
                    #f)))
            (list r1 r2 blocked?)))))))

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

;; ---- 5. End-to-End Mock OpenAI HTTP/1.1 Server Tests ----

(parameterize ((current-http-proxy #f))
  (let* ((auth-seen (make-atomic-box #f))
         (req-count (make-atomic-box 0))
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
                      ;; Scenario 1: Code Mode + Object Memory multi-turn
                      ((and (string=? last-role "user")
                            (string-contains? last-content "CODE_MODE_TASK"))
                       (make-http-response 200 '(("Content-Type" . "application/json"))
                         (make-openai-ok-json #f
                           (list (make-mock-tool-call "call_cm_1" "npl_eval"
                                   (list (cons 'code "(define (sq x) (* x x)) (map sq '(2 3 4))")
                                         (cons 'store_as "squares")))))))
                      ((and (string=? last-role "tool")
                            (string=? (jref last-msg 'tool_call_id "") "call_cm_1"))
                       ;; Verify squares appeared in system NPL object memory!
                       (if (string-contains? sys-content "- squares (code-mode) = (4 9 16)")
                           (make-http-response 200 '(("Content-Type" . "application/json"))
                             (make-openai-ok-json #f
                               (list (make-mock-tool-call "call_cm_2" "npl_eval"
                                       (list (cons 'code "(+ (sq 5) (sq 6))"))))))
                           (make-http-response 200 '(("Content-Type" . "application/json"))
                             (make-openai-ok-json "ERROR: memory missing" '()))))
                      ((and (string=? last-role "tool")
                            (string=? (jref last-msg 'tool_call_id "") "call_cm_2"))
                       (make-http-response 200 '(("Content-Type" . "application/json"))
                         (make-openai-ok-json (string-append "sum=" last-content) '())))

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
                       ;; Collect last 3 tool messages in order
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
                           (if (string-contains? sys-content "- shared-seed (seed) = 42")
                               "child-ok:42"
                               "child-missing-seed")
                           '())))
                      ((and (string=? last-role "tool")
                            (string=? (jref last-msg 'tool_call_id "") "sub1"))
                       (make-http-response 200 '(("Content-Type" . "application/json"))
                         (make-openai-ok-json (string-append "parent-got:" last-content) '())))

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
                       (make-http-response 200 '(("Content-Type" . "application/json"))
                         (make-openai-ok-json
                           (string-append "migrated-result=" last-content) '())))

                      (else
                       (make-http-response 200 '(("Content-Type" . "application/json"))
                         (make-openai-ok-json (string-append "echo:" last-content) '()))))))))))
         (srv (http-server-start "127.0.0.1" 0 handler))
         (port (http-server-port srv))
         (base-url (string-append "http://127.0.0.1:" (number->string port) "/v1")))
    (dynamic-wind
      (lambda () (values))
      (lambda ()
        ;; 5a. OpenAI error handling on 401
        (test-equal "openai-http-401-error"
          '(401 "invalid api key")
          (guard (exn
                   ((openai-error? exn)
                    (list (openai-error-status exn) (openai-error-message exn))))
            (let ((bad-cfg (make-openai-config base-url "bad-key" "mock-gpt")))
              (openai-chat-completion bad-cfg (list (make-user-message "hi")))
              'unexpected-success)))

        ;; 5b. Multi-turn Code Mode + NPL Object Memory
        (test-equal "e2e-code-mode-and-memory"
          (list "sum=61" '(4 9 16) "Bearer test-secret-key" 3)
          (let* ((cfg (make-openai-config base-url "test-secret-key" "mock-gpt"))
                 (ag (make-agent cfg))
                 (ans (agent-run! ag "CODE_MODE_TASK")))
            (list ans
                  (memory-get (agent-memory ag) 'squares)
                  (atomic-box-ref auth-seen (memory-order acquire))
                  (agent-step-count ag))))

        ;; 5c. Concurrent tool execution on virtual threads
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

        ;; 5d. Sub-agent delegation with memory snapshot inheritance
        (test-equal "e2e-subagent-delegation"
          "parent-got:child-ok:42"
          (let* ((cfg (make-openai-config base-url "test-secret-key" "mock-gpt"))
                 (tools (make-standard-tool-registry))
                 (_ (tool-registry-register! tools (make-subagent-tool)))
                 (ag (make-agent cfg "Parent agent." tools)))
            (memory-put! (agent-memory ag) 'shared-seed 42 '(seed))
            (agent-run! ag "DELEGATE_TASK")))

        ;; 5e. Delimited continuation HITL interrupt, deny, and approve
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

        ;; 5f. Checkpoint/Rewind + Portable Image Dump & Cross-Session Migration
        (test-equal "e2e-checkpoint-and-image-migration"
          (list 'v1 #f #u8(1 2 3 4) #(alpha beta) "migrated-result=42")
          (let ((tmp (make-temporary-directory)))
            (dynamic-wind
              (lambda () (values))
              (lambda ()
                (let* ((cfg (make-openai-config base-url "super-secret-api-key" "mock-gpt"))
                       (ag (make-agent cfg))
                       (img-path (path-join tmp "session.nplimg")))
                  ;; Seed rich NPL objects & persistent Code Mode binding
                  (memory-put! (agent-memory ag) 'stage 'v1 '(checkpoint))
                  (memory-put! (agent-memory ag) 'blob #u8(1 2 3 4) '(bin))
                  (memory-put! (agent-memory ag) 'tags #(alpha beta) '(meta))
                  (agent-checkpoint! ag 'before-mutation)
                  (memory-put! (agent-memory ag) 'stage 'corrupted '(checkpoint))
                  (agent-restore-checkpoint! ag 'before-mutation)
                  (let ((restored-stage (memory-get (agent-memory ag) 'stage)))
                    ;; Define a persistent Code-Mode variable via npl_eval tool
                    (let ((eval-tool (tool-registry-ref (agent-tools ag) "npl_eval"))
                          (ctx (make-tool-context (agent-memory ag)
                                                  (vector (agent-code-bindings ag))
                                                  (agent-scheduler ag)
                                                  (lambda (p) p))))
                      ((tool-handler eval-tool) (list (cons 'code "(define factor 7) factor")) ctx)
                      ;; Persist bindings onto agent via image dump after running through agent
                      (let* ((ag2 (make-agent cfg)))
                        (memory-put! (agent-memory ag2) 'blob #u8(1 2 3 4) '(bin))
                        (memory-put! (agent-memory ag2) 'tags #(alpha beta) '(meta))
                        ;; Run one real turn defining `factor` in Code Mode via mock server?
                        ;; Better: seed via npl_eval inside agent-step or use a small turn:
                        (agent-run! ag2 "CODE_MODE_TASK")
                        ;; Now also define factor via direct tool invocation on ag2's own box:
                        ;; Instead, dump ag2 and verify `sq` (defined during CODE_MODE_TASK) + blob + tags migrate!
                        (agent-dump-image ag2 img-path)
                        (let* ((raw-text (read-file-string img-path))
                               (leaked-key? (string-contains? raw-text "super-secret-api-key"))
                               ;; Load into a brand new agent with fresh tools & API key
                               (ag3 (agent-load-image img-path "new-machine-key"
                                                      (make-standard-tool-registry)
                                                      (make-agent-scheduler 4)
                                                      base-url))
                               ;; Define factor=7 inside migrated session and continue conversation
                               (_ (call-with-values
                                    (lambda () (npl-code-eval "(sq 6)" (agent-code-bindings ag3)))
                                    (lambda (v _b)
                                      (unless (= v 36)
                                        (error "migrated code-mode binding sq failed" v)))))
                               ;; Verify round-trip image with factor=7 via string dump/load
                               (img-with-factor
                                 (let* ((d (agent-snapshot-image ag3))
                                        ;; Inject factor=7 binding cleanly via image API
                                        (patched
                                          (make-agent-image-datum
                                            (agent-image-ref d 'agent-id "m")
                                            (agent-image-ref d 'config '())
                                            (agent-image-ref d 'system-prompt "")
                                            (agent-image-ref d 'messages '())
                                            (agent-image-ref d 'memory '())
                                            (cons (cons 'factor (cons 'val 7))
                                                  (agent-image-ref d 'code-bindings '()))
                                            (agent-image-ref d 'step-count 0)
                                            (agent-image-ref d 'max-steps 16)
                                            (agent-image-ref d 'checkpoints '())
                                            (agent-image-ref d 'tool-names '()))))
                                   (agent-image->string patched)))
                               (ag4 (agent-load-image-string img-with-factor "new-machine-key"
                                                             (make-standard-tool-registry)
                                                             (make-agent-scheduler 4)
                                                             base-url))
                               (final-ans (agent-run! ag4 "AFTER_MIGRATION")))
                          (list restored-stage
                                leaked-key?
                                (memory-get (agent-memory ag3) 'blob)
                                (memory-get (agent-memory ag3) 'tags)
                                final-ans)))))))
              (lambda () (delete-directory* tmp))))))
      (lambda () (http-server-stop srv)))))

(test-end "npl-agent")
(finish-tests "npl-agent")
