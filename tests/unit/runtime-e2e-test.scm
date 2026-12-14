;; End-to-end runtime tests for (npl agent) against a local mock OpenAI HTTP/1.1 server:
;; 401 errors, Code Mode + memory, parallel tool calls, sub-agents, HITL interrupts,
;; budget guard + LLM compaction accounting, and checkpoint/image migration.
(import (scheme base)
        (scheme cxr)
        (npl atomic)
        (npl fs)
        (npl http)
        (npl json)
        (npl test)
        (npl thread virtual)
        (npl agent))

(test-begin "npl-agent-runtime-e2e")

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

                      ;; Scenario 2: Parallel tool calls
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

                      ;; Scenario 5: Post-migration continuation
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

                      ;; Scenario 7: No-usage response with large tool call payload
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

                      ;; Scenario 8: Multi-agent mailbox IPC (peer send_message / recv_message)
                      ((and (string=? last-role "user")
                            (string-contains? last-content "PEER_SEND:"))
                       (let ((target (substring last-content 10 (string-length last-content))))
                         (make-http-response 200 '(("Content-Type" . "application/json"))
                           (make-openai-ok-json #f
                             (list (make-mock-tool-call "ipc_s1" "send_message"
                                     (list (cons 'to target)
                                           (cons 'payload "ping-42")
                                           (cons 'topic "sync"))))))))
                      ((and (string=? last-role "tool")
                            (string=? (jref last-msg 'tool_call_id "") "ipc_s1"))
                       (make-http-response 200 '(("Content-Type" . "application/json"))
                         (make-openai-ok-json #f
                           (list (make-mock-tool-call "ipc_r1" "recv_message"
                                   (list (cons 'timeout_ms 5000)))))))
                      ((and (string=? last-role "tool")
                            (string=? (jref last-msg 'tool_call_id "") "ipc_r1"))
                       (make-http-response 200 '(("Content-Type" . "application/json"))
                         (make-openai-ok-json
                           (if (string-contains? last-content "pong-42")
                               "initiator-got:pong-42"
                               (string-append "initiator-bad:" last-content))
                           '())))
                      ((and (string=? last-role "user")
                            (string-contains? last-content "PEER_ECHO_LOOP"))
                       (make-http-response 200 '(("Content-Type" . "application/json"))
                         (make-openai-ok-json #f
                           (list (make-mock-tool-call "ipc_r2" "recv_message"
                                   (list (cons 'timeout_ms 5000)))))))
                      ((and (string=? last-role "tool")
                            (string=? (jref last-msg 'tool_call_id "") "ipc_r2"))
                       (let* ((parsed (string->json last-content))
                              (m (jref parsed 'message '()))
                              (sender (jref m 'from "")))
                         (make-http-response 200 '(("Content-Type" . "application/json"))
                           (make-openai-ok-json #f
                             (list (make-mock-tool-call "ipc_s2" "send_message"
                                     (list (cons 'to sender)
                                           (cons 'payload "pong-42")
                                           (cons 'topic "reply"))))))))
                      ((and (string=? last-role "tool")
                            (string=? (jref last-msg 'tool_call_id "") "ipc_s2"))
                       (make-http-response 200 '(("Content-Type" . "application/json"))
                         (make-openai-ok-json "responder-done" '())))

                      (else
                       (make-http-response 200 '(("Content-Type" . "application/json"))
                         (make-openai-ok-json (string-append "echo:" last-content) '()))))))))))
         (srv (http-server-start "127.0.0.1" 0 handler))
         (port (http-server-port srv))
         (base-url (string-append "http://127.0.0.1:" (number->string port) "/v1")))
    (dynamic-wind
      (lambda () (values))
      (lambda ()
        (test-equal "openai-http-401-error"
          '(401 "invalid api key")
          (guard (exn
                   ((openai-error? exn)
                    (list (openai-error-status exn) (openai-error-message exn))))
            (let ((bad-cfg (make-openai-config base-url "bad-key" "mock-gpt")))
              (openai-chat-completion bad-cfg (list (make-user-message "hi")))
              'unexpected-success)))

        (test-equal "e2e-code-mode-and-memory"
          (list "sum=61" '(4 9 16) "Bearer test-secret-key" 3)
          (let* ((cfg (make-openai-config base-url "test-secret-key" "mock-gpt"))
                 (ag (agent-use! (make-agent cfg) (with-code-bindings-context)))
                 (ans (agent-run! ag "CODE_MODE_TASK")))
            (list ans
                  (memory-get (agent-memory ag) 'squares)
                  (atomic-box-ref auth-seen (memory-order acquire))
                  (agent-step-count ag))))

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

        (test-equal "e2e-subagent-delegation"
          "parent-got:child-ok:42"
          (let* ((cfg (make-openai-config base-url "test-secret-key" "mock-gpt"))
                 (tools (make-standard-tool-registry))
                 (_ (tool-registry-register! tools (make-subagent-tool)))
                 (ag (make-agent cfg "Parent agent." tools)))
            (memory-put! (agent-memory ag) 'shared-seed 42 '(seed))
            (agent-run! ag "DELEGATE_TASK")))

        (test-equal "e2e-hitl-shift-reset-interrupt"
          (list #t "deploy_release" "deploy-aborted" "deploy-finished:deployed-v1.2" #t #f "tool")
          (let* ((cfg (make-openai-config base-url "test-secret-key" "mock-gpt"))
                 (ran-cancelled? (make-atomic-box #f))
                 (make-deploy-tools
                   (lambda (track-cancel?)
                     (let ((reg (make-standard-tool-registry)))
                       (tool-registry-register! reg
                         (make-tool "deploy_release" "Deploy a release version"
                           (list (cons 'type "object")
                                 (cons 'properties (list (cons 'version (list (cons 'type "string"))))))
                           (lambda (args ctx)
                             (when track-cancel?
                               (atomic-box-compare-and-swap! ran-cancelled? #f #t (memory-order acquire-release)))
                             (string-append "deployed-" (cdr (assq 'version args))))
                           #t))
                       reg)))
                 (ag1 (make-agent cfg "Deploy agent." (make-deploy-tools #f)))
                 (intr1 (agent-run! ag1 "DEPLOY_TASK"))
                 (res-deny ((agent-interrupt-resume intr1) 'deny))
                 (ag2 (make-agent cfg "Deploy agent." (make-deploy-tools #f)))
                 (intr2 (agent-run! ag2 "DEPLOY_TASK"))
                 (res-approve ((agent-interrupt-resume intr2) 'approve))
                 ;; Cancelled while suspended: approving must NOT execute handler,
                 ;; and must record a cancelled tool result in history.
                 (ag3 (make-agent cfg "Deploy agent." (make-deploy-tools #t)))
                 (intr3 (agent-run! ag3 "DEPLOY_TASK"))
                 (_ (agent-cancel! ag3))
                 (cancelled-ok?
                   (guard (exn ((agent-cancelled-error? exn) #t))
                     ((agent-interrupt-resume intr3) 'approve)
                     #f))
                 (last-role-ag3 (message-role (car (reverse (agent-messages ag3))))))
            (list (agent-interrupt? intr1)
                  (agent-interrupt-tool-name intr1)
                  res-deny
                  res-approve
                  cancelled-ok?
                  (atomic-box-ref ran-cancelled? (memory-order acquire))
                  last-role-ag3)))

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
                         (sys-cap-blocked?
                           (let* ((b-sys (make-agent-budget #f 100 #f))
                                  (ag-sys (make-agent cfg (make-string 1200 #\s))))
                             (agent-use! ag-sys (with-budget-guard b-sys))
                             (guard (exn ((budget-exceeded-error? exn) #t))
                               (agent-run! ag-sys "hi")
                               #f)))
                         (tc-fallback-ok?
                           (let* ((b-tc (make-agent-budget #f #f #f))
                                  (ag-tc (make-agent cfg "Tool fallback test.")))
                             (agent-use! ag-tc (with-budget-guard b-tc))
                             (agent-run! ag-tc "NO_USAGE_LARGE_TC")
                             (> (budget-completion-tokens b-tc) 250)))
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
                          (guard (exn ((budget-exceeded-error? exn) #t))
                            (agent-compact! ag 1 'llm)
                            #f)))))
              (lambda () (delete-directory* tmp)))))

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

        (test-equal "e2e-multi-agent-mailbox-ipc"
          (list "initiator-got:pong-42" "responder-done" #t #t #t)
          (let* ((cfg (make-openai-config base-url "test-secret-key" "mock-gpt"))
                 (parent (agent-use! (make-agent cfg "Parent bus host.") (with-agent-messaging)))
                 (worker-a (agent-fork parent))
                 (worker-b (agent-fork parent))
                 (t-b (scheduler-spawn (agent-scheduler parent) "worker-b"
                        (lambda () (agent-run! worker-b "PEER_ECHO_LOOP"))))
                 (t-a (scheduler-spawn (agent-scheduler parent) "worker-a"
                        (lambda ()
                          (agent-run! worker-a (string-append "PEER_SEND:" (agent-id worker-b))))))
                 (ans-a (task-join t-a))
                 (ans-b (task-join t-b))
                 ;; Unread mailbox hint appears in tail <runtime_context>, keeping Message 0 immutable
                 (_ (agent-send-message! worker-a (agent-id parent) "unread-alert" "ops"))
                 (_ (agent-add-message! parent (make-user-message "check status")))
                 (req-msgs (agent-build-request-messages parent))
                 (sys-clean? (not (string-contains? (message-content (car req-msgs)) "Mailbox (")))
                 (tail-has-hint? (string-contains? (message-content (car (reverse req-msgs)))
                                                   "1 unread message(s)"))
                 ;; Cancelling a blocked agent-recv-message! raises <agent-cancelled-error>
                 (waiter (agent-fork parent))
                 (canceller (scheduler-spawn (agent-scheduler parent) "cancel-waiter"
                              (lambda ()
                                (virtual-thread-sleep! 0.02)
                                (agent-cancel! waiter))))
                 (recv-cancelled?
                   (guard (exn ((agent-cancelled-error? exn) #t))
                     (agent-recv-message! waiter 2.0)
                     #f)))
            (task-join canceller)
            (list ans-a ans-b sys-clean? tail-has-hint? recv-cancelled?))))
      (lambda () (http-server-stop srv)))))

(test-end "npl-agent-runtime-e2e")
(finish-tests "npl-agent-runtime-e2e")
