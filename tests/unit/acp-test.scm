;; End-to-end Agent Client Protocol (ACP v1) server tests:
;; initialize, id:null rejection, session/new, session/prompt, failed tool status,
;; session/load + non-colliding IDs, sessionId traversal guard, corrupt image recovery,
;; concurrent prompt reentrancy guard, and live session/cancel.
(import (scheme base)
        (scheme cxr)
        (npl fs)
        (npl http)
        (npl json)
        (npl test)
        (npl thread virtual)
        (npl agent))

(test-begin "npl-agent-acp")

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
      (list (cons 'id "chatcmpl-acp-mock")
            (cons 'object "chat.completion")
            (cons 'model "mock-gpt")
            (cons 'choices (vector choice))
            (cons 'usage (list (cons 'prompt_tokens 10)
                               (cons 'completion_tokens 5)
                               (cons 'total_tokens 15)))))))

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

(define (parse-json-lines s)
  (let ((in (open-input-string s)))
    (let loop ((acc '()))
      (let ((l (read-line in)))
        (if (eof-object? l) (reverse acc) (loop (cons (string->json l) acc)))))))

(define (find-by-id lines tid)
  (let loop ((xs lines))
    (cond
      ((null? xs) '())
      ((equal? (jref (car xs) 'id #f) tid) (car xs))
      (else (loop (cdr xs))))))

(parameterize ((current-http-proxy #f))
  (let* ((handler
           (lambda (req)
             (let* ((body-str (utf8->string (http-request-body req)))
                    (payload (string->json body-str))
                    (msgs (vector->list (jref payload 'messages '#())))
                    (last-msg (car (reverse msgs)))
                    (last-role (jref last-msg 'role ""))
                    (last-content (or (jref last-msg 'content "") "")))
               (cond
                 ((and (string=? last-role "user")
                       (string-contains? last-content "CODE_MODE_TASK"))
                  (make-http-response 200 '(("Content-Type" . "application/json"))
                    (make-openai-ok-json #f
                      (list (make-mock-tool-call "call_cm_1" "npl_eval"
                              (list (cons 'code "(+ 25 36)")))))))
                 ((and (string=? last-role "tool")
                       (string=? (jref last-msg 'tool_call_id "") "call_cm_1"))
                  (make-http-response 200 '(("Content-Type" . "application/json"))
                    (make-openai-ok-json "sum=61" '())))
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
                 ((and (string=? last-role "user")
                       (string-contains? last-content "SLOW_TASK"))
                  (virtual-thread-sleep! 0.08)
                  (make-http-response 200 '(("Content-Type" . "application/json"))
                    (make-openai-ok-json "slow-done" '())))
                 (else
                  (make-http-response 200 '(("Content-Type" . "application/json"))
                    (make-openai-ok-json (string-append "echo:" last-content) '())))))))
         (srv (http-server-start "127.0.0.1" 0 handler))
         (port (http-server-port srv))
         (base-url (string-append "http://127.0.0.1:" (number->string port) "/v1")))
    (dynamic-wind
      (lambda () (values))
      (lambda ()
        (test-equal "e2e-acp-v1-lifecycle-security-reentrancy-and-cancel"
          (list 1 #t -32600 #t #t #t "end_turn" #t #t #t -32602 -32603 -32602 #t -32000 "cancelled")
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
                  (let* ((lines1 (parse-json-lines (get-output-string out1)))
                         (init-res (jref (car lines1) 'result '()))
                         (err-res (jref (cadr lines1) 'error '()))
                         (sid (jref (jref (caddr lines1) 'result '()) 'sessionId ""))
                         ;; 2. session/prompt with tool call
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
                           (lines2 (parse-json-lines raw2))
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
                             ;; 3. Fresh ACP server reloads persisted sess_1, allocates non-colliding sess_2,
                             ;;    rejects path traversal sessionId, and survives corrupt image load.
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
                            "{\"jsonrpc\":\"2.0\",\"id\":12,\"method\":\"session/load\",\"params\":{\"sessionId\":\"../escape\",\"cwd\":\""
                            tmp "\"}}"))
                        (acp-handle-line! srv2
                          (string-append
                            "{\"jsonrpc\":\"2.0\",\"id\":13,\"method\":\"session/load\",\"params\":{\"sessionId\":\"corrupt\",\"cwd\":\""
                            tmp "\"}}"))
                        (acp-handle-line! srv2
                          "{\"jsonrpc\":\"2.0\",\"id\":15,\"method\":\"session/prompt\",\"params\":{\"sessionId\":5,\"prompt\":[]}}")
                        (acp-handle-line! srv2
                          "{\"jsonrpc\":\"2.0\",\"id\":14,\"method\":\"authenticate\",\"params\":{}}")
                        (let* ((raw3 (get-output-string out3))
                               (lines3 (parse-json-lines raw3))
                               (sid2 (jref (jref (find-by-id lines3 11) 'result '()) 'sessionId ""))
                               (traversal-code (jref (jref (find-by-id lines3 12) 'error '()) 'code 0))
                               (corrupt-code (jref (jref (find-by-id lines3 13) 'error '()) 'code 0))
                               (bad-sid-code (jref (jref (find-by-id lines3 15) 'error '()) 'code 0))
                               (still-alive? (if (assq 'result (find-by-id lines3 14)) #t #f))
                               ;; 4. Concurrent prompt on same session rejected (-32000),
                               ;;    and live session/cancel interrupts running SLOW_TASK -> "cancelled".
                               (out4 (open-output-string)))
                          (acp-serve-ports! srv2
                            (open-input-string
                              (string-append
                                "{\"jsonrpc\":\"2.0\",\"id\":20,\"method\":\"session/prompt\",\"params\":{\"sessionId\":\""
                                sid2
                                "\",\"prompt\":[{\"type\":\"text\",\"text\":\"SLOW_TASK\"}]}}\n"
                                "{\"jsonrpc\":\"2.0\",\"id\":21,\"method\":\"session/prompt\",\"params\":{\"sessionId\":\""
                                sid2
                                "\",\"prompt\":[{\"type\":\"text\",\"text\":\"SECOND_CONCURRENT\"}]}}\n"
                                "{\"jsonrpc\":\"2.0\",\"method\":\"session/cancel\",\"params\":{\"sessionId\":\""
                                sid2 "\"}}\n"))
                            out4)
                          (let* ((lines4 (parse-json-lines (get-output-string out4)))
                                 (busy-code (jref (jref (find-by-id lines4 21) 'error '()) 'code 0))
                                 (cancel-reason (jref (jref (find-by-id lines4 20) 'result '()) 'stopReason "")))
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
                                  traversal-code
                                  corrupt-code
                                  bad-sid-code
                                  still-alive?
                                  busy-code
                                  cancel-reason))))))))
              (lambda () (delete-directory* tmp))))))
      (lambda () (http-server-stop srv)))))

(test-end "npl-agent-acp")
(finish-tests "npl-agent-acp")
