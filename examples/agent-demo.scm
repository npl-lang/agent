;; examples/agent-demo.scm — Minimal runnable demo of the native (npl agent) runtime.
;;
;; Usage:
;;   1. With a real OpenAI-compatible endpoint:
;;        OPENAI_API_KEY=sk-... \
;;        OPENAI_BASE_URL=https://api.openai.com/v1 \
;;        OPENAI_MODEL=gpt-4o-mini \
;;        npli examples/agent-demo.scm "Compute the first 10 Fibonacci numbers in NPL and store them in memory."
;;   2. Without credentials (built-in local mock OpenAI server):
;;        npli examples/agent-demo.scm
(import (scheme base)
        (scheme process-context)
        (scheme write)
        (npl http)
        (npl json)
        (npl agent))

(define (run-with-real-api api-key base-url model prompt)
  (let* ((cfg (make-openai-config base-url api-key model))
         (tools (make-standard-tool-registry))
         (_ (tool-registry-register! tools (make-subagent-tool)))
         (ag (make-agent cfg
               "You are an NPL-native coding agent. Prefer npl_eval for computation and store structured results as NPL objects in memory."
               tools)))
    (display (agent-run! ag prompt))
    (newline)))

(define (run-with-mock-server)
  (parameterize ((current-http-proxy #f))
    (let* ((handler
             (lambda (req)
               (let* ((payload (string->json (utf8->string (http-request-body req))))
                      (msgs (vector->list (cdr (assq 'messages payload))))
                      (last-msg (car (reverse msgs)))
                      (role (cdr (assq 'role last-msg))))
                 (if (string=? role "user")
                     (make-http-response 200 '(("Content-Type" . "application/json"))
                       (json->string
                         (list (cons 'id "demo-1")
                               (cons 'model "mock-npl")
                               (cons 'choices
                                     (vector
                                       (list (cons 'index 0)
                                             (cons 'finish_reason "tool_calls")
                                             (cons 'message
                                                   (list (cons 'role "assistant")
                                                         (cons 'content 'null)
                                                         (cons 'tool_calls
                                                               (vector
                                                                 (list (cons 'id "c1")
                                                                       (cons 'type "function")
                                                                       (cons 'function
                                                                             (list (cons 'name "npl_eval")
                                                                                   (cons 'arguments
                                                                                         (json->string
                                                                                           (list (cons 'code "(define (fib n) (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2))))) (map fib '(0 1 2 3 4 5 6 7 8 9))")
                                                                                                 (cons 'store_as "fib10")))))))))))))))))
                     (make-http-response 200 '(("Content-Type" . "application/json"))
                       (json->string
                         (list (cons 'id "demo-2")
                               (cons 'model "mock-npl")
                               (cons 'choices
                                     (vector
                                       (list (cons 'index 0)
                                             (cons 'finish_reason "stop")
                                             (cons 'message
                                                   (list (cons 'role "assistant")
                                                         (cons 'content
                                                               (string-append "Computed via NPL Code Mode and saved to memory: "
                                                                              (cdr (assq 'content last-msg))))))))))))))))
           (srv (http-server-start "127.0.0.1" 0 handler))
           (url (string-append "http://127.0.0.1:" (number->string (http-server-port srv)) "/v1")))
      (dynamic-wind
        (lambda () (values))
        (lambda ()
          (let* ((cfg (make-openai-config url "demo-key" "mock-npl"))
                 (ag (make-agent cfg))
                 (reply (agent-run! ag "Compute fib(0..9) in NPL.")))
            (display reply)
            (newline)
            (display "Memory[fib10] = ")
            (write (memory-get (agent-memory ag) 'fib10))
            (newline)))
        (lambda () (http-server-stop srv))))))

(let ((api-key (get-environment-variable "OPENAI_API_KEY"))
      (base-url (or (get-environment-variable "OPENAI_BASE_URL") "https://api.openai.com/v1"))
      (model (or (get-environment-variable "OPENAI_MODEL") "gpt-4o-mini"))
      (args (cdr (command-line))))
  (if (and api-key (> (string-length api-key) 0))
      (run-with-real-api api-key base-url model
                         (if (null? args) "Hello from NPL Agent!" (car args)))
      (run-with-mock-server)))
