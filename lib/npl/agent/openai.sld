;; (npl agent openai) — OpenAI-compatible Chat Completions client over (npl http) and (npl json).
(define-library (npl agent openai)
  (export make-openai-config openai-config?
          openai-config-base-url openai-config-api-key
          openai-config-model openai-config-temperature
          openai-config-max-tokens openai-config-extra-headers
          openai-config-without-key
          make-openai-tool-call openai-tool-call?
          openai-tool-call-id openai-tool-call-name
          openai-tool-call-arguments-raw openai-tool-call-arguments
          make-openai-response openai-response?
          openai-response-id openai-response-model
          openai-response-finish-reason openai-response-content
          openai-response-tool-calls openai-response-usage
          openai-response-raw
          openai-error? openai-error-status openai-error-message openai-error-body
          make-system-message make-user-message
          make-assistant-message make-tool-message
          message-role message-content message-tool-calls
          message-tool-call-id message-name
          openai-chat-completion)
  (import (scheme base)
          (scheme case-lambda)
          (npl http)
          (npl json))
  (begin
    (define-record-type <openai-config>
      (%make-openai-config base-url api-key model temperature max-tokens extra-headers)
      openai-config?
      (base-url openai-config-base-url)
      (api-key openai-config-api-key)
      (model openai-config-model)
      (temperature openai-config-temperature)
      (max-tokens openai-config-max-tokens)
      (extra-headers openai-config-extra-headers))

    (define-record-type <openai-tool-call>
      (make-openai-tool-call id name arguments-raw arguments)
      openai-tool-call?
      (id openai-tool-call-id)
      (name openai-tool-call-name)
      (arguments-raw openai-tool-call-arguments-raw)
      (arguments openai-tool-call-arguments))

    (define-record-type <openai-response>
      (make-openai-response id model finish-reason content tool-calls usage raw)
      openai-response?
      (id openai-response-id)
      (model openai-response-model)
      (finish-reason openai-response-finish-reason)
      (content openai-response-content)
      (tool-calls openai-response-tool-calls)
      (usage openai-response-usage)
      (raw openai-response-raw))

    (define-record-type <openai-error>
      (make-openai-error status message body)
      openai-error?
      (status openai-error-status)
      (message openai-error-message)
      (body openai-error-body))

    (define (strip-trailing-slash s)
      (let ((n (string-length s)))
        (if (and (> n 1) (char=? (string-ref s (- n 1)) #\/))
            (substring s 0 (- n 1))
            s)))

    (define make-openai-config
      (case-lambda
        ((base-url api-key model)
         (make-openai-config base-url api-key model #f #f '()))
        ((base-url api-key model temperature)
         (make-openai-config base-url api-key model temperature #f '()))
        ((base-url api-key model temperature max-tokens)
         (make-openai-config base-url api-key model temperature max-tokens '()))
        ((base-url api-key model temperature max-tokens extra-headers)
         (unless (and (string? base-url) (> (string-length base-url) 0))
           (error "make-openai-config: base-url must be a non-empty string" base-url))
         (unless (or (not api-key) (string? api-key))
           (error "make-openai-config: api-key must be a string or #f" api-key))
         (unless (and (string? model) (> (string-length model) 0))
           (error "make-openai-config: model must be a non-empty string" model))
         (%make-openai-config (strip-trailing-slash base-url)
                              api-key model temperature max-tokens extra-headers))))

    (define (openai-config-without-key cfg)
      (%make-openai-config
        (openai-config-base-url cfg)
        #f
        (openai-config-model cfg)
        (openai-config-temperature cfg)
        (openai-config-max-tokens cfg)
        (openai-config-extra-headers cfg)))

    ;; ---- Message Constructors & Accessors (OpenAI JSON-compatible alists) ----

    (define (alist-ref alist key default)
      (let ((p (assq key alist)))
        (if p (cdr p) default)))

    (define (make-system-message content)
      (list (cons 'role "system") (cons 'content content)))

    (define (make-user-message content)
      (list (cons 'role "user") (cons 'content content)))

    (define (tool-call->json-alist tc)
      (list (cons 'id (openai-tool-call-id tc))
            (cons 'type "function")
            (cons 'function
                  (list (cons 'name (openai-tool-call-name tc))
                        (cons 'arguments (openai-tool-call-arguments-raw tc))))))

    (define make-assistant-message
      (case-lambda
        ((content)
         (list (cons 'role "assistant") (cons 'content (or content 'null))))
        ((content tool-calls)
         (let ((base (list (cons 'role "assistant")
                           (cons 'content (or content 'null)))))
           (if (or (not tool-calls) (null? tool-calls))
               base
               (append base
                       (list (cons 'tool_calls
                                   (list->vector
                                     (map (lambda (tc)
                                            (if (openai-tool-call? tc)
                                                (tool-call->json-alist tc)
                                                tc))
                                          tool-calls))))))))))

    (define make-tool-message
      (case-lambda
        ((tool-call-id content)
         (list (cons 'role "tool")
               (cons 'tool_call_id tool-call-id)
               (cons 'content content)))
        ((tool-call-id name content)
         (list (cons 'role "tool")
               (cons 'tool_call_id tool-call-id)
               (cons 'name name)
               (cons 'content content)))))

    (define (message-role msg) (alist-ref msg 'role #f))
    (define (message-content msg)
      (let ((v (alist-ref msg 'content #f)))
        (if (eq? v 'null) #f v)))
    (define (message-tool-calls msg) (alist-ref msg 'tool_calls #f))
    (define (message-tool-call-id msg) (alist-ref msg 'tool_call_id #f))
    (define (message-name msg) (alist-ref msg 'name #f))

    ;; ---- Request / Response Wire Codec ----

    (define (build-request-payload cfg messages tools tool-choice)
      (let* ((base (list (cons 'model (openai-config-model cfg))
                         (cons 'messages (list->vector messages))))
             (p1 (if (openai-config-temperature cfg)
                     (append base (list (cons 'temperature (openai-config-temperature cfg))))
                     base))
             (p2 (if (openai-config-max-tokens cfg)
                     (append p1 (list (cons 'max_tokens (openai-config-max-tokens cfg))))
                     p1))
             (p3 (if (and tools (not (null? tools)))
                     (append p2 (list (cons 'tools (list->vector tools))))
                     p2))
             (p4 (if (and tool-choice tools (not (null? tools)))
                     (append p3 (list (cons 'tool_choice tool-choice)))
                     p3)))
        p4))

    (define (build-request-headers cfg)
      (let* ((h0 (http-header-set (openai-config-extra-headers cfg)
                                  "Content-Type" "application/json"))
             (h1 (http-header-set h0 "Accept" "application/json"))
             (key (openai-config-api-key cfg)))
        (if (and (string? key) (> (string-length key) 0))
            (http-header-set h1 "Authorization" (string-append "Bearer " key))
            h1)))

    (define (parse-tool-call-entry raw)
      (let* ((id (alist-ref raw 'id ""))
             (fn (alist-ref raw 'function '()))
             (name (alist-ref fn 'name ""))
             (args-raw (alist-ref fn 'arguments "{}"))
             (args-str (if (string? args-raw) args-raw (json->string args-raw)))
             (parsed (guard (exn (else #f))
                       (string->json args-str))))
        (make-openai-tool-call id name args-str parsed)))

    (define (parse-chat-response body-str)
      (let ((data (guard (exn (else
                                (raise (make-openai-error
                                         0 "invalid JSON in OpenAI response" body-str))))
                    (string->json body-str))))
        (unless (pair? data)
          (raise (make-openai-error 0 "OpenAI response must be a JSON object" body-str)))
        (let ((choices (alist-ref data 'choices #f)))
          (unless (and (vector? choices) (> (vector-length choices) 0))
            (raise (make-openai-error 0 "OpenAI response missing choices" body-str)))
          (let* ((choice (vector-ref choices 0))
                 (msg (alist-ref choice 'message '()))
                 (raw-content (alist-ref msg 'content #f))
                 (content (if (or (not raw-content) (eq? raw-content 'null))
                              #f
                              raw-content))
                 (raw-tcs (alist-ref msg 'tool_calls #f))
                 (tcs (if (vector? raw-tcs)
                          (map parse-tool-call-entry (vector->list raw-tcs))
                          '())))
            (make-openai-response
              (alist-ref data 'id "")
              (alist-ref data 'model "")
              (alist-ref choice 'finish_reason "")
              content
              tcs
              (alist-ref data 'usage #f)
              data)))))

    (define (extract-error-message body-str status)
      (guard (exn (else (string-append "HTTP " (number->string status))))
        (let* ((obj (string->json body-str))
               (err (and (pair? obj) (alist-ref obj 'error #f)))
               (msg (and (pair? err) (alist-ref err 'message #f))))
          (if (string? msg) msg (string-append "HTTP " (number->string status))))))

    (define openai-chat-completion
      (case-lambda
        ((cfg messages)
         (openai-chat-completion cfg messages '() #f))
        ((cfg messages tools)
         (openai-chat-completion cfg messages tools #f))
        ((cfg messages tools tool-choice)
         (unless (openai-config? cfg)
           (error "openai-chat-completion: expected an openai-config" cfg))
         (let* ((url (string-append (openai-config-base-url cfg) "/chat/completions"))
                (payload (build-request-payload cfg messages tools tool-choice))
                (body (json->string payload))
                (headers (build-request-headers cfg))
                (resp (http-post url headers body))
                (status (http-response-status resp))
                (resp-body (utf8->string (http-response-body resp))))
           (when (or (< status 200) (>= status 300))
             (raise (make-openai-error
                      status
                      (extract-error-message resp-body status)
                      resp-body)))
           (parse-chat-response resp-body)))))))
