;; (npl agent acp) — Agent Client Protocol (ACP v1) JSON-RPC 2.0 server.
;;
;; Implements the editor-to-agent boundary defined at https://agentclientprotocol.com:
;;   - Transport : newline-delimited JSON-RPC 2.0 over stdio (or injectable ports)
;;   - Methods   : initialize, authenticate, session/new, session/load,
;;                 session/prompt, session/cancel
;;   - Updates   : session/update notifications for agent_message_chunk,
;;                 user_message_chunk, tool_call, tool_call_update, usage_update
;;   - Persistence: sessions auto-dump to .nplimg files in session-dir so
;;                 session/load replays history and restores NPL memory/bindings.
(define-library (npl agent acp)
  (export ACP-PROTOCOL-VERSION
          make-acp-server acp-server?
          acp-handle-line!
          acp-serve-ports!
          acp-serve-stdio!)
  (import (scheme base)
          (scheme case-lambda)
          (scheme write)
          (npl atomic)
          (npl fs)
          (npl json)
          (npl agent openai)
          (npl agent tools)
          (npl agent scheduler)
          (npl agent runtime)
          (npl agent budget)
          (npl agent config))
  (begin
    (define ACP-PROTOCOL-VERSION 1)

    (define-record-type <acp-session>
      (%make-acp-session id agent budget cwd cancelled?)
      acp-session?
      (id acp-session-id)
      (agent acp-session-agent)
      (budget acp-session-budget)
      (cwd acp-session-cwd)
      (cancelled? acp-session-cancelled? acp-session-cancelled-set!))

    (define-record-type <acp-server>
      (%make-acp-server app-cfg out-port initialized? sessions seq tool-seq)
      acp-server?
      (app-cfg acp-server-app-cfg)
      (out-port acp-server-out-port acp-server-out-port-set!)
      (initialized? acp-server-initialized? acp-server-initialized-set!)
      (sessions acp-server-sessions acp-server-sessions-set!)
      (seq acp-server-seq)
      (tool-seq acp-server-tool-seq))

    (define make-acp-server
      (case-lambda
        ((app-cfg) (make-acp-server app-cfg (current-output-port)))
        ((app-cfg out-port)
         (unless (agent-app-config? app-cfg)
           (error "make-acp-server: expected an agent-app-config" app-cfg))
         (%make-acp-server app-cfg out-port #f '()
                           (make-atomic-box 0) (make-atomic-box 0)))))

    ;; ---- Helpers ----

    (define (next-id! box prefix)
      (let loop ()
        (let* ((old (atomic-box-ref box (memory-order acquire)))
               (new (+ old 1))
               (cur (atomic-box-compare-and-swap!
                      box old new (memory-order acquire-release))))
          (if (eqv? cur old)
              (string-append prefix (number->string new))
              (loop)))))

    (define (jref obj key default)
      (if (pair? obj)
          (let ((p (assq key obj)))
            (if p (cdr p) default))
          default))

    (define (trim-line s)
      (let* ((len (string-length s))
             (end (if (and (> len 0) (char=? (string-ref s (- len 1)) #\return))
                      (- len 1)
                      len)))
        (substring s 0 end)))

    (define (send-json! srv payload)
      (let ((out (acp-server-out-port srv)))
        (write-string (json->string payload) out)
        (newline out)
        (flush-output-port out)))

    (define (send-result! srv id result)
      (send-json! srv
        (list (cons 'jsonrpc "2.0")
              (cons 'id id)
              (cons 'result result))))

    (define (send-error! srv id code message)
      (send-json! srv
        (list (cons 'jsonrpc "2.0")
              (cons 'id id)
              (cons 'error
                    (list (cons 'code code)
                          (cons 'message message))))))

    (define (send-session-update! srv session-id update)
      (send-json! srv
        (list (cons 'jsonrpc "2.0")
              (cons 'method "session/update")
              (cons 'params
                    (list (cons 'sessionId session-id)
                          (cons 'update update))))))

    (define (tool-kind-for-name name)
      (cond
        ((or (string=? name "fs_read") (string=? name "fs_list")
             (string=? name "memory_get") (string=? name "memory_list")
             (string=? name "load_skill"))
         "read")
        ((or (string=? name "fs_write") (string=? name "memory_set"))
         "edit")
        ((or (string=? name "npl_eval") (string=? name "spawn_subagent"))
         "execute")
        (else "other")))

    (define (find-session srv sid)
      (let ((p (assoc sid (acp-server-sessions srv))))
        (and p (cdr p))))

    (define (register-session! srv sess)
      (let* ((sid (acp-session-id sess))
             (prev (let loop ((xs (acp-server-sessions srv)) (acc '()))
                     (cond
                       ((null? xs) (reverse acc))
                       ((string=? (caar xs) sid) (loop (cdr xs) acc))
                       (else (loop (cdr xs) (cons (car xs) acc)))))))
        (acp-server-sessions-set! srv (cons (cons sid sess) prev))
        sess))

    (define (session-image-path srv sid)
      (let ((dir (app-config-session-dir (acp-server-app-cfg srv))))
        (path-join dir (string-append sid ".nplimg"))))

    (define (persist-session! srv sess)
      (let ((dir (app-config-session-dir (acp-server-app-cfg srv))))
        (guard (exn (else #f))
          (make-directory* dir)
          (agent-dump-image (acp-session-agent sess)
                            (session-image-path srv (acp-session-id sess)))
          #t)))

    ;; Attach ACP live tool-call & usage notification hooks to an agent.
    (define (attach-acp-bridge! srv sid ag budget)
      (let ((active-call-id (vector #f)))
        (agent-use! ag
          (make-agent-extension
            "acp-bridge"
            #f #f #f
            #f
            (lambda (_ag _resp) ; after-turn -> usage_update
              (let ((sum (budget-summary budget)))
                (send-session-update! srv sid
                  (list (cons 'sessionUpdate "usage_update")
                        (cons 'used (cdr (assq 'total-tokens sum)))
                        (cons 'size (or (cdr (assq 'max-total-tokens sum)) 128000))))))
            (lambda (_ag name args) ; before-tool -> tool_call
              (let ((tcid (next-id! (acp-server-tool-seq srv) "tc_")))
                (vector-set! active-call-id 0 tcid)
                (send-session-update! srv sid
                  (list (cons 'sessionUpdate "tool_call")
                        (cons 'toolCallId tcid)
                        (cons 'title (string-append "Running " name))
                        (cons 'name name)
                        (cons 'kind (tool-kind-for-name name))
                        (cons 'status "in_progress")
                        (cons 'rawInput (or args '()))))))
            (lambda (_ag name _args result) ; after-tool -> tool_call_update
              (let ((tcid (or (vector-ref active-call-id 0)
                              (next-id! (acp-server-tool-seq srv) "tc_"))))
                (send-session-update! srv sid
                  (list (cons 'sessionUpdate "tool_call_update")
                        (cons 'toolCallId tcid)
                        (cons 'status "completed")
                        (cons 'content
                              (vector
                                (list (cons 'type "content")
                                      (cons 'content
                                            (list (cons 'type "text")
                                                  (cons 'text (if (string? result) result "")))))))))))))))

    ;; ---- Prompt Content Extraction ----

    (define (extract-prompt-text prompt-blocks)
      (let ((blocks (cond
                      ((vector? prompt-blocks) (vector->list prompt-blocks))
                      ((list? prompt-blocks) prompt-blocks)
                      ((string? prompt-blocks)
                       (list (list (cons 'type "text") (cons 'text prompt-blocks))))
                      (else '())))
            (out (open-output-string)))
        (let loop ((xs blocks) (first #t))
          (unless (null? xs)
            (let* ((blk (car xs))
                   (btype (jref blk 'type ""))
                   (piece
                     (cond
                       ((string=? btype "text")
                        (jref blk 'text ""))
                       ((string=? btype "resource")
                        (let* ((res (jref blk 'resource '()))
                               (uri (jref res 'uri ""))
                               (txt (jref res 'text "")))
                          (string-append "[Resource " uri "]\n" txt)))
                       ((string=? btype "resource_link")
                        (string-append "[Resource Link: " (jref blk 'uri "") "]"))
                       (else ""))))
              (if (and (string? piece) (> (string-length piece) 0))
                  (begin
                    (unless first (write-string "\n\n" out))
                    (write-string piece out)
                    (loop (cdr xs) #f))
                  (loop (cdr xs) first)))))
        (get-output-string out)))

    ;; ---- ACP Method Handlers ----

    (define (handle-initialize! srv id params)
      (acp-server-initialized-set! srv #t)
      (send-result! srv id
        (list (cons 'protocolVersion ACP-PROTOCOL-VERSION)
              (cons 'agentCapabilities
                    (list (cons 'loadSession #t)
                          (cons 'promptCapabilities
                                (list (cons 'image #f)
                                      (cons 'audio #f)
                                      (cons 'embeddedContext #t)))))
              (cons 'agentInfo
                    (list (cons 'name "npl-agent")
                          (cons 'title "NPL Native Agent")
                          (cons 'version "0.3.0")))
              (cons 'authMethods (vector)))))

    (define (handle-session-new! srv id params)
      (let* ((cwd (or (jref params 'cwd #f)
                      (app-config-workspace (acp-server-app-cfg srv))))
             (cfg (app-config-with-workspace (acp-server-app-cfg srv) cwd))
             (sid (next-id! (acp-server-seq srv) "sess_")))
        (call-with-values
          (lambda () (build-configured-agent cfg))
          (lambda (ag budget)
            (attach-acp-bridge! srv sid ag budget)
            (let ((sess (%make-acp-session sid ag budget cwd #f)))
              (register-session! srv sess)
              (send-result! srv id
                (list (cons 'sessionId sid))))))))

    (define (replay-session-history! srv sid ag)
      (for-each
        (lambda (m)
          (let ((role (or (message-role m) ""))
                (content (message-content m)))
            (when (and (string? content) (> (string-length content) 0))
              (cond
                ((string=? role "user")
                 (send-session-update! srv sid
                   (list (cons 'sessionUpdate "user_message_chunk")
                         (cons 'content (list (cons 'type "text")
                                              (cons 'text content))))))
                ((string=? role "assistant")
                 (send-session-update! srv sid
                   (list (cons 'sessionUpdate "agent_message_chunk")
                         (cons 'content (list (cons 'type "text")
                                              (cons 'text content))))))))))
        (agent-messages ag)))

    (define (handle-session-load! srv id params)
      (let* ((sid (jref params 'sessionId #f))
             (cwd (or (jref params 'cwd #f)
                      (app-config-workspace (acp-server-app-cfg srv)))))
        (cond
          ((not (and (string? sid) (> (string-length sid) 0)))
           (send-error! srv id -32602 "session/load requires sessionId"))
          ((find-session srv sid)
           => (lambda (sess)
                (replay-session-history! srv sid (acp-session-agent sess))
                (send-result! srv id '())))
          ((fs-file? (session-image-path srv sid))
           (let* ((cfg (app-config-with-workspace (acp-server-app-cfg srv) cwd))
                  (budget (make-agent-budget (app-config-budget-max-tokens cfg)
                                             #f
                                             (app-config-budget-max-steps cfg)))
                  (tools (if (app-config-enable-fs? cfg)
                             (make-standard-tool-registry cwd)
                             (make-standard-tool-registry)))
                  (_ (when (app-config-enable-subagent? cfg)
                       (tool-registry-register! tools (make-subagent-tool))))
                  (ag (agent-load-image (session-image-path srv sid)
                                        (app-config-api-key cfg)
                                        tools
                                        (make-agent-scheduler (app-config-concurrency cfg))
                                        (app-config-base-url cfg))))
             (attach-configured-capabilities! ag cfg budget)
             (attach-acp-bridge! srv sid ag budget)
             (register-session! srv (%make-acp-session sid ag budget cwd #f))
             (replay-session-history! srv sid ag)
             (send-result! srv id '())))
          (else
           (send-error! srv id -32002 (string-append "Unknown session: " sid))))))

    (define (handle-session-prompt! srv id params)
      (let* ((sid (jref params 'sessionId #f))
             (sess (and (string? sid) (find-session srv sid))))
        (if (not sess)
            (send-error! srv id -32002 (string-append "Unknown session: " (or sid "")))
            (let ((prompt-text (extract-prompt-text (jref params 'prompt '#())))
                  (ag (acp-session-agent sess)))
              (acp-session-cancelled-set! sess #f)
              (guard (exn
                       ((budget-exceeded-error? exn)
                        (send-session-update! srv sid
                          (list (cons 'sessionUpdate "agent_message_chunk")
                                (cons 'content
                                      (list (cons 'type "text")
                                            (cons 'text (string-append "Budget exceeded: "
                                                                       (budget-exceeded-reason exn)))))))
                        (send-result! srv id (list (cons 'stopReason "max_tokens"))))
                       (else
                        (send-error! srv id -32603
                          (if (error-object? exn)
                              (error-object-message exn)
                              (if (openai-error? exn)
                                  (openai-error-message exn)
                                  "internal agent error")))))
                (let ((outcome (agent-run! ag prompt-text)))
                  (let ((reply (cond
                                 ((agent-interrupt? outcome)
                                  (string-append "Tool approval required for: "
                                                 (agent-interrupt-tool-name outcome)))
                                 ((string? outcome) outcome)
                                 (else ""))))
                    (send-session-update! srv sid
                      (list (cons 'sessionUpdate "agent_message_chunk")
                            (cons 'content (list (cons 'type "text")
                                                 (cons 'text reply)))))
                    (persist-session! srv sess)
                    (send-result! srv id
                      (list (cons 'stopReason
                                  (if (acp-session-cancelled? sess)
                                      "cancelled"
                                      "end_turn")))))))))))

    (define (handle-session-cancel! srv params)
      (let* ((sid (jref params 'sessionId #f))
             (sess (and (string? sid) (find-session srv sid))))
        (when sess
          (acp-session-cancelled-set! sess #t))))

    ;; ---- Dispatch & Transport Loop ----

    (define (acp-handle-line! srv raw-line)
      (let ((line (trim-line raw-line)))
        (unless (= (string-length line) 0)
          (let ((msg (guard (exn (else #f)) (string->json line))))
            (if (not (pair? msg))
                (send-error! srv 'null -32700 "Parse error")
                (let* ((has-id? (if (assq 'id msg) #t #f))
                       (id (jref msg 'id #f))
                       (method (jref msg 'method #f))
                       (params (jref msg 'params '())))
                  (cond
                    ((and has-id? (eq? id 'null) (string? method))
                     ;; ACP rule: request id MUST NOT be null
                     (send-error! srv 'null -32600 "Invalid Request: id must not be null"))
                    ((not (string? method))
                     (when has-id?
                       (send-error! srv id -32600 "Invalid Request: missing method")))
                    ((string=? method "initialize")
                     (handle-initialize! srv id params))
                    ((string=? method "authenticate")
                     (send-result! srv id '()))
                    ((string=? method "session/new")
                     (handle-session-new! srv id params))
                    ((string=? method "session/load")
                     (handle-session-load! srv id params))
                    ((string=? method "session/prompt")
                     (handle-session-prompt! srv id params))
                    ((string=? method "session/cancel")
                     (handle-session-cancel! srv params))
                    (else
                     (when has-id?
                       (send-error! srv id -32601
                         (string-append "Method not found: " method)))))))))))

    (define (acp-serve-ports! srv in-port out-port)
      (acp-server-out-port-set! srv out-port)
      (let loop ()
        (let ((line (read-line in-port)))
          (unless (eof-object? line)
            (acp-handle-line! srv line)
            (loop)))))

    (define (acp-serve-stdio! app-cfg)
      (let ((srv (make-acp-server app-cfg (current-output-port))))
        (acp-serve-ports! srv (current-input-port) (current-output-port))))))
