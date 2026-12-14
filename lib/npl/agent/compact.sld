;; (npl agent compact) — Session compaction preserving tool-call pair integrity.
;;
;; Supports both zero-cost deterministic compaction and LLM-summarized
;; compaction, plus `with-auto-compact` for Pi-agent-style automatic context
;; management when token estimates cross a threshold.
(define-library (npl agent compact)
  (export compact-messages
          agent-compact!
          with-auto-compact)
  (import (scheme base)
          (scheme case-lambda)
          (scheme write)
          (npl agent openai)
          (npl agent budget)
          (npl agent runtime))
  (begin
    (define *summary-prefix* "[Compacted Session Summary")

    (define (string-prefix? prefix s)
      (let ((plen (string-length prefix)))
        (and (string? s)
             (<= plen (string-length s))
             (string=? prefix (substring s 0 plen)))))

    (define (prior-summary-message? msg)
      (and (string=? (or (message-role msg) "") "assistant")
           (not (message-tool-calls msg))
           (string-prefix? *summary-prefix* (or (message-content msg) ""))))

    ;; Extract the body lines of a prior compaction summary (skipping its
    ;; `[Compacted Session Summary ...]` header line) so repeated compactions
    ;; merge earlier bullets instead of truncating the whole summary to 140 chars.
    (define (extract-prior-summary-body text)
      (let ((len (string-length text)))
        (let loop ((i 0))
          (cond
            ((>= i len) "")
            ((char=? (string-ref text i) #\newline)
             (let ((body (substring text (+ i 1) len)))
               (if (> (string-length body) 4000)
                   (substring body (- (string-length body) 4000) (string-length body))
                   body)))
            (else (loop (+ i 1)))))))

    ;; Group a flat OpenAI message list into atomic logical units so compaction
    ;; NEVER separates an `assistant(tool_calls)` message from its trailing
    ;; `role: "tool"` result messages.
    (define (group-logical-units msgs)
      (let loop ((xs msgs) (acc '()))
        (if (null? xs)
            (reverse acc)
            (let ((m (car xs)))
              (if (and (string=? (or (message-role m) "") "assistant")
                       (message-tool-calls m))
                  (let collect ((rest (cdr xs)) (unit (list m)))
                    (if (and (pair? rest)
                             (string=? (or (message-role (car rest)) "") "tool"))
                        (collect (cdr rest) (cons (car rest) unit))
                        (loop rest (cons (reverse unit) acc))))
                  (loop (cdr xs) (cons (list m) acc)))))))

    (define (flatten-units units)
      (let loop ((us units) (acc '()))
        (if (null? us)
            acc
            (loop (cdr us) (append acc (car us))))))

    (define (split-at-tail xs keep-n)
      (let ((total (length xs)))
        (if (<= total keep-n)
            (values '() xs)
            (let ((drop-n (- total keep-n)))
              (let loop ((rest xs) (i 0) (head '()))
                (if (= i drop-n)
                    (values (reverse head) rest)
                    (loop (cdr rest) (+ i 1) (cons (car rest) head))))))))

    (define (truncate-str s max-len)
      (if (<= (string-length s) max-len)
          s
          (string-append (substring s 0 max-len) "...")))

    (define (summarize-unit-line unit)
      (let* ((first (car unit))
             (role (or (message-role first) "unknown"))
             (content (message-content first))
             (tcs (message-tool-calls first)))
        (cond
          ((prior-summary-message? first)
           (extract-prior-summary-body content))
          (tcs
           (let ((tool-count (if (vector? tcs) (vector-length tcs) (length tcs))))
             (string-append "- [assistant+tools] called "
                            (number->string tool-count)
                            " tool(s)"
                            (if (and (string? content) (> (string-length content) 0))
                                (string-append ": " (truncate-str content 100))
                                ""))))
          ((string? content)
           (string-append "- [" role "] " (truncate-str content 140)))
          (else
           (string-append "- [" role "] (empty)")))))

    (define (build-deterministic-summary dropped-units)
      (let ((out (open-output-string)))
        (write-string "[Compacted Session Summary — " out)
        (write-string (number->string (length dropped-units)) out)
        (write-string " earlier turn(s) condensed; NPL object memory and Code Mode bindings remain intact]\n" out)
        (for-each
          (lambda (u)
            (let ((piece (summarize-unit-line u)))
              (when (> (string-length piece) 0)
                (write-string piece out)
                (unless (char=? (string-ref piece (- (string-length piece) 1)) #\newline)
                  (newline out)))))
          dropped-units)
        (get-output-string out)))

    ;; Render the full dropped transcript (including tool names, arguments, and
    ;; tool results) for LLM-mode summarization so key results and file paths
    ;; are never lost before the summarizer sees them.
    (define (format-dropped-transcript dropped-units)
      (let ((out (open-output-string)))
        (for-each
          (lambda (unit)
            (for-each
              (lambda (m)
                (let ((role (or (message-role m) "unknown"))
                      (content (message-content m))
                      (tcs (message-tool-calls m)))
                  (cond
                    ((prior-summary-message? m)
                     (write-string "[prior-summary]\n" out)
                     (write-string (extract-prior-summary-body content) out)
                     (newline out))
                    ((string=? role "tool")
                     (write-string "[tool:" out)
                     (write-string (or (message-name m) "unknown") out)
                     (write-string "] " out)
                     (write-string
                       (if (string? content) (truncate-str content 4000) "(empty)")
                       out)
                     (newline out))
                    (tcs
                     (write-string "[assistant]" out)
                     (when (and (string? content) (> (string-length content) 0))
                       (write-string " " out)
                       (write-string (truncate-str content 2000) out))
                     (newline out)
                     (let ((tc-list (if (vector? tcs) (vector->list tcs) tcs)))
                       (for-each
                         (lambda (tc)
                           (write-string "  tool_call: " out)
                           (if (openai-tool-call? tc)
                               (begin
                                 (write-string (openai-tool-call-name tc) out)
                                 (write-string " args=" out)
                                 (write-string
                                   (truncate-str (or (openai-tool-call-arguments-raw tc) "{}") 2000)
                                   out))
                               (write tc out))
                           (newline out))
                         tc-list)))
                    (else
                     (write-string "[" out)
                     (write-string role out)
                     (write-string "] " out)
                     (if (string? content)
                         (write-string (truncate-str content 4000) out)
                         (write content out))
                     (newline out)))))
              unit))
          dropped-units)
        (get-output-string out)))

    ;; Routes the LLM summarization request through `agent-llm-complete!` so
    ;; budget guards and token accounting apply to summary requests too.
    (define (build-llm-summary ag dropped-units)
      (let* ((transcript (format-dropped-transcript dropped-units))
             (summary-msgs
               (list (make-system-message
                       "Summarize the following earlier agent turns concisely in <= 8 bullet points, preserving user goals, key results, file paths, and decisions.")
                     (make-user-message transcript)))
             (resp (agent-llm-complete! ag summary-msgs '()))
             (reply (openai-response-content resp)))
        (if (and (string? reply) (> (string-length reply) 0))
            (string-append "[Compacted Session Summary]\n" reply)
            (build-deterministic-summary dropped-units))))

    ;; Compacts a message list deterministically, keeping `keep-units` recent
    ;; logical turns intact. Returns (values compacted-messages dropped-unit-count).
    (define compact-messages
      (case-lambda
        ((msgs) (compact-messages msgs 6))
        ((msgs keep-units)
         (unless (and (exact-integer? keep-units) (>= keep-units 1))
           (error "compact-messages: keep-units must be a positive integer" keep-units))
         (let ((units (group-logical-units msgs)))
           (call-with-values
             (lambda () (split-at-tail units keep-units))
             (lambda (dropped kept)
               (if (null? dropped)
                   (values msgs 0)
                   (let ((summary-msg (make-assistant-message
                                        (build-deterministic-summary dropped))))
                     (values (cons summary-msg (flatten-units kept))
                             (length dropped))))))))))

    ;; Compacts an agent's transcript in place.
    ;; mode: 'deterministic (default, zero LLM cost) or 'llm (model-generated summary).
    ;; Returns number of dropped logical units.
    (define agent-compact!
      (case-lambda
        ((ag) (agent-compact! ag 6 'deterministic))
        ((ag keep-units) (agent-compact! ag keep-units 'deterministic))
        ((ag keep-units mode)
         (unless (agent? ag)
           (error "agent-compact!: expected an agent" ag))
         (unless (or (eq? mode 'deterministic) (eq? mode 'llm))
           (error "agent-compact!: mode must be 'deterministic or 'llm" mode))
         (let ((units (group-logical-units (agent-messages ag))))
           (call-with-values
             (lambda () (split-at-tail units keep-units))
             (lambda (dropped kept)
               (if (null? dropped)
                   0
                   (let* ((summary-text
                            (if (eq? mode 'llm)
                                (build-llm-summary ag dropped)
                                (build-deterministic-summary dropped)))
                          (new-msgs (cons (make-assistant-message summary-text)
                                          (flatten-units kept))))
                     (agent-set-messages! ag new-msgs)
                     (length dropped)))))))))

    ;; ---- Composable Extension ----

    (define with-auto-compact
      (case-lambda
        ((token-threshold)
         (with-auto-compact token-threshold 6 'deterministic))
        ((token-threshold keep-units)
         (with-auto-compact token-threshold keep-units 'deterministic))
        ((token-threshold keep-units mode)
         (unless (and (exact-integer? token-threshold) (> token-threshold 0))
           (error "with-auto-compact: token-threshold must be a positive integer" token-threshold))
         (make-agent-extension
           "auto-compact"
           #f
           #f
           (lambda (ag) ; before-turn
             (when (> (estimate-messages-tokens (agent-messages ag)) token-threshold)
               (agent-compact! ag keep-units mode)))
           #f
           #f
           #f))))))
