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
            (write-string (summarize-unit-line u) out)
            (newline out))
          dropped-units)
        (get-output-string out)))

    (define (build-llm-summary cfg dropped-units)
      (let ((transcript (build-deterministic-summary dropped-units)))
        (let ((resp (openai-chat-completion
                      cfg
                      (list (make-system-message
                              "Summarize the following earlier agent turns concisely in <= 8 bullet points, preserving user goals, key results, file paths, and decisions.")
                            (make-user-message transcript)))))
          (string-append "[Compacted Session Summary]\n"
                         (or (openai-response-content resp) transcript)))))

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
                                (build-llm-summary (agent-config ag) dropped)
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
