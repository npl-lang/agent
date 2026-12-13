;; (npl agent budget) — Composable token, step, and cost budget accounting.
;;
;; Tracks exact OpenAI `usage` counters when returned by the provider, falling
;; back to a fast character-based token estimator over the complete outgoing
;; request (system prompt, memory, extension context, tool schemas) and
;; generated completion (text + tool-call payloads).
(define-library (npl agent budget)
  (export make-agent-budget agent-budget?
          budget-max-total-tokens budget-max-prompt-tokens budget-max-steps
          budget-prompt-tokens budget-completion-tokens budget-total-tokens
          budget-last-prompt-tokens budget-turns budget-estimated-cost
          budget-summary budget-record-usage! budget-check!
          budget-exceeded-error? budget-exceeded-reason budget-exceeded-summary
          estimate-text-tokens estimate-messages-tokens
          estimate-request-tokens estimate-response-completion-tokens
          with-budget-guard)
  (import (scheme base)
          (scheme case-lambda)
          (scheme write)
          (only (npl thread) make-mutex mutex-lock! mutex-unlock!)
          (npl agent openai)
          (npl agent runtime))
  (begin
    (define-record-type <budget-exceeded-error>
      (make-budget-exceeded-error reason summary)
      budget-exceeded-error?
      (reason budget-exceeded-reason)
      (summary budget-exceeded-summary))

    (define-record-type <agent-budget>
      (%make-agent-budget lock max-total max-prompt max-steps
                          in-cost-1k out-cost-1k
                          prompt-tokens completion-tokens
                          last-prompt-tokens turns)
      agent-budget?
      (lock budget-lock)
      (max-total budget-max-total-tokens)
      (max-prompt budget-max-prompt-tokens)
      (max-steps budget-max-steps)
      (in-cost-1k budget-in-cost-1k)
      (out-cost-1k budget-out-cost-1k)
      (prompt-tokens budget-prompt-tokens-raw budget-prompt-tokens-set!)
      (completion-tokens budget-completion-tokens-raw budget-completion-tokens-set!)
      (last-prompt-tokens budget-last-prompt-tokens-raw budget-last-prompt-tokens-set!)
      (turns budget-turns-raw budget-turns-set!))

    (define (with-budget-lock b thunk)
      (let ((mtx (budget-lock b)))
        (dynamic-wind
          (lambda () (mutex-lock! mtx))
          thunk
          (lambda () (mutex-unlock! mtx)))))

    (define make-agent-budget
      (case-lambda
        (() (make-agent-budget #f #f #f 0.0 0.0))
        ((max-total-tokens)
         (make-agent-budget max-total-tokens #f #f 0.0 0.0))
        ((max-total-tokens max-prompt-tokens)
         (make-agent-budget max-total-tokens max-prompt-tokens #f 0.0 0.0))
        ((max-total-tokens max-prompt-tokens max-steps)
         (make-agent-budget max-total-tokens max-prompt-tokens max-steps 0.0 0.0))
        ((max-total-tokens max-prompt-tokens max-steps in-cost-1k out-cost-1k)
         (when (and max-total-tokens (not (and (exact-integer? max-total-tokens) (> max-total-tokens 0))))
           (error "make-agent-budget: max-total-tokens must be positive integer or #f" max-total-tokens))
         (when (and max-prompt-tokens (not (and (exact-integer? max-prompt-tokens) (> max-prompt-tokens 0))))
           (error "make-agent-budget: max-prompt-tokens must be positive integer or #f" max-prompt-tokens))
         (when (and max-steps (not (and (exact-integer? max-steps) (> max-steps 0))))
           (error "make-agent-budget: max-steps must be positive integer or #f" max-steps))
         (%make-agent-budget (make-mutex "agent-budget")
                             max-total-tokens max-prompt-tokens max-steps
                             in-cost-1k out-cost-1k
                             0 0 0 0))))

    ;; ---- Token Estimation ----

    ;; Conservative ~4 chars per token heuristic (+ overhead for non-ASCII).
    (define (estimate-text-tokens s)
      (if (not (string? s))
          0
          (let ((len (string-length s)))
            (if (= len 0)
                0
                (let loop ((i 0) (units 0))
                  (if (= i len)
                      (max 1 (quotient (+ units 3) 4))
                      (let ((cp (char->integer (string-ref s i))))
                        (loop (+ i 1) (+ units (if (> cp 127) 3 1))))))))))

    (define (datum-char-estimate obj)
      (let ((out (open-output-string)))
        (write obj out)
        (estimate-text-tokens (get-output-string out))))

    (define (estimate-message-tokens msg)
      (let ((content (message-content msg))
            (tcs (message-tool-calls msg)))
        (+ 4
           (cond
             ((string? content) (estimate-text-tokens content))
             (content (datum-char-estimate content))
             (else 0))
           (if tcs (datum-char-estimate tcs) 0))))

    (define (estimate-messages-tokens msgs)
      (let loop ((xs msgs) (acc 0))
        (if (null? xs)
            acc
            (loop (cdr xs) (+ acc (estimate-message-tokens (car xs)))))))

    ;; Estimates total prompt tokens across the complete assembled request
    ;; (system prompt, history, runtime context, and tool schemas).
    (define estimate-request-tokens
      (case-lambda
        ((msgs) (estimate-request-tokens msgs '()))
        ((msgs schemas)
         (+ (estimate-messages-tokens msgs)
            (if (pair? schemas) (datum-char-estimate schemas) 0)))))

    ;; Estimates completion tokens from both assistant text and generated
    ;; tool-call names + raw argument payloads when provider usage is absent.
    (define (estimate-response-completion-tokens resp)
      (if (not (openai-response? resp))
          0
          (let* ((content (openai-response-content resp))
                 (text-toks (if (string? content) (estimate-text-tokens content) 0))
                 (tcs (openai-response-tool-calls resp))
                 (tc-toks
                   (let loop ((xs (or tcs '())) (acc 0))
                     (if (null? xs)
                         acc
                         (let* ((tc (car xs))
                                (name (openai-tool-call-name tc))
                                (raw-args (openai-tool-call-arguments-raw tc)))
                           (loop (cdr xs)
                                 (+ acc 8
                                    (estimate-text-tokens name)
                                    (if (string? raw-args)
                                        (estimate-text-tokens raw-args)
                                        (datum-char-estimate (openai-tool-call-arguments tc))))))))))
            (let ((total (+ text-toks tc-toks)))
              (if (> total 0) total 1)))))

    ;; ---- Accessors & Recording ----

    (define (budget-prompt-tokens b)
      (with-budget-lock b (lambda () (budget-prompt-tokens-raw b))))

    (define (budget-completion-tokens b)
      (with-budget-lock b (lambda () (budget-completion-tokens-raw b))))

    (define (budget-total-tokens b)
      (with-budget-lock b
        (lambda () (+ (budget-prompt-tokens-raw b)
                      (budget-completion-tokens-raw b)))))

    (define (budget-last-prompt-tokens b)
      (with-budget-lock b (lambda () (budget-last-prompt-tokens-raw b))))

    (define (budget-turns b)
      (with-budget-lock b (lambda () (budget-turns-raw b))))

    (define (budget-estimated-cost b)
      (with-budget-lock b
        (lambda ()
          (+ (* (/ (budget-prompt-tokens-raw b) 1000.0) (budget-in-cost-1k b))
             (* (/ (budget-completion-tokens-raw b) 1000.0) (budget-out-cost-1k b))))))

    (define (budget-summary b)
      (with-budget-lock b
        (lambda ()
          (let* ((pt (budget-prompt-tokens-raw b))
                 (ct (budget-completion-tokens-raw b))
                 (tot (+ pt ct))
                 (max-t (budget-max-total-tokens b))
                 (cost (+ (* (/ pt 1000.0) (budget-in-cost-1k b))
                          (* (/ ct 1000.0) (budget-out-cost-1k b)))))
            (list (cons 'prompt-tokens pt)
                  (cons 'completion-tokens ct)
                  (cons 'total-tokens tot)
                  (cons 'last-prompt-tokens (budget-last-prompt-tokens-raw b))
                  (cons 'turns (budget-turns-raw b))
                  (cons 'max-total-tokens max-t)
                  (cons 'remaining-tokens (and max-t (max 0 (- max-t tot))))
                  (cons 'estimated-cost cost))))))

    (define (usage-int usage key)
      (and (pair? usage)
           (let ((p (assq key usage)))
             (and p (integer? (cdr p)) (exact (cdr p))))))

    (define (budget-record-usage! b usage fallback-prompt fallback-completion)
      (let* ((pt (or (usage-int usage 'prompt_tokens) fallback-prompt 0))
             (ct (or (usage-int usage 'completion_tokens) fallback-completion 0)))
        (with-budget-lock b
          (lambda ()
            (budget-prompt-tokens-set! b (+ (budget-prompt-tokens-raw b) pt))
            (budget-completion-tokens-set! b (+ (budget-completion-tokens-raw b) ct))
            (budget-last-prompt-tokens-set! b pt)
            (budget-turns-set! b (+ (budget-turns-raw b) 1))))))

    (define (budget-check! b next-prompt-estimate)
      (let* ((sum (budget-summary b))
             (tot (cdr (assq 'total-tokens sum)))
             (turns (cdr (assq 'turns sum)))
             (max-tot (budget-max-total-tokens b))
             (max-pmt (budget-max-prompt-tokens b))
             (max-st (budget-max-steps b)))
        (when (and max-tot (>= tot max-tot))
          (raise (make-budget-exceeded-error "max-total-tokens exceeded" sum)))
        (when (and max-st (>= turns max-st))
          (raise (make-budget-exceeded-error "max-steps exceeded" sum)))
        (when (and max-pmt next-prompt-estimate (> next-prompt-estimate max-pmt))
          (raise (make-budget-exceeded-error "max-prompt-tokens exceeded" sum)))
        #t))

    ;; ---- Composable Extension ----

    ;; Hooks every outgoing LLM request (both main ReAct turns and auxiliary
    ;; calls such as LLM-mode compaction) using the complete assembled request.
    (define (with-budget-guard budget)
      (unless (agent-budget? budget)
        (error "with-budget-guard: expected an agent-budget" budget))
      (make-agent-extension
        "budget-guard"
        (lambda (ag) ; on-attach
          (agent-add-llm-hook! ag
            (lambda (_ag msgs schemas) ; before-llm
              (budget-check! budget (estimate-request-tokens msgs schemas)))
            (lambda (_ag msgs schemas resp) ; after-llm
              (let* ((usage (and resp (openai-response-usage resp)))
                     (est-in (estimate-request-tokens msgs schemas))
                     (est-out (estimate-response-completion-tokens resp)))
                (budget-record-usage! budget usage est-in est-out)))))
        #f #f #f #f #f))))
