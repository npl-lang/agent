;; Core unit tests for (npl agent): memory, NPL Code Mode, workspace FS tools,
;; virtual-thread scheduler, deterministic compaction, workspace skills, and
;; structured-content dynamic context fallback.
(import (scheme base)
        (scheme cxr)
        (scheme write)
        (npl atomic)
        (npl fs)
        (npl test)
        (npl thread virtual)
        (npl agent))

(test-begin "npl-agent-core")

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
  (list '(4 9 16) 61 '(1 2 3 5 9) '(0 2 4 6) #t #t #t #t 123 "" 8)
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
                             ;; Concurrent PRNG calls under mutex
                             (prng-batch
                               (scheduler-map (make-agent-scheduler 4)
                                 (lambda (_i)
                                   (call-with-values
                                     (lambda () (npl-code-eval "(random 1000)" '()))
                                     (lambda (v _b) (and (exact-integer? v) (>= v 0) (< v 1000)))))
                                 '(0 1 2 3 4 5 6 7)))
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
                              leaked-stdout
                              (length (let loop ((xs prng-batch) (acc '()))
                                        (cond ((null? xs) acc)
                                              ((car xs) (loop (cdr xs) (cons #t acc)))
                                              (else (loop (cdr xs) acc))))))))))))))))))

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


;; ---- 8. Bounded Virtual-Thread Channels & Multi-Agent Mailbox Bus ----

(test-equal "bounded-channel-and-mailbox-bus"
  (list #t #t #f '(a b c) #f #t "a1" "a2" "sync" "hello-peer" 2 "broadcast-note" '("a1" "a2"))
  (let* ((sched (make-agent-scheduler 4))
         (ch (make-channel 2))
         (s1 (channel-try-send! ch 'a))
         (s2 (channel-try-send! ch 'b))
         (s3-full (channel-try-send! ch 'c))
         ;; Blocking send on a virtual thread completes once consumer drains a slot
         (prod (scheduler-spawn sched "chan-prod" (lambda () (channel-send! ch 'c 2.0))))
         (v1 (call-with-values (lambda () (channel-recv! ch 2.0)) (lambda (v _ok) v)))
         (v2 (call-with-values (lambda () (channel-recv! ch 2.0)) (lambda (v _ok) v)))
         (v3 (call-with-values (lambda () (channel-recv! ch 2.0)) (lambda (v _ok) v)))
         (_ (task-join prod))
         (_ (channel-close! ch))
         (closed-recv-ok?
           (call-with-values (lambda () (channel-recv! ch 1.0)) (lambda (_v ok?) ok?)))
         (send-closed-errored?
           (guard (exn ((error-object? exn) #t))
             (channel-try-send! ch 'd)
             #f))
         ;; Multi-agent mailbox bus
         (bus (make-agent-bus 8))
         (_ (bus-register! bus "a1"))
         (_ (bus-register! bus "a2"))
         (_ (bus-register! bus "a3"))
         (_ (bus-send! bus "a1" "a2" "hello-peer" "sync"))
         (env1 (bus-recv! bus "a2" 1.0))
         (bcast-n (bus-broadcast! bus "a1" "broadcast-note" "news"))
         (env2 (bus-try-recv! bus "a3"))
         (_ (bus-unregister! bus "a3")))
    (list s1 s2 s3-full (list v1 v2 v3)
          closed-recv-ok? send-closed-errored?
          (envelope-from env1) (envelope-to env1)
          (envelope-topic env1) (envelope-payload env1)
          bcast-n (envelope-payload env2)
          (bus-agents bus))))

(test-end "npl-agent-core")
(finish-tests "npl-agent-core")
