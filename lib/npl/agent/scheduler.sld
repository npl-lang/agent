;; (npl agent scheduler) — Virtual-thread task scheduler, bounded channels,
;; and multi-agent message bus (Actor/Mailbox IPC).
;;
;; Built on (npl thread virtual), (npl thread), and (npl atomic) so concurrency
;; throttling and channel waits yield virtual threads cooperatively instead of
;; pinning OS carrier threads.
(define-library (npl agent scheduler)
  (export make-agent-scheduler agent-scheduler?
          scheduler-max-concurrency scheduler-stats
          agent-task? task-id task-name task-status
          task-join task-result task-error
          scheduler-spawn scheduler-map scheduler-race
          scheduler-run-tools
          ;; Bounded virtual-thread channels
          make-channel channel?
          channel-capacity channel-length channel-closed?
          channel-close!
          channel-try-send! channel-send!
          channel-try-recv! channel-recv!
          ;; Multi-agent mailbox bus
          make-agent-envelope agent-envelope?
          envelope-from envelope-to envelope-topic
          envelope-payload envelope-timestamp
          make-agent-bus agent-bus?
          bus-register! bus-unregister! bus-agents
          bus-pending-count
          bus-send! bus-broadcast!
          bus-try-recv! bus-recv!)
  (import (scheme base)
          (scheme case-lambda)
          (scheme time)
          (npl atomic)
          (only (npl thread) make-mutex mutex-lock! mutex-unlock! thread-yield!)
          (npl thread virtual))
  (begin
    (define-record-type <agent-scheduler>
      (%make-agent-scheduler max-concurrency in-flight next-id completed failed)
      agent-scheduler?
      (max-concurrency scheduler-max-concurrency)
      (in-flight scheduler-in-flight-box)
      (next-id scheduler-next-id-box)
      (completed scheduler-completed-box)
      (failed scheduler-failed-box))

    (define-record-type <agent-task>
      (%make-agent-task id name vthread status-box result-box error-box)
      agent-task?
      (id task-id)
      (name task-name)
      (vthread task-vthread)
      (status-box task-status-box)
      (result-box task-result-box)
      (error-box task-error-box))

    (define (with-mutex mtx thunk)
      (dynamic-wind
        (lambda () (mutex-lock! mtx))
        thunk
        (lambda () (mutex-unlock! mtx))))

    (define (atomic-add! box delta)
      (let loop ()
        (let* ((old (atomic-box-ref box (memory-order acquire)))
               (new (+ old delta))
               (cur (atomic-box-compare-and-swap!
                      box old new (memory-order acquire-release))))
          (if (eqv? cur old) new (loop)))))

    (define (acquire-slot! sched)
      (let ((limit (scheduler-max-concurrency sched))
            (box (scheduler-in-flight-box sched)))
        (let loop ()
          (let ((cur (atomic-box-ref box (memory-order acquire))))
            (if (< cur limit)
                (let ((prev (atomic-box-compare-and-swap!
                              box cur (+ cur 1) (memory-order acquire-release))))
                  (unless (eqv? prev cur) (loop)))
                (begin
                  (virtual-thread-sleep! 0.001)
                  (loop)))))))

    (define (release-slot! sched)
      (atomic-add! (scheduler-in-flight-box sched) -1))

    (define make-agent-scheduler
      (case-lambda
        (() (make-agent-scheduler 16))
        ((max-concurrency)
         (unless (and (exact-integer? max-concurrency) (> max-concurrency 0))
           (error "make-agent-scheduler: max-concurrency must be a positive integer"
                  max-concurrency))
         (%make-agent-scheduler max-concurrency
                                (make-atomic-box 0)
                                (make-atomic-box 0)
                                (make-atomic-box 0)
                                (make-atomic-box 0)))))

    (define (scheduler-stats sched)
      (unless (agent-scheduler? sched)
        (error "scheduler-stats: expected an agent-scheduler" sched))
      (list (cons 'max-concurrency (scheduler-max-concurrency sched))
            (cons 'in-flight (atomic-box-ref (scheduler-in-flight-box sched) (memory-order acquire)))
            (cons 'completed (atomic-box-ref (scheduler-completed-box sched) (memory-order acquire)))
            (cons 'failed (atomic-box-ref (scheduler-failed-box sched) (memory-order acquire)))))

    (define (task-status task)
      (atomic-box-ref (task-status-box task) (memory-order acquire)))

    (define (task-result task)
      (atomic-box-ref (task-result-box task) (memory-order acquire)))

    (define (task-error task)
      (atomic-box-ref (task-error-box task) (memory-order acquire)))

    (define (atomic-set! box val)
      (let loop ()
        (let* ((old (atomic-box-ref box (memory-order acquire)))
               (cur (atomic-box-compare-and-swap!
                      box old val (memory-order acquire-release))))
          (unless (eq? cur old) (loop)))))

    (define scheduler-spawn
      (case-lambda
        ((sched thunk) (scheduler-spawn sched "agent-task" thunk))
        ((sched name thunk)
         (unless (agent-scheduler? sched)
           (error "scheduler-spawn: expected an agent-scheduler" sched))
         (unless (procedure? thunk)
           (error "scheduler-spawn: expected a thunk" thunk))
         (let* ((id (atomic-add! (scheduler-next-id-box sched) 1))
                (status-box (make-atomic-box 'pending))
                (result-box (make-atomic-box #f))
                (error-box (make-atomic-box #f))
                (vt (make-virtual-thread
                      (lambda ()
                        (acquire-slot! sched)
                        (dynamic-wind
                          (lambda () (atomic-set! status-box 'running))
                          (lambda ()
                            (guard (exn
                                     (else
                                       (atomic-set! error-box exn)
                                       (atomic-set! status-box 'failed)
                                       (atomic-add! (scheduler-failed-box sched) 1)
                                       #f))
                              (let ((val (thunk)))
                                (atomic-set! result-box val)
                                (atomic-set! status-box 'completed)
                                (atomic-add! (scheduler-completed-box sched) 1)
                                val)))
                          (lambda () (release-slot! sched))))
                      name)))
           (virtual-thread-start! vt)
           (%make-agent-task id name vt status-box result-box error-box)))))

    (define (task-join task)
      (unless (agent-task? task)
        (error "task-join: expected an agent-task" task))
      (virtual-thread-join! (task-vthread task))
      (if (eq? (task-status task) 'failed)
          (raise (task-error task))
          (task-result task)))

    (define (scheduler-map sched proc items)
      (unless (agent-scheduler? sched)
        (error "scheduler-map: expected an agent-scheduler" sched))
      (unless (procedure? proc)
        (error "scheduler-map: expected a procedure" proc))
      (let ((tasks (map (lambda (item)
                          (scheduler-spawn sched "map-worker"
                                           (lambda () (proc item))))
                        items)))
        (map task-join tasks)))

    ;; Runs all thunks concurrently on virtual threads and returns the first
    ;; successful result. Raises an error if all thunks fail.
    (define (scheduler-race sched thunks)
      (unless (agent-scheduler? sched)
        (error "scheduler-race: expected an agent-scheduler" sched))
      (when (null? thunks)
        (error "scheduler-race: requires at least one thunk"))
      (let* ((total (length thunks))
             (winner-box (make-atomic-box #f))
             (done-count (make-atomic-box 0))
             (first-err (make-atomic-box #f))
             (tasks
               (map (lambda (th)
                      (scheduler-spawn sched "race-worker"
                        (lambda ()
                          (guard (exn
                                   (else
                                     (atomic-box-compare-and-swap!
                                       first-err #f exn (memory-order acquire-release))
                                     (atomic-add! done-count 1)
                                     #f))
                            (let ((res (th)))
                              (atomic-box-compare-and-swap!
                                winner-box #f (cons 'ok res) (memory-order acquire-release))
                              (atomic-add! done-count 1)
                              res)))))
                    thunks)))
        (let wait ()
          (let ((w (atomic-box-ref winner-box (memory-order acquire))))
            (cond
              (w (cdr w))
              ((>= (atomic-box-ref done-count (memory-order acquire)) total)
               (let ((err (atomic-box-ref first-err (memory-order acquire))))
                 (if err
                     (raise err)
                     (error "scheduler-race: all tasks failed"))))
              (else
               (virtual-thread-sleep! 0.001)
               (wait)))))))

    ;; Execute a list of (call-id . thunk) pairs concurrently and return
    ;; ((call-id . (ok . val)) | (call-id . (err . exn)) ...) in input order.
    (define (scheduler-run-tools sched call-thunks)
      (let ((spawned
              (map (lambda (pair)
                     (cons (car pair)
                           (scheduler-spawn sched "tool-worker" (cdr pair))))
                   call-thunks)))
        (map (lambda (entry)
               (let ((cid (car entry))
                     (t (cdr entry)))
                 (virtual-thread-join! (task-vthread t))
                 (if (eq? (task-status t) 'failed)
                     (cons cid (cons 'err (task-error t)))
                     (cons cid (cons 'ok (task-result t))))))
             spawned)))

    ;; ---- Bounded Virtual-Thread Channels ----
    ;;
    ;; Two-list FIFO queue protected by a short-lived mutex; blocking waits
    ;; release the mutex and yield cooperatively via `virtual-thread-sleep!`
    ;; so carrier OS threads are never pinned.

    (define-record-type <channel>
      (%make-channel lock capacity front back count closed?)
      channel?
      (lock channel-lock)
      (capacity channel-capacity)
      (front channel-front channel-front-set!)
      (back channel-back channel-back-set!)
      (count channel-count channel-count-set!)
      (closed? channel-closed-raw channel-closed-set!))

    (define make-channel
      (case-lambda
        (() (make-channel 64))
        ((capacity)
         (unless (and (exact-integer? capacity) (> capacity 0))
           (error "make-channel: capacity must be a positive integer" capacity))
         (%make-channel (make-mutex "agent-channel") capacity '() '() 0 #f))))

    (define (channel-length ch)
      (unless (channel? ch)
        (error "channel-length: expected a channel" ch))
      (with-mutex (channel-lock ch)
        (lambda () (channel-count ch))))

    (define (channel-closed? ch)
      (unless (channel? ch)
        (error "channel-closed?: expected a channel" ch))
      (with-mutex (channel-lock ch)
        (lambda () (channel-closed-raw ch))))

    (define (channel-close! ch)
      (unless (channel? ch)
        (error "channel-close!: expected a channel" ch))
      (with-mutex (channel-lock ch)
        (lambda ()
          (channel-closed-set! ch #t)
          #t)))

    (define (channel-try-send! ch val)
      (unless (channel? ch)
        (error "channel-try-send!: expected a channel" ch))
      (with-mutex (channel-lock ch)
        (lambda ()
          (when (channel-closed-raw ch)
            (error "channel-send!: cannot send on a closed channel"))
          (if (< (channel-count ch) (channel-capacity ch))
              (begin
                (channel-back-set! ch (cons val (channel-back ch)))
                (channel-count-set! ch (+ (channel-count ch) 1))
                #t)
              #f))))

    (define channel-send!
      (case-lambda
        ((ch val) (channel-send! ch val #f))
        ((ch val timeout-sec)
         (unless (channel? ch)
           (error "channel-send!: expected a channel" ch))
         (let ((deadline (and (number? timeout-sec)
                              (+ (current-second) timeout-sec))))
           (let loop ()
             (if (channel-try-send! ch val)
                 #t
                 (if (and deadline (>= (current-second) deadline))
                     #f
                     (begin
                       (virtual-thread-sleep! 0.001)
                       (loop)))))))))

    ;; Returns (values val #t) if an item was dequeued, or (values #f #f) if empty.
    (define (channel-try-recv! ch)
      (unless (channel? ch)
        (error "channel-try-recv!: expected a channel" ch))
      (with-mutex (channel-lock ch)
        (lambda ()
          (if (= (channel-count ch) 0)
              (values #f #f)
              (let ((f (channel-front ch)))
                (if (pair? f)
                    (begin
                      (channel-front-set! ch (cdr f))
                      (channel-count-set! ch (- (channel-count ch) 1))
                      (values (car f) #t))
                    (let ((rev (reverse (channel-back ch))))
                      (channel-back-set! ch '())
                      (channel-front-set! ch (cdr rev))
                      (channel-count-set! ch (- (channel-count ch) 1))
                      (values (car rev) #t))))))))

    ;; Returns (values val #t) on message, or (values #f #f) when closed & empty
    ;; or when `timeout-sec` expires.
    (define channel-recv!
      (case-lambda
        ((ch) (channel-recv! ch #f))
        ((ch timeout-sec)
         (unless (channel? ch)
           (error "channel-recv!: expected a channel" ch))
         (let ((deadline (and (number? timeout-sec)
                              (+ (current-second) timeout-sec))))
           (let loop ()
             (call-with-values
               (lambda () (channel-try-recv! ch))
               (lambda (val ok?)
                 (cond
                   (ok? (values val #t))
                   ((channel-closed? ch) (values #f #f))
                   ((and deadline (>= (current-second) deadline))
                    (values #f #f))
                   (else
                    (virtual-thread-sleep! 0.001)
                    (loop))))))))))

    ;; ---- Multi-Agent Mailbox Bus ----

    (define-record-type <agent-envelope>
      (%make-agent-envelope from to topic payload timestamp)
      agent-envelope?
      (from envelope-from)
      (to envelope-to)
      (topic envelope-topic)
      (payload envelope-payload)
      (timestamp envelope-timestamp))

    (define make-agent-envelope
      (case-lambda
        ((from to payload) (make-agent-envelope from to #f payload))
        ((from to topic payload)
         (%make-agent-envelope from to topic payload (current-second)))))

    (define-record-type <agent-bus>
      (%make-agent-bus lock mailbox-capacity mailboxes)
      agent-bus?
      (lock bus-lock)
      (mailbox-capacity bus-mailbox-capacity)
      (mailboxes bus-mailboxes bus-mailboxes-set!))

    (define make-agent-bus
      (case-lambda
        (() (make-agent-bus 64))
        ((mailbox-capacity)
         (unless (and (exact-integer? mailbox-capacity) (> mailbox-capacity 0))
           (error "make-agent-bus: mailbox-capacity must be a positive integer"
                  mailbox-capacity))
         (%make-agent-bus (make-mutex "agent-bus") mailbox-capacity '()))))

    (define (bus-lookup-channel bus agent-id)
      (with-mutex (bus-lock bus)
        (lambda ()
          (let ((p (assoc agent-id (bus-mailboxes bus))))
            (and p (cdr p))))))

    (define (bus-register! bus agent-id)
      (unless (agent-bus? bus)
        (error "bus-register!: expected an agent-bus" bus))
      (unless (and (string? agent-id) (> (string-length agent-id) 0))
        (error "bus-register!: agent-id must be a non-empty string" agent-id))
      (with-mutex (bus-lock bus)
        (lambda ()
          (let ((existing (assoc agent-id (bus-mailboxes bus))))
            (if existing
                (cdr existing)
                (let ((ch (make-channel (bus-mailbox-capacity bus))))
                  (bus-mailboxes-set! bus (cons (cons agent-id ch) (bus-mailboxes bus)))
                  ch))))))

    (define (bus-unregister! bus agent-id)
      (unless (agent-bus? bus)
        (error "bus-unregister!: expected an agent-bus" bus))
      (let ((removed
              (with-mutex (bus-lock bus)
                (lambda ()
                  (let loop ((xs (bus-mailboxes bus)) (acc '()) (found #f))
                    (cond
                      ((null? xs)
                       (bus-mailboxes-set! bus (reverse acc))
                       found)
                      ((string=? (caar xs) agent-id)
                       (loop (cdr xs) acc (cdar xs)))
                      (else
                       (loop (cdr xs) (cons (car xs) acc) found))))))))
        (when removed
          (channel-close! removed))
        (if removed #t #f)))

    (define (bus-agents bus)
      (unless (agent-bus? bus)
        (error "bus-agents: expected an agent-bus" bus))
      (with-mutex (bus-lock bus)
        (lambda ()
          (map car (reverse (bus-mailboxes bus))))))

    (define (bus-pending-count bus agent-id)
      (unless (agent-bus? bus)
        (error "bus-pending-count: expected an agent-bus" bus))
      (let ((ch (bus-lookup-channel bus agent-id)))
        (if ch (channel-length ch) 0)))

    (define bus-send!
      (case-lambda
        ((bus from-id to-id payload)
         (bus-send! bus from-id to-id payload #f #f))
        ((bus from-id to-id payload topic)
         (bus-send! bus from-id to-id payload topic #f))
        ((bus from-id to-id payload topic timeout-sec)
         (unless (agent-bus? bus)
           (error "bus-send!: expected an agent-bus" bus))
         (let ((ch (bus-lookup-channel bus to-id)))
           (unless ch
             (error "bus-send!: unknown recipient agent-id" to-id))
           (let ((env (make-agent-envelope from-id to-id topic payload)))
             (channel-send! ch env timeout-sec))))))

    ;; Delivers an envelope to every registered agent other than `from-id`.
    ;; Returns the number of recipients that accepted the message.
    (define bus-broadcast!
      (case-lambda
        ((bus from-id payload)
         (bus-broadcast! bus from-id payload #f))
        ((bus from-id payload topic)
         (unless (agent-bus? bus)
           (error "bus-broadcast!: expected an agent-bus" bus))
         (let ((targets
                 (with-mutex (bus-lock bus)
                   (lambda ()
                     (let loop ((xs (bus-mailboxes bus)) (acc '()))
                       (cond
                         ((null? xs) (reverse acc))
                         ((string=? (caar xs) from-id) (loop (cdr xs) acc))
                         (else (loop (cdr xs) (cons (car xs) acc)))))))))
           (let loop ((xs targets) (sent 0))
             (if (null? xs)
                 sent
                 (let* ((to-id (caar xs))
                        (ch (cdar xs))
                        (env (make-agent-envelope from-id to-id topic payload))
                        (ok? (guard (exn (else #f))
                               (channel-try-send! ch env))))
                   (loop (cdr xs) (if ok? (+ sent 1) sent)))))))))

    ;; Non-blocking receive: returns <agent-envelope> or #f.
    (define (bus-try-recv! bus agent-id)
      (unless (agent-bus? bus)
        (error "bus-try-recv!: expected an agent-bus" bus))
      (let ((ch (bus-lookup-channel bus agent-id)))
        (if (not ch)
            #f
            (call-with-values
              (lambda () (channel-try-recv! ch))
              (lambda (val ok?) (if ok? val #f))))))

    ;; Blocking receive with optional timeout: returns <agent-envelope> or #f.
    (define bus-recv!
      (case-lambda
        ((bus agent-id) (bus-recv! bus agent-id #f))
        ((bus agent-id timeout-sec)
         (unless (agent-bus? bus)
           (error "bus-recv!: expected an agent-bus" bus))
         (let ((ch (bus-lookup-channel bus agent-id)))
           (if (not ch)
               #f
               (call-with-values
                 (lambda () (channel-recv! ch timeout-sec))
                 (lambda (val ok?) (if ok? val #f))))))))))
