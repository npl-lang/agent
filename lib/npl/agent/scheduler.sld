;; (npl agent scheduler) — Virtual-thread task scheduler for concurrent agents and tools.
;;
;; Built on (npl thread virtual) and (npl atomic) so concurrency throttling yields
;; virtual threads cooperatively instead of pinning OS carrier threads.
(define-library (npl agent scheduler)
  (export make-agent-scheduler agent-scheduler?
          scheduler-max-concurrency scheduler-stats
          agent-task? task-id task-name task-status
          task-join task-result task-error
          scheduler-spawn scheduler-map scheduler-race
          scheduler-run-tools)
  (import (scheme base)
          (scheme case-lambda)
          (npl atomic)
          (only (npl thread) thread-yield!)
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
             spawned)))))
