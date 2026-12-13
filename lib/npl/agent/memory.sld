;; (npl agent memory) — Thread-safe NPL-object-native memory store for agents.
;;
;; Stores arbitrary NPL objects (numbers, strings, symbols, lists, vectors,
;; bytevectors, alists) with tags, metadata, versions, and timestamps.
(define-library (npl agent memory)
  (export make-agent-memory agent-memory? agent-memory-copy
          memory-entry? memory-entry-key memory-entry-value
          memory-entry-tags memory-entry-meta
          memory-entry-version memory-entry-updated-at
          memory-put! memory-get memory-ref-entry memory-has?
          memory-delete! memory-keys memory-entries memory-size
          memory-query memory-find-by-tag
          memory->alist memory-load-alist!
          memory->context-string)
  (import (scheme base)
          (scheme case-lambda)
          (scheme time)
          (scheme write)
          (only (npl thread) make-mutex mutex-lock! mutex-unlock!))
  (begin
    (define-record-type <memory-entry>
      (%make-memory-entry key value tags meta version updated-at)
      memory-entry?
      (key memory-entry-key)
      (value memory-entry-value)
      (tags memory-entry-tags)
      (meta memory-entry-meta)
      (version memory-entry-version)
      (updated-at memory-entry-updated-at))

    (define-record-type <agent-memory>
      (%make-agent-memory lock entries)
      agent-memory?
      (lock memory-lock)
      (entries memory-entries-box memory-entries-set!))

    (define (normalize-key k)
      (cond
        ((symbol? k) k)
        ((string? k) (string->symbol k))
        (else (error "agent-memory: key must be symbol or string" k))))

    (define (normalize-tags tags)
      (unless (list? tags)
        (error "agent-memory: tags must be a list" tags))
      (map (lambda (t)
             (cond
               ((symbol? t) t)
               ((string? t) (string->symbol t))
               (else (error "agent-memory: tag must be symbol or string" t))))
           tags))

    (define (with-memory-lock mem thunk)
      (let ((mtx (memory-lock mem)))
        (dynamic-wind
          (lambda () (mutex-lock! mtx))
          thunk
          (lambda () (mutex-unlock! mtx)))))

    (define (deep-clone-datum x)
      (cond
        ((pair? x) (cons (deep-clone-datum (car x)) (deep-clone-datum (cdr x))))
        ((vector? x)
         (let* ((n (vector-length x))
                (v (make-vector n)))
           (let loop ((i 0))
             (if (= i n)
                 v
                 (begin
                   (vector-set! v i (deep-clone-datum (vector-ref x i)))
                   (loop (+ i 1)))))))
        ((bytevector? x) (bytevector-copy x))
        ((string? x) (string-copy x))
        (else x)))

    (define (clone-entry e)
      (%make-memory-entry
        (memory-entry-key e)
        (deep-clone-datum (memory-entry-value e))
        (list-copy (memory-entry-tags e))
        (deep-clone-datum (memory-entry-meta e))
        (memory-entry-version e)
        (memory-entry-updated-at e)))

    (define (make-agent-memory)
      (%make-agent-memory (make-mutex "agent-memory") '()))

    (define (agent-memory-copy mem)
      (unless (agent-memory? mem)
        (error "agent-memory-copy: expected an agent-memory" mem))
      (let ((cloned (with-memory-lock mem
                      (lambda ()
                        (map (lambda (p) (cons (car p) (clone-entry (cdr p))))
                             (memory-entries-box mem))))))
        (%make-agent-memory (make-mutex "agent-memory") cloned)))

    (define (alist-replace xs k v)
      (let loop ((rest xs) (acc '()) (found #f))
        (cond
          ((null? rest)
           (reverse (if found acc (cons (cons k v) acc))))
          ((eq? (caar rest) k)
           (loop (cdr rest) (cons (cons k v) acc) #t))
          (else
           (loop (cdr rest) (cons (car rest) acc) found)))))

    (define (alist-remove xs k)
      (let loop ((rest xs) (acc '()))
        (cond
          ((null? rest) (reverse acc))
          ((eq? (caar rest) k) (loop (cdr rest) acc))
          (else (loop (cdr rest) (cons (car rest) acc))))))

    (define memory-put!
      (case-lambda
        ((mem key value) (memory-put! mem key value '() '()))
        ((mem key value tags) (memory-put! mem key value tags '()))
        ((mem key value tags meta)
         (unless (agent-memory? mem)
           (error "memory-put!: expected an agent-memory" mem))
         (let ((k (normalize-key key))
               (ts (normalize-tags tags))
               (now (current-second)))
           (with-memory-lock mem
             (lambda ()
               (let* ((existing (assq k (memory-entries-box mem)))
                      (ver (if existing
                               (+ (memory-entry-version (cdr existing)) 1)
                               1))
                      (entry (%make-memory-entry k value ts meta ver now)))
                 (memory-entries-set! mem
                   (alist-replace (memory-entries-box mem) k entry))
                 entry)))))))

    (define (memory-ref-entry mem key)
      (unless (agent-memory? mem)
        (error "memory-ref-entry: expected an agent-memory" mem))
      (let ((k (normalize-key key)))
        (with-memory-lock mem
          (lambda ()
            (let ((p (assq k (memory-entries-box mem))))
              (and p (cdr p)))))))

    (define memory-get
      (case-lambda
        ((mem key) (memory-get mem key #f))
        ((mem key default)
         (let ((entry (memory-ref-entry mem key)))
           (if entry (memory-entry-value entry) default)))))

    (define (memory-has? mem key)
      (if (memory-ref-entry mem key) #t #f))

    (define (memory-delete! mem key)
      (unless (agent-memory? mem)
        (error "memory-delete!: expected an agent-memory" mem))
      (let ((k (normalize-key key)))
        (with-memory-lock mem
          (lambda ()
            (let* ((xs (memory-entries-box mem))
                   (existed? (if (assq k xs) #t #f)))
              (when existed?
                (memory-entries-set! mem (alist-remove xs k)))
              existed?)))))

    (define (memory-keys mem)
      (unless (agent-memory? mem)
        (error "memory-keys: expected an agent-memory" mem))
      (with-memory-lock mem
        (lambda () (map car (memory-entries-box mem)))))

    (define (memory-entries mem)
      (unless (agent-memory? mem)
        (error "memory-entries: expected an agent-memory" mem))
      (with-memory-lock mem
        (lambda () (map cdr (memory-entries-box mem)))))

    (define (memory-size mem)
      (unless (agent-memory? mem)
        (error "memory-size: expected an agent-memory" mem))
      (with-memory-lock mem
        (lambda () (length (memory-entries-box mem)))))

    (define (memory-query mem pred)
      (unless (agent-memory? mem)
        (error "memory-query: expected an agent-memory" mem))
      (unless (procedure? pred)
        (error "memory-query: expected predicate" pred))
      (let ((all (memory-entries mem)))
        (let loop ((rest all) (acc '()))
          (cond
            ((null? rest) (reverse acc))
            ((pred (car rest)) (loop (cdr rest) (cons (car rest) acc)))
            (else (loop (cdr rest) acc))))))

    (define (memory-find-by-tag mem tag)
      (let ((t (normalize-key tag)))
        (memory-query mem
          (lambda (e) (if (memq t (memory-entry-tags e)) #t #f)))))

    (define (memory->alist mem)
      (unless (agent-memory? mem)
        (error "memory->alist: expected an agent-memory" mem))
      (with-memory-lock mem
        (lambda ()
          (map (lambda (p)
                 (let ((e (cdr p)))
                   (list (cons 'key (memory-entry-key e))
                         (cons 'value (deep-clone-datum (memory-entry-value e)))
                         (cons 'tags (list-copy (memory-entry-tags e)))
                         (cons 'meta (deep-clone-datum (memory-entry-meta e)))
                         (cons 'version (memory-entry-version e))
                         (cons 'updated-at (memory-entry-updated-at e)))))
               (memory-entries-box mem)))))

    (define (memory-load-alist! mem records)
      (unless (agent-memory? mem)
        (error "memory-load-alist!: expected an agent-memory" mem))
      (unless (list? records)
        (error "memory-load-alist!: expected a list of entry alists" records))
      (let ((entries
              (map (lambda (rec)
                     (let ((k (normalize-key (cdr (assq 'key rec))))
                           (v (deep-clone-datum (cdr (assq 'value rec))))
                           (ts (normalize-tags (cdr (assq 'tags rec))))
                           (m (deep-clone-datum (cdr (assq 'meta rec))))
                           (ver (cdr (assq 'version rec)))
                           (ts-at (cdr (assq 'updated-at rec))))
                       (cons k (%make-memory-entry k v ts m ver ts-at))))
                   records)))
        (with-memory-lock mem
          (lambda ()
            (memory-entries-set! mem entries)
            mem))))

    (define (datum->preview obj max-chars)
      (let* ((out (open-output-string))
             (_ (write obj out))
             (s (get-output-string out)))
        (if (and max-chars (> (string-length s) max-chars))
            (string-append (substring s 0 max-chars)
                           "... (truncated, "
                           (number->string (string-length s))
                           " chars; use memory_get for full datum)")
            s)))

    (define memory->context-string
      (case-lambda
        ((mem) (memory->context-string mem 180))
        ((mem max-value-chars)
         (let ((entries (memory-entries mem)))
           (if (null? entries)
               ""
               (let ((out (open-output-string)))
                 (write-string "NPL Object Memory:\n" out)
                 (for-each
                   (lambda (e)
                     (write-string "- " out)
                     (write (memory-entry-key e) out)
                     (let ((tags (memory-entry-tags e)))
                       (unless (null? tags)
                         (write-string " " out)
                         (write tags out)))
                     (write-string " = " out)
                     (write-string (datum->preview (memory-entry-value e) max-value-chars) out)
                     (newline out))
                   entries)
                 (get-output-string out)))))))))
