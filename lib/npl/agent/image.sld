;; (npl agent image) — Portable S-expression session image dump and restore.
;;
;; Serializes the complete logical state of an agent session (config without
;; secrets, transcript, NPL-object memory, persistent Code-Mode bindings,
;; step count, checkpoints, and tool manifest) into a portable S-expression
;; image so sessions can be persisted and migrated across machines.
(define-library (npl agent image)
  (export IMAGE-FORMAT-VERSION
          make-agent-image-datum
          agent-image-datum?
          agent-image-version
          agent-image-ref
          agent-image->string
          string->agent-image
          agent-image-dump-file
          agent-image-load-file)
  (import (scheme base)
          (scheme read)
          (scheme time)
          (scheme write)
          (npl fs))
  (begin
    (define IMAGE-FORMAT-VERSION 1)

    (define (make-agent-image-datum agent-id config-alist system-prompt
                                    messages memory-alist code-bindings
                                    step-count max-steps checkpoints tool-names)
      (list 'npl-agent-image
            (list 'version IMAGE-FORMAT-VERSION)
            (list 'created-at (current-second))
            (list 'agent-id agent-id)
            (list 'config config-alist)
            (list 'system-prompt system-prompt)
            (list 'messages messages)
            (list 'memory memory-alist)
            (list 'code-bindings code-bindings)
            (list 'step-count step-count)
            (list 'max-steps max-steps)
            (list 'checkpoints checkpoints)
            (list 'tool-names tool-names)))

    (define (agent-image-datum? obj)
      (and (pair? obj)
           (eq? (car obj) 'npl-agent-image)
           (list? (cdr obj))))

    (define (agent-image-ref img key default)
      (unless (agent-image-datum? img)
        (error "agent-image-ref: expected an npl-agent-image datum" img))
      (let ((p (assq key (cdr img))))
        (if (and p (pair? (cdr p)))
            (cadr p)
            default)))

    (define (agent-image-version img)
      (agent-image-ref img 'version #f))

    (define (validate-image! img)
      (unless (agent-image-datum? img)
        (error "agent-image: invalid image header" img))
      (let ((ver (agent-image-version img)))
        (unless (and (exact-integer? ver) (= ver IMAGE-FORMAT-VERSION))
          (error "agent-image: unsupported image version" ver)))
      img)

    (define (agent-image->string img)
      (validate-image! img)
      (let ((out (open-output-string)))
        (write-string ";; NPL Agent Session Image v1\n" out)
        (write img out)
        (newline out)
        (get-output-string out)))

    (define (string->agent-image str)
      (unless (string? str)
        (error "string->agent-image: expected string" str))
      (let* ((in (open-input-string str))
             (datum (read in)))
        (when (eof-object? datum)
          (error "string->agent-image: empty image"))
        (validate-image! datum)))

    (define (agent-image-dump-file img path)
      (unless (and (string? path) (> (string-length path) 0))
        (error "agent-image-dump-file: path must be a non-empty string" path))
      (write-file-string path (agent-image->string img))
      path)

    (define (agent-image-load-file path)
      (unless (and (string? path) (> (string-length path) 0))
        (error "agent-image-load-file: path must be a non-empty string" path))
      (string->agent-image (read-file-string path)))))
