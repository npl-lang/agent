;; (npl agent tools) — Tool registry, capability-isolated NPL Code Mode,
;; NPL-object memory tools, and workspace-scoped filesystem tools.
(define-library (npl agent tools)
  (export make-tool tool?
          tool-name tool-description tool-parameters-schema
          tool-handler tool-requires-approval?
          tool->openai-schema
          make-tool-registry tool-registry?
          tool-registry-register! tool-registry-ref
          tool-registry-names tool-registry-all
          tool-registry->openai-schemas
          make-tool-context tool-context?
          tool-context-memory tool-context-code-bindings
          tool-context-code-bindings-set! tool-context-scheduler
          tool-context-spawn-subagent
          tool-context-agent-id tool-context-bus tool-context-cancelled?
          npl-code-eval
          code-bindings->context-string
          make-npl-eval-tool
          make-memory-tools
          make-fs-tools
          make-standard-tool-registry)
  (import (scheme base)
          (scheme case-lambda)
          (scheme cxr)
          (scheme eval)
          (scheme read)
          (scheme time)
          (scheme write)
          (only (npl thread) make-mutex mutex-lock! mutex-unlock!)
          (npl json)
          (npl fs)
          (npl agent memory))
  (begin
    (define-record-type <agent-tool>
      (%make-tool name description schema handler requires-approval?)
      tool?
      (name tool-name)
      (description tool-description)
      (schema tool-parameters-schema)
      (handler tool-handler)
      (requires-approval? tool-requires-approval?))

    (define-record-type <tool-registry>
      (%make-tool-registry entries)
      tool-registry?
      (entries registry-entries registry-entries-set!))

    (define-record-type <tool-context>
      (%make-tool-context memory code-bindings-box scheduler spawn-subagent
                          agent-id bus cancelled-fn)
      tool-context?
      (memory tool-context-memory)
      (code-bindings-box tool-context-code-bindings-box)
      (scheduler tool-context-scheduler)
      (spawn-subagent tool-context-spawn-subagent)
      (agent-id tool-context-agent-id)
      (bus tool-context-bus)
      (cancelled-fn tool-context-cancelled-fn))

    (define make-tool-context
      (case-lambda
        ((memory code-bindings-box scheduler spawn-subagent)
         (%make-tool-context memory code-bindings-box scheduler spawn-subagent
                             #f #f (lambda () #f)))
        ((memory code-bindings-box scheduler spawn-subagent agent-id bus cancelled-fn)
         (%make-tool-context memory code-bindings-box scheduler spawn-subagent
                             agent-id bus cancelled-fn))))

    (define (tool-context-cancelled? ctx)
      (let ((fn (tool-context-cancelled-fn ctx)))
        (and (procedure? fn) (fn))))

    (define (tool-context-code-bindings ctx)
      (vector-ref (tool-context-code-bindings-box ctx) 0))

    (define (tool-context-code-bindings-set! ctx bindings)
      (vector-set! (tool-context-code-bindings-box ctx) 0 bindings))

    (define make-tool
      (case-lambda
        ((name description schema handler)
         (make-tool name description schema handler #f))
        ((name description schema handler requires-approval?)
         (unless (and (string? name) (> (string-length name) 0))
           (error "make-tool: name must be a non-empty string" name))
         (unless (string? description)
           (error "make-tool: description must be a string" description))
         (unless (procedure? handler)
           (error "make-tool: handler must be a procedure" handler))
         (%make-tool name description schema handler (if requires-approval? #t #f)))))

    (define (tool->openai-schema t)
      (list (cons 'type "function")
            (cons 'function
                  (list (cons 'name (tool-name t))
                        (cons 'description (tool-description t))
                        (cons 'parameters (tool-parameters-schema t))))))

    (define (make-tool-registry)
      (%make-tool-registry '()))

    (define (registry-replace xs name t)
      (let loop ((rest xs) (acc '()) (found #f))
        (cond
          ((null? rest)
           (reverse (if found acc (cons (cons name t) acc))))
          ((string=? (caar rest) name)
           (loop (cdr rest) (cons (cons name t) acc) #t))
          (else
           (loop (cdr rest) (cons (car rest) acc) found)))))

    (define (tool-registry-register! reg t)
      (unless (tool-registry? reg)
        (error "tool-registry-register!: expected a tool-registry" reg))
      (unless (tool? t)
        (error "tool-registry-register!: expected a tool" t))
      (registry-entries-set! reg
        (registry-replace (registry-entries reg) (tool-name t) t))
      reg)

    (define (tool-registry-ref reg name)
      (let ((p (assoc name (registry-entries reg))))
        (and p (cdr p))))

    (define (tool-registry-names reg)
      (map car (registry-entries reg)))

    (define (tool-registry-all reg)
      (map cdr (registry-entries reg)))

    (define (tool-registry->openai-schemas reg)
      (map tool->openai-schema (tool-registry-all reg)))

    ;; ---- Helpers ----

    (define (arg-ref args key default)
      (if (pair? args)
          (let ((p (assq key args)))
            (if p (cdr p) default))
          default))

    (define (datum->string obj)
      (let ((out (open-output-string)))
        (write obj out)
        (get-output-string out)))

    (define (read-all-forms code-str)
      (let ((in (open-input-string code-str)))
        (let loop ((acc '()))
          (let ((form (read in)))
            (if (eof-object? form)
                (reverse acc)
                (loop (cons form acc)))))))

    ;; ---- Capability-Isolated NPL Code Mode Evaluator ----
    ;;
    ;; Uses a frozen R7RS environment exposing pure computation and data
    ;; libraries (never fs/process/net/http), plus pure-NPL seeded PRNG helpers.
    ;; Session definitions are stored as plain NPL data in `code-bindings` so
    ;; they survive image dump & migration.

    (define *sandbox-env-cache* #f)

    (define (get-sandbox-env)
      (unless *sandbox-env-cache*
        (set! *sandbox-env-cache*
          (environment '(scheme base)
                       '(scheme char)
                       '(scheme cxr)
                       '(scheme inexact)
                       '(scheme write)
                       '(scheme case-lambda)
                       '(scheme lazy)
                       '(scheme time)
                       '(npl json)
                       '(npl list)
                       '(npl vector)
                       '(npl string)
                       '(npl sort)
                       '(npl hashtable)
                       '(npl hash))))
      *sandbox-env-cache*)

    ;; Pure-NPL LCG PRNG (31-bit modulus 2^31, upper 23 bits extracted)
    ;; Synchronized with a mutex so concurrent virtual threads never race.
    (define *prng-lock* (make-mutex "npl-prng"))
    (define *prng-state*
      (vector (let ((s (modulo (abs (exact (current-jiffy))) 2147483648)))
                (if (= s 0) 123456789 s))))

    (define (with-prng-lock thunk)
      (dynamic-wind
        (lambda () (mutex-lock! *prng-lock*))
        thunk
        (lambda () (mutex-unlock! *prng-lock*))))

    (define (prng-next-bits!)
      (with-prng-lock
        (lambda ()
          (let* ((s (vector-ref *prng-state* 0))
                 (next (modulo (+ (* s 1103515245) 12345) 2147483648)))
            (vector-set! *prng-state* 0 next)
            (quotient next 256)))))

    (define (npl-random-seed! seed)
      (unless (number? seed)
        (error "random-seed!: expected a number" seed))
      (let ((s (modulo (abs (exact (truncate seed))) 2147483648)))
        (with-prng-lock
          (lambda ()
            (vector-set! *prng-state* 0 (if (= s 0) 1 s))
            s))))

    (define (npl-random-real)
      (/ (inexact (prng-next-bits!)) 8388608.0))

    (define (npl-random n)
      (unless (and (exact-integer? n) (> n 0))
        (error "random: expected a positive exact integer" n))
      (modulo (prng-next-bits!) n))

    ;; Isolate sandbox stdout so (display ...) / (write ...) inside npl_eval
    ;; never leaks raw text onto protocol transports such as ACP stdio.
    (define (eval-in-sandbox expr env)
      (let ((sink (open-output-string)))
        (parameterize ((current-output-port sink))
          (let ((fn (eval (list 'lambda '(random random-real random-seed!) expr) env)))
            (fn npl-random npl-random-real npl-random-seed!)))))

    (define (bindings-set bindings sym entry)
      (let loop ((rest bindings) (acc '()) (found #f))
        (cond
          ((null? rest)
           (reverse (if found acc (cons (cons sym entry) acc))))
          ((eq? (caar rest) sym)
           (loop (cdr rest) (cons (cons sym entry) acc) #t))
          (else
           (loop (cdr rest) (cons (car rest) acc) found)))))

    ;; Build a letrec* wrapper binding stored values (quoted) and stored
    ;; function lambdas (reconstructed from source) before evaluating `expr`.
    (define (wrap-with-bindings bindings expr)
      (if (null? bindings)
          expr
          (let ((clauses
                  (map (lambda (b)
                         (let ((sym (car b))
                               (spec (cdr b)))
                           (if (and (pair? spec) (eq? (car spec) 'fn))
                               (list sym (cdr spec))
                               (list sym (list 'quote (cdr spec))))))
                       bindings)))
            (list 'letrec* clauses expr))))

    (define (eval-single-form form bindings env)
      (cond
        ((and (pair? form) (memq (car form) '(import load include)))
         (error "npl_eval: import/load is disallowed and unnecessary; pre-loaded libraries are (scheme base char cxr inexact write case-lambda lazy time), (npl json list vector string sort hashtable hash), plus (random n), (random-real), (random-seed! s)"
                form))
        ((and (pair? form) (eq? (car form) 'define))
         (unless (>= (length form) 3)
           (error "npl_eval: malformed define" form))
         (let ((target (cadr form)))
           (cond
             ((symbol? target)
              (let ((val (eval-in-sandbox (wrap-with-bindings bindings (caddr form)) env)))
                (values val (bindings-set bindings target (cons 'val val)))))
             ((and (pair? target) (symbol? (car target)))
              (let* ((fn-name (car target))
                     (params (cdr target))
                     (body (cddr form))
                     (lam (cons 'lambda (cons params body))))
                (let ((next-b (bindings-set bindings fn-name (cons 'fn lam))))
                  ;; Validate recursive lambda compiles in sandbox env
                  (eval-in-sandbox (wrap-with-bindings next-b fn-name) env)
                  (values fn-name next-b))))
             (else
              (error "npl_eval: unsupported define target" target)))))
        (else
         (let ((val (eval-in-sandbox (wrap-with-bindings bindings form) env)))
           (values val bindings)))))

    ;; Evaluates one or more NPL expressions sequentially, returning
    ;; (values last-result updated-bindings).
    (define (npl-code-eval code-str bindings)
      (let ((forms (read-all-forms code-str))
            (env (get-sandbox-env)))
        (when (null? forms)
          (error "npl_eval: empty expression"))
        (let loop ((rest forms) (cur-bindings bindings) (last-val #f))
          (if (null? rest)
              (values last-val cur-bindings)
              (call-with-values
                (lambda () (eval-single-form (car rest) cur-bindings env))
                (lambda (val next-bindings)
                  (loop (cdr rest) next-bindings val)))))))

    (define (truncate-preview s max-chars)
      (if (<= (string-length s) max-chars)
          s
          (string-append (substring s 0 max-chars) "...")))

    (define (code-bindings->context-string bindings)
      (if (null? bindings)
          ""
          (let ((out (open-output-string)))
            (write-string "Persistent NPL Code Mode Bindings (already defined in npl_eval — call directly without redefining):\n" out)
            (for-each
              (lambda (b)
                (let ((sym (car b))
                      (spec (cdr b)))
                  (write-string "- " out)
                  (if (and (pair? spec) (eq? (car spec) 'fn)
                           (pair? (cdr spec)) (pair? (cddr spec)))
                      (let ((params (cadr (cdr spec))))
                        (write (cons sym params) out))
                      (begin
                        (write sym out)
                        (write-string " = " out)
                        (write-string
                          (truncate-preview (datum->string (if (pair? spec) (cdr spec) spec)) 80)
                          out)))
                  (newline out)))
              bindings)
            (get-output-string out))))

    (define (make-npl-eval-tool)
      (make-tool
        "npl_eval"
        "Evaluate NPL (R7RS Scheme) S-expressions in a persistent, capability-isolated session. Definitions via (define ...) persist automatically across calls—REUSE already-defined functions instead of redefining them. Pre-loaded libraries (do NOT call import/load): (scheme base char cxr inexact write case-lambda lazy time), (npl json list vector string sort hashtable hash), plus (random n), (random-real), (random-seed! s). When store_as is set, the result is saved to memory automatically (no need to call memory_set)."
        (list (cons 'type "object")
              (cons 'properties
                    (list (cons 'code
                                (list (cons 'type "string")
                                      (cons 'description "NPL S-expression code to evaluate.")))
                          (cons 'store_as
                                (list (cons 'type "string")
                                      (cons 'description "Optional memory key to automatically store the resulting NPL object.")))))
              (cons 'required (vector "code")))
        (lambda (args ctx)
          (let ((code (arg-ref args 'code #f))
                (store-as (arg-ref args 'store_as #f)))
            (unless (and (string? code) (> (string-length code) 0))
              (error "npl_eval: 'code' argument must be a non-empty string"))
            (call-with-values
              (lambda () (npl-code-eval code (tool-context-code-bindings ctx)))
              (lambda (result new-bindings)
                (tool-context-code-bindings-set! ctx new-bindings)
                (if (and (string? store-as) (> (string-length store-as) 0))
                    (begin
                      (memory-put! (tool-context-memory ctx) store-as result '(code-mode))
                      (string-append "(stored in memory key '" store-as ") => "
                                     (datum->string result)))
                    (datum->string result))))))))

    ;; ---- NPL Object Memory Tools ----

    (define (parse-datum-or-string raw)
      (if (string? raw)
          (guard (exn (else raw))
            (let* ((in (open-input-string raw))
                   (v (read in)))
              (if (eof-object? v) raw v)))
          raw))

    (define (make-memory-tools)
      (list
        (make-tool
          "memory_set"
          "Store a structured NPL object (S-expression datum or JSON value) in session object memory."
          (list (cons 'type "object")
                (cons 'properties
                      (list (cons 'key (list (cons 'type "string")))
                            (cons 'datum (list (cons 'type "string")
                                               (cons 'description "NPL datum literal (e.g. \"(1 2 3)\", \"#(a b)\", or string).")))
                            (cons 'tags (list (cons 'type "array")
                                              (cons 'items (list (cons 'type "string")))))))
                (cons 'required (vector "key" "datum")))
          (lambda (args ctx)
            (let* ((k (arg-ref args 'key #f))
                   (d (arg-ref args 'datum #f))
                   (tags-raw (arg-ref args 'tags '#()))
                   (tags (if (vector? tags-raw) (vector->list tags-raw) '()))
                   (obj (parse-datum-or-string d))
                   (entry (memory-put! (tool-context-memory ctx) k obj tags)))
              (json->string
                (list (cons 'stored (symbol->string (memory-entry-key entry)))
                      (cons 'version (memory-entry-version entry))
                      (cons 'datum (datum->string (memory-entry-value entry))))))))

        (make-tool
          "memory_get"
          "Retrieve a stored NPL object from session memory by key."
          (list (cons 'type "object")
                (cons 'properties
                      (list (cons 'key (list (cons 'type "string")))))
                (cons 'required (vector "key")))
          (lambda (args ctx)
            (let* ((k (arg-ref args 'key #f))
                   (entry (memory-ref-entry (tool-context-memory ctx) k)))
              (if entry
                  (json->string
                    (list (cons 'found #t)
                          (cons 'key (symbol->string (memory-entry-key entry)))
                          (cons 'version (memory-entry-version entry))
                          (cons 'datum (datum->string (memory-entry-value entry)))))
                  (json->string (list (cons 'found #f)))))))

        (make-tool
          "memory_list"
          "List keys and summaries of NPL objects currently stored in session memory."
          (list (cons 'type "object")
                (cons 'properties '()))
          (lambda (args ctx)
            (let ((entries (memory-entries (tool-context-memory ctx))))
              (json->string
                (list->vector
                  (map (lambda (e)
                         (list (cons 'key (symbol->string (memory-entry-key e)))
                               (cons 'version (memory-entry-version e))
                               (cons 'tags (list->vector (map symbol->string (memory-entry-tags e))))
                               (cons 'datum (truncate-preview (datum->string (memory-entry-value e)) 180))))
                       entries))))))))

    ;; ---- Workspace-Scoped Filesystem Tools ----

    (define (string-prefix? prefix s)
      (let ((plen (string-length prefix))
            (slen (string-length s)))
        (and (<= plen slen)
             (string=? prefix (substring s 0 plen)))))

    (define (resolve-scoped-path root rel)
      (unless (and (string? rel) (> (string-length rel) 0))
        (error "fs-tool: path must be a non-empty string" rel))
      (when (path-absolute? rel)
        (error "fs-tool: absolute paths are not permitted" rel))
      (let* ((norm-root (path-normalize root))
             (joined (path-normalize (path-join norm-root rel)))
             (root-prefix (if (string=? norm-root "/")
                              "/"
                              (string-append norm-root "/"))))
        (unless (or (string=? joined norm-root)
                    (string-prefix? root-prefix joined))
          (error "fs-tool: path escapes workspace root" rel))
        joined))

    (define (make-fs-tools workspace-root)
      (unless (and (string? workspace-root) (> (string-length workspace-root) 0))
        (error "make-fs-tools: workspace-root must be a non-empty string" workspace-root))
      (list
        (make-tool
          "fs_read"
          "Read a UTF-8 text file relative to the agent workspace root."
          (list (cons 'type "object")
                (cons 'properties
                      (list (cons 'path (list (cons 'type "string")))))
                (cons 'required (vector "path")))
          (lambda (args ctx)
            (let ((full (resolve-scoped-path workspace-root (arg-ref args 'path #f))))
              (read-file-string full))))

        (make-tool
          "fs_write"
          "Write a UTF-8 text file relative to the agent workspace root."
          (list (cons 'type "object")
                (cons 'properties
                      (list (cons 'path (list (cons 'type "string")))
                            (cons 'content (list (cons 'type "string")))))
                (cons 'required (vector "path" "content")))
          (lambda (args ctx)
            (let ((full (resolve-scoped-path workspace-root (arg-ref args 'path #f)))
                  (content (arg-ref args 'content "")))
              (write-file-string full content)
              (json->string (list (cons 'written #t)
                                  (cons 'bytes (string-length content)))))))

        (make-tool
          "fs_list"
          "List entries in a directory relative to the agent workspace root."
          (list (cons 'type "object")
                (cons 'properties
                      (list (cons 'path (list (cons 'type "string"))))))
          (lambda (args ctx)
            (let* ((rel (arg-ref args 'path "."))
                   (full (resolve-scoped-path workspace-root rel))
                   (items (fs-list-directory full)))
              (json->string (list->vector items)))))))

    (define make-standard-tool-registry
      (case-lambda
        (()
         (let ((reg (make-tool-registry)))
           (tool-registry-register! reg (make-npl-eval-tool))
           (for-each (lambda (t) (tool-registry-register! reg t))
                     (make-memory-tools))
           reg))
        ((workspace-root)
         (let ((reg (make-standard-tool-registry)))
           (for-each (lambda (t) (tool-registry-register! reg t))
                     (make-fs-tools workspace-root))
           reg))))))
