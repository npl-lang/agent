;; (npl agent skills) — AGENTS.md & .agents/skills progressive-disclosure loader.
;;
;; Discovers workspace instructions (`AGENTS.md`) and skill packages under
;; `.agents/skills/<name>/SKILL.md` (or `skills/<name>/SKILL.md`). Injects only
;; compact, static metadata into the system prompt (prefix-cache safe) and
;; exposes `load_skill` so the agent loads full skill instructions on demand.
(define-library (npl agent skills)
  (export skill-spec? skill-spec-name skill-spec-description
          skill-spec-path skill-spec-body
          discover-agents-md
          parse-skill-file
          discover-skills
          skills-catalog-string
          make-load-skill-tool
          with-workspace-context)
  (import (scheme base)
          (scheme case-lambda)
          (npl fs)
          (npl json)
          (npl agent tools)
          (npl agent runtime))
  (begin
    (define-record-type <skill-spec>
      (make-skill-spec name description path body)
      skill-spec?
      (name skill-spec-name)
      (description skill-spec-description)
      (path skill-spec-path)
      (body skill-spec-body))

    ;; ---- String Helpers ----

    (define (trim-ws s)
      (let* ((len (string-length s))
             (start (let loop ((i 0))
                      (if (and (< i len)
                               (or (char=? (string-ref s i) #\space)
                                   (char=? (string-ref s i) #\tab)
                                   (char=? (string-ref s i) #\return)
                                   (char=? (string-ref s i) #\newline)))
                          (loop (+ i 1))
                          i)))
             (end (let loop ((i len))
                    (if (and (> i start)
                             (or (char=? (string-ref s (- i 1)) #\space)
                                 (char=? (string-ref s (- i 1)) #\tab)
                                 (char=? (string-ref s (- i 1)) #\return)
                                 (char=? (string-ref s (- i 1)) #\newline)))
                        (loop (- i 1))
                        i))))
        (substring s start end)))

    (define (strip-quotes s)
      (let ((len (string-length s)))
        (if (and (>= len 2)
                 (or (and (char=? (string-ref s 0) #\")
                          (char=? (string-ref s (- len 1)) #\"))
                     (and (char=? (string-ref s 0) #\')
                          (char=? (string-ref s (- len 1)) #\'))))
            (substring s 1 (- len 1))
            s)))

    (define (split-lines text)
      (let ((len (string-length text)))
        (let loop ((start 0) (i 0) (acc '()))
          (cond
            ((= i len)
             (reverse (cons (substring text start i) acc)))
            ((char=? (string-ref text i) #\newline)
             (let ((end (if (and (> i start)
                                 (char=? (string-ref text (- i 1)) #\return))
                            (- i 1)
                            i)))
               (loop (+ i 1) (+ i 1) (cons (substring text start end) acc))))
            (else (loop start (+ i 1) acc))))))

    (define (join-lines lines)
      (let ((out (open-output-string)))
        (let loop ((xs lines) (first #t))
          (unless (null? xs)
            (unless first (newline out))
            (write-string (car xs) out)
            (loop (cdr xs) #f)))
        (get-output-string out)))

    (define (index-of-colon line)
      (let ((len (string-length line)))
        (let loop ((i 0))
          (cond
            ((>= i len) #f)
            ((char=? (string-ref line i) #\:) i)
            (else (loop (+ i 1)))))))

    ;; ---- AGENTS.md Discovery ----

    (define (discover-agents-md workspace-root)
      (let ((p (path-join workspace-root "AGENTS.md")))
        (if (fs-file? p)
            (trim-ws (read-file-string p))
            #f)))

    ;; ---- SKILL.md Parsing & Discovery ----

    (define (parse-frontmatter lines)
      (if (and (pair? lines) (string=? (trim-ws (car lines)) "---"))
          (let loop ((rest (cdr lines)) (meta '()))
            (cond
              ((null? rest) (values (reverse meta) lines))
              ((string=? (trim-ws (car rest)) "---")
               (values (reverse meta) (cdr rest)))
              (else
               (let ((colon (index-of-colon (car rest))))
                 (if (and colon (> colon 0))
                     (let ((k (trim-ws (substring (car rest) 0 colon)))
                           (v (strip-quotes
                                (trim-ws (substring (car rest) (+ colon 1)
                                                    (string-length (car rest)))))))
                       (loop (cdr rest) (cons (cons k v) meta)))
                     (loop (cdr rest) meta))))))
          (values '() lines)))

    (define (parse-skill-file path fallback-name)
      (let* ((raw (read-file-string path))
             (lines (split-lines raw)))
        (call-with-values
          (lambda () (parse-frontmatter lines))
          (lambda (meta body-lines)
            (let ((name (let ((p (assoc "name" meta)))
                          (if (and p (> (string-length (cdr p)) 0))
                              (cdr p)
                              fallback-name)))
                  (desc (let ((p (assoc "description" meta)))
                          (if p (cdr p) ""))))
              (make-skill-spec name desc path (trim-ws (join-lines body-lines))))))))

    (define (scan-skills-dir dir)
      (if (not (fs-directory? dir))
          '()
          (let loop ((entries (fs-list-directory dir)) (acc '()))
            (if (null? entries)
                (reverse acc)
                (let* ((entry (car entries))
                       (skill-file (path-join (path-join dir entry) "SKILL.md")))
                  (if (fs-file? skill-file)
                      (loop (cdr entries)
                            (cons (parse-skill-file skill-file entry) acc))
                      (loop (cdr entries) acc)))))))

    (define (discover-skills workspace-root)
      (let* ((primary (scan-skills-dir (path-join workspace-root ".agents/skills")))
             (secondary (scan-skills-dir (path-join workspace-root "skills"))))
        ;; Deduplicate by skill name (primary .agents/skills wins)
        (let loop ((rest secondary) (acc (reverse primary)))
          (if (null? rest)
              (reverse acc)
              (let ((s (car rest)))
                (if (let exists? ((xs acc))
                      (and (pair? xs)
                           (or (string=? (skill-spec-name (car xs)) (skill-spec-name s))
                               (exists? (cdr xs)))))
                    (loop (cdr rest) acc)
                    (loop (cdr rest) (cons s acc))))))))

    (define (skills-catalog-string skills)
      (if (null? skills)
          ""
          (let ((out (open-output-string)))
            (write-string "Available Skills (call load_skill with name to read full instructions):\n" out)
            (for-each
              (lambda (s)
                (write-string "- " out)
                (write-string (skill-spec-name s) out)
                (unless (string=? (skill-spec-description s) "")
                  (write-string ": " out)
                  (write-string (skill-spec-description s) out))
                (newline out))
              skills)
            (get-output-string out))))

    (define (find-skill skills name)
      (let loop ((xs skills))
        (cond
          ((null? xs) #f)
          ((string=? (skill-spec-name (car xs)) name) (car xs))
          (else (loop (cdr xs))))))

    (define (make-load-skill-tool skills)
      (make-tool
        "load_skill"
        "Load the full SKILL.md instructions for an available workspace skill by name."
        (list (cons 'type "object")
              (cons 'properties
                    (list (cons 'name
                                (list (cons 'type "string")
                                      (cons 'description "Exact skill name from Available Skills.")))))
              (cons 'required (vector "name")))
        (lambda (args ctx)
          (let* ((name (let ((p (assq 'name args))) (and p (cdr p))))
                 (spec (and (string? name) (find-skill skills name))))
            (if spec
                (skill-spec-body spec)
                (json->string
                  (list (cons 'error (string-append "skill not found: " (or name ""))))))))))

    ;; ---- Composable Extension (Static System Context — Prefix-Cache Safe) ----

    (define (with-workspace-context workspace-root)
      (unless (and (string? workspace-root) (> (string-length workspace-root) 0))
        (error "with-workspace-context: workspace-root must be a non-empty string" workspace-root))
      (let* ((agents-md (discover-agents-md workspace-root))
             (skills (discover-skills workspace-root))
             (static-block
               (let ((parts '()))
                 (when (and agents-md (> (string-length agents-md) 0))
                   (set! parts (cons (string-append "Project Instructions (AGENTS.md):\n" agents-md) parts)))
                 (let ((cat (skills-catalog-string skills)))
                   (unless (string=? cat "")
                     (set! parts (cons cat parts))))
                 (if (null? parts)
                     ""
                     (join-lines (reverse parts))))))
        (make-agent-extension
          "workspace-context"
          (lambda (ag) ; on-attach
            (unless (null? skills)
              (agent-register-tool! ag (make-load-skill-tool skills))))
          (lambda (ag) static-block) ; static-context-provider (immutable in Message 0)
          #f ; dynamic-context-provider
          #f #f #f #f)))))
