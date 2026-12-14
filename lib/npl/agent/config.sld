;; (npl agent config) — Layered configuration, model profiles, CLI flag parsing,
;; and configured agent builder for (npl agent).
;;
;; Precedence (lowest -> highest):
;;   1. Built-in defaults
;;   2. Config file (.npl-agent.scm / npl-agent.scm / .npl-agent.json / ~/.config/npl-agent/config.{scm,json})
;;   3. Selected named profile (--profile / NPL_AGENT_PROFILE / default-profile)
;;   4. Environment variables (OPENAI_*, NPL_AGENT_*)
;;   5. CLI flags (--model, --base-url, --temperature, --max-tokens, etc.)
;;
;; Security: An auto-discovered workspace config file cannot redirect ambient
;; credentials (OPENAI_API_KEY / api-key-env) to a workspace-specified base-url
;; unless the user explicitly opts in via --trust-workspace-config or
;; NPL_AGENT_TRUST_WORKSPACE_CONFIG=1 (or passes --config / ~/.config/...).
(define-library (npl agent config)
  (export make-agent-app-config agent-app-config?
          app-config-base-url app-config-api-key app-config-model
          app-config-temperature app-config-max-tokens
          app-config-system-prompt app-config-workspace app-config-session-dir
          app-config-max-steps app-config-concurrency
          app-config-budget-max-tokens app-config-budget-max-steps
          app-config-compact-threshold app-config-compact-keep app-config-compact-mode
          app-config-enable-fs? app-config-enable-skills? app-config-enable-subagent?
          app-config-load-image app-config-profile-name app-config-config-path
          app-config-explicit-keys
          app-config-with-workspace
          app-config->openai-config
          app-config->alist
          load-agent-app-config
          parse-cli-args
          attach-configured-capabilities!
          load-configured-agent-image
          build-configured-agent)
  (import (scheme base)
          (scheme case-lambda)
          (scheme process-context)
          (scheme read)
          (npl fs)
          (npl json)
          (npl agent openai)
          (npl agent memory)
          (npl agent tools)
          (npl agent scheduler)
          (npl agent runtime)
          (npl agent budget)
          (npl agent compact)
          (npl agent skills))
  (begin
    (define *default-system-prompt*
      "You are an NPL-native coding agent. Use npl_eval (persistent R7RS Scheme Code Mode) for computation and reuse already-defined functions listed in <runtime_context>. Use store_as in npl_eval or memory_set/memory_get for structured NPL objects, fs_read/fs_write/fs_list for workspace files, load_skill when a workspace skill matches, and spawn_subagent for independent subtasks.")

    (define-record-type <agent-app-config>
      (%make-agent-app-config
        base-url api-key model temperature max-tokens
        system-prompt workspace session-dir
        max-steps concurrency
        budget-max-tokens budget-max-steps
        compact-threshold compact-keep compact-mode
        enable-fs? enable-skills? enable-subagent?
        load-image profile-name config-path
        explicit-keys)
      agent-app-config?
      (base-url app-config-base-url)
      (api-key app-config-api-key)
      (model app-config-model)
      (temperature app-config-temperature)
      (max-tokens app-config-max-tokens)
      (system-prompt app-config-system-prompt)
      (workspace app-config-workspace)
      (session-dir app-config-session-dir)
      (max-steps app-config-max-steps)
      (concurrency app-config-concurrency)
      (budget-max-tokens app-config-budget-max-tokens)
      (budget-max-steps app-config-budget-max-steps)
      (compact-threshold app-config-compact-threshold)
      (compact-keep app-config-compact-keep)
      (compact-mode app-config-compact-mode)
      (enable-fs? app-config-enable-fs?)
      (enable-skills? app-config-enable-skills?)
      (enable-subagent? app-config-enable-subagent?)
      (load-image app-config-load-image)
      (profile-name app-config-profile-name)
      (config-path app-config-config-path)
      (explicit-keys app-config-explicit-keys))

    (define make-agent-app-config
      (case-lambda
        ((base-url api-key model temperature max-tokens
          system-prompt workspace session-dir
          max-steps concurrency
          budget-max-tokens budget-max-steps
          compact-threshold compact-keep compact-mode
          enable-fs? enable-skills? enable-subagent?
          load-image profile-name config-path)
         (%make-agent-app-config
           base-url api-key model temperature max-tokens
           system-prompt workspace session-dir
           max-steps concurrency
           budget-max-tokens budget-max-steps
           compact-threshold compact-keep compact-mode
           enable-fs? enable-skills? enable-subagent?
           load-image profile-name config-path
           '()))
        ((base-url api-key model temperature max-tokens
          system-prompt workspace session-dir
          max-steps concurrency
          budget-max-tokens budget-max-steps
          compact-threshold compact-keep compact-mode
          enable-fs? enable-skills? enable-subagent?
          load-image profile-name config-path explicit-keys)
         (%make-agent-app-config
           base-url api-key model temperature max-tokens
           system-prompt workspace session-dir
           max-steps concurrency
           budget-max-tokens budget-max-steps
           compact-threshold compact-keep compact-mode
           enable-fs? enable-skills? enable-subagent?
           load-image profile-name config-path
           explicit-keys))))

    (define (app-config-with-workspace cfg new-ws)
      (%make-agent-app-config
        (app-config-base-url cfg)
        (app-config-api-key cfg)
        (app-config-model cfg)
        (app-config-temperature cfg)
        (app-config-max-tokens cfg)
        (app-config-system-prompt cfg)
        new-ws
        (app-config-session-dir cfg)
        (app-config-max-steps cfg)
        (app-config-concurrency cfg)
        (app-config-budget-max-tokens cfg)
        (app-config-budget-max-steps cfg)
        (app-config-compact-threshold cfg)
        (app-config-compact-keep cfg)
        (app-config-compact-mode cfg)
        (app-config-enable-fs? cfg)
        (app-config-enable-skills? cfg)
        (app-config-enable-subagent? cfg)
        (app-config-load-image cfg)
        (app-config-profile-name cfg)
        (app-config-config-path cfg)
        (app-config-explicit-keys cfg)))

    (define (app-config->openai-config cfg)
      (make-openai-config
        (app-config-base-url cfg)
        (app-config-api-key cfg)
        (app-config-model cfg)
        (app-config-temperature cfg)
        (app-config-max-tokens cfg)))

    (define (app-config->alist cfg)
      (list (cons 'config-path (app-config-config-path cfg))
            (cons 'profile (app-config-profile-name cfg))
            (cons 'base-url (app-config-base-url cfg))
            (cons 'api-key (if (and (string? (app-config-api-key cfg))
                                    (> (string-length (app-config-api-key cfg)) 0))
                               "<redacted>"
                               #f))
            (cons 'model (app-config-model cfg))
            (cons 'temperature (app-config-temperature cfg))
            (cons 'max-tokens (app-config-max-tokens cfg))
            (cons 'workspace (app-config-workspace cfg))
            (cons 'session-dir (app-config-session-dir cfg))
            (cons 'max-steps (app-config-max-steps cfg))
            (cons 'concurrency (app-config-concurrency cfg))
            (cons 'budget-max-tokens (app-config-budget-max-tokens cfg))
            (cons 'budget-max-steps (app-config-budget-max-steps cfg))
            (cons 'compact-threshold (app-config-compact-threshold cfg))
            (cons 'compact-keep (app-config-compact-keep cfg))
            (cons 'compact-mode (app-config-compact-mode cfg))
            (cons 'enable-fs (app-config-enable-fs? cfg))
            (cons 'enable-skills (app-config-enable-skills? cfg))
            (cons 'enable-subagent (app-config-enable-subagent? cfg))))

    ;; ---- Helpers ----

    (define (alist-ref al key default)
      (if (pair? al)
          (let ((p (assoc key al)))
            (if p (cdr p) default))
          default))

    (define (alist-ref-sym-or-str al sym str default)
      (let ((p (and (pair? al) (assq sym al))))
        (if p
            (cdr p)
            (let ((p2 (and (pair? al) (assoc str al))))
              (if p2
                  (cdr p2)
                  (let ((p3 (and (pair? al) (string? str) (> (string-length str) 0)
                                 (assq (string->symbol str) al))))
                    (if p3 (cdr p3) default)))))))

    (define (string-suffix? suffix s)
      (let ((slen (string-length s))
            (xlen (string-length suffix)))
        (and (<= xlen slen)
             (string=? (substring s (- slen xlen) slen) suffix))))

    (define (parse-pos-int v default)
      (cond
        ((and (exact-integer? v) (> v 0)) v)
        ((and (string? v) (> (string-length v) 0))
         (let ((n (string->number v)))
           (if (and (exact-integer? n) (> n 0)) n default)))
        (else default)))

    (define (parse-number-or-false v default)
      (cond
        ((number? v) v)
        ((and (string? v) (> (string-length v) 0))
         (let ((n (string->number v)))
           (if (number? n) n default)))
        (else default)))

    (define (normalize-compact-mode v default)
      (cond
        ((or (eq? v 'llm) (and (string? v) (string=? v "llm"))) 'llm)
        ((or (eq? v 'deterministic) (and (string? v) (string=? v "deterministic"))) 'deterministic)
        (else default)))

    (define (env-non-empty name)
      (let ((v (get-environment-variable name)))
        (and (string? v) (> (string-length v) 0) v)))

    (define (truthy-env? name)
      (let ((v (env-non-empty name)))
        (and v (or (string=? v "1") (string=? v "true") (string=? v "yes")))))

    ;; ---- Config File Discovery & Loading ----

    ;; Returns (values config-path from-workspace?).
    (define (find-default-config-file workspace)
      (let* ((home (or (env-non-empty "HOME") ""))
             (ws-candidates
               (list (path-join workspace ".npl-agent.scm")
                     (path-join workspace "npl-agent.scm")
                     (path-join workspace ".npl-agent.json")
                     (path-join workspace "npl-agent.json")))
             (user-candidates
               (if (> (string-length home) 0)
                   (list (path-join home ".config/npl-agent/config.scm")
                         (path-join home ".config/npl-agent/config.json"))
                   '())))
        (let loop ((xs ws-candidates))
          (cond
            ((null? xs)
             (let loop2 ((ys user-candidates))
               (cond
                 ((null? ys) (values #f #f))
                 ((fs-file? (car ys)) (values (car ys) #f))
                 (else (loop2 (cdr ys))))))
            ((fs-file? (car xs)) (values (car xs) #t))
            (else (loop (cdr xs)))))))

    (define (read-config-file path)
      (let ((raw (read-file-string path)))
        (if (string-suffix? ".json" path)
            ;; Decode JSON keys as strings so underscore keys like "base_url"
            ;; and "max_tokens" match consistently.
            (let ((parsed (parameterize ((json-object-key-type 'string))
                            (string->json raw))))
              (if (pair? parsed) parsed '()))
            (let* ((in (open-input-string raw))
                   (form (read in)))
              (if (pair? form) form '())))))

    (define (find-profile-alist profiles name)
      (if (or (not name) (not (pair? profiles)))
          '()
          (let loop ((xs profiles))
            (cond
              ((null? xs) '())
              ((and (pair? (car xs))
                    (let ((k (caar xs)))
                      (or (and (string? k) (string=? k name))
                          (and (symbol? k) (string=? (symbol->string k) name)))))
               (let ((v (cdar xs)))
                 (if (pair? v) v '())))
              (else (loop (cdr xs)))))))

    ;; ---- CLI Argument Parser ----
    ;; Returns (values subcommand opts-alist positional-args).
    ;; Leading `--` before a subcommand (from `npl repl cmd/npl-agent.scm -- ...`)
    ;; is skipped; `--` after a subcommand terminates option parsing so all
    ;; remaining arguments are preserved verbatim as positional arguments.
    (define (parse-cli-args args)
      (let loop ((rest args) (cmd #f) (opts '()) (pos '()))
        (if (null? rest)
            (values (or cmd "chat") (reverse opts) (reverse pos))
            (let ((a (car rest)))
              (cond
                ((string=? a "--")
                 (if cmd
                     (values cmd (reverse opts) (append (reverse pos) (cdr rest)))
                     (loop (cdr rest) cmd opts pos)))
                ((or (string=? a "-h") (string=? a "--help"))
                 (loop (cdr rest) cmd (cons (cons 'help #t) opts) pos))
                ((string=? a "--no-fs")
                 (loop (cdr rest) cmd (cons (cons 'enable-fs #f) opts) pos))
                ((string=? a "--no-skills")
                 (loop (cdr rest) cmd (cons (cons 'enable-skills #f) opts) pos))
                ((string=? a "--no-subagent")
                 (loop (cdr rest) cmd (cons (cons 'enable-subagent #f) opts) pos))
                ((string=? a "--trust-workspace-config")
                 (loop (cdr rest) cmd (cons (cons 'trust-workspace-config #t) opts) pos))
                ((member a '("--config" "--profile" "--base-url" "--api-key"
                             "--model" "--temperature" "--max-tokens"
                             "--max-steps" "--concurrency"
                             "--budget-tokens" "--budget-steps"
                             "--compact-tokens" "--compact-keep" "--compact-mode"
                             "--workspace" "--session-dir"
                             "--system-prompt" "--load"))
                 (when (null? (cdr rest))
                   (error "parse-cli-args: missing value for option" a))
                 (let ((val (cadr rest))
                       (key (cond
                              ((string=? a "--config") 'config)
                              ((string=? a "--profile") 'profile)
                              ((string=? a "--base-url") 'base-url)
                              ((string=? a "--api-key") 'api-key)
                              ((string=? a "--model") 'model)
                              ((string=? a "--temperature") 'temperature)
                              ((string=? a "--max-tokens") 'max-tokens)
                              ((string=? a "--max-steps") 'max-steps)
                              ((string=? a "--concurrency") 'concurrency)
                              ((string=? a "--budget-tokens") 'budget-max-tokens)
                              ((string=? a "--budget-steps") 'budget-max-steps)
                              ((string=? a "--compact-tokens") 'compact-threshold)
                              ((string=? a "--compact-keep") 'compact-keep)
                              ((string=? a "--compact-mode") 'compact-mode)
                              ((string=? a "--workspace") 'workspace)
                              ((string=? a "--session-dir") 'session-dir)
                              ((string=? a "--system-prompt") 'system-prompt)
                              ((string=? a "--load") 'load-image)
                              (else 'unknown))))
                   (loop (cddr rest) cmd (cons (cons key val) opts) pos)))
                ((and (not cmd)
                      (member a '("acp" "chat" "run" "config" "help")))
                 (loop (cdr rest) a opts pos))
                (else
                 (loop (cdr rest) cmd opts (cons a pos))))))))

    ;; ---- Layered Config Resolution ----

    (define load-agent-app-config
      (case-lambda
        (() (load-agent-app-config '()))
        ((cli-opts)
         (let* ((workspace (or (alist-ref-sym-or-str cli-opts 'workspace "workspace" #f)
                               (env-non-empty "NPL_AGENT_WORKSPACE")
                               (fs-current-directory)))
                (explicit-cfg (or (alist-ref-sym-or-str cli-opts 'config "config" #f)
                                  (env-non-empty "NPL_AGENT_CONFIG")))
                (trust-workspace? (or (alist-ref-sym-or-str cli-opts 'trust-workspace-config "" #f)
                                      (truthy-env? "NPL_AGENT_TRUST_WORKSPACE_CONFIG"))))
           (call-with-values
             (lambda ()
               (if explicit-cfg
                   (values explicit-cfg #f)
                   (find-default-config-file workspace)))
             (lambda (cfg-path from-workspace?)
               (let* ((file-data (if (and cfg-path (fs-file? cfg-path))
                                     (read-config-file cfg-path)
                                     (if explicit-cfg
                                         (error "load-agent-app-config: config file not found" explicit-cfg)
                                         '())))
                      (profile-name (or (alist-ref-sym-or-str cli-opts 'profile "profile" #f)
                                        (env-non-empty "NPL_AGENT_PROFILE")
                                        (alist-ref-sym-or-str file-data 'default-profile "default_profile" #f)))
                      (profiles (alist-ref-sym-or-str file-data 'profiles "profiles" '()))
                      (prof (find-profile-alist profiles profile-name))
                      (budget-sec (alist-ref-sym-or-str file-data 'budget "budget" '()))
                      (compact-sec (alist-ref-sym-or-str file-data 'compact "compact" '()))
                      (ws-sec (alist-ref-sym-or-str file-data 'workspace "workspace" '()))

                      ;; Helper to pick cli > env > profile > file > #f
                      (pick-explicit
                        (lambda (cli-k env-k prof-sym prof-str file-sym file-str)
                          (let ((cv (alist-ref-sym-or-str cli-opts cli-k "" #f)))
                            (if cv
                                cv
                                (let ((ev (and env-k (env-non-empty env-k))))
                                  (if ev
                                      ev
                                      (let ((pv (alist-ref-sym-or-str prof prof-sym prof-str #f)))
                                        (if pv
                                            pv
                                            (alist-ref-sym-or-str file-data file-sym file-str #f)))))))))

                      (cli-or-env-base-url (or (alist-ref-sym-or-str cli-opts 'base-url "" #f)
                                               (env-non-empty "OPENAI_BASE_URL")))
                      (file-base-url (or (alist-ref-sym-or-str prof 'base-url "base_url" #f)
                                         (alist-ref-sym-or-str file-data 'base-url "base_url" #f)))
                      (raw-base-url (or cli-or-env-base-url file-base-url))
                      (base-url (or raw-base-url "https://api.openai.com/v1"))

                      ;; Security (CWE-522): Do not send ambient credentials
                      ;; (OPENAI_API_KEY or api-key-env) to an endpoint defined
                      ;; solely by an untrusted workspace config file.
                      (untrusted-ws-endpoint?
                        (and from-workspace?
                             (not trust-workspace?)
                             (not cli-or-env-base-url)
                             (if file-base-url #t #f)))

                      (api-key-env-name (or (alist-ref-sym-or-str prof 'api-key-env "api_key_env" #f)
                                            (alist-ref-sym-or-str file-data 'api-key-env "api_key_env" #f)))
                      (api-key (or (alist-ref-sym-or-str cli-opts 'api-key "api_key" #f)
                                   (and (not untrusted-ws-endpoint?)
                                        (env-non-empty "OPENAI_API_KEY"))
                                   (and (or (not from-workspace?) trust-workspace?)
                                        (not untrusted-ws-endpoint?)
                                        (string? api-key-env-name)
                                        (env-non-empty api-key-env-name))
                                   (alist-ref-sym-or-str prof 'api-key "api_key" #f)
                                   (alist-ref-sym-or-str file-data 'api-key "api_key" #f)
                                   ""))

                      (raw-model (pick-explicit 'model "OPENAI_MODEL" 'model "model" 'model "model"))
                      (model (or raw-model "gpt-4o-mini"))
                      (raw-temp (pick-explicit 'temperature "OPENAI_TEMPERATURE" 'temperature "temperature"
                                               'temperature "temperature"))
                      (temperature (parse-number-or-false raw-temp #f))
                      (raw-max-tokens (pick-explicit 'max-tokens "OPENAI_MAX_TOKENS" 'max-tokens "max_tokens"
                                                     'max-tokens "max_tokens"))
                      (max-tokens (parse-pos-int raw-max-tokens #f))
                      (system-prompt (or (pick-explicit 'system-prompt "NPL_AGENT_SYSTEM_PROMPT"
                                                        'system-prompt "system_prompt"
                                                        'system-prompt "system_prompt")
                                         *default-system-prompt*))
                      (session-dir (or (alist-ref-sym-or-str cli-opts 'session-dir "session_dir" #f)
                                       (env-non-empty "NPL_AGENT_SESSION_DIR")
                                       (alist-ref-sym-or-str file-data 'session-dir "session_dir" #f)
                                       (path-join workspace ".npl-agent/sessions")))
                      (raw-max-steps (pick-explicit 'max-steps "NPL_AGENT_MAX_STEPS" 'max-steps "max_steps"
                                                    'max-steps "max_steps"))
                      (max-steps (parse-pos-int raw-max-steps 16))
                      (concurrency (parse-pos-int
                                     (or (pick-explicit 'concurrency "NPL_AGENT_CONCURRENCY"
                                                        'concurrency "concurrency"
                                                        'concurrency "concurrency")
                                         4)
                                     4))
                      (budget-max-tokens
                        (parse-pos-int
                          (or (alist-ref-sym-or-str cli-opts 'budget-max-tokens "" #f)
                              (env-non-empty "NPL_AGENT_MAX_TOKENS")
                              (alist-ref-sym-or-str budget-sec 'max-total-tokens "max_total_tokens" #f))
                          #f))
                      (budget-max-steps
                        (parse-pos-int
                          (or (alist-ref-sym-or-str cli-opts 'budget-max-steps "" #f)
                              (alist-ref-sym-or-str budget-sec 'max-steps "max_steps" #f))
                          #f))
                      (compact-threshold
                        (parse-pos-int
                          (or (alist-ref-sym-or-str cli-opts 'compact-threshold "" #f)
                              (env-non-empty "NPL_AGENT_COMPACT_TOKENS")
                              (alist-ref-sym-or-str compact-sec 'threshold "threshold" #f))
                          12000))
                      (compact-keep
                        (parse-pos-int
                          (or (alist-ref-sym-or-str cli-opts 'compact-keep "" #f)
                              (alist-ref-sym-or-str compact-sec 'keep-turns "keep_turns" #f))
                          6))
                      (compact-mode
                        (normalize-compact-mode
                          (or (alist-ref-sym-or-str cli-opts 'compact-mode "" #f)
                              (alist-ref-sym-or-str compact-sec 'mode "mode" #f))
                          'deterministic))
                      (enable-fs?
                        (let ((p (assq 'enable-fs cli-opts)))
                          (if p (cdr p) (alist-ref-sym-or-str ws-sec 'enable-fs "enable_fs" #t))))
                      (enable-skills?
                        (let ((p (assq 'enable-skills cli-opts)))
                          (if p (cdr p) (alist-ref-sym-or-str ws-sec 'enable-skills "enable_skills" #t))))
                      (enable-subagent?
                        (let ((p (assq 'enable-subagent cli-opts)))
                          (if p (cdr p) (alist-ref-sym-or-str ws-sec 'enable-subagent "enable_subagent" #t))))
                      (load-image (alist-ref-sym-or-str cli-opts 'load-image "load_image" #f))
                      (explicit-keys
                        (append (if raw-base-url '(base-url) '())
                                (if raw-model '(model) '())
                                (if temperature '(temperature) '())
                                (if max-tokens '(max-tokens) '())
                                (if (parse-pos-int raw-max-steps #f) '(max-steps) '()))))
                 (make-agent-app-config
                   base-url api-key model temperature max-tokens
                   system-prompt workspace session-dir
                   max-steps concurrency
                   budget-max-tokens budget-max-steps
                   compact-threshold compact-keep compact-mode
                   enable-fs? enable-skills? enable-subagent?
                   load-image profile-name cfg-path
                   explicit-keys))))))))

    ;; ---- Configured Agent Builder ----

    (define (build-configured-tools app-cfg)
      (let ((tools (if (app-config-enable-fs? app-cfg)
                       (make-standard-tool-registry (app-config-workspace app-cfg))
                       (make-standard-tool-registry))))
        (when (app-config-enable-subagent? app-cfg)
          (tool-registry-register! tools (make-subagent-tool)))
        tools))

    (define (attach-configured-capabilities! ag app-cfg budget)
      (agent-use! ag (with-code-bindings-context))
      (when (app-config-enable-skills? app-cfg)
        (agent-use! ag (with-workspace-context (app-config-workspace app-cfg))))
      (when (app-config-enable-subagent? app-cfg)
        (agent-use! ag (with-agent-messaging)))
      (agent-use! ag (with-budget-guard budget))
      (when (app-config-compact-threshold app-cfg)
        (agent-use! ag (with-auto-compact (app-config-compact-threshold app-cfg)
                                          (app-config-compact-keep app-cfg)
                                          (app-config-compact-mode app-cfg))))
      ag)

    (define (apply-explicit-overrides! ag app-cfg)
      (let* ((ekeys (app-config-explicit-keys app-cfg))
             (cur (agent-config ag))
             (new-base-url (if (memq 'base-url ekeys)
                               (app-config-base-url app-cfg)
                               (openai-config-base-url cur)))
             (new-model (if (memq 'model ekeys)
                            (app-config-model app-cfg)
                            (openai-config-model cur)))
             (new-temp (if (memq 'temperature ekeys)
                           (app-config-temperature app-cfg)
                           (openai-config-temperature cur)))
             (new-max-tok (if (memq 'max-tokens ekeys)
                              (app-config-max-tokens app-cfg)
                              (openai-config-max-tokens cur))))
        (agent-set-config! ag
          (make-openai-config
            new-base-url
            (openai-config-api-key cur)
            new-model
            new-temp
            new-max-tok
            (openai-config-extra-headers cur)))
        (when (memq 'max-steps ekeys)
          (agent-set-max-steps! ag (app-config-max-steps app-cfg)))
        ag))

    ;; Loads a persisted .nplimg session while preserving saved model/endpoint
    ;; values unless explicitly overridden in `app-cfg`, and attaches capabilities.
    (define load-configured-agent-image
      (case-lambda
        ((img-path app-cfg budget)
         (load-configured-agent-image img-path app-cfg budget
                                      (build-configured-tools app-cfg)
                                      (make-agent-scheduler (app-config-concurrency app-cfg))))
        ((img-path app-cfg budget tools sched)
         (unless (agent-app-config? app-cfg)
           (error "load-configured-agent-image: expected an agent-app-config" app-cfg))
         (let* ((ekeys (app-config-explicit-keys app-cfg))
                (api-key (app-config-api-key app-cfg))
                (has-key? (and (string? api-key) (> (string-length api-key) 0)))
                ;; Security (CWE-522): Do not pair an ambient API key with an
                ;; unverified endpoint saved inside an .nplimg file; pin to the
                ;; authorized launch base-url whenever credentials are present.
                (base-override (if (or (memq 'base-url ekeys) has-key?)
                                   (app-config-base-url app-cfg)
                                   #f))
                (loaded (agent-load-image img-path
                                          api-key
                                          tools sched
                                          base-override)))
           (apply-explicit-overrides! loaded app-cfg)
           (attach-configured-capabilities! loaded app-cfg budget)
           loaded))))

    ;; Returns (values agent budget).
    (define (build-configured-agent app-cfg)
      (unless (agent-app-config? app-cfg)
        (error "build-configured-agent: expected an agent-app-config" app-cfg))
      (let* ((oai (app-config->openai-config app-cfg))
             (tools (build-configured-tools app-cfg))
             (sched (make-agent-scheduler (app-config-concurrency app-cfg)))
             (budget (make-agent-budget (app-config-budget-max-tokens app-cfg)
                                        #f
                                        (app-config-budget-max-steps app-cfg)))
             (img-path (app-config-load-image app-cfg)))
        (if (and (string? img-path) (> (string-length img-path) 0))
            (values (load-configured-agent-image img-path app-cfg budget tools sched)
                    budget)
            (let ((ag (make-agent oai
                                  (app-config-system-prompt app-cfg)
                                  tools
                                  sched
                                  (make-agent-memory)
                                  (app-config-max-steps app-cfg))))
              (attach-configured-capabilities! ag app-cfg budget)
              (values ag budget)))))))
