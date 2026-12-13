;; Configuration, profile, CLI parser, workspace trust, and image-override tests
;; for (npl agent config).
(import (scheme base)
        (scheme cxr)
        (npl fs)
        (npl test)
        (npl agent))

(test-begin "npl-agent-config")

(test-equal "config-layered-profiles-json-cli-and-image-overrides"
  (list "acp" "local" "http://127.0.0.1:11434/v1" "override-model" 0.25 50000 #f "<redacted>"
        "http://localhost:11434/v1" 512
        "run" '("--help") #f
        #t
        "replacement-model" 2 0.7 "http://saved-custom.local/v1"
        "https://api.openai.com/v1" "orig-model")
  (let ((tmp (make-temporary-directory))
        (tmp-json (make-temporary-directory))
        (tmp-img (make-temporary-directory)))
    (dynamic-wind
      (lambda () (values))
      (lambda ()
        (let ((cfg-file (path-join tmp ".npl-agent.scm"))
              (json-file (path-join tmp-json ".npl-agent.json"))
              (img-path (path-join tmp-img "saved.nplimg")))
          (write-file-string cfg-file
            "((default-profile . \"local\")
              (profiles
                (\"local\" . ((base-url . \"http://127.0.0.1:11434/v1\")
                            (model . \"qwen3.5:9b-mlx\")
                            (api-key . \"secret-local-key\")
                            (temperature . 0.25))))
              (budget (max-total-tokens . 50000)))")
          (write-file-string json-file
            "{\"base_url\":\"http://localhost:11434/v1\",\"max_tokens\":512}")
          ;; Save an image with custom endpoint, temperature=0.7, model="orig-model", max-steps=9
          (let* ((orig-cfg (make-openai-config "http://saved-custom.local/v1" "k" "orig-model" 0.7 #f))
                 (orig-ag (make-agent orig-cfg "sys" (make-standard-tool-registry)
                                      (make-agent-scheduler 2) (make-agent-memory) 9)))
            (agent-dump-image orig-ag img-path))
          (call-with-values
            (lambda ()
              (parse-cli-args
                (list "acp" "--workspace" tmp "--model" "override-model" "--no-fs")))
            (lambda (subcmd opts _pos)
              (let* ((cfg (load-agent-app-config opts))
                     (al (app-config->alist cfg))
                     ;; JSON config with underscore keys
                     (jcfg (load-agent-app-config (list (cons 'workspace tmp-json))))
                     ;; CLI -- separator after subcommand
                     (run-parsed
                       (call-with-values
                         (lambda () (parse-cli-args (list "run" "--" "--help")))
                         (lambda (c o p) (list c p (if (assq 'help o) #t #f)))))
                     ;; Trailing value option without value must raise an error
                     (missing-val-errored?
                       (guard (exn ((error-object? exn) #t))
                         (parse-cli-args (list "run" "--model"))
                         #f))
                     ;; Image load with explicit --model and --max-steps overrides,
                     ;; preserving saved base-url & temperature
                     (load-cfg
                       (call-with-values
                         (lambda ()
                           (parse-cli-args
                             (list "run" "--workspace" tmp-img "--load" img-path
                                   "--model" "replacement-model" "--max-steps" "2")))
                         (lambda (_c o _p) (load-agent-app-config o)))))
                (call-with-values
                  (lambda () (build-configured-agent load-cfg))
                  (lambda (loaded-ag _b)
                    (list subcmd
                          (app-config-profile-name cfg)
                          (app-config-base-url cfg)
                          (app-config-model cfg)
                          (app-config-temperature cfg)
                          (app-config-budget-max-tokens cfg)
                          (app-config-enable-fs? cfg)
                          (cdr (assq 'api-key al))
                          (app-config-base-url jcfg)
                          (app-config-max-tokens jcfg)
                          (car run-parsed)
                          (cadr run-parsed)
                          (caddr run-parsed)
                          missing-val-errored?
                          (openai-config-model (agent-config loaded-ag))
                          (agent-max-steps loaded-ag)
                          (openai-config-temperature (agent-config loaded-ag))
                          (openai-config-base-url (agent-config loaded-ag))
                          ;; When an ambient/CLI API key is present, loading an image
                          ;; must pin base-url to the authorized launch endpoint (CWE-522)
                          ;; while still restoring non-endpoint image settings (e.g. model).
                          (let ((keyed-cfg
                                  (call-with-values
                                    (lambda ()
                                      (parse-cli-args
                                        (list "run" "--workspace" tmp-img "--load" img-path
                                              "--api-key" "ambient-secret")))
                                    (lambda (_c o _p) (load-agent-app-config o)))))
                            (call-with-values
                              (lambda () (build-configured-agent keyed-cfg))
                              (lambda (k-ag _kb)
                                (openai-config-base-url (agent-config k-ag)))))
                          (let ((keyed-cfg
                                  (call-with-values
                                    (lambda ()
                                      (parse-cli-args
                                        (list "run" "--workspace" tmp-img "--load" img-path
                                              "--api-key" "ambient-secret")))
                                    (lambda (_c o _p) (load-agent-app-config o)))))
                            (call-with-values
                              (lambda () (build-configured-agent keyed-cfg))
                              (lambda (k-ag _kb)
                                (openai-config-model (agent-config k-ag)))))))))))))
      (lambda ()
        (delete-directory* tmp)
        (delete-directory* tmp-json)
        (delete-directory* tmp-img)))))

(test-end "npl-agent-config")
(finish-tests "npl-agent-config")
