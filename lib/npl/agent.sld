;; (npl agent) — Native NPL OpenAI-compatible Agent Runtime.
;;
;; Umbrella library re-exporting the full agent harness surface:
;;   - (npl agent openai)    : OpenAI /v1/chat/completions HTTP/JSON client
;;   - (npl agent memory)    : Thread-safe NPL-object-native memory store
;;   - (npl agent tools)     : Tool registry, capability-isolated NPL Code Mode,
;;                             memory tools, and workspace-scoped FS tools
;;   - (npl agent scheduler) : Virtual-thread bounded scheduler & fan-out/race
;;   - (npl agent image)     : Portable S-expression session image codec
;;   - (npl agent runtime)   : ReAct harness, prefix-cache-safe extensions (`agent-use!`),
;;                             cooperative cancellation, HITL shift/reset interrupts,
;;                             checkpoints, sub-agents
;;   - (npl agent budget)    : Token, step, and cost budget guard
;;   - (npl agent compact)   : Deterministic & LLM session compaction
;;   - (npl agent skills)    : AGENTS.md & .agents/skills progressive loader
;;   - (npl agent config)    : Layered config, named model profiles, CLI parser & builder
;;   - (npl agent acp)       : Agent Client Protocol (ACP v1) stdio JSON-RPC server
(define-library (npl agent)
  (export
    ;; OpenAI client & messages
    make-openai-config openai-config?
    openai-config-base-url openai-config-api-key
    openai-config-model openai-config-temperature
    openai-config-max-tokens openai-config-extra-headers
    openai-config-without-key
    make-openai-tool-call openai-tool-call?
    openai-tool-call-id openai-tool-call-name
    openai-tool-call-arguments-raw openai-tool-call-arguments
    make-openai-response openai-response?
    openai-response-id openai-response-model
    openai-response-finish-reason openai-response-content
    openai-response-tool-calls openai-response-usage
    openai-response-raw
    openai-error? openai-error-status openai-error-message openai-error-body
    make-system-message make-user-message
    make-assistant-message make-tool-message
    message-role message-content message-tool-calls
    message-tool-call-id message-name
    openai-chat-completion

    ;; NPL-object memory
    make-agent-memory agent-memory? agent-memory-copy
    memory-entry? memory-entry-key memory-entry-value
    memory-entry-tags memory-entry-meta
    memory-entry-version memory-entry-updated-at
    memory-put! memory-get memory-ref-entry memory-has?
    memory-delete! memory-keys memory-entries memory-size
    memory-query memory-find-by-tag
    memory->alist memory-load-alist!
    memory->context-string

    ;; Tools & NPL Code Mode
    make-tool tool?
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
    make-standard-tool-registry

    ;; Scheduler
    make-agent-scheduler agent-scheduler?
    scheduler-max-concurrency scheduler-stats
    agent-task? task-id task-name task-status
    task-join task-result task-error
    scheduler-spawn scheduler-map scheduler-race
    scheduler-run-tools
    make-channel channel?
    channel-capacity channel-length channel-closed?
    channel-close!
    channel-try-send! channel-send!
    channel-try-recv! channel-recv!
    make-agent-envelope agent-envelope?
    envelope-from envelope-to envelope-topic
    envelope-payload envelope-timestamp
    make-agent-bus agent-bus?
    bus-register! bus-unregister! bus-agents
    bus-pending-count
    bus-send! bus-broadcast!
    bus-try-recv! bus-recv!

    ;; Session image codec
    IMAGE-FORMAT-VERSION
    make-agent-image-datum agent-image-datum?
    agent-image-version agent-image-ref
    agent-image->string string->agent-image
    agent-image-dump-file agent-image-load-file

    ;; Core agent runtime & composable extensions
    make-agent agent?
    agent-id agent-config agent-set-config! agent-system-prompt
    agent-messages agent-set-messages!
    agent-memory agent-tools agent-scheduler agent-bus
    agent-code-bindings agent-step-count agent-max-steps agent-set-max-steps!
    agent-checkpoints agent-last-response
    agent-extensions agent-use!
    agent-add-llm-hook! agent-llm-complete! agent-build-request-messages
    agent-cancel! agent-reset-cancel! agent-cancelled?
    agent-cancelled-error? agent-cancelled-agent-id
    make-agent-extension agent-extension? agent-extension-name
    with-code-bindings-context
    agent-register-tool! agent-add-message! agent-eval!
    agent-interrupt? agent-interrupt-call-id
    agent-interrupt-tool-name agent-interrupt-tool-args
    agent-interrupt-resume
    agent-run! agent-step!
    agent-checkpoint! agent-restore-checkpoint! agent-fork
    agent-snapshot-image agent-dump-image agent-dump-image-string
    agent-load-image agent-load-image-string
    agent-spawn-subagent
    make-subagent-tool
    agent-peers
    agent-send-message! agent-broadcast-message!
    agent-try-recv-message! agent-recv-message!
    make-messaging-tools with-agent-messaging

    ;; Budget & token accounting
    make-agent-budget agent-budget?
    budget-max-total-tokens budget-max-prompt-tokens budget-max-steps
    budget-prompt-tokens budget-completion-tokens budget-total-tokens
    budget-last-prompt-tokens budget-turns budget-estimated-cost
    budget-summary budget-record-usage! budget-check!
    budget-exceeded-error? budget-exceeded-reason budget-exceeded-summary
    estimate-text-tokens estimate-messages-tokens
    estimate-request-tokens estimate-response-completion-tokens
    with-budget-guard

    ;; Session compaction
    compact-messages
    agent-compact!
    with-auto-compact

    ;; AGENTS.md & .agents/skills progressive loader
    skill-spec? skill-spec-name skill-spec-description
    skill-spec-path skill-spec-body
    discover-agents-md
    parse-skill-file
    discover-skills
    skills-catalog-string
    make-load-skill-tool
    with-workspace-context

    ;; Layered configuration & profiles
    make-agent-app-config agent-app-config?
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
    build-configured-agent

    ;; Agent Client Protocol (ACP v1) server
    ACP-PROTOCOL-VERSION
    make-acp-server acp-server?
    acp-handle-line!
    acp-serve-ports!
    acp-serve-stdio!)
  (import (npl agent openai)
          (npl agent memory)
          (npl agent tools)
          (npl agent scheduler)
          (npl agent image)
          (npl agent runtime)
          (npl agent budget)
          (npl agent compact)
          (npl agent skills)
          (npl agent config)
          (npl agent acp)))
