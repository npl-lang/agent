# npl-agent

Pure-NPL OpenAI-compatible AI Agent Runtime for [NPL](https://github.com/kimmywork/npl), packaged as a **standalone schema-3 NPL package** with zero C code and zero modifications required to the `npl` compiler or runtime.

## Features

- **OpenAI-compatible client (`(npl agent openai)`)**: `/v1/chat/completions` over `(npl http)` + `(npl json)` + `(npl tls)`, supporting OpenAI, DeepSeek, OpenRouter, vLLM, Ollama, or any compatible endpoint.
- **NPL-object-native memory (`(npl agent memory)`)**: Thread-safe store holding arbitrary NPL objects (lists, vectors, bytevectors, alists, symbols) with tags, versioning, deep snapshots, and system-context projection.
- **Capability-isolated NPL Code Mode (`(npl agent tools)`)**: Native `npl_eval` tool evaluating S-expressions inside a frozen R7RS `(environment ...)` with persistent `letrec*` session bindings, alongside memory tools and workspace-scoped filesystem tools.
- **Virtual-thread scheduler (`(npl agent scheduler)`)**: Bounded-concurrency scheduler over `(npl thread virtual)` + `(npl atomic)` supporting `scheduler-spawn`, `task-join`, `scheduler-map`, `scheduler-race`, and parallel `tool_calls`.
- **Delimited-continuation HITL (`(npl agent runtime)`)**: Approval-gated tools suspend via `(npl control shift-reset)` and return an `<agent-interrupt>` that can be resumed with `'approve`, `'deny`, or `'(override . value)`.
- **Portable session images (`(npl agent image)`)**: Secret-safe S-expression dump/load (`agent-dump-image` / `agent-load-image`) preserving conversation transcript, NPL object memory, Code Mode bindings, and checkpoints across machines.

## Prerequisites

- An unmodified installation or build of `npl` (`npl`, `nplc`, `npli`). No native build step or external dependencies are needed.

## Test & Run

```bash
# Run the full 10-test end-to-end suite (includes a local mock OpenAI HTTP/1.1 server)
npl --locked test

# Run the demo in built-in mock mode (no API key required)
npli -I lib examples/agent-demo.scm

# Run the demo against a real OpenAI-compatible endpoint
OPENAI_API_KEY=sk-... \
OPENAI_BASE_URL=https://api.openai.com/v1 \
OPENAI_MODEL=gpt-4o-mini \
npli -I lib examples/agent-demo.scm "Compute the first 10 Fibonacci numbers in NPL and store them in memory."
```

## Quick Example

```scheme
(import (scheme base) (scheme process-context) (npl agent))

(define cfg (make-openai-config "https://api.openai.com/v1"
                                (get-environment-variable "OPENAI_API_KEY")
                                "gpt-4o-mini"))
(define ag (make-agent cfg))

(memory-put! (agent-memory ag) 'seed '(1 2 3) '(init))
(display (agent-run! ag "Double every number in seed using npl_eval."))

;; Save portable session image (API key is never written to disk)
(agent-dump-image ag "session.nplimg")

;; Restore on another machine and continue
(define ag2 (agent-load-image "session.nplimg"
                              (get-environment-variable "OPENAI_API_KEY")))
(display (agent-run! ag2 "What is in memory now?"))
```
