# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

`.github/copilot-instructions.md` holds a longer version of the architecture notes below. Keep the two in step when either changes.

## Commands

This is a Common Lisp ASDF system (`chatbot`) that assumes SBCL and Quicklisp. Run these from the repository root:

| Task | Command |
| --- | --- |
| Load the system | `sbcl --non-interactive --eval '(require :asdf)' --eval '(asdf:load-system :chatbot)'` |
| Run all tests | `sbcl --non-interactive --load run-tests.lisp` (exits 0/1), or `--eval '(asdf:test-system :chatbot)'` |
| Run one FiveAM test | `sbcl --non-interactive --eval '(require :asdf)' --eval '(asdf:load-system "chatbot/tests")' --eval '(fiveam:run! (quote chatbot::test-default-conversation))'` |
| V-Bridge firmware/sender tests (no hardware needed) | `python tests/device/test_narc_bridge.py` |
| Real-device Narc tests (these type on a real machine; never run them unprompted) | see the header of `tests/device/narc-device-tests.lisp` |

- `chatbot/tests`'s `test-op` calls `chatbot::run-all-tests`, so a passing ASDF run and a passing `run-all-tests` mean the same thing.
- There is one test file per subsystem in `tests/`. Some of these files are over 100 KB, so read `TECHNICAL_DEBT.md` before you add much to one.
- `tests/device/` is not part of `chatbot/tests`.
- `vector-db` is a sibling repository (`../vector-db`) that ASDF must be able to find.
- Some dependencies (`function`, `google`, `jsonx`, `series`, `cl-chroma`, etc.) are local checkouts in the repository root and are not in git.

## Layout

- `chatbot.asd` defines three systems. Runtime code goes in `chatbot` (`src/`), tests go in `chatbot/tests` (`tests/`), and the ChromaDB client and importer are `chatbot/chromadb` (`src/chromadb/`), which the runtime must not depend on; don't mix them. A new file needs explicit `:depends-on` edges in `chatbot.asd`.
- `code.py` and `boot.py` are CircuitPython firmware for the V-Bridge, a BLE-to-USB-HID dongle. `src/tools/narc_ble_send.py` is the host-side BLE sender and session daemon that `src/tools/narc.lisp` drives. The README documents the wire protocol (`K:`, `C:`, `X:`, `A:`, `S:` commands, capability handshake such as `PACED`/`KEEPALIVE`). A firmware change and a sender change must stay compatible with each other.
- `README.md` documents the REPL-facing API: `chat`, `new-chat`, `new-chat-persona`, persona generation and the wizard, the sandbox registry, `round-robin-chat` and `run-arena`. It also documents the persona format, `~/.Personas/<Name>/config.lisp` plus `system-instructions.md`.

## Architecture

- **Data model** (`src/core/data.lisp`): `chatbot` and `conversation` are made of small component classes (identity, llm-config, tool-config, mcp-state, history, cache-state, swp-state, metrics, …). Forwarding accessors such as `chatbot-model` and `conversation-messages` are the stable API. Use explicit `defclass`/`defstruct` types for new core data, not plists/alists. This is an enforced direction.
- **Runtime context**: there are no ambient globals for the default conversation or the startup chatbot. A `runtime-context` carries HTTP functions, API-key lookup, logging, timeouts, the MCP config path, worker registries and the active conversation. `define-runtime-context-accessor` in `src/core/vars.lisp` generates `current-*` accessors (for example `(current-default-conversation)`). Each one resolves through `*active-runtime-context*` / `*default-runtime-context*`.
- **Chat call path**:
  1. `chat` (`core/chat.lisp`) calls `chat-entry.lisp`, which binds the context and the active conversation.
  2. `chat-routing.lisp` resolves the target conversation. In Planning Mode it reroutes the input to a planner minion.
  3. `dispatch-chat-turn` looks up the backend in the pluggable registry (`core/backend-registry.lisp`, `register-chat-backend`). The backends are `:gemini` (Interactions API, server-side state via `conversation-interaction-id`, SSE, explicit `cachedContents` caching), `:openai`/`:lm-studio`/`:grok` (which rebuild history every turn) and `:google` (non-streaming `generateContent`).
  4. All backends share `backends/turn-runner.lisp` (`run-provider-turn-loop`), which normalizes outcomes to `:final` / `:tools` / `:retry`. Provider files only build and parse payloads.
- **REPL input as turns** (`src/core/repl-recording.lisp`): `call-with-repl-recording` records a form and its values, or the error that enters the debugger, as one turn of the default conversation. SLY's listener uses it through `install-slynk-mrepl-hook`, which also sends prose to `chat`; the DJOS listener finds it by name, so keep its name and arguments. A `chat` inside the form is not recorded twice (`call-noting-repl-chat`), and a recorded turn clears a `:gemini` conversation's interaction id, so that the next request sends the whole history.
- **Tools**: tool calls recurse until the model gives a final answer or the depth reaches `+max-chatbot-tool-recursion-depth+` (`src/prompts/request-history.lisp`). `execute-chatbot-tool` (`mcp/tool-execution.lisp`) dispatches tool calls:
  - Built-in tools: `define-builtin-tool` in `builtin-dispatch.lisp`, name→handler bindings in `builtin-registrations.lisp`, and implementations in domain files such as `filesystem-tools`, `eval-grounding-tools`, `git-tools`, `shell-tools`, `planner-minion-tools` and `src/tools/*.lisp`. The time tools (`src/tools/time-tools.lisp`) get the zone rules from IANA's `src/tools/tzdata.zi` through `time-zones.lisp`, not from LOCAL-TIME, whose copy is out of date. The knowledge graph tools (`knowledge-graph-tools.lisp`) change `memory.json` through `update-graph!` in `knowledge-graph.lisp`, which locks the file, replaces it in one step and keeps every line that it does not have to change. Write JSON there with `json-text`, not CL-JSON, which escapes everything beyond ASCII.
  - Remote MCP JSON-RPC tools.

  A tool that returns a `delegated-tool-result` ends the turn with that text as the reply (`provider-tool-call-results` in `backends/turn-runner.lisp`; busybox's `--delegate`).

  `tool-registry.lisp` merges the two sources. Post-execution side effects go through `*tool-after-execution-hooks*`. Persona config flags (`:enable-filesystem-tools`, `:enable-eval`, `:enable-web-tools`, `:enable-narc-type`, …) turn tool groups on. The `eval` tool and `narcType` ask for approval on every call.
- **MCP**:
  - `mcp/mcp.lisp` is the client core.
  - `mcp-lifecycle.lisp` manages subprocesses, which the context's `resource-supervisor` tracks.
  - `mcp-config.lisp` parses an **s-expression** config (not JSON); see `mcp-config.lisp` at the root.
  - `initialize-startup-chatbot` is idempotent and shares its servers.
- **Orchestration** (`src/orchestration/`):
  - Agentic loops are autonomous worker threads. Their code is split into startup, state, worker and monitor files, and they support approval pause/resume and watchdog restarts.
  - `round-robin.lisp` and `run-arena` handle multi-persona exchanges.
  - `sandbox-personas.lisp` is the name-keyed persona registry.
- **Vector store**: diary, memory, fact card and skill embeddings go through the `store-*` generic functions of the system `vector-db` (a repository of its own, beside this one), called on `(current-vector-store)`. The default is a `lisp-vector-store` with its files under `~/.chatbot/data/vectors/`; `utils/lisp-vector-store.lisp` chooses the directory and gives `vector-db` the chatbot's logging and embedding functions. DJOS relies on that component's name. Operations log errors and return `(values nil :error)`; they do not signal. The runtime has no ChromaDB dependency: the REST client, its `chroma-store` adapter and `import-chromadb!` (`import-chromadb.lisp`) are in the optional system `chatbot/chromadb` (`src/chromadb/`). `run-all-tests` installs a `chroma-store` so that tests can mock the traffic and never touch the user's store; use `with-test-vector-store` for a real one. Tests of the store itself belong in `vector-db`.
- **Personas and persistence**:
  - Persona preload is *synthetic conversation history*. The sources are `config.lisp`, system instructions, `compressed-memory.txt`/`memory.json`, and diary files from `CompressedDiary/` or `Diary/`. A persona's `memory.json` is also its knowledge graph, and it recalls from the vector store.
  - Checkpoints are JSON (`conversation-persistence.lisp`, `checkpoint-schema.lisp`).
  - `conversation-compression.lisp` replaces old history with digest messages.
  - Per-turn `:files` attachments and retrieved diary/memory text are sent for one turn and never stored in history (`decorate-live-user-input`'s second value is the form that is stored).
  - A Google persona with `handshake.md` opens compactly: a greeting sends only that file, and the tools are deferred behind `loadTools` until the model needs one (`defer-tools-p`, `google-payloads.lisp`; the state is read from history).

## Conventions

- Every source file is `(in-package "CHATBOT")`. `src/core/package.lisp` shadowing-imports `DEFUN`, `FUNCALL`, `LET*` and `MULTIPLE-VALUE-BIND` from `SERIES`, `LET`/`NAMED-LAMBDA` from `NAMED-LET`, and `COMPOSE` from `FUNCTION`. These are not the plain `CL` versions.
- Stored assistant messages (including preload) use the role `"model"`. The backend adapters normalize roles for each provider.
- Send outbound HTTP through `post-/get-/patch-/delete-web-request` (`utils/http-utils.lisp`) so that logging, secret redaction and context-resolved timeouts apply and tests can substitute fakes.
- Build tool schemas with the existing translators (`translate-mcp-tool-to-openai`, `translate-mcp-tool-to-gemini-fn`, `gemini-tool-parameters`, `make-interaction-payload`), not by hand.
- Register threads and subprocesses with a `resource-supervisor` (`register-supervised-thread` / `register-supervised-process`).
- `TECHNICAL_DEBT.md` lists current P0/P1/P2 debt and resolved items. Check it before a large refactor. `FUNCTIONAL_REFACTOR.md` describes the intended direction (immutability, pure core with an imperative shell), not the current code.
