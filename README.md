# Chatbot REPL Interface

This document describes the core top-level functions used to interact with the Common Lisp Chatbot environment from the REPL, as well as how to configure persistent personas.

## Quick Chat Functions

The most common way to interact with the chatbot is using the `chat` function.

### `chat`

Sends a prompt to the active conversation and returns the response string.

**Basic Usage:**
```commonlisp
(chat "Hello, who are you?")
```

**Keyword Arguments:**
* `:conversation` - Target a specific conversation object instead of the default active conversation.
* `:file` / `:files` - Attach local files or remote URLs to the prompt.
* `:temperature` / `:top-p` - Override the sampling parameters for this specific turn.
* `:callback` - Provide a function to receive text tokens as they stream in real-time.

### Talking and evaluating at the same prompt

In SLY's REPL (after `(chatbot:install-slynk-mrepl-hook)`) and in the DJOS listener, you can mix Lisp with plain text:

- **Plain text** goes to `chat`. That means several words, or one word that isn't a bound variable, starting with an ordinary character rather than Lisp syntax such as `(`, `'`, `#` or `:`.
- **Anything else** is evaluated as usual, and also recorded in the default conversation: the form as your message, its printed values as the reply. If the evaluation enters the debugger, the error message is the reply.

So you can evaluate something and then ask "why did that fail?". Nothing is recorded without a default conversation, and each value or error is cut to `chatbot::*repl-value-max-length*` characters. The next message sends the recorded turns to the model's provider, so avoid printing secrets.

Another REPL can do the same by evaluating through `(chatbot:call-with-repl-recording form thunk)`.

### `new-chat`

Creates a fresh conversation state. Useful when you want to clear the history without loading a specific persona.

**Basic Usage:**
```commonlisp
(new-chat :backend :gemini :model "gemini-pro-latest")
```

```commonlisp
(setf (current-default-conversation) (new-chat :backend :gemini :model "gemini-pro-latest"))
```

## Persona Configuration

A "persona" is a persistent configuration that defines a chatbot's backend, model, system instructions, and optional tools. Personas are stored in your home directory under `~/.Personas/`.

### Directory Structure

To create a persona named `MyPersona`, create the following directory structure:

```
~/.Personas/MyPersona/
    config.lisp
    system-instructions.md (or system-instructions)
```

### `config.lisp`

This file contains a single Lisp property list (plist) defining the persona's settings.

**Example `config.lisp`:**
```commonlisp
(:backend :gemini
 :model "gemini-pro-latest"
 :temperature 0.7
 :enable-filesystem-tools t
 :enable-eval t
 :enable-web-tools t)
```

Optional `:thinking-level` (`:low`, `:medium` or `:high`) sets how much the model may think before it answers. A lower level answers sooner, but may do worse on hard questions. Only the `:google` backend (`:googleapi :google-api`) sends it, and the model must support Gemini's `thinkingLevel`. Without it, the provider's default applies. `new-chat` takes the same `:thinking-level` argument, and `(setf (chatbot::chatbot-thinking-level bot) :low)` changes a live chatbot.

Every chatbot has the built-in tools `getCurrentTime`, `convertTime` and `getTimeAgo`, which need no MCP server and no approval. They take IANA time zone names, and a zone that is left out is this machine's own. The rules of the zones are in `src/tools/tzdata.zi`, a copy of IANA's database. Governments change them several times a year; to update them, replace the file with <https://data.iana.org/time-zones/tzdb/tzdata.zi> and restart Lisp.

Every chatbot also has the built-in tool `sequentialThinking`, with which the model thinks a problem through one step at a time. Each thought is logged as `[THOUGHT 2/5] ...`, and `(chatbot::chatbot-thoughts bot)` returns those of a chatbot, the latest first, up to `chatbot::*maximum-retained-thoughts*` (1000). They are not saved in checkpoints.

Every chatbot has a knowledge graph of entities, observations about them and relations between them, with the built-in tools `create_entities`, `create_relations`, `add_observations`, `delete_entities`, `delete_observations`, `delete_relations`, `search_nodes` and `open_nodes`. A persona's graph is the `memory.json` in its directory (an empty file will do to start one). Chatbots without one share `~/.chatbot/data/memory.json`. The file has one JSON record to a line, in the format of the MCP server `@modelcontextprotocol/server-memory`, which these tools replace: if your MCP configuration still has that server, remove it.

Optional `:enable-shell t` enables the built-in `shell`, `powershell` and `python` tools, which run a command in the system shell, in PowerShell, or with the Python interpreter (`args` is its argument list, e.g. `["-c", "print(1)"]`) and return its output and exit code. Each call asks the user for approval. A call is killed after `chatbot::*command-tool-timeout-seconds*` (120), or after its own `timeoutSeconds` argument, up to `chatbot::*command-tool-maximum-timeout-seconds*` (600); `gitCall` has the same limits. Standard output and error output longer than `chatbot::*command-tool-maximum-output-bytes*` (20000 each) lose their middle. `chatbot::*powershell-program*` selects the PowerShell executable (default `"pwsh"`, PowerShell 7; use `"powershell"` for Windows PowerShell 5.1), and `chatbot::*python-program*` the Python interpreter (default `"python"`).

On DJOS, `:enable-shell t` also enables the `busybox` tool while DJOS's Linux disk is mounted and has `/linux/bin/busybox` (`chatbot::*busybox-program*`). It runs BusyBox on `args`, e.g. `["ls", "-l", "/data"]`, with the same approval and time limits. It is the only one of these tools that works there. A call that writes more than `chatbot::*busybox-maximum-captured-characters*` (1 MiB) is killed.

With `--delegate` right after the command name, e.g. `["ls", "--delegate", "-l", "/data"]`, the output of `busybox` is the reply to the prompt: the turn ends, and the model is not called again. A failure or an empty output is noted in brackets. The history shows the call, a note as its result, and the output as the model's message (with the Gemini Interactions API, only the output, and the next turn starts a new interaction). A call that is denied or cannot start goes back to the model as usual.

Optional `:enable-narc-type t` enables the built-in `narcType` tool, which types text on the Narc machine's keyboard through the V-Bridge (BLE Nordic UART, `K:` commands). Each call asks the user for approval; newlines press Enter (`C:ENTER`); text must be printable ASCII. It needs Python with `bleak` and uses `src/tools/narc_ble_send.py`, which starts a background session daemon that keeps one BLE connection open (PING/PONG keepalive every 5 s, automatic reconnect, exits after 30 idle minutes; `--one-shot` disables it, `--stop-daemon` stops it; the dongle advertises the `KEEPALIVE` capability and releases held keys when the host disconnects) (override via `*narc-ble-script*` / `*narc-python*`). Arguments: `text`, `pressEnter` (default true), `delayMs` (0-1000, default 50). The companion `narcChord` tool (same flag, no per-call approval) presses shortcuts and special keys from names such as `"ctrl+c"`, `"alt+tab"`, `"gui+r"` or `"escape"` (up to 6 keys), sending the firmware's native `C:NAME+NAME` command with adafruit_hid Keycode names (e.g. `C:CAPS_LOCK+A`). `narcPress` / `narcRelease` (`key`: a name like `"shift"` or `"down_arrow"`, or a numeric HID keycode) keep a held-key set and send it as a raw `X:` report each time (held keys autorepeat on the Narc until released), and `narcReleaseAll` sends the all-zero report. `narcRawHid` (`report`: eight hex bytes or an array of 8 integers) sends an exact 8-byte HID report as `X:<16 hex digits>`. `narcClick` (`x` 0-1919, `y` 0-1079, optional `button` `"left"`/`"right"`/`"middle"`/`"none"`, `clicks` 1-3) moves the absolute pointer with the firmware's `A:x,y,buttons` command and sends a press/release report pair per click; `"none"` only moves the pointer. `narcCalibrate` (`screenWidth`, `screenHeight`, `screenXOffset`, `screenYOffset`) sends the firmware's `S:` command to tune the absolute pointer (`hid = pixel / (size - 1) * 32767 + offset`, offsets in raw HID units); its description contains a calibration protocol (move with `narcClick` `"none"`, read the pointer with `narcPeek`, correct offsets and scale, repeat). The Narc runs a Dvorak layout, so `narcType`, `narcChord`, `narcPress` and `narcRelease` translate characters and key names to the physical QWERTY keys before sending (see `*narc-keyboard-layout*` and the mapping strings in `src/tools/narc.lisp`; set it to `:qwerty` to disable). The Narc also swaps Caps Lock and Control, so the names `ctrl`/`control` send the physical Caps Lock key and `capslock` sends left Control (set `*narc-swap-caps-lock-and-control*` to nil to disable). `narcRawHid` reports and numeric keycodes are physical and never translated.

The sender requires the matching `code.py` installed on the V-Bridge. It waits for the bridge to finish each command and pauses for `delayMs` after each acknowledgement. Firmware that reports the `PACED` capability in its handshake holds each key down for 8 ms and then waits 8 ms after release; with that firmware, the sender merges adjacent typing commands into 24-character batches. With older firmware, it sends each character separately (`*narc-type-chunk-size*` is 1). An acknowledgement confirms that the bridge sent the HID reports, not that the target application received them; failed or unacknowledged commands are not retried automatically.

`narcPeek` captures the Narc's screen from the PC's capture card (Elgato 4K X), 1920x1080. On Windows it runs `*narc-grab-script*`, which has PotPlayer save the frame it is showing. On DJOS (`:djos` in `*features*`) it reads the card itself with DJOS's driver; there the PC must share the card (DJOS's `go-qemu.ps1`, `go-hyperv.ps1` or `-LendUsb`), and no Windows program, PotPlayer included, may have it open.

With the Google `generateContent` backend, `narcPeek` screenshots are sent to the model as images. When a new `narcPeek` result arrives, earlier `narcPeek` images in the conversation history are replaced with the text `[narcPeek image]`, so only the latest screenshot stays in context (see `*superseded-tool-media-names*` in `src/backends/backend-google.lisp`). OpenAI-compatible backends store only a text placeholder for images. Gemini Interactions keeps tool results on the server, so earlier images there cannot be removed.

### `system-instructions.md`

This file contains the plain text Markdown instructions that tell the AI who it is and how to behave.

### `handshake.md` (optional, Google `generateContent`)

For a short first greeting such as `Hey, you there?` or `Hi MyPersona!`, a
nonblank `handshake.md` beside the system instructions **replaces** them for
that reply only. Keep it self-contained: include the persona's name, voice,
and any boundaries that must apply even during a greeting.

The greeting skips tools, the full prompt cache, diary and memory retrieval,
and background fact-card generation. Both messages stay in history. The next
turn uses the full persona, as does a first message with a task, attachment,
extra prompt instructions, or pending inbox messages. Omit `handshake.md` to
use the normal request on every turn.

A persona with `handshake.md` also starts with its tools deferred: requests
declare only `queryMemory` and `loadTools`, whose description names the
others. When the model calls `loadTools` (or any tool it was not yet given),
the rest of that turn and every later one declare the full set. The state is
read from the conversation's history; subordinates and planners always get
the full set.

### Generating personas

`random-persona-spec` samples (or accepts explicitly) persona traits: gender, verbosity, sarcasm, education, social class, region, era, temperament, humor, quirks, `:swearing` (0 "Oh Sugar!" … 5 "Son-of-a-goddam-fucking-bitch!") and `:flirting` (0 none, the default … 3 PG-13+). `generate-persona!` then asks an LLM for each section (one-shot prompted) and writes `~/.Personas/<Name>/system-instructions.md` and a minimal `config.lisp`. Fixed boundary text keeps every generated persona in character and within built-in guidelines.

```lisp
(generate-persona! (random-persona-spec :seed 42 :swearing 5 :flirting 0)
                   :backend :gemini)   ; add :force-p t to overwrite
```

`persona-wizard` is a guided questionnaire that builds the spec interactively: how to address you, the persona's name, a one-line concept ("a goth chick", "a stuffy British butler"), and an adult age (21–121, `indeterminate`, or a descriptive string for ancient non-humans — never a child). The concept selects an archetype whose traits become the defaults for the follow-up questions (non-human concepts skip education/class and ask where they come from), and it ends by eliciting a quirk. `(persona-wizard :generate-p t)` offers to generate the files afterwards.

## Persona Memory (the Vector Store)

Google personas recall diary entries, memories and past turns by meaning. The embeddings live in a vector store written in Lisp, the separate system [`vector-db`](https://github.com/jrm-code-project/vector-db), which ASDF must be able to find; nothing needs to be running besides the chatbot. Each persona has up to four collections: `<Name>_Diary`, `<Name>_Memory`, `<Name>_Facts` and `<Name>_Skills`.

The store is the directory `~/.chatbot/data/vectors/`, or whatever `CHATBOT_VECTOR_STORE_DIR` names. To back it up, copy the directory. Several chatbot processes can use it at once.

```commonlisp
(store-list-collections (current-vector-store))
(store-get (current-vector-store) "V_Memory" :where '((:entity . "V")) :limit 5)
(store-query (current-vector-store) "V_Diary" (list (string->embedding-vector "a rainy day" :model "gemini-embedding-2"))
             :n-results 3)
```

The filters `:where` and `:where-document` use ChromaDB's operators (`$gt`, `$in`, `$or`, `$contains`, ...). When an operation fails, it logs a warning and returns `NIL` and `:error`. `*diary-relevance-threshold*` and `*memory-relevance-threshold*` limit how distant a recalled entry may be.

### Importing from ChromaDB

Earlier versions kept this data on a ChromaDB server. With that server running:

```
sbcl --non-interactive --load import-chromadb.lisp
```

This only reads from the server, and skips records that are already in the store, so it can be repeated. The client and `import-chromadb!` are a separate system, `chatbot/chromadb`; the chatbot does not load it.

## Interacting with Personas

### `new-chat-persona`

Loads a persona from the `~/.Personas/` directory and creates a new conversation using its configuration.

**Basic Usage:**
```commonlisp
(setf (current-default-conversation) (new-chat-persona "MyPersona"))
```

Once loaded, subsequent calls to `chat` will automatically route to this newly instantiated persona conversation unless overridden.

### The Sandbox Registry (Optional)

You can also spawn personas into a named registry for easy multi-agent or background tasking.

* **`spawn-persona`**: Loads a persona and binds it to a specific registry name.
* **`list-personas`**: Lists all active personas in the registry.
* **`remove-persona`**: Removes a persona from the registry.

## Advanced Orchestration

### `round-robin-chat`

Passes a prompt sequentially to a configured list of participants, allowing multiple personas to weigh in on the same conversation thread.

### `run-arena`

Forces multiple personas to debate or respond to *each other's* outputs for a specified number of rounds.
