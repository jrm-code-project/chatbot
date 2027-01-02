;;;; chatbot.asd

(defsystem "chatbot"
  :description "A chatbot framework for building conversational agents"
  :author "Joe Marshall <eval.apply@gmail.com>"
  :license "MIT"
  :depends-on ("alexandria"
               "cl-json"
               "cl-ppcre"
               "dexador"
               "fold"
               "function"
               "google"
               "jsonx"
               "local-time"
               "named-let"
               "series"
               "str"
               "trivial-timeout"
               "uiop"
               "vector-db")
  :weakly-depends-on ("llambda")
  :in-order-to ((test-op (test-op "chatbot/tests")))
  :components
  ((:module "src"
    :pathname "src/"
    :components
    ((:file "package"            :pathname "core/package")
     (:file "backend-registry"   :pathname "core/backend-registry" :depends-on ("package"))
     (:file "data"               :pathname "core/data" :depends-on ("package"))
     (:file "checkpoint-schema"  :pathname "core/checkpoint-schema" :depends-on ("package" "data" "json-utils"))
     (:file "agentic-directives" :pathname "core/agentic-directives" :depends-on ("package"))
     (:file "provider-config"    :pathname "core/provider-config" :depends-on ("package"))
     (:file "tool-approval"      :pathname "core/tool-approval" :depends-on ("package"))
     (:file "mcp-vars"           :pathname "mcp/mcp-vars" :depends-on ("package"))
     (:file "process-globals"    :pathname "core/process-globals" :depends-on ("package"))
     (:file "runtime-context"    :pathname "core/runtime-context" :depends-on ("package" "data" "provider-config" "tool-approval"))
     (:file "chatbot-lifecycle"  :pathname "core/chatbot-lifecycle" :depends-on ("package" "data" "provider-config" "runtime-context"))
     (:file "vars"               :pathname "core/vars" :depends-on ("package" "data" "agentic-directives" "provider-config" "tool-approval" "mcp-vars" "process-globals" "runtime-context" "chatbot-lifecycle"))
    (:file "json-utils"         :pathname "utils/json-utils" :depends-on ("package"))
    (:file "source-utils"       :pathname "utils/source-utils" :depends-on ("package"))
     (:file "logging"            :pathname "utils/logging" :depends-on ("package" "vars"))
    (:file "chat-routing"       :pathname "core/chat-routing" :depends-on ("package" "vars" "data" "logging"))
    (:file "chat-entry"         :pathname "core/chat-entry" :depends-on ("package" "vars" "data" "chat-routing"))
    (:file "repl-recording"     :pathname "core/repl-recording" :depends-on ("package" "vars" "data" "chat-routing" "chat-entry"))
    (:file "inbox-polling"      :pathname "core/inbox-polling" :depends-on ("package" "vars" "data" "logging"))
    (:file "http-utils"         :pathname "utils/http-utils" :depends-on ("package" "vars" "logging"))
    (:file "text-to-speech"     :pathname "utils/text-to-speech" :depends-on ("package" "vars" "logging" "http-utils" "json-utils" "inbox-polling"))
     (:file "lisp-vector-store"  :pathname "utils/lisp-vector-store" :depends-on ("package" "data" "provider-config" "runtime-context" "logging"))
     (:file "text-utils"         :pathname "utils/text-utils" :depends-on ("package" "json-utils"))
     (:file "builtin-tools"      :pathname "mcp/builtin-tools" :depends-on ("package" "data"))
     (:file "mcp-dispatch"       :pathname "mcp/mcp-dispatch" :depends-on ("package" "vars" "data" "json-utils" "builtin-tools"))
     (:file "tool-registry"      :pathname "mcp/tool-registry" :depends-on ("package" "vars" "data" "json-utils" "builtin-tools" "mcp-dispatch"))
     (:file "mcp"                :pathname "mcp/mcp" :depends-on ("package" "vars" "data" "json-utils" "builtin-tools" "tool-registry"))
     (:file "mcp-lifecycle"      :pathname "mcp/mcp-lifecycle" :depends-on ("package" "vars" "data" "mcp"))
     (:file "mcp-config"         :pathname "mcp/mcp-config" :depends-on ("package" "vars" "data" "json-utils" "mcp-lifecycle"))
     (:file "mcp-startup"        :pathname "mcp/mcp-startup" :depends-on ("package" "vars" "data" "mcp-config"))
     (:file "builtin-dispatch"   :pathname "mcp/builtin-dispatch" :depends-on ("package" "mcp"))
     (:file "tool-arguments"     :pathname "mcp/tool-arguments" :depends-on ("package" "mcp"))
     (:file "filesystem-tools"   :pathname "mcp/filesystem-tools" :depends-on ("package" "vars" "data" "json-utils" "mcp" "tool-arguments"))
     (:file "chatbot-state-tools" :pathname "mcp/chatbot-state-tools" :depends-on ("package" "data" "json-utils" "mcp" "tool-arguments"))
     (:file "eval-grounding-tools" :pathname "mcp/eval-grounding-tools" :depends-on ("package" "vars" "json-utils" "mcp" "tool-arguments" "http-utils" "prompt-decoration" "facecam" "attachments"))
     (:file "git-tools"          :pathname "mcp/git-tools" :depends-on ("package" "data" "mcp" "shell-tools"))
     (:file "shell-tools"        :pathname "mcp/shell-tools" :depends-on ("package" "data" "mcp" "tool-arguments"))
     (:file "planner-minion-tools" :pathname "mcp/planner-minion-tools" :depends-on ("package" "vars" "data" "json-utils" "mcp" "tool-arguments"))
     (:file "agentic-loop-startup" :pathname "orchestration/agentic-loop-startup" :depends-on ("package" "vars" "data"))
     (:file "agentic-loop-state" :pathname "orchestration/agentic-loop-state" :depends-on ("package" "vars" "data" "logging" "agentic-loop-startup"))
     (:file "agentic-loop-worker" :pathname "orchestration/agentic-loop-worker" :depends-on ("package" "vars" "data" "logging" "agentic-loop-state"))
     (:file "agentic-loop-monitor" :pathname "orchestration/agentic-loop-monitor" :depends-on ("package" "vars" "data" "logging" "agentic-loop-state" "agentic-loop-worker"))
     (:file "agentic-loop-tools" :pathname "mcp/agentic-loop-tools" :depends-on ("package" "vars" "data" "mcp" "tool-arguments" "agentic-loop-worker"))
     (:file "builtin-registrations" :pathname "mcp/builtin-registrations" :depends-on ("package" "vars" "data" "json-utils" "builtin-dispatch" "mcp" "tool-arguments" "filesystem-tools" "chatbot-state-tools" "eval-grounding-tools" "git-tools" "shell-tools" "planner-minion-tools" "agentic-loop-worker" "agentic-loop-tools" "time-tools" "thinking-tools" "knowledge-graph-tools"))
     (:file "tool-execution"     :pathname "mcp/tool-execution" :depends-on ("package" "vars" "data" "json-utils" "builtin-tools" "builtin-dispatch" "mcp-dispatch" "tool-registry" "mcp" "tool-arguments" "filesystem-tools" "chatbot-state-tools" "eval-grounding-tools" "git-tools" "shell-tools" "planner-minion-tools" "agentic-loop-worker" "agentic-loop-tools" "builtin-registrations" "lisp-vector-store"))
     (:file "attachment-paths"   :pathname "attachments/attachment-paths" :depends-on ("package" "vars"))
     (:file "attachment-mime"    :pathname "attachments/attachment-mime" :depends-on ("package"))
     (:file "prompt-decoration"  :pathname "prompts/prompt-decoration" :depends-on ("package" "data" "lisp-vector-store"))
     (:file "request-history"    :pathname "prompts/request-history" :depends-on ("package" "data" "prompt-decoration"))
     (:file "attachments"        :pathname "attachments/attachments" :depends-on ("package" "attachment-paths" "attachment-mime"))
     (:file "payloads"           :pathname "payloads/payloads" :depends-on ("package" "data" "json-utils" "mcp" "attachments" "prompt-decoration" "request-history"))
     (:file "openai-payloads"    :pathname "payloads/openai-payloads" :depends-on ("package" "data" "mcp" "attachments" "prompt-decoration" "request-history" "payloads"))
     (:file "google-payloads"    :pathname "payloads/google-payloads" :depends-on ("package" "data" "mcp" "attachments" "prompt-decoration" "request-history" "payloads"))
     (:file "gemini-payloads"    :pathname "payloads/gemini-payloads" :depends-on ("package" "data" "mcp" "attachments" "prompt-decoration" "request-history" "payloads"))
     (:file "personas"           :pathname "personas/personas" :depends-on ("package" "logging" "lisp-vector-store" "knowledge-graph"))
     (:file "conversation-constructors" :pathname "core/conversation-constructors" :depends-on ("package" "vars" "data" "logging"))
     (:file "fact-cards"         :pathname "core/fact-cards" :depends-on ("package" "vars" "data" "logging" "runtime-context" "provider-config" "lisp-vector-store" "prompt-decoration" "request-history" "payloads" "conversation-constructors"))
     (:file "persona-spec"       :pathname "personas/persona-spec" :depends-on ("package"))
     (:file "persona-generator"  :pathname "personas/persona-generator" :depends-on ("package" "personas" "persona-spec" "conversation-constructors" "chat"))
     (:file "persona-wizard"     :pathname "personas/persona-wizard" :depends-on ("package" "persona-spec" "persona-generator"))
     (:file "conversation-persistence"  :pathname "core/conversation-persistence"  :depends-on ("package" "vars" "data" "logging" "checkpoint-schema" "personas" "mcp" "request-history" "conversation-constructors" "text-to-speech" "fact-cards"))
     (:file "conversation-compression"  :pathname "core/conversation-compression"  :depends-on ("package" "vars" "data" "logging" "conversation-constructors" "conversation-persistence"))
     (:file "turn-runner"        :pathname "backends/turn-runner" :depends-on ("package" "vars" "data" "request-history" "tool-execution"))
     (:file "google-caching"     :pathname "backends/google-caching" :depends-on ("package" "vars" "data" "logging" "http-utils" "google-payloads" "conversation-compression"))
     (:file "backend-gemini"     :pathname "backends/backend-gemini" :depends-on ("package" "backend-registry" "vars" "data" "logging" "http-utils" "text-utils" "payloads" "gemini-payloads" "mcp" "tool-execution" "turn-runner"))
     (:file "backend-openai"     :pathname "backends/backend-openai" :depends-on ("package" "backend-registry" "vars" "data" "http-utils" "text-utils" "payloads" "openai-payloads" "mcp" "tool-execution" "turn-runner" "fact-cards"))
     (:file "backend-google"     :pathname "backends/backend-google" :depends-on ("package" "backend-registry" "vars" "data" "logging" "http-utils" "payloads" "google-payloads" "google-caching" "mcp" "tool-execution" "turn-runner" "fact-cards"))
     (:file "chat"               :pathname "core/chat" :depends-on ("package" "backend-registry" "vars" "data" "attachments" "prompt-decoration" "conversation-compression" "chat-entry" "repl-recording" "inbox-polling" "backend-gemini" "backend-openai" "backend-google"))
     (:file "backend-llambda-loader" :pathname "backends/backend-llambda-loader" :depends-on ("chat"))
     (:file "test-runner"        :pathname "core/test-runner" :depends-on ("package"))
     (:file "round-robin"        :pathname "orchestration/round-robin" :depends-on ("package" "data" "attachments" "prompt-decoration" "text-utils" "chat"))
     (:file "sandbox-personas"   :pathname "orchestration/sandbox-personas" :depends-on ("package" "data" "conversation-compression" "prompt-decoration" "text-utils" "chat"))
     (:file "prompt-tools"       :pathname "tools/prompt-tools" :depends-on ("package" "vars" "chat" "attachment-paths"))
     (:file "screenshot-tools"   :pathname "tools/screenshot-tools" :depends-on ("package" "attachment-paths" "chat"))
     (:file "facecam"            :pathname "tools/facecam" :depends-on ("package"))
     (:file "narc"               :pathname "tools/narc" :depends-on ("package" "attachment-paths" "chat" "facecam"))
     (:file "time-zones"         :pathname "tools/time-zones" :depends-on ("package"))
     (:file "time-tools"         :pathname "tools/time-tools" :depends-on ("package" "json-utils" "mcp" "tool-registry" "tool-arguments" "time-zones"))
     (:file "thinking-tools"     :pathname "tools/thinking-tools" :depends-on ("package" "data" "logging" "json-utils" "mcp" "tool-registry" "tool-arguments"))
     (:file "knowledge-graph"    :pathname "tools/knowledge-graph" :depends-on ("package" "json-utils"))
     (:file "knowledge-graph-tools" :pathname "tools/knowledge-graph-tools" :depends-on ("package" "vars" "data" "json-utils" "mcp" "tool-registry" "tool-arguments" "knowledge-graph"))
     (:file "news-tools"         :pathname "tools/news-tools" :depends-on ("package" "chat"))))))

(defsystem "chatbot/chromadb"
  :description "A ChromaDB client, and an importer from ChromaDB into the chatbot's own vector store"
  :depends-on ("chatbot")
  :components
  ((:module "chromadb"
    :pathname "src/chromadb/"
    :serial t
    :components
    ((:file "chromadb")
     (:file "chroma-store")
     (:file "import")))))

(defsystem "chatbot/tests"
  :description "FiveAM test suite for the Chatbot framework"
  :depends-on ("chatbot" "chatbot/chromadb" "fiveam")
  :perform (test-op (operation component)
            (declare (ignore operation component))
            (unless (funcall (find-symbol "RUN-ALL-TESTS" "CHATBOT"))
              (error "Chatbot test suite failed.")))
  :components
  ((:module "tests"
    :pathname "tests/"
    :components
    ((:file "tests")
     (:file "tests-payloads"    :depends-on ("tests"))
     (:file "tests-runtime"     :depends-on ("tests"))
     (:file "tests-round-robin" :depends-on ("tests"))
     (:file "tests-sandbox"     :depends-on ("tests"))
     (:file "tests-openai"      :depends-on ("tests"))
     (:file "tests-google"      :depends-on ("tests"))
     (:file "tests-personas"    :depends-on ("tests"))
     (:file "tests-persona-generator" :depends-on ("tests"))
     (:file "tests-persona-wizard" :depends-on ("tests"))
     (:file "tests-mcp"         :depends-on ("tests"))
     (:file "tests-agentic-loops" :depends-on ("tests"))
     (:file "tests-chromadb"     :depends-on ("tests"))
     (:file "tests-vector-store" :depends-on ("tests" "tests-fact-cards"))
     (:file "tests-tts"          :depends-on ("tests"))
     (:file "tests-time"         :depends-on ("tests"))
     (:file "tests-thinking"     :depends-on ("tests"))
     (:file "tests-knowledge-graph" :depends-on ("tests"))
     (:file "tests-turns"        :depends-on ("tests"))
     (:file "tests-repl"         :depends-on ("tests" "tests-turns"))
     (:file "tests-fact-cards"   :depends-on ("tests"))))))
