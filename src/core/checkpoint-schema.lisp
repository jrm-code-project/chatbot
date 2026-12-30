(in-package "CHATBOT")

(defun get-string-plist-value (plist key)
  "Gets the value associated with KEY (a string) in a string-keyed PLIST."
  (loop for (k v) on plist by #'cddr
        when (string-equal k key)
        return v))

(defun persisted-state-field (state key)
  "Returns the value of KEY, a string, in STATE, a decoded checkpoint, with JSON's true as T, and its false
and null as NIL. JSONX has them decoded as objects, which all count as true. Checkpoints used to be written
with the string \"nil\" for NIL, so that string is read as NIL too."
  (let ((value (get-string-plist-value state key)))
    (cond
      ((eq value +json-true+) t)
      ((member value (list +json-false+ +json-null+ "nil") :test #'equal) nil)
      (t value))))

(defun empty-string-p (value)
  "Returns true when VALUE is the empty string."
  (and (stringp value)
       (string= value "")))

(defun persisted-message-field (msg key-kw key-str)
  "Safely retrieves a field value from MSG (supporting keyword alist, string alist, or plist).
Only falls back to plist-style traversal when MSG is not alist-shaped: an
alist whose entries are conses legitimately has no matching entry for some
keys (e.g. a message with no \"turn\" tag yet), and must not be misread as a
flat plist in that case, which would error (or silently misread content)."
  (cond
    ((and (listp msg) (every #'consp msg))
     (let ((assoc-val (or (assoc key-kw msg)
                          (assoc key-str msg :test #'string-equal))))
       (and (consp assoc-val) (cdr assoc-val))))
    ((listp msg)
     (get-string-plist-value msg key-str))
    (t nil)))

(defun persisted-backend-keyword (backend-str)
  "Returns BACKEND-STR normalized to a backend keyword."
  (if (and backend-str
           (not (empty-string-p backend-str)))
      (intern (string-upcase backend-str) "KEYWORD")
      :gemini))

(defun persisted-system-instruction-value (system-instruction)
  "Returns SYSTEM-INSTRUCTION normalized for persisted JSON state."
  (cond
    ((null system-instruction) "")
    ((stringp system-instruction) system-instruction)
    ((vectorp system-instruction) (coerce system-instruction 'list))
    (t "")))

(defun normalize-persisted-system-instruction (raw-system-instruction)
  "Returns RAW-SYSTEM-INSTRUCTION normalized for NEW-CHAT."
  (cond
    ((null raw-system-instruction) nil)
    ((empty-string-p raw-system-instruction) nil)
    ((stringp raw-system-instruction) raw-system-instruction)
    ((listp raw-system-instruction) (coerce raw-system-instruction 'vector))
    (t nil)))

(defun persisted-pathname-value (path)
  "Returns PATH normalized for persisted JSON state."
  (if path
     (namestring path)
     ""))

(defun normalize-persisted-pathname (raw-path &key directory-p)
  "Returns RAW-PATH normalized to a pathname, or NIL."
  (when (and raw-path
            (not (empty-string-p raw-path)))
    (if directory-p
       (uiop:ensure-directory-pathname raw-path)
       (pathname raw-path))))

(defun persisted-pathname-list-value (paths)
  "Returns PATHS normalized for persisted JSON state."
  (if paths
     (mapcar #'namestring paths)
     nil))

(defun normalize-persisted-pathname-list (raw-paths &key directory-p)
  "Returns RAW-PATHS normalized to a pathname list."
  (if (and raw-paths (listp raw-paths))
     (mapcar (lambda (raw-path)
               (normalize-persisted-pathname raw-path :directory-p directory-p))
             raw-paths)
     nil))

(defun normalize-persisted-system-instruction-storage-kind (raw-kind)
  "Returns RAW-KIND normalized to one canonical storage-kind keyword."
  (cond
    ((or (null raw-kind)
        (empty-string-p raw-kind))
    :transient)
    ((keywordp raw-kind)
    raw-kind)
    ((symbolp raw-kind)
    (intern (string-upcase (symbol-name raw-kind)) "KEYWORD"))
    ((stringp raw-kind)
    (intern (string-upcase raw-kind) "KEYWORD"))
    (t
    :transient)))

(defun persisted-real-value (value)
  "Returns VALUE normalized for persisted JSON state."
  (if (realp value)
     (princ-to-string value)
     nil))

(defun normalize-persisted-real-value (raw-value)
  "Returns RAW-VALUE normalized to a real number, or NIL."
  (cond
    ((null raw-value) nil)
    ((realp raw-value) (float raw-value 1.0d0))
    ((and (stringp raw-value)
         (not (empty-string-p raw-value)))
    (let ((parsed (read-from-string raw-value)))
      (when (realp parsed)
        (float parsed 1.0d0))))
    (t nil)))

(defun normalize-persisted-thinking-level (raw-level)
  "Returns RAW-LEVEL normalized to one of *CHATBOT-THINKING-LEVELS*, or NIL when it names none."
  (and (stringp raw-level)
       (find raw-level *chatbot-thinking-levels* :test #'string-equal)))

(defun normalize-persisted-content-cache-policy (raw-policy)
  "Returns RAW-POLICY normalized for NEW-CHAT content-cache policy."
  (cond
    ((or (null raw-policy)
        (empty-string-p raw-policy))
    nil)
    ((string-equal raw-policy "auto") :auto)
    ((string-equal raw-policy "off") :off)
    (t nil)))

(defun decode-persisted-messages (text)
  "Returns the messages in TEXT, the JSON text of a checkpoint, as alists whose keys are the very strings
in TEXT, with arrays as vectors and an empty object as EMPTY-JSON-OBJECT. A tool's arguments have names of
its own choosing, and the usual translation to keywords and back does not preserve them all."
  (let ((end-of-object cl-json:*end-of-object-handler*))
    (cl-json:bind-custom-vars (:end-of-object (lambda ()
                                                (or (cl:funcall end-of-object) (empty-json-object))))
      (let ((cl-json:*json-identifier-name-to-lisp* #'identity)
            (cl-json:*identifier-name-to-key* #'identity)
            (cl-json:*json-array-type* 'vector))
        (persisted-state-field (coerce (cl-json:decode-json-from-string text) 'list) "messages")))))

(defun parse-persisted-conversation-state (text)
  "Returns TEXT, the JSON text of a checkpoint, as the state that DECODE-PERSISTED-CONVERSATION-STATE takes."
  (list* "messages" (decode-persisted-messages text)
         (cl-json:decode-json-from-string text)))

(defun normalize-persisted-message (msg)
  "Returns MSG normalized to the internal alist shape. The turn tag and the tool calls and results, which
Google's messages have in \"parts\" and OpenAI's in fields of their own, are kept when present."
  (let* ((msg (if (vectorp msg) (coerce msg 'list) msg))
         (content (persisted-message-field msg :content "content"))
         (extras (remove nil
                         (mapcar (lambda (key)
                                   (cons key (persisted-message-field msg (make-keyword (string-upcase key)) key)))
                                 '("parts" "tool_calls" "tool_call_id" "name" "turn"))
                         :key #'cdr)))
    (flet ((extra? (key) (assoc key extras :test #'string=)))
      (append (list (cons "role" (persisted-message-field msg :role "role")))
              (unless (extra? "parts")
                ;; a message of tool calls has no text, which is written as null or "nil"
                (list (cons "content" (if (or (eq content +json-null+)
                                              (and (extra? "tool_calls") (equal content "nil")))
                                          nil
                                          content))))
              extras))))

(defun normalize-persisted-history (messages)
  "Returns the list of MESSAGES, a list or vector, normalized to the internal alist shape,
backfilling any legacy messages that predate turn tagging."
  (if (or (stringp messages) (not (typep messages 'sequence)))
      nil
      (backfill-message-turn-timestamps (map 'list #'normalize-persisted-message messages))))

(defun recovery-handshake-message ()
  "Returns the synthetic crash-recovery handshake message."
  (list (cons "role" "user")
        (cons "content"
              "[SYSTEM: Recovered from unexpected shutdown. Please review your context and resume your last uncompleted task.]")))

(defun maybe-append-recovery-handshake (history append-recovery-handshake-p)
  "Returns HISTORY, optionally appending the synthetic recovery handshake as a new turn."
  (if append-recovery-handshake-p
      (append history (list (tag-message-starting-new-turn (recovery-handshake-message) history)))
      history))

(defun conversation-persistence-worker-kind (conversation)
  "Returns CONVERSATION's persisted worker kind string, or NIL."
  (let ((bot (conversation-chatbot conversation)))
    (cond
      ((chatbot-planner-p bot)
       "planner")
      ((chatbot-parent-name bot)
       "delegated")
      (t
       nil))))

(defun persisted-worker-kind-keyword (kind)
  "Returns KIND decoded to one canonical worker kind keyword, or NIL."
  (cond
    ((null kind) nil)
    ((keywordp kind)
     (case kind
       (:subordinate :delegated)
       (:autonomous :loop)
       ((:delegated :planner :loop) kind)
       (t nil)))
    ((symbolp kind)
     (persisted-worker-kind-keyword (symbol-name kind)))
    ((stringp kind)
     (let ((normalized (string-downcase kind)))
       (cond
         ((string= normalized "subordinate") :delegated)
         ((string= normalized "delegated") :delegated)
         ((string= normalized "planner") :planner)
         ((string= normalized "autonomous") :loop)
         ((string= normalized "loop") :loop)
         (t nil))))
    (t
     nil)))

(defun conversation-persistence-state (conversation &key name)
  "Returns CONVERSATION serialized to the shared persisted-state schema."
  (let ((bot (conversation-chatbot conversation)))
    (list :name (or name
                    (conversation-checkpoint-name conversation))
          :persona-name (or (chatbot-persona-name bot) "")
          :persona-source-name (or (chatbot-persona-source-name bot) "")
          :backend (string-downcase (symbol-name (chatbot-backend bot)))
          :model (or (chatbot-model bot) "")
          :system-instruction-path
          (persisted-pathname-value (chatbot-system-instruction-path bot))
          :system-instruction-storage-kind
          (string-downcase
           (symbol-name (chatbot-system-instruction-storage-kind bot)))
          :temperature (persisted-real-value (chatbot-temperature bot))
          :top-p (persisted-real-value (chatbot-top-p bot))
          :thinking-level (string-downcase (or (chatbot-thinking-level bot) ""))
          :parent-name (chatbot-parent-name bot)
          :depth (chatbot-depth bot)
          :token-budget (chatbot-token-budget bot)
          :spent-tokens (chatbot-spent-tokens bot)
          :content-cache-policy (string-downcase (symbol-name (chatbot-content-cache-policy bot)))
          :content-cache-ttl-seconds (chatbot-content-cache-ttl-seconds bot)
          :content-cache-min-tokens (chatbot-content-cache-min-tokens bot)
          :google-search-p (chatbot-google-search-p bot)
          :gemini-fallback-to-google-p (chatbot-gemini-fallback-to-google-p bot)
          :web-tools-p (chatbot-web-tools-p bot)
          :code-execution-p (chatbot-code-execution-p bot)
          :include-timestamp-p (chatbot-include-timestamp-p bot)
          :include-model-p (chatbot-include-model-p bot)
          :include-elapsed-time-p (chatbot-include-elapsed-time-p bot)
          :enable-eval-p (chatbot-enable-eval-p bot)
          :enable-shell-p (chatbot-enable-shell-p bot)
          :enable-narc-type-p (chatbot-enable-narc-type-p bot)
          :enable-git-tools-p (chatbot-enable-git-tools-p bot)
          :filesystem-tools-p (chatbot-filesystem-tools-p bot)
          :filesystem-root-directory
          (persisted-pathname-value (chatbot-filesystem-root-directory bot))
          :filesystem-allowed-directories
          (persisted-pathname-list-value (chatbot-filesystem-allowed-directories bot))
          :filesystem-allowlist-path
          (persisted-pathname-value (chatbot-filesystem-allowlist-path bot))
          :filesystem-read-only-p (chatbot-filesystem-read-only-p bot)
          :scoped-directory (and (chatbot-scoped-directory bot)
                                 (namestring (chatbot-scoped-directory bot)))
          :inbox-s3-path (or (chatbot-inbox-s3-path bot) "")
          :system-instruction (persisted-system-instruction-value
                               (chatbot-system-instruction bot))
          :worker-kind (conversation-persistence-worker-kind conversation)
          :adaptive-context-pruning-max-tokens
          (conversation-adaptive-context-pruning-max-tokens conversation)
          :interaction-id (or (conversation-interaction-id conversation) "")
          :cached-content-name (or (conversation-cached-content-name conversation) "")
          :cached-content-key (or (conversation-cached-content-key conversation) "")
          :cached-content-metadata (or (conversation-cached-content-metadata conversation) nil)
          :turns-since-cache-reload (conversation-turns-since-cache-reload conversation)
          :messages (conversation-messages conversation))))

(defun decode-persisted-conversation-state (state &key runtime-context append-recovery-handshake-p)
  "Returns STATE decoded from the shared persisted-state schema."
  (let* ((name (persisted-state-field state "name"))
         (persona-name (persisted-state-field state "personaName"))
         (persona-source-name (persisted-state-field state "personaSourceName"))
         (backend-str (persisted-state-field state "backend"))
         (model (persisted-state-field state "model"))
         (system-instruction-path (persisted-state-field state "systemInstructionPath"))
         (parent-name (persisted-state-field state "parentName"))
         (scoped-dir-str (persisted-state-field state "scopedDirectory"))
         (spent-tokens (persisted-state-field state "spentTokens"))
         (history (normalize-persisted-history
                   (persisted-state-field state "messages"))))
    (list :name (if (empty-string-p name) nil name)
          :checkpoint-name (if (empty-string-p name) nil name)
          :persona-name (if (empty-string-p persona-name) nil persona-name)
          :persona-source-name (if (empty-string-p persona-source-name) nil persona-source-name)
          :backend (persisted-backend-keyword backend-str)
          :model (if (empty-string-p model) nil model)
          :system-instruction-path
          (normalize-persisted-pathname system-instruction-path)
          :system-instruction-storage-kind
          (normalize-persisted-system-instruction-storage-kind
           (persisted-state-field state "systemInstructionStorageKind"))
          :temperature (normalize-persisted-real-value
                        (persisted-state-field state "temperature"))
          :top-p (normalize-persisted-real-value
                  (persisted-state-field state "topP"))
          :thinking-level (normalize-persisted-thinking-level
                           (persisted-state-field state "thinkingLevel"))
          :parent-name (if (empty-string-p parent-name) nil parent-name)
          :depth (or (persisted-state-field state "depth") 1)
          :token-budget (persisted-state-field state "tokenBudget")
          :spent-tokens (or spent-tokens 0)
          :content-cache-policy (normalize-persisted-content-cache-policy
                                 (persisted-state-field state "contentCachePolicy"))
          :content-cache-ttl-seconds (persisted-state-field state "contentCacheTtlSeconds")
          :content-cache-min-tokens (persisted-state-field state "contentCacheMinTokens")
          :google-search-p (persisted-state-field state "googleSearchP")
          :gemini-fallback-to-google-p (persisted-state-field state "geminiFallbackToGoogleP")
          :web-tools-p (persisted-state-field state "webToolsP")
          :code-execution-p (persisted-state-field state "codeExecutionP")
          :include-timestamp-p (persisted-state-field state "includeTimestampP")
          :include-model-p (persisted-state-field state "includeModelP")
          :include-elapsed-time-p (persisted-state-field state "includeElapsedTimeP")
          :enable-eval-p (persisted-state-field state "enableEvalP")
          :enable-shell-p (persisted-state-field state "enableShellP")
          :enable-narc-type-p (persisted-state-field state "enableNarcTypeP")
          :enable-git-tools-p (persisted-state-field state "enableGitToolsP")
          :filesystem-tools-p (persisted-state-field state "filesystemToolsP")
          :filesystem-root-directory
          (normalize-persisted-pathname
           (persisted-state-field state "filesystemRootDirectory")
           :directory-p t)
          :filesystem-allowed-directories
          (normalize-persisted-pathname-list
           (persisted-state-field state "filesystemAllowedDirectories")
           :directory-p t)
          :filesystem-allowlist-path
          (normalize-persisted-pathname
           (persisted-state-field state "filesystemAllowlistPath"))
          :filesystem-read-only-p (persisted-state-field state "filesystemReadOnlyP")
          :scoped-directory (and scoped-dir-str
                                 (not (empty-string-p scoped-dir-str))
                                 (uiop:ensure-directory-pathname scoped-dir-str))
          :inbox-s3-path (let ((inbox-s3-path-str (persisted-state-field state "inboxS3Path")))
                           (if (empty-string-p inbox-s3-path-str) nil inbox-s3-path-str))
          :system-instruction
          (normalize-persisted-system-instruction
           (persisted-state-field state "systemInstruction"))
          :worker-kind
          (persisted-worker-kind-keyword
           (persisted-state-field state "workerKind"))
          :adaptive-context-pruning-max-tokens
          (persisted-state-field state "adaptiveContextPruningMaxTokens")
          :interaction-id (let ((interaction-id (persisted-state-field state "interactionId")))
                            (if (empty-string-p interaction-id)
                                nil
                                interaction-id))
          :cached-content-name (let ((name (persisted-state-field state "cachedContentName")))
                                 (if (empty-string-p name)
                                     nil
                                     name))
          :cached-content-key (let ((key (persisted-state-field state "cachedContentKey")))
                                (if (empty-string-p key)
                                    nil
                                    key))
          :cached-content-metadata (persisted-state-field state "cachedContentMetadata")
          :turns-since-cache-reload (or (persisted-state-field state "turnsSinceCacheReload") 0)
          :history (maybe-append-recovery-handshake history append-recovery-handshake-p)
          :runtime-context runtime-context)))
