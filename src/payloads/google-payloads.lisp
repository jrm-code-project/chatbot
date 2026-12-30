;;; -*- Lisp -*-
;;; google-payloads.lisp - Google generateContent payload translation

(in-package "CHATBOT")

(defun generate-content-role-for-message (role)
  "Normalizes a stored conversation ROLE for Google generateContent."
  (if (assistant-like-role-p role) "model" "user"))

(defun sanitize-generate-content-function-call (function-call)
  "Returns FUNCTION-CALL with nil args normalized to an empty JSON object."
  (let* ((name-entry (or (assoc "name" function-call :test #'string=)
                         (assoc :name function-call)))
         (args-entry (or (assoc "args" function-call :test #'string=)
                         (assoc :args function-call)))
         (id-entry (or (assoc "id" function-call :test #'string=)
                       (assoc :id function-call)))
         (raw-args (and args-entry (cdr args-entry)))
         (payload-args (if args-entry
                           (if raw-args
                               (json-encodable-value raw-args #())
                               (empty-json-object))
                           nil)))
    (remove nil
            (list (when name-entry
                    (cons "name" (cdr name-entry)))
                  (when args-entry
                    (cons "args" payload-args))
                  (when id-entry
                    (cons "id" (cdr id-entry)))))))

(defun sanitize-generate-content-part (part)
  "Returns PART with Google function-call fields normalized for generateContent."
  (let* ((function-call-entry (or (assoc "functionCall" part :test #'string=)
                                  (assoc :functionCall part)
                                  (assoc :function-call part)
                                  (assoc :function--call part)))
         (sanitized-function-call
           (and function-call-entry
                (sanitize-generate-content-function-call (cdr function-call-entry)))))
    (if sanitized-function-call
        (append
         (remove-if (lambda (entry)
                      (member (car entry)
                              '("functionCall" :functionCall :function-call :function--call)
                              :test #'equal))
                    part)
         (list (cons "functionCall" sanitized-function-call)))
        part)))

(defun sanitize-generate-content-parts (parts)
  "Returns PARTS with provider-specific function-call payloads normalized."
  (typecase parts
    (vector (map 'vector #'sanitize-generate-content-part parts))
    (list (mapcar #'sanitize-generate-content-part parts))
    (t parts)))

(defun generate-content-live-user-message (chatbot input file-attachments &key effective-model)
  "Builds the transient current user message for generateContent requests."
  (let ((parts nil)
        (decorated-input (decorate-live-user-input chatbot input
                                                  :effective-model effective-model)))
    (when (and (stringp decorated-input)
               (string/= decorated-input ""))
      (push (list (cons "text" decorated-input)) parts))
    (dolist (attachment file-attachments)
      (push (make-generate-content-file-part attachment) parts))
    (if parts
        (list (cons "role" "user")
              (cons "parts" (coerce (nreverse parts) 'vector)))
        nil)))

(defun openai-tool-calls->text (tool-calls)
  "Renders OpenAI-style assistant TOOL-CALLS as plain text for providers lacking that shape."
  (format nil "~{~A~^~%~}"
          (map 'list
               (lambda (tool-call)
                 (let ((function (cdr (assoc "function" tool-call :test #'string=))))
                   (format nil "[Called tool ~A with arguments ~A]"
                           (cdr (assoc "name" function :test #'string=))
                           (cdr (assoc "arguments" function :test #'string=)))))
               tool-calls)))

(defun history-message-text (message)
  "Returns plain text for a stored MESSAGE that has no Google-style parts, including
OpenAI-style tool call and tool result messages carried over from another backend."
  (let ((role (cdr (assoc "role" message :test #'string=)))
        (content (cdr (assoc "content" message :test #'string=)))
        (tool-calls (cdr (assoc "tool_calls" message :test #'string=)))
        (name (cdr (assoc "name" message :test #'string=))))
    (cond
      (tool-calls
       (let ((calls-text (openai-tool-calls->text tool-calls)))
         (if (stringp content)
             (format nil "~A~%~A" content calls-text)
             calls-text)))
      ((equal role "tool")
       (format nil "[Result of tool ~A: ~A]" (or name "unknown") (or content "")))
      ((stringp content) content)
      (t ""))))

(defun history-message->generate-content-message (message)
  "Converts one stored provider-neutral MESSAGE into a generateContent message."
  (let ((role (cdr (assoc "role" message :test #'string=)))
        (parts (cdr (assoc "parts" message :test #'string=))))
    (cond
      (parts
       (list (cons "role" (generate-content-role-for-message role))
             (cons "parts" (sanitize-generate-content-parts parts))))
      (t
       (list (cons "role" (generate-content-role-for-message role))
             (cons "parts" (vector (list (cons "text" (history-message-text message))))))))))

(defun generate-content-cacheable-prefix-contents (chatbot persona-memory persona-diary-entries)
  "Returns the reusable generateContent prefix contents implied by CHATBOT preload."
  (mapcar #'history-message->generate-content-message
          (append ;(persona-memory-messages persona-memory)
                  (persona-diary-messages persona-diary-entries))))

(defun build-generate-content-request-contents (messages input &key chatbot persona-memory persona-diary-entries file-attachments effective-model omit-preloaded-history-p relevant-fact-card-messages)
  "Builds the Google generateContent contents list for the current turn."
  (let ((history (build-request-history-messages messages
                                                 nil
                                                 :chatbot chatbot
                                                 :persona-memory (unless omit-preloaded-history-p
                                                                  persona-memory)
                                                 :persona-diary-entries (unless omit-preloaded-history-p
                                                                         persona-diary-entries)
                                                 :effective-model effective-model
                                                 :relevant-fact-card-messages relevant-fact-card-messages))
        (current-user-message (generate-content-live-user-message chatbot
                                                                 input
                                                                 file-attachments
                                                                 :effective-model effective-model)))
    (append
     (mapcar #'history-message->generate-content-message history)
     (when current-user-message
       (list current-user-message)))))

(defun persona-handshake-text (bot)
  "Returns the text of the nonblank handshake.md with which BOT's persona opts into a compact
opening, or NIL. Subordinates and planners never have one."
  (let ((path (chatbot-system-instruction-path bot)))
    (when (and path (eq :google (chatbot-backend bot))
               (not (chatbot-parent-name bot)) (not (chatbot-planner-p bot)))
      (let ((file (probe-file (merge-pathnames "handshake.md" path))))
        (when file
          (let ((text (string-trim '(#\Space #\Tab #\Return #\Newline) (uiop:read-file-string file))))
            (when (plusp (length text)) text)))))))

(defparameter *undeferred-tool-names* '("queryMemory")
  "Names of the tools declared from the start even while the others are deferred.")

(defun message-uses-deferred-tool-p (message)
  "Returns true when MESSAGE calls a tool other than those in *UNDEFERRED-TOOL-NAMES*."
  (some (lambda (part)
          (let ((call (cdr (assoc "functionCall" (sanitize-generate-content-part part) :test #'equal))))
            (and call
                 (not (member (cdr (assoc "name" call :test #'string=)) *undeferred-tool-names*
                              :test #'equal)))))
        (coerce (or (cdr (assoc "parts" message :test #'string=)) '()) 'list)))

(defun defer-tools-p (bot messages)
  "Returns true while BOT, whose persona has a compact opening, has not used a tool in MESSAGES.
The state is read from history, so it survives checkpoints without a slot of its own."
  (and (notany #'message-uses-deferred-tool-p messages)
       (persona-handshake-text bot)
       t))

(defun deferred-chatbot-tools (tools)
  "Returns the (source . tool) pairs to declare in place of TOOLS while they are deferred."
  (flet ((undeferred-p (pair)
           (member (mcp-val :name (cdr pair)) *undeferred-tool-names* :test #'equal)))
    (let ((deferred (remove-if #'undeferred-p tools)))
      (if deferred
          (cons (cons :built-in
                      (builtin-load-tools-tool
                       (sort (mapcar (lambda (pair) (mcp-val :name (cdr pair))) deferred) #'string<)))
                (remove-if-not #'undeferred-p tools))
          tools))))

(defun generate-content-request-tools (chatbot &key defer-tools-p)
  "Builds the Google generateContent tools payload for CHATBOT from built-in and MCP tools.
With DEFER-TOOLS-P, most of them are only named, in the description of loadTools."
  (let* ((all-tools (get-all-chatbot-tools chatbot))
         (mcp-tools (if defer-tools-p (deferred-chatbot-tools all-tools) all-tools)))
    (when mcp-tools
      (list `(("functionDeclarations" . ,(coerce
                                          (sort (mapcar (lambda (pair)
                                                          (translate-mcp-tool-to-gemini-fn (cdr pair)))
                                                        mcp-tools)
                                                #'string<
                                                :key (lambda (tool)
                                                       (mcp-val :name tool)))
                                          'vector)))))))
