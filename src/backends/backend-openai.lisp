;;; -*- Lisp -*-
;;; backend-openai.lisp - OpenAI-compatible streaming chat flow

(in-package "CHATBOT")

(defun openai-request-state (bot input conversation file-attachments effective-generation-config
                               &key request-messages history-messages malformed-response-retry-attempted-p)
  "Builds the provider-runner state for an OpenAI-compatible turn."
  (let* ((system-inst (chatbot-system-instruction bot))
         (current-messages (conversation-messages conversation))
         (recent-messages (recent-turns-messages current-messages))
         (persona-memory (conversation-persona-memory conversation))
         (persona-diary-entries (conversation-persona-diary-entries conversation))
         (decorated (decorate-live-user-input bot input :conversation conversation)))
    (list :input input
          :conversation conversation
          :file-attachments file-attachments
          :effective-generation-config effective-generation-config
          :malformed-response-retry-attempted-p malformed-response-retry-attempted-p
          :history-messages (or history-messages
                               (stateless-history-messages current-messages decorated))
          :request-messages (or request-messages
                                (build-openai-request-messages system-inst
                                                               recent-messages
                                                               input
                                                               :chatbot bot
                                                               :persona-memory persona-memory
                                                               :persona-diary-entries persona-diary-entries
                                                               :file-attachments file-attachments
                                                               :relevant-fact-card-messages
                                                               (when (and (stringp input)
                                                                          (memory-rag-supported? bot))
                                                                 (relevant-turn-fact-card-messages
                                                                  (chatbot-persona-name bot)
                                                                  input
                                                                  recent-messages)))))))

(defun openai-tool-result-message (id name args-str res-text tool-call)
  "Returns the OpenAI-compatible tool role message for a successful tool call."
  (declare (ignore args-str tool-call))
  `(("role" . "tool")
    ("tool_call_id" . ,id)
    ("name" . ,name)
    ("content" . ,(tool-result-text res-text))))

(defun openai-tool-error-message (id name args-str condition tool-call)
  "Returns the OpenAI-compatible tool role message for a failed tool call."
  (declare (ignore args-str tool-call))
  `(("role" . "tool")
    ("tool_call_id" . ,id)
    ("name" . ,name)
    ("content" . ,(chatbot-tool-error-text name condition))))

(defun openai-assistant-tool-call-message (tool-calls)
  "Returns the OpenAI-compatible assistant tool call envelope for TOOL-CALLS."
  (let ((assistant-tool-calls
          (mapcar (lambda (tool-call)
                    (let ((id (cdr (assoc :id tool-call)))
                          (name (cdr (assoc :name tool-call)))
                          (args (coerce (cdr (assoc :arguments tool-call)) 'string)))
                      `(("id" . ,id)
                        ("type" . "function")
                        ("function" . (("name" . ,name)
                                       ("arguments" . ,args))))))
                  tool-calls)))
    `(("role" . "assistant")
      ("content" . nil)
      ("tool_calls" . ,assistant-tool-calls))))

(defun openai-tool-arguments-log-label (name tool-call)
  "Returns the debug label for one OpenAI-compatible tool request."
  (declare (ignore tool-call))
  (format nil "OpenAI tool arguments for ~A" name))

(defun openai-tool-recursion-messages (tool-calls ordered-tool-responses)
  "Returns the OpenAI recursion messages formed from TOOL-CALLS and ORDERED-TOOL-RESPONSES."
  (append (list (openai-assistant-tool-call-message tool-calls))
          ordered-tool-responses))

(defun openai-tool-recursion-request-message (message)
  "Returns MESSAGE, one of the messages of a tool-recursion round, as it is sent to the provider. Its content
is normalized as BUILD-OPENAI-REQUEST-MESSAGES does on later turns, because the NIL content of a message that
only calls tools would be encoded as the string \"nil\"."
  (mapcar (lambda (field)
            (if (string= (car field) "content")
                (cons "content" (openai-normalize-message-content (cdr field)))
                field))
          (message-without-turn-tag message)))

(defun openai-tool-recursion-state (bot conversation outcome recursive-history recursion-messages)
  "Returns the next OpenAI request state after one tool-recursion round."
  (openai-request-state bot
                        nil
                        conversation
                        (getf outcome :file-attachments)
                        (getf outcome :effective-generation-config)
                        :history-messages recursive-history
                        :request-messages (append (getf outcome :request-messages)
                                                  (mapcar #'openai-tool-recursion-request-message
                                                          recursion-messages))))

(defun continue-openai-provider-tool-recursion (bot conversation outcome next-depth step callback)
  "Continues the OpenAI-compatible turn loop after the model requested tool execution, or ends the turn
when a tool's output is the reply; CALLBACK gets that, which was never streamed."
  (continue-stateless-provider-tool-recursion
   bot
   (getf outcome :history-messages)
   (provider-turn-outcome-tool-calls outcome)
   #'openai-tool-arguments-log-label
   #'openai-tool-result-message
   #'openai-tool-recursion-messages
   (lambda (recursive-history recursion-messages)
     (funcall step
              (openai-tool-recursion-state
               bot
               conversation
               outcome
               recursive-history
               recursion-messages)
              next-depth))
   :error-builder #'openai-tool-error-message
   :reply-finisher
   (lambda (history recursion-messages reply)
     (declare (ignore recursion-messages))
     (finish-stateless-text-turn history "assistant" reply
                                 :callback callback
                                 :usage (provider-turn-outcome-usage outcome)
                                 :interaction-id (conversation-interaction-id conversation)
                                 :verbatim-p t))))

(defun openai-request-target (bot)
  "Returns BOT's resolved backend, API key, base URL, and backend label."
  (let ((backend (chatbot-backend bot)))
    (cond
      ((eq backend :lm-studio)
       (list :backend backend
             :api-key (lm-studio-api-key)
             :base-url (lm-studio-api-base-url)
             :backend-label "LM Studio"))
      ((eq backend :grok)
       (list :backend backend
             :api-key (grok-api-key)
             :base-url (grok-api-base-url)
             :backend-label "Grok"))
      (t
       (list :backend backend
             :api-key (openai-api-key)
             :base-url *openai-base-url*
             :backend-label "OpenAI")))))

(defun openai-request-payload-alist (bot request-messages effective-generation-config)
  "Returns the chat completions payload alist for BOT."
  (let ((openai-tools (openai-request-tools bot)))
    (append (list (cons "model" (chatbot-model bot))
                  (cons "messages" request-messages)
                  (cons "stream" t)
                  (cons "stream_options" (list (cons "include_usage" t))))
            (when (getf effective-generation-config :temperature)
              (list (cons "temperature" (getf effective-generation-config :temperature))))
            (when (getf effective-generation-config :top-p)
              (list (cons "top_p" (getf effective-generation-config :top-p))))
            (when openai-tools
              (list (cons "tools" openai-tools))))))

(defun openai-request-url (base-url)
  "Returns the chat completions URL under BASE-URL."
  (concatenate 'string base-url "/chat/completions"))

(defun openai-request-headers (api-key &key grok-conv-id)
  "Returns the standard OpenAI-compatible request headers for API-KEY, optionally including grok-conv-id."
  (let ((headers (list (cons "Authorization" (concatenate 'string "Bearer " api-key))
                       (cons "Content-Type" "application/json"))))
    (if grok-conv-id
        (cons (cons "x-grok-conv-id" grok-conv-id) headers)
        headers)))

(defun openai-empty-tool-call-entry ()
  "Returns a fresh mutable tool-call accumulator entry."
  (list (cons :id nil)
        (cons :name nil)
        (cons :arguments (make-array 0 :element-type 'character :fill-pointer 0 :adjustable t))))

(defun ensure-openai-tool-call-entry (accumulated-tool-calls index)
  "Returns the accumulator entry for INDEX in ACCUMULATED-TOOL-CALLS, creating it when absent."
  (or (gethash index accumulated-tool-calls)
      (setf (gethash index accumulated-tool-calls)
            (openai-empty-tool-call-entry))))

(defun append-string-to-buffer (buffer text)
  "Appends TEXT to adjustable character BUFFER."
  (loop for char across text
        do (vector-push-extend char buffer))
  buffer)

(defun accumulate-openai-tool-call (accumulated-tool-calls tool-call)
  "Merges one streaming TOOL-CALL delta into ACCUMULATED-TOOL-CALLS."
  (let* ((index (cdr (assoc :index tool-call)))
         (id (json-field tool-call :id))
         (function (json-field tool-call :function))
         (name (json-field function :name))
         (args (json-field function :arguments))
         (existing (ensure-openai-tool-call-entry accumulated-tool-calls index)))
    (when id
      (setf (cdr (assoc :id existing)) id))
    (when name
      (setf (cdr (assoc :name existing)) name))
    (when args
      (append-string-to-buffer (cdr (assoc :arguments existing)) args))
    existing))

(defun handle-openai-stream-delta (delta callback full-text accumulated-tool-calls)
  "Applies one streaming DELTA to FULL-TEXT and ACCUMULATED-TOOL-CALLS."
  (let ((tool-calls (json-field delta :tool--calls))
        (delta-text (cdr (assoc :content delta))))
    (when (and (stringp delta-text) (string/= delta-text ""))
      (append-string-to-buffer full-text delta-text)
      (when callback
        (funcall callback delta-text)))
    (when tool-calls
      (dolist (tool-call tool-calls)
        (accumulate-openai-tool-call accumulated-tool-calls tool-call)))))

(defun parse-openai-stream-event (event callback full-text accumulated-tool-calls)
  "Applies one parsed SSE EVENT to FULL-TEXT and ACCUMULATED-TOOL-CALLS."
  (let* ((choices (json-field event :choices))
         (first-choice (car choices))
         (delta (json-field first-choice :delta)))
    (when delta
      (handle-openai-stream-delta delta callback full-text accumulated-tool-calls))))

(defun collect-openai-stream-state (stream callback stream-read-timeout)
  "Consumes STREAM and returns the accumulated full text, tool calls, and usage stats."
  (let ((full-text (make-array 0 :element-type 'character :fill-pointer 0 :adjustable t))
        (accumulated-tool-calls (make-hash-table :test 'equal))
        (usage nil))
    (unwind-protect
         (loop for line = (read-sse-line stream
                                         :timeout-seconds stream-read-timeout
                                         :timeout-context "OpenAI streaming response")
               until (or (eq line :eof)
                         (and (stringp line)
                              (alexandria:starts-with-subseq "data: [DONE]" line)))
               do (let ((event (parse-sse-event line)))
                    (when event
                      (let ((found-usage (json-field event :usage)))
                        (when found-usage
                          (setf usage found-usage)))
                      (parse-openai-stream-event event
                                                 callback
                                                 full-text
                                                 accumulated-tool-calls))))
      (close stream))
    (list :text (coerce full-text 'string)
          :accumulated-tool-calls accumulated-tool-calls
          :usage usage)))

(defun accumulated-openai-tool-calls (accumulated-tool-calls)
  "Returns ACCUMULATED-TOOL-CALLS as the list shape expected by provider outcomes."
  (let ((tool-calls nil))
    (maphash (lambda (key value)
               (declare (ignore key))
               (push value tool-calls))
             accumulated-tool-calls)
    (nreverse tool-calls)))

(defun openai-final-text-retryable-p (state text)
  "Returns true when TEXT should trigger one retry for malformed OpenAI-compatible output."
  (and (not (getf state :malformed-response-retry-attempted-p))
       (or (null text)
           (string= text "")
           (markup-only-text-p text))))

(defun normalize-openai-usage (raw-usage)
  "Converts raw OpenAI/Grok usage alist into canonical chatbot usage keys."
  (when raw-usage
    (let* ((prompt-tokens (json-field raw-usage :prompt--tokens))
           (completion-tokens (json-field raw-usage :completion--tokens))
           (total-tokens (json-field raw-usage :total--tokens))
           (prompt-details (json-field raw-usage :prompt--tokens--details))
           (cached-tokens (json-field prompt-details :cached--tokens)))
      (list (cons :total-input-tokens prompt-tokens)
            (cons :total-output-tokens completion-tokens)
            (cons :total-cached-tokens cached-tokens)
            (cons :total-tokens total-tokens)))))

(defun openai-stream-state->provider-outcome (state stream-state)
  "Returns the provider outcome implied by STREAM-STATE."
  (let* ((tool-calls (accumulated-openai-tool-calls
                     (getf stream-state :accumulated-tool-calls)))
         (text (getf stream-state :text))
         (raw-usage (getf stream-state :usage))
         (normalized-usage (normalize-openai-usage raw-usage)))
    (if tool-calls
        (make-provider-turn-tool-outcome tool-calls
                                        :history-messages (getf state :history-messages)
                                        :request-messages (getf state :request-messages)
                                        :file-attachments (getf state :file-attachments)
                                        :effective-generation-config (getf state :effective-generation-config)
                                        :usage normalized-usage)
        (if (openai-final-text-retryable-p state text)
            (make-provider-turn-retry-outcome :reason :malformed-response)
            (make-provider-turn-final-outcome text :usage normalized-usage)))))

(defun openai-api-key-or-error (request-target)
  "Returns REQUEST-TARGET's configured API key or signals when it is missing."
  (let ((api-key (getf request-target :api-key)))
    (unless (and api-key (string/= api-key ""))
      (error "~A API Key is not set." (getf request-target :backend-label)))
    api-key))

(defun openai-turn-request-payload-json (bot state)
  "Returns the encoded chat completions request payload for STATE."
  (cl-json:encode-json-to-string
   (openai-request-payload-alist bot
                                 (getf state :request-messages)
                                 (getf state :effective-generation-config))))

(defun openai-turn-request-details (bot state)
  "Returns the request details plist for one OpenAI-compatible turn."
  (let* ((request-target (openai-request-target bot))
         (api-key (openai-api-key-or-error request-target))
         (backend (getf request-target :backend))
         (read-timeout (backend-http-read-timeout backend))
         (conversation (getf state :conversation))
         (grok-conv-id (when (and (eq backend :grok) conversation)
                         (or (conversation-interaction-id conversation)
                             (let* ((new-id (generate-unique-grok-conv-id))
                                    (new-conv (copy-conversation conversation :interaction-id new-id)))
                               ;; For backward-compatible bridge phase, update the conversation's internal slot
                               (setf (conversation-interaction-id conversation) new-id)
                               new-id)))))
    (list :payload-json (openai-turn-request-payload-json bot state)
          :url (openai-request-url (getf request-target :base-url))
          :headers (openai-request-headers api-key :grok-conv-id grok-conv-id)
          :http-read-timeout read-timeout
          :stream-read-timeout read-timeout)))

(defun post-openai-turn-request (request-details)
  "Executes one OpenAI-compatible streaming request from REQUEST-DETAILS."
  (multiple-value-bind (stream status)
      (post-web-request (getf request-details :url)
                        (getf request-details :headers)
                        (getf request-details :payload-json)
                        :want-stream t
                        :read-timeout (getf request-details :http-read-timeout))
    (unless (= status 200)
      (error "API responded with HTTP status ~A" status))
    stream))

(defun submit-openai-turn (bot callback state)
  "Submits one OpenAI-compatible streaming turn and returns a normalized outcome."
  (let ((request-details (openai-turn-request-details bot state)))
    (openai-stream-state->provider-outcome
     state
     (collect-openai-stream-state
      (post-openai-turn-request request-details)
      callback
      (getf request-details :stream-read-timeout)))))

(defun chat-openai (bot input conversation callback
                    &key file-attachments request-messages history-messages effective-generation-config
                      return-turn-result-p
                      (recursion-depth 0))
  "Sends user input to the active conversation using an OpenAI-compliant chat completions API."
  (let ((result
          (run-provider-turn-loop
           :openai
           (openai-request-state bot input conversation file-attachments effective-generation-config
                                 :request-messages request-messages
                                 :history-messages history-messages)
           (lambda (state current-depth)
             (declare (ignore current-depth))
             (submit-openai-turn bot callback state))
           :retry-turn
           (lambda (state outcome current-depth step)
             (declare (ignore outcome))
             (let ((retry-state (copy-list state)))
               (setf (getf retry-state :malformed-response-retry-attempted-p) t)
               (funcall step retry-state current-depth)))
           :continue-with-tools
           (lambda (state outcome next-depth step)
             (declare (ignore state))
             (continue-openai-provider-tool-recursion
              bot conversation outcome next-depth step callback))
           :finalize-turn
           (lambda (state outcome)
             (finish-stateless-text-turn (getf state :history-messages)
                                         "assistant"
                                         (provider-turn-outcome-text outcome)
                                         :usage (provider-turn-outcome-usage outcome)
                                         :thought-text (provider-turn-outcome-thought-text outcome)
                                         :interaction-id (conversation-interaction-id conversation)))
           :error-handler
           (lambda (state condition current-depth)
             (declare (ignore state current-depth))
             (error "OpenAI Chat Error: ~A" condition))
           :initial-recursion-depth recursion-depth)))
    (if return-turn-result-p
        result
        (apply-chat-turn-result result conversation))))

(defun openai-chat-backend-handler (input &key bot conversation callback file-attachments
                                               effective-model effective-generation-config)
  "Runs one registered OpenAI-compatible backend turn."
  (declare (ignore effective-model))
  (chat-openai bot input conversation callback
               :file-attachments file-attachments
               :effective-generation-config effective-generation-config
               :return-turn-result-p t))

(register-chat-backend :openai #'openai-chat-backend-handler)
(register-chat-backend :lm-studio #'openai-chat-backend-handler)
(register-chat-backend :grok #'openai-chat-backend-handler)

(defun openai-string->embedding-vector (text &key (model "text-embedding-3-small") api-key base-url)
  "Calls the OpenAI embeddings API to generate an embedding vector for TEXT.
Returns a vector of floats."
  (let* ((resolved-api-key (or api-key (openai-api-key)))
         (resolved-base-url (or base-url *openai-base-url*))
         (headers (openai-request-headers resolved-api-key))
         (url (concatenate 'string resolved-base-url "/embeddings"))
         (payload (cl-json:encode-json-to-string
                   `((:input . ,text)
                     (:model . ,model))))
         (response-json (post-web-request url headers payload)))
    (let* ((response (cl-json:decode-json-from-string response-json))
           (data-list (cdr (assoc :data response)))
           (first-item (first data-list))
           (embedding (cdr (assoc :embedding first-item))))
      (coerce embedding 'vector))))
