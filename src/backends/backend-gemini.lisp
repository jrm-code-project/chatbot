;;; -*- Lisp -*-
;;; backend-gemini.lisp - Gemini Interactions API flow

(in-package "CHATBOT")

(defun gemini-thought-delta-type-p (delta-type)
  "Returns true when DELTA-TYPE represents streamed thought text."
  (member delta-type
          '("reasoning" "thinking" "thought")
          :test #'string-equal))

(defun gemini-fallback-to-google-enabled-p (bot)
  "Returns true when BOT should fall back to Google generateContent on Interactions 404 errors."
  (chatbot-gemini-fallback-to-google-p bot))

(defun retry-gemini-turn-on-google-gemini-pro-latest (bot input conversation callback
                                                           &key file-attachments effective-model effective-generation-config
                                                             use-stronger-model-p
                                                             return-turn-result-p
                                                             (recursion-depth 0))
  "Resubmits a Gemini turn through the Google backend on a stronger model."
  (retry-on-google-gemini-pro-latest bot
                                     input
                                     conversation
                                     callback
                                     :file-attachments file-attachments
                                     :effective-model effective-model
                                     :effective-generation-config effective-generation-config
                                     :use-stronger-model-p use-stronger-model-p
                                     :return-turn-result-p return-turn-result-p
                                     :recursion-depth recursion-depth))

(defun gemini-request-state (input conversation file-attachments effective-model effective-generation-config
                                  &key messages persona-memory persona-diary-entries
                                    original-interaction-id current-interaction-id live-user-input
                                    force-fresh-interaction-p)
  "Builds the provider-runner state for a Gemini Interactions turn.
When FORCE-FRESH-INTERACTION-P is true, both interaction ids are forced to nil so the
turn is submitted as a brand-new interaction instead of chaining onto a prior
previous_interaction_id (used to recover from a corrupted server-side thought/signature
chain; see GEMINI-FUNCTION-RESPONSE-TURN-ERROR-P)."
  (let ((decorated (decorate-live-user-input (conversation-chatbot conversation) input
                                             :effective-model effective-model
                                             :conversation conversation)))
    (list :input input
          :live-user-input (or live-user-input
                               (and (stringp decorated) decorated))
          :file-attachments file-attachments
          :effective-model effective-model
          :effective-generation-config effective-generation-config
          :messages (or messages (conversation-messages conversation))
          :persona-memory (or persona-memory (conversation-persona-memory conversation))
          :persona-diary-entries (or persona-diary-entries (conversation-persona-diary-entries conversation))
          :original-interaction-id (unless force-fresh-interaction-p
                                     (or original-interaction-id
                                         (conversation-interaction-id conversation)))
          :current-interaction-id (unless force-fresh-interaction-p
                                     (or current-interaction-id
                                         (conversation-interaction-id conversation))))))

(defun gemini-function-result-payload (type name id signature result-parts)
  "Returns one Gemini Interactions function_result payload, echoing SIGNATURE when present.
RESULT-PARTS is the list of content parts making up the result.
Gemini requires the thought signature carried on the originating function_call step to be
echoed back on its function_result, or later turns are rejected once the reasoning chain is
no longer consistent (\"function response turn ... immediately after a function call turn\")."
  (append
   `(("type" . ,type)
     ("name" . ,name)
     ("call_id" . ,id))
   (when signature
     (list (cons "signature" signature)))
   `(("result" . ,result-parts))))

(defun gemini-tool-result-message (id name args-str res-text tool-call)
  "Returns the Gemini Interactions function_result payload for a successful tool call.
Media results are returned as native image/audio/video content parts."
  (declare (ignore args-str))
  (gemini-function-result-payload
   "function_result" name id (cdr (assoc :signature tool-call))
   (if (tool-media-result-p res-text)
       (list `(("type" . ,(mime-type-interaction-content-type (tool-media-result-mime-type res-text)))
                ("data" . ,(tool-media-result-base64-data res-text))
                ("mime_type" . ,(tool-media-result-mime-type res-text))))
       (list `(("type" . "text") ("text" . ,res-text))))))

(defun gemini-tool-error-message (id name args-str condition tool-call)
  "Returns the Gemini Interactions function_result payload for a failed tool call."
  (declare (ignore args-str))
  (gemini-function-result-payload "function_result" name id (cdr (assoc :signature tool-call))
                                  (list `(("type" . "text") ("text" . ,(chatbot-tool-error-text name condition))))))

(defun gemini-tool-arguments-log-label (name tool-call)
  "Returns the debug label for one Gemini tool request."
  (declare (ignore tool-call))
  (format nil "Gemini tool arguments for ~A" name))

(defun gemini-tool-call-results (bot outcome)
  "Returns ordered Gemini function_result steps for OUTCOME, and the reply, as PROVIDER-TOOL-CALL-RESULTS."
  (provider-tool-call-results
   bot
   (provider-turn-outcome-tool-calls outcome)
   #'gemini-tool-arguments-log-label
   #'gemini-tool-result-message
   :error-builder #'gemini-tool-error-message))

(defun gemini-tool-recursion-state (state conversation outcome results)
  "Returns the next Gemini request state after one tool-recursion round."
  (gemini-request-state results
                        conversation
                        nil
                        (getf outcome :effective-model)
                        (getf outcome :effective-generation-config)
                        :messages (getf state :messages)
                        :persona-memory (getf state :persona-memory)
                        :persona-diary-entries (getf state :persona-diary-entries)
                        :original-interaction-id (getf state :original-interaction-id)
                        :current-interaction-id (getf outcome :interaction-id)
                        :live-user-input (getf state :live-user-input)))

(defun finish-gemini-text-turn (state outcome text &key interaction-id callback verbatim-p)
  "Emits TEXT, the reply that ends the turn of STATE and OUTCOME, and returns the turn result. The history
gets the user's message and TEXT; tool calls are only in the server's, that of INTERACTION-ID."
  (let* ((usage (provider-turn-outcome-usage outcome))
         (thought-text (provider-turn-outcome-thought-text outcome))
         (prior-messages (getf state :messages))
         (new-user-message
           (tag-message-starting-new-turn
            (list (cons "role" "user")
                  (cons "content" (getf state :live-user-input)))
            prior-messages))
         (new-model-message
           (tag-message-continuing-turn
            (list (cons "role" "model")
                  (cons "content" text))
            (append prior-messages (list new-user-message)))))
    (emit-chat-response-text text :callback callback :usage usage :thought-text thought-text
                                  :verbatim-p verbatim-p)
    (make-chat-turn-result
     text
     :messages (update-conversation-stateless-history prior-messages new-user-message new-model-message)
     :interaction-id interaction-id
     :usage usage
     :thought-text thought-text)))

(defun continue-gemini-provider-tool-recursion (bot state conversation outcome next-depth step callback)
  "Continues the Gemini turn loop after the model requested tool execution, or ends the turn, calling
CALLBACK, when a tool's output is the reply. The server then still waits for the tool's result, so its
interaction is given up: without an id the next turn sends the whole history."
  (multiple-value-bind (results reply) (gemini-tool-call-results bot outcome)
    (if reply
        (finish-gemini-text-turn state outcome reply :callback callback :verbatim-p t)
        (funcall step
                 (gemini-tool-recursion-state state conversation outcome results)
                 next-depth))))

(defun gemini-request-url ()
  "Returns the Gemini Interactions streaming endpoint."
  (concatenate 'string *gemini-base-url* "/interactions?alt=sse"))

(defun gemini-request-headers (api-key)
  "Returns the Gemini Interactions request headers for API-KEY."
  (list (cons "x-goog-api-key" api-key)
        (cons "Api-Revision" (gemini-api-revision))
        (cons "Content-Type" "application/json")))

(defun gemini-append-buffer-text (buffer text)
  "Appends TEXT to adjustable character BUFFER."
  (loop for char across text
        do (vector-push-extend char buffer))
  buffer)

(defun gemini-empty-function-call (id name &optional signature)
  "Returns a fresh function-call accumulator for ID, NAME, and SIGNATURE."
  (list (cons :id id)
        (cons :name name)
        (cons :signature signature)
        (cons :arguments (make-array 0 :element-type 'character
                                    :fill-pointer 0
                                    :adjustable t))))

(defun gemini-initial-stream-state (current-interaction-id)
  "Returns the initial mutable state used while consuming a Gemini SSE stream."
  (list :current-interaction-id current-interaction-id
        :full-text (make-array 0 :element-type 'character :fill-pointer 0 :adjustable t)
        :full-thought-text (make-array 0 :element-type 'character :fill-pointer 0 :adjustable t)
        :active-fn-call nil
        :function-calls-to-run nil
        :completed-usage nil
        :completed-stop-reason nil
        :completed-interaction-p nil))

(defun gemini-stream-state-current-interaction-id (stream-state)
  "Returns STREAM-STATE's latest interaction id."
  (getf stream-state :current-interaction-id))

(defun gemini-stream-state-full-text (stream-state)
  "Returns STREAM-STATE's accumulated visible text buffer."
  (getf stream-state :full-text))

(defun gemini-stream-state-full-thought-text (stream-state)
  "Returns STREAM-STATE's accumulated thought text buffer."
  (getf stream-state :full-thought-text))

(defun gemini-stream-state-active-fn-call (stream-state)
  "Returns STREAM-STATE's in-progress function call accumulator."
  (getf stream-state :active-fn-call))

(defun gemini-stream-state-function-calls-to-run (stream-state)
  "Returns STREAM-STATE's completed function-call accumulator list."
  (getf stream-state :function-calls-to-run))

(defun gemini-stream-state-completed-usage (stream-state)
  "Returns STREAM-STATE's completed usage payload."
  (getf stream-state :completed-usage))

(defun gemini-stream-state-completed-stop-reason (stream-state)
  "Returns STREAM-STATE's completed stop reason."
  (getf stream-state :completed-stop-reason))

(defun gemini-stream-state-completed-interaction-p (stream-state)
  "Returns whether STREAM-STATE observed interaction.completed."
  (getf stream-state :completed-interaction-p))

(defun gemini-handle-step-start (stream-state event)
  "Updates STREAM-STATE for one Gemini step.start EVENT."
  (let* ((step (cdr (assoc :step event)))
         (type (cdr (assoc :type step)))
         (id (json-field step :id))
         (name (cdr (assoc :name step)))
         (signature (json-field step :signature)))
    (when (string= type "function_call")
      (setf (getf stream-state :active-fn-call)
           (gemini-empty-function-call id name signature))))
  stream-state)

(defun gemini-handle-step-delta (stream-state delta callback)
  "Updates STREAM-STATE for one Gemini step DELTA."
  (let* ((delta-type (cdr (assoc :type delta)))
         (delta-text (cdr (assoc :text delta)))
         (delta-args (json-field delta :arguments))
         (active-fn-call (gemini-stream-state-active-fn-call stream-state)))
    (cond
      ((and (string= delta-type "text")
           (stringp delta-text))
       (gemini-append-buffer-text (gemini-stream-state-full-text stream-state) delta-text)
       (when callback
         (funcall callback delta-text)))
      ((and (gemini-thought-delta-type-p delta-type)
           (stringp delta-text))
       (gemini-append-buffer-text (gemini-stream-state-full-thought-text stream-state) delta-text))
      ((and active-fn-call delta-args)
       (gemini-append-buffer-text (cdr (assoc :arguments active-fn-call)) delta-args))))
  stream-state)

(defun gemini-handle-step-stop (stream-state)
  "Moves any active Gemini function call from in-progress to ready-to-run."
  (let ((active-fn-call (gemini-stream-state-active-fn-call stream-state)))
    (when active-fn-call
      (push active-fn-call (getf stream-state :function-calls-to-run))
      (setf (getf stream-state :active-fn-call) nil)))
  stream-state)

(defun gemini-handle-interaction-event (stream-state event event-type status)
  "Updates STREAM-STATE for one Gemini interaction EVENT of EVENT-TYPE."
  (let* ((interaction (cdr (assoc :interaction event)))
         (id (cdr (assoc :id interaction))))
    (when id
      (setf (getf stream-state :current-interaction-id) id))
    (when (string= event-type "interaction.completed")
      (setf (getf stream-state :completed-interaction-p) t)
      (setf (getf stream-state :completed-usage) (cdr (assoc :usage interaction)))
      (setf (getf stream-state :completed-stop-reason) (response-stop-reason interaction))
      (log-backend-response-stats
       :gemini
       :http-status status
       :interaction-id id
       :model (cdr (assoc :model interaction))
       :finish-reason (gemini-stream-state-completed-stop-reason stream-state)
       :usage (gemini-stream-state-completed-usage stream-state))))
  stream-state)

(defun gemini-handle-status-update (stream-state event)
  "Updates STREAM-STATE for one Gemini interaction.status_update EVENT."
  (let ((id (cdr (assoc :interaction--id event))))
    (when id
      (setf (getf stream-state :current-interaction-id) id)))
  stream-state)

(defun gemini-handle-stream-event (stream-state event callback status)
  "Updates STREAM-STATE for one parsed Gemini SSE EVENT."
  (let ((event-type (cdr (assoc :event--type event))))
    (cond
      ((string= event-type "step.start")
       (gemini-handle-step-start stream-state event))
      ((string= event-type "step.delta")
       (gemini-handle-step-delta stream-state (cdr (assoc :delta event)) callback))
      ((string= event-type "step.stop")
       (gemini-handle-step-stop stream-state))
      ((or (string= event-type "interaction.created")
           (string= event-type "interaction.completed"))
       (gemini-handle-interaction-event stream-state event event-type status))
      ((string= event-type "interaction.status_update")
       (gemini-handle-status-update stream-state event))
      (t stream-state))))

(defun collect-gemini-stream-state (stream callback stream-read-timeout status current-interaction-id)
  "Consumes STREAM and returns the accumulated Gemini stream state."
  (let ((stream-state (gemini-initial-stream-state current-interaction-id)))
    (unwind-protect
         (loop for line = (read-sse-line stream
                                        :timeout-seconds stream-read-timeout
                                        :timeout-context "Gemini streaming response")
              until (eq line :eof)
              do (let ((event (parse-sse-event line)))
                   (when event
                     (gemini-handle-stream-event stream-state event callback status))))
      (close stream))
    stream-state))

(defun gemini-tool-call-outcome (state stream-state)
  "Returns the provider tool outcome implied by STREAM-STATE."
  (make-provider-turn-tool-outcome
   (nreverse (gemini-stream-state-function-calls-to-run stream-state))
   :interaction-id (gemini-stream-state-current-interaction-id stream-state)
   :effective-model (getf state :effective-model)
   :effective-generation-config (getf state :effective-generation-config)))

(defun gemini-response-retryable-p (state stream-state)
  "Returns true when STREAM-STATE should trigger the Google retry path."
  (and (stringp (getf state :input))
       (gemini-stream-state-completed-interaction-p stream-state)
       (or (malformed-response-stop-reason-p
           (gemini-stream-state-completed-stop-reason stream-state))
           (= 0 (length (gemini-stream-state-full-text stream-state))))))

(defun gemini-stream-state->provider-outcome (state stream-state)
  "Returns the provider outcome implied by STREAM-STATE."
  (cond
    ((gemini-stream-state-function-calls-to-run stream-state)
     (gemini-tool-call-outcome state stream-state))
    ((gemini-response-retryable-p state stream-state)
     (let ((reason (if (= 0 (length (gemini-stream-state-full-text stream-state)))
                       :empty-response
                       :malformed-response)))
       (make-provider-turn-retry-outcome
        :reason reason
        :interaction-id (gemini-stream-state-current-interaction-id stream-state))))
    (t
     (make-provider-turn-final-outcome
      (coerce (gemini-stream-state-full-text stream-state) 'string)
      :interaction-id (gemini-stream-state-current-interaction-id stream-state)
      :usage (gemini-stream-state-completed-usage stream-state)
      :thought-text (coerce (gemini-stream-state-full-thought-text stream-state) 'string)))))

(defun gemini-function-response-turn-error-p (message)
  "Returns true when MESSAGE (a downcased error string) is Gemini's 400 error for a
function response not immediately following its function call turn. This is a known,
intermittent server-side defect (the Interactions API occasionally returns a reasoning
'thought' step with an invalid/empty signature, which then poisons the stateful
previous_interaction_id chain for every later turn) rather than a client-side mistake;
recovery requires abandoning the poisoned interaction chain and starting fresh."
  (search "function response turn" message))

(defun gemini-api-key-or-error ()
  "Returns the configured Gemini API key or signals when it is missing."
  (let ((api-key (gemini-api-key)))
    (unless (and api-key (string/= api-key ""))
      (error "Gemini API Key is not set. Please ensure (gemini-api-key) is configured."))
    api-key))

(defun gemini-turn-request-payload-json (bot state)
  "Returns the encoded Interactions request payload for STATE."
  (let ((input (if (listp (getf state :input))
                   (getf state :input)
                   (getf state :live-user-input))))
    (cl-json:encode-json-to-string
     (make-interaction-payload
      bot
      input
      :messages (getf state :messages)
      :persona-memory (getf state :persona-memory)
      :persona-diary-entries (getf state :persona-diary-entries)
      :previous-interaction-id (getf state :current-interaction-id)
      :file-attachments (getf state :file-attachments)
      :effective-model (getf state :effective-model)
      :effective-generation-config (getf state :effective-generation-config)
      :stream t))))

(defun gemini-turn-request-details (bot state)
  "Returns the request details plist for one Gemini Interactions turn."
  (let ((api-key (gemini-api-key-or-error))
       (read-timeout (backend-http-read-timeout :gemini)))
   (list :payload-json (gemini-turn-request-payload-json bot state)
         :url (gemini-request-url)
         :headers (gemini-request-headers api-key)
         :http-read-timeout read-timeout
         :stream-read-timeout read-timeout
         :current-interaction-id (getf state :current-interaction-id))))

(defun post-gemini-turn-request (request-details)
  "Executes one Gemini Interactions streaming request from REQUEST-DETAILS."
  (multiple-value-bind (stream status)
     (post-web-request (getf request-details :url)
                       (getf request-details :headers)
                       (getf request-details :payload-json)
                       :want-stream t
                       :read-timeout (getf request-details :http-read-timeout))
    (unless (= status 200)
      (error "API responded with HTTP status ~A" status))
    (list :stream stream
          :status status)))

(defun submit-gemini-turn (bot callback state)
  "Submits one Gemini Interactions turn and returns a normalized outcome."
  (let* ((request-details (gemini-turn-request-details bot state))
         (http-response (post-gemini-turn-request request-details)))
    (gemini-stream-state->provider-outcome
     state
     (collect-gemini-stream-state
      (getf http-response :stream)
      callback
      (getf request-details :stream-read-timeout)
      (getf http-response :status)
      (getf request-details :current-interaction-id)))))

(defun chat-gemini (bot input conversation callback &key file-attachments effective-model effective-generation-config
                                                     return-turn-result-p
                                                     (recursion-depth 0)
                                                     bypass-cache-p
                                                     force-fresh-interaction-p)
  "Sends user input to the active conversation using the Gemini Interactions API.
When FORCE-FRESH-INTERACTION-P is true, the turn is submitted without chaining onto any
prior previous_interaction_id (see GEMINI-REQUEST-STATE); this is used internally to
recover once from GEMINI-FUNCTION-RESPONSE-TURN-ERROR-P."
  (declare (ignore bypass-cache-p))
  (let ((result
          (run-provider-turn-loop
           :gemini
           (gemini-request-state input conversation file-attachments effective-model effective-generation-config
                                 :force-fresh-interaction-p force-fresh-interaction-p)
           (lambda (state current-depth)
             (declare (ignore current-depth))
             (submit-gemini-turn bot callback state))
           :retry-turn
           (lambda (state outcome current-depth step)
             (declare (ignore step))
             (let ((reason (getf outcome :reason)))
               (retry-gemini-turn-on-google-gemini-pro-latest
                bot
                (getf state :input)
                conversation
                callback
                :file-attachments (getf state :file-attachments)
                :effective-model (getf state :effective-model)
                :effective-generation-config (getf state :effective-generation-config)
                :use-stronger-model-p (eq reason :empty-response)
                :return-turn-result-p t
                :recursion-depth current-depth)))
           :continue-with-tools
           (lambda (state outcome next-depth step)
             (continue-gemini-provider-tool-recursion
              bot state conversation outcome next-depth step callback))
           :finalize-turn
           (lambda (state outcome)
             (finish-gemini-text-turn state outcome (provider-turn-outcome-text outcome)
                                      :interaction-id (getf outcome :interaction-id)))
           :error-handler
           (lambda (state condition current-depth)
             (let ((message (string-downcase (princ-to-string condition))))
               (cond
                 ((and (gemini-fallback-to-google-enabled-p bot)
                       (search "/interactions?alt=sse" message)
                       (search "404" message)
                       (search "not found" message))
                  (chat-google bot
                               (getf state :input)
                               conversation
                               callback
                               :file-attachments (getf state :file-attachments)
                               :effective-model (getf state :effective-model)
                               :effective-generation-config (getf state :effective-generation-config)
                               :return-turn-result-p t
                               :recursion-depth recursion-depth))
                 ((and (not force-fresh-interaction-p)
                       (gemini-function-response-turn-error-p message)
                       (getf state :live-user-input))
                  (log-message :warn
                               "Gemini Interactions API returned a poisoned function-response-turn error; retrying once as a fresh interaction"
                               :context (list (cons "interaction-id" (getf state :current-interaction-id))
                                              (cons "recursion-depth" current-depth)))
                  (chat-gemini bot
                               (getf state :live-user-input)
                               conversation
                               callback
                               :file-attachments (getf state :file-attachments)
                               :effective-model (getf state :effective-model)
                               :effective-generation-config (getf state :effective-generation-config)
                               :return-turn-result-p t
                               :recursion-depth current-depth
                               :force-fresh-interaction-p t))
                 (t (error "Gemini Chat Error: ~A" condition)))))
           :initial-recursion-depth recursion-depth)))
    (if return-turn-result-p
        result
        (apply-chat-turn-result result conversation))))

(defun gemini-chat-backend-handler (input &key bot conversation callback file-attachments
                                               effective-model effective-generation-config)
  "Runs one registered Gemini backend turn."
  (chat-gemini bot input conversation callback
               :file-attachments file-attachments
               :effective-model effective-model
               :effective-generation-config effective-generation-config
               :return-turn-result-p t
               :bypass-cache-p (and effective-model t)))

(register-chat-backend :gemini #'gemini-chat-backend-handler)

(defun string->embedding-vector (text &key (model "text-embedding-004") api-key)
  "Calls the Gemini embedContent API to generate an embedding vector for TEXT.
Returns a vector of floats."
  (let* ((resolved-api-key (or api-key (gemini-api-key)))
         (headers (list (cons "x-goog-api-key" resolved-api-key)
                        (cons "Content-Type" "application/json")))
         ;; Ensure model name is properly prefixed with models/ if not already present
         (full-model-name (if (search "models/" model)
                              model
                              (concatenate 'string "models/" model)))
         (url (format nil "~A/~A:embedContent" *gemini-base-url* full-model-name))
         (payload (cl-json:encode-json-to-string
                   `((:model . ,full-model-name)
                     (:content . ((:parts . ,(vector `((:text . ,text)))))))))
         (response-json (post-web-request url headers payload)))
    (let* ((response (cl-json:decode-json-from-string response-json))
           (embedding (cdr (assoc :embedding response)))
           (values-list (cdr (assoc :values embedding))))
      (coerce values-list 'vector))))

(defun vector-dot-product (v1 v2)
  "Calculates the dot product of two vectors."
  (loop for x across v1
        for y across v2
        sum (* x y)))

(defun vector-magnitude (v)
  "Calculates the magnitude (Euclidean norm) of a vector."
  (sqrt (loop for x across v sum (* x x))))

(defun cosine-similarity (v1 v2)
  "Calculates the cosine similarity between two vectors."
  (let ((mag1 (vector-magnitude v1))
        (mag2 (vector-magnitude v2)))
    (if (and (> mag1 0) (> mag2 0))
        (/ (vector-dot-product v1 v2) (* mag1 mag2))
        0.0)))

(defun create-persona-vector-database (persona-name-or-directory &key (model "text-embedding-004") api-key)
  "Loads the persona's memory.json, generates persona-memory-entity-summary-lines,
and indexes each line by its Gemini embedding. Returns a giant alist mapping (embedding-vector . line-string)."
  (let* ((persona-dir (resolve-persona-directory persona-name-or-directory))
         (memory-json-path (or (persona-memory-json-path persona-dir)
                               (error "Persona ~A does not contain memory.json."
                                      persona-name-or-directory)))
         (records (persona-memory-json-records memory-json-path))
         (entities (safe-getf records :entities))
         ;; Extract all lines using persona-memory-entity-summary-lines
         (lines (remove-duplicates
                 (mapcan #'persona-memory-entity-summary-lines entities)
                 :test #'string=)))
    (mapcar (lambda (line)
              (let ((embedding (string->embedding-vector line :model model :api-key api-key)))
                (cons embedding line)))
            lines)))

(defun search-persona-vector-database (query db &key (model "text-embedding-004") api-key)
  "Takes a QUERY prompt, gets its Gemini embedding, calculates cosine similarity
across the DB alist, and returns the top 8 results as a sorted alist of (similarity . line-string)."
  (let* ((query-embedding (string->embedding-vector query :model model :api-key api-key))
         (scored-lines
           (mapcar (lambda (pair)
                     (let* ((embedding (car pair))
                            (line (cdr pair))
                            (score (cosine-similarity query-embedding embedding)))
                       (cons score line)))
                   db))
         (sorted-lines (stable-sort scored-lines #'> :key #'car)))
    (subseq sorted-lines 0 (min 8 (length sorted-lines)))))
