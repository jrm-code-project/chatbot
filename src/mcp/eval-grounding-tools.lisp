;;; -*- Lisp -*-
;;; eval-grounding-tools.lisp - built-in chatbot eval and grounding helpers

(in-package "CHATBOT")

(defun whitespace-only-stream-remaining-p (stream)
  "Returns true when the remainder of STREAM contains only whitespace."
  (let ((eof-marker (gensym "EOF")))
    (loop for char = (read-char stream nil eof-marker)
          until (eq char eof-marker)
          always (find char '(#\Space #\Tab #\Newline #\Return #\Page)))))

(defun read-eval-tool-form (expression tool-name)
  "Reads exactly one Lisp form from EXPRESSION with reader eval disabled."
  (handler-case
      (let ((*read-eval* nil)
            (*package* (find-package "CHATBOT")))
        (with-input-from-string (stream expression)
          (let ((eof-marker (gensym "EOF")))
            (let ((form (read stream nil eof-marker)))
              (when (eq form eof-marker)
                (error 'mcp-tool-execution-error
                       :tool-name tool-name
                       :reason "expression must contain one s-expression."))
              (unless (whitespace-only-stream-remaining-p stream)
                (error 'mcp-tool-execution-error
                       :tool-name tool-name
                       :reason "expression must contain exactly one s-expression."))
              form))))
    (mcp-tool-execution-error (e)
      (error e))
    (error (e)
      (error 'mcp-tool-execution-error
             :tool-name tool-name
             :reason (format nil "Failed to parse expression: ~A" e)))))

(defun approve-chatbot-eval-expression (bot expression tool-name)
  "Requests approval to evaluate EXPRESSION for BOT."
  (let ((approval-function (current-eval-approval-function
                            (chatbot-runtime-context bot))))
    (unless approval-function
      (error 'mcp-tool-execution-error
             :tool-name tool-name
             :reason "No eval approval function is configured."))
    (let ((approval (funcall approval-function bot expression tool-name)))
      (unless (and approval (not (stringp approval)))
        (error 'mcp-tool-execution-error
               :tool-name tool-name
               :reason (tool-approval-denied-reason
                        approval
                        "Evaluation denied by user."))))
    t))

(defun eval-tool-result-json (values stdout stderr)
  "Returns a stable JSON result string for VALUES, STDOUT, and STDERR."
  (cl-json:encode-json-to-string
   `(("values" . ,(coerce (mapcar #'prin1-to-string values) 'vector))
     ("stdout" . ,stdout)
     ("stderr" . ,stderr))))

(defun hash-table-value-any (table keys)
  "Returns the first value present in TABLE for any of KEYS."
  (when (hash-table-p table)
    (dolist (key keys nil)
      (multiple-value-bind (value foundp) (gethash key table)
        (when foundp
          (return value))))))

(defun normalize-grounding-search-response (response tool-name)
  "Returns RESPONSE as a hash table or signals an execution error."
  (unless (hash-table-p response)
    (error 'mcp-tool-execution-error
           :tool-name tool-name
           :reason "Search returned an unexpected response shape."))
  response)

(defun grounding-search-items (response)
  "Returns the result items vector/list from RESPONSE."
  (let ((items (hash-table-value-any response '(:items "items"))))
    (cond
      ((vectorp items) (coerce items 'list))
      ((listp items) items)
      (t nil))))

(defun format-grounding-search-results (label query response tool-name)
  "Formats grounding RESPONSE into stable text for LABEL and QUERY."
  (let* ((normalized (normalize-grounding-search-response response tool-name))
         (items (grounding-search-items normalized))
         (search-info (hash-table-value-any normalized '(:search-information "searchInformation" :search--information)))
         (total-results (or (hash-table-value-any search-info '(:total-results "totalResults" :total--results))
                            (and items (princ-to-string (length items)))
                            "0")))
    (with-output-to-string (stream)
      (format stream "~A query: ~A~%Total results: ~A" label query total-results)
      (if items
          (loop for item in items
                for index from 1
                for title = (or (hash-table-value-any item '(:title "title"))
                                "(untitled)")
                for link = (or (hash-table-value-any item '(:link "link"))
                               "(no link)")
                for snippet = (or (hash-table-value-any item '(:snippet "snippet"))
                                  "")
                do (format stream "~%~%~D. ~A~%URL: ~A" index title link)
                   (when (string/= snippet "")
                     (format stream "~%Snippet: ~A" snippet)))
          (format stream "~%~%No results found.")))))

(defun run-grounding-search (tool-name label function query)
  "Runs grounding search FUNCTION for QUERY and formats a stable tool result."
  (handler-case
      (format-grounding-search-results label
                                       query
                                       (funcall function query)
                                       tool-name)
    (mcp-tool-execution-error (e)
      (error e))
    (error (e)
      (error 'mcp-tool-execution-error
             :tool-name tool-name
             :reason (format nil "Search failed for query ~S: ~A" query e)))))

(defparameter *eval-tool-timeout-seconds* 60
  "Maximum number of seconds an approved eval tool expression may run.")

(defun execute-approved-eval-expression (expression form tool-name)
  "Evaluates FORM and returns a structured JSON string with values and captured output."
  (let ((stdout-stream (make-string-output-stream))
        (stderr-stream (make-string-output-stream)))
    (let ((*standard-output* stdout-stream)
          (*error-output* stderr-stream)
          (*package* (find-package "CHATBOT")))
      (handler-case
          (let ((values (trivial-timeout:with-timeout (*eval-tool-timeout-seconds*)
                          (multiple-value-list (eval form)))))
            (eval-tool-result-json values
                                   (get-output-stream-string stdout-stream)
                                   (get-output-stream-string stderr-stream)))
        (trivial-timeout:timeout-error ()
          (let ((stdout (get-output-stream-string stdout-stream))
                (stderr (get-output-stream-string stderr-stream)))
            (error 'mcp-tool-execution-error
                   :tool-name tool-name
                   :reason (format nil "Evaluation timed out after ~D seconds.~@[~%stdout:~%~A~]~@[~%stderr:~%~A~]"
                                   *eval-tool-timeout-seconds*
                                   (and (string/= stdout "") stdout)
                                   (and (string/= stderr "") stderr)))))
        (error (e)
          (let ((stdout (get-output-stream-string stdout-stream))
                (stderr (get-output-stream-string stderr-stream)))
            (error 'mcp-tool-execution-error
                   :tool-name tool-name
                   :reason (format nil "Evaluation failed for expression ~S: ~A~@[~%stdout:~%~A~]~@[~%stderr:~%~A~]"
                                   expression
                                   e
                                   (and (string/= stdout "") stdout)
                                   (and (string/= stderr "") stderr)))))))))

(defun execute-web-search-tool (bot arguments tool-name)
  "Runs the built-in web grounding search tool."
  (unless (chatbot-web-tools-p bot)
    (error 'mcp-tool-execution-error
           :tool-name tool-name
           :reason "Web grounding tools are not enabled."))
  (let ((query (normalize-builtin-tool-string-argument
                (or (mcp-val "query" arguments)
                    (mcp-val :query arguments))
                "query"
                tool-name)))
    (format t "~&Googling: ~A~%" query)
    (run-grounding-search tool-name
                         "Web search"
                         *web-search-function*
                         query)))

(defun execute-hyperspec-search-tool (bot arguments tool-name)
  "Runs the built-in HyperSpec grounding search tool."
  (unless (chatbot-web-tools-p bot)
    (error 'mcp-tool-execution-error
           :tool-name tool-name
           :reason "Web grounding tools are not enabled."))
  (run-grounding-search tool-name
                        "HyperSpec search"
                        *hyperspec-search-function*
                        (normalize-builtin-tool-string-argument
                         (or (mcp-val "query" arguments)
                             (mcp-val :query arguments))
                         "query"
                         tool-name)))

(defun execute-fetch-url-tool (bot arguments tool-name)
  "Runs the built-in fetchUrl tool, retrieving the raw content of a web page."
  (unless (chatbot-web-tools-p bot)
    (error 'mcp-tool-execution-error
           :tool-name tool-name
           :reason "Web grounding tools are not enabled."))
  (let ((url (normalize-builtin-tool-string-argument
              (or (mcp-val "url" arguments)
                  (mcp-val :url arguments))
              "url"
              tool-name)))
    (handler-case
        (get-web-request url)
      (mcp-tool-execution-error (e)
        (error e))
      (error (e)
        (error 'mcp-tool-execution-error
               :tool-name tool-name
               :reason (format nil "Failed to fetch URL ~S: ~A" url e))))))

(defun execute-narc-peek-tool (bot arguments tool-name)
  "Runs the built-in narcPeek tool, returning the captured Narc frame as an image tool result."
  (declare (ignore bot arguments))
  (unless (narc-available-p)
    (error 'mcp-tool-execution-error
           :tool-name tool-name
           :reason "Narc capture scripts are not available."))
  (handler-case
      (narc-peek-frame)
    (error (e)
      (error 'mcp-tool-execution-error
             :tool-name tool-name
             :reason (format nil "Narc peek failed: ~A" e)))))

(defun execute-boss-peek-tool (bot arguments tool-name)
  "Returns a live Facecam JPEG as native tool media without requesting approval."
  (declare (ignore bot arguments))
  (handler-case
      (multiple-value-bind (image-path diagnostic) (capture-facecam-frame)
        (unless image-path
          (error 'mcp-tool-execution-error
                 :tool-name tool-name
                 :reason (or diagnostic "Facecam capture produced no image.")))
        (let ((attachment (make-chat-file-attachment image-path)))
          (make-tool-media-result
           :mime-type (cdr (assoc :mime-type attachment))
           :base64-data (cdr (assoc :base64-data attachment))
           :description (format nil "Study camera capture (~A)"
                                (cdr (assoc :display-name attachment))))))
    (mcp-tool-execution-error (condition)
      (error condition))
    (error (condition)
      (error 'mcp-tool-execution-error
             :tool-name tool-name
             :reason (format nil "Boss peek failed: ~A" condition)))))

(defparameter *narc-type-function* 'narc-type!
  "Function called with the V-Bridge command list and :DELAY-MS to type on the Narc.")

(defun execute-narc-type-tool (bot arguments tool-name)
  "Runs the built-in narcType tool after approval, typing text on the Narc keyboard."
  (unless (chatbot-enable-narc-type-p bot)
    (error 'mcp-tool-execution-error
           :tool-name tool-name
           :reason "narcType tool is not enabled."))
  (unless (narc-type-available?)
    (error 'mcp-tool-execution-error
           :tool-name tool-name
           :reason "The V-Bridge BLE sender script is not available."))
  (let* ((text (normalize-builtin-tool-string-argument
                (or (mcp-val "text" arguments) (mcp-val :text arguments))
                "text"
                tool-name))
         (press-enter (multiple-value-bind (foundp value)
                          (builtin-tool-argument arguments "pressEnter" :press-enter)
                        (or (not foundp)
                            (normalize-builtin-tool-boolean-argument foundp value "pressEnter" tool-name))))
         (delay-ms (multiple-value-bind (foundp value)
                       (builtin-tool-argument arguments "delayMs" :delay-ms)
                     (let ((delay (if foundp
                                      (normalize-builtin-tool-integer-argument value "delayMs" tool-name)
                                      50)))
                       (unless (<= 0 delay 1000)
                         (error 'mcp-tool-execution-error
                                :tool-name tool-name
                                :reason "delayMs must be between 0 and 1000."))
                       delay)))
         (commands (handler-case (narc-type-commands text :press-enter press-enter)
                     (error (e)
                       (error 'mcp-tool-execution-error
                              :tool-name tool-name
                              :reason (princ-to-string e))))))
    (let ((approval (funcall *narc-type-approval-function* bot text tool-name)))
      (unless (and approval (not (stringp approval)))
        (error 'mcp-tool-execution-error
               :tool-name tool-name
               :reason (tool-approval-denied-reason
                        approval
                        "Typing on the Narc denied by user."))))
    (handler-case
        (progn (funcall *narc-type-function* commands :delay-ms delay-ms)
               (format nil "Typed ~D characters on the Narc~:[~; and pressed Enter~]."
                       (length (remove #\Newline text))
                       (narc-pressed-enter? commands)))
      (error (e)
        (error 'mcp-tool-execution-error
               :tool-name tool-name
               :reason (format nil "narcType failed: ~A" e))))))

(defun execute-narc-chord-tool (bot arguments tool-name)
  "Runs the built-in narcChord tool, pressing a key chord on the Narc keyboard."
  (unless (chatbot-enable-narc-type-p bot)
    (error 'mcp-tool-execution-error
           :tool-name tool-name
           :reason "narcChord tool is not enabled."))
  (unless (narc-type-available?)
    (error 'mcp-tool-execution-error
           :tool-name tool-name
           :reason "The V-Bridge BLE sender script is not available."))
  (multiple-value-bind (foundp chord) (builtin-tool-argument arguments "chord" :chord)
    (unless foundp
      (error 'mcp-tool-execution-error :tool-name tool-name :reason "chord is required."))
    (let ((commands (handler-case (narc-chord-wire-commands chord)
                      (error (e)
                        (error 'mcp-tool-execution-error
                               :tool-name tool-name :reason (princ-to-string e))))))
      (handler-case
          (progn (funcall *narc-type-function* commands :delay-ms 50)
                 (format nil "Pressed chord ~A (~{~A~^ ~}) on the Narc." chord commands))
        (error (e)
          (error 'mcp-tool-execution-error
                 :tool-name tool-name
                 :reason (format nil "narcChord failed: ~A" e)))))))

(defun send-narc-key-state-command (bot tool-name command-function arguments keyed-p
                                    &optional (argument-name "key"))
  "Sends the command built by COMMAND-FUNCTION   (called with the key argument when KEYED-P, else with no
  arguments) to the Narc. Returns the sent command."
  (unless (chatbot-enable-narc-type-p bot)
    (error 'mcp-tool-execution-error
           :tool-name tool-name
           :reason (format nil "~A tool is not enabled." tool-name)))
  (unless (narc-type-available?)
    (error 'mcp-tool-execution-error
           :tool-name tool-name
           :reason "The V-Bridge BLE sender script is not available."))
  (let ((command
          (handler-case
              (if keyed-p
                  (multiple-value-bind (foundp key)
                      (builtin-tool-argument arguments argument-name (intern (string-upcase argument-name) :keyword))
                    (unless foundp
                      (error "~A is required." argument-name))
                    (funcall command-function key))
                  (funcall command-function))
            (error (e)
              (error 'mcp-tool-execution-error
                     :tool-name tool-name :reason (princ-to-string e))))))
    (handler-case (funcall *narc-type-function* (list command) :delay-ms 50)
      (error (e)
        (error 'mcp-tool-execution-error
               :tool-name tool-name
               :reason (format nil "~A failed: ~A" tool-name e))))
    command))

(defun execute-narc-press-tool (bot arguments tool-name)
  (format nil "Holding key (~A). Remember to release it with narcRelease."
          (send-narc-key-state-command bot tool-name #'narc-press-wire-command! arguments t)))

(defun execute-narc-release-tool (bot arguments tool-name)
  (format nil "Released key (~A)."
          (send-narc-key-state-command bot tool-name #'narc-release-wire-command! arguments t)))

(defun execute-narc-release-all-tool (bot arguments tool-name)
  (declare (ignore arguments))
  (format nil "Released all keys (~A)."
          (send-narc-key-state-command bot tool-name #'narc-release-all-wire-command! nil nil)))

(defun execute-narc-raw-hid-tool (bot arguments tool-name)
  (format nil "Sent raw HID report (~A)."
          (send-narc-key-state-command bot tool-name #'narc-raw-hid-command arguments t "report")))

(defun execute-narc-click-tool (bot arguments tool-name)
  "Runs the built-in narcClick tool, moving the Narc's absolute pointer and clicking."
  (unless (chatbot-enable-narc-type-p bot)
    (error 'mcp-tool-execution-error
           :tool-name tool-name
           :reason "narcClick tool is not enabled."))
  (unless (narc-type-available?)
    (error 'mcp-tool-execution-error
           :tool-name tool-name
           :reason "The V-Bridge BLE sender script is not available."))
  (flet ((integer-argument (name keyword default)
           (multiple-value-bind (foundp value) (builtin-tool-argument arguments name keyword)
             (cond (foundp (normalize-builtin-tool-integer-argument value name tool-name))
                   (default)
                   (t (error 'mcp-tool-execution-error
                             :tool-name tool-name
                             :reason (format nil "~A is required." name)))))))
    (let* ((x (integer-argument "x" :x nil))
           (y (integer-argument "y" :y nil))
           (clicks (integer-argument "clicks" :clicks 1))
           (button (multiple-value-bind (foundp value) (builtin-tool-argument arguments "button" :button)
                     (if foundp value "left")))
           (commands (handler-case (narc-click-commands x y :button button :clicks clicks)
                       (error (e)
                         (error 'mcp-tool-execution-error
                                :tool-name tool-name :reason (princ-to-string e))))))
      (handler-case
          (progn (funcall *narc-type-function* commands :delay-ms 50)
                 (if (rest commands)
                     (format nil "Clicked ~A ~D time~:P at (~D, ~D) on the Narc (~{~A~^ ~})."
                             button clicks x y commands)
                     (format nil "Moved the Narc pointer to (~D, ~D) (~{~A~^ ~})." x y commands)))
        (error (e)
          (error 'mcp-tool-execution-error
                 :tool-name tool-name
                 :reason (format nil "narcClick failed: ~A" e)))))))

(defun execute-narc-calibrate-tool (bot arguments tool-name)
  "Runs the built-in narcCalibrate tool, sending the S: calibration command to the dongle."
  (unless (chatbot-enable-narc-type-p bot)
    (error 'mcp-tool-execution-error
           :tool-name tool-name
           :reason "narcCalibrate tool is not enabled."))
  (unless (narc-type-available?)
    (error 'mcp-tool-execution-error
           :tool-name tool-name
           :reason "The V-Bridge BLE sender script is not available."))
  (flet ((integer-argument (name keyword)
           (multiple-value-bind (foundp value) (builtin-tool-argument arguments name keyword)
             (unless foundp
               (error 'mcp-tool-execution-error
                      :tool-name tool-name
                      :reason (format nil "~A is required." name)))
             (normalize-builtin-tool-integer-argument value name tool-name))))
    (let* ((width (integer-argument "screenWidth" :screen-width))
           (height (integer-argument "screenHeight" :screen-height))
           (x-offset (integer-argument "screenXOffset" :screen-x-offset))
           (y-offset (integer-argument "screenYOffset" :screen-y-offset))
           (command (handler-case (narc-calibrate-command width height x-offset y-offset)
                      (error (e)
                        (error 'mcp-tool-execution-error
                               :tool-name tool-name :reason (princ-to-string e))))))
      (handler-case
          (progn (funcall *narc-type-function* (list command) :delay-ms 50)
                 (setf *narc-screen-width* width
                       *narc-screen-height* height)
                 (format nil "Calibrated the Narc pointer: width ~D, height ~D, x offset ~D, y offset ~D (~A)."
                         width height x-offset y-offset command))
        (error (e)
          (error 'mcp-tool-execution-error
                 :tool-name tool-name
                 :reason (format nil "narcCalibrate failed: ~A" e)))))))

(defun execute-query-memory-tool (bot arguments tool-name)
  "Runs the built-in queryMemory tool, proactively querying BOT's persona-scoped vector store
Memory collection (the same vector database consulted automatically before each prompt)
for the top 3 semantic matches to the given query."
  (let ((persona (chatbot-persona-name bot)))
    (unless persona
      (error 'mcp-tool-execution-error
             :tool-name tool-name
             :reason "Semantic memory is not available (no persona is configured)."))
    (unless (memory-rag-supported? bot)
      (error 'mcp-tool-execution-error
             :tool-name tool-name
             :reason "Semantic memory is only available with the :google and :gemini backends."))
    (let ((query (normalize-builtin-tool-string-argument
                  (or (mcp-val "query" arguments)
                      (mcp-val :query arguments))
                  "query"
                  tool-name)))
      (query-persona-memory-tool-text persona query 3))))

(defun execute-eval-tool (bot arguments tool-name)
  "Runs the built-in eval tool after approval."
  (unless (chatbot-enable-eval-p bot)
    (error 'mcp-tool-execution-error
           :tool-name tool-name
           :reason "Eval tool is not enabled."))
  (let* ((expression (normalize-builtin-tool-string-argument
                      (or (mcp-val "expression" arguments)
                          (mcp-val :expression arguments))
                      "expression"
                      tool-name))
         (form (read-eval-tool-form expression tool-name)))
    (approve-chatbot-eval-expression bot expression tool-name)
    (execute-approved-eval-expression expression form tool-name)))
