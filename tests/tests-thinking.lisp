;;; tests-thinking.lisp - the built-in sequentialThinking tool

(in-package "CHATBOT")
(fiveam:in-suite chatbot-suite)

(defun think (bot json)
  "Returns the JSON text that sequentialThinking returns to BOT for the arguments JSON, as a model writes them."
  (execute-chatbot-tool-by-name-json-arguments bot "sequentialThinking" json "test"))

(defun thinking-error (bot json)
  "Returns the reason that sequentialThinking gives BOT for failing with JSON, or NIL if it does not fail."
  (handler-case (progn (think bot json) nil)
    (mcp-tool-execution-error (condition) (mcp-tool-execution-error-reason condition))))

(defun make-logging-chatbot (stream &key (logging-enabled-p t))
  "Returns a chatbot that logs to STREAM."
  (make-instance 'chatbot
                 :runtime-context (make-runtime-context :logging-enabled-p logging-enabled-p
                                                        :log-stream stream)))

(fiveam:test test-sequential-thinking-keeps-count
  (let* ((log (make-string-output-stream))
         (bot (make-logging-chatbot log))
         (other-bot (make-logging-chatbot log)))
    (fiveam:is (string= "{\"thoughtNumber\":1,\"totalThoughts\":2,\"nextThoughtNeeded\":true,\"branches\":[],\"thoughtHistoryLength\":1}"
                        (think bot "{\"thought\":\"Hm.\",\"thoughtNumber\":1,\"totalThoughts\":2,\"nextThoughtNeeded\":true}")))
    ;; a thought beyond the expected total raises it, and some models send everything as strings
    (fiveam:is (string= "{\"thoughtNumber\":3,\"totalThoughts\":3,\"nextThoughtNeeded\":false,\"branches\":[],\"thoughtHistoryLength\":2}"
                        (think bot "{\"thought\":\"Ah.\",\"thoughtNumber\":\"3\",\"totalThoughts\":\"2\",\"nextThoughtNeeded\":\"false\"}")))
    (fiveam:is (equal '("Ah." "Hm.") (mapcar #'thought/text (chatbot-thoughts bot))))
    ;; each chatbot has thoughts of its own, and a clone begins with none
    (fiveam:is (null (chatbot-thoughts other-bot)))
    (fiveam:is (null (chatbot-thoughts (clone-chatbot bot))))
    (fiveam:is (search "\"thoughtHistoryLength\":1}"
                       (think other-bot "{\"thought\":\"Eh?\",\"thoughtNumber\":1,\"totalThoughts\":1,\"nextThoughtNeeded\":false}")))
    (fiveam:is (= 2 (length (chatbot-thoughts bot))))))

(fiveam:test test-sequential-thinking-branches-and-revisions
  (let* ((log (make-string-output-stream))
         (bot (make-logging-chatbot log)))
    (flet ((branches (json)
             (coerce (mcp-val :branches (cl-json:decode-json-from-string (think bot json))) 'list)))
      (fiveam:is (null (branches "{\"thought\":\"a\",\"thoughtNumber\":1,\"totalThoughts\":5,\"nextThoughtNeeded\":true}")))
      (fiveam:is (null (branches "{\"thought\":\"b\",\"thoughtNumber\":2,\"totalThoughts\":5,\"nextThoughtNeeded\":true,\"isRevision\":true,\"revisesThought\":1}")))
      (fiveam:is (equal '("slow") (branches "{\"thought\":\"c\",\"thoughtNumber\":3,\"totalThoughts\":5,\"nextThoughtNeeded\":true,\"branchFromThought\":1,\"branchId\":\"slow\"}")))
      (fiveam:is (equal '("slow" "fast") (branches "{\"thought\":\"d\",\"thoughtNumber\":3,\"totalThoughts\":5,\"nextThoughtNeeded\":true,\"branchFromThought\":1,\"branchId\":\"fast\"}")))
      (fiveam:is (equal '("slow" "fast") (branches "{\"thought\":\"e\",\"thoughtNumber\":4,\"totalThoughts\":5,\"nextThoughtNeeded\":true,\"branchFromThought\":3,\"branchId\":\"slow\"}")))
      ;; a name alone makes no branch
      (fiveam:is (equal '("slow" "fast") (branches "{\"thought\":\"f\",\"thoughtNumber\":5,\"totalThoughts\":5,\"nextThoughtNeeded\":false,\"branchId\":\"lost\"}"))))
    (let ((text (get-output-stream-string log)))
      (mapc (lambda (line) (fiveam:is (search line text)))
            '("[THOUGHT 1/5] a" "[THOUGHT 2/5 (revises thought 1)] b"
              "[THOUGHT 3/5 (branches from thought 1 as slow)] c")))))

(fiveam:test test-sequential-thinking-log-can-be-off
  (let* ((log (make-string-output-stream))
         (bot (make-logging-chatbot log :logging-enabled-p nil)))
    (think bot "{\"thought\":\"Hush.\",\"thoughtNumber\":1,\"totalThoughts\":1,\"nextThoughtNeeded\":false}")
    (fiveam:is (string= "" (get-output-stream-string log)))
    (fiveam:is (= 1 (length (chatbot-thoughts bot))))))

(fiveam:test test-sequential-thinking-forgets-the-oldest
  (let ((*maximum-retained-thoughts* 2)
        (bot (make-logging-chatbot (make-string-output-stream))))
    (think bot "{\"thought\":\"a\",\"thoughtNumber\":1,\"totalThoughts\":3,\"nextThoughtNeeded\":true,\"branchFromThought\":1,\"branchId\":\"x\"}")
    (think bot "{\"thought\":\"b\",\"thoughtNumber\":2,\"totalThoughts\":3,\"nextThoughtNeeded\":true}")
    (fiveam:is (search "\"branches\":[],\"thoughtHistoryLength\":2}"
                       (think bot "{\"thought\":\"c\",\"thoughtNumber\":3,\"totalThoughts\":3,\"nextThoughtNeeded\":false}")))
    (fiveam:is (equal '("c" "b") (mapcar #'thought/text (chatbot-thoughts bot))))))

(fiveam:test test-sequential-thinking-rejects-bad-arguments
  (let* ((log (make-string-output-stream))
         (bot (make-logging-chatbot log)))
    (mapc (lambda (reason json)
            (fiveam:is (search reason (thinking-error bot json))))
          '("thoughtNumber must be an integer" "thought must be a non-empty string" "nextThoughtNeeded is required"
            "thoughtNumber must be at least 1" "nextThoughtNeeded must be a boolean" "revisesThought must be at least 1")
          '("{}"
            "{\"thoughtNumber\":1,\"totalThoughts\":1,\"nextThoughtNeeded\":true}"
            "{\"thought\":\"a\",\"thoughtNumber\":1,\"totalThoughts\":1}"
            "{\"thought\":\"a\",\"thoughtNumber\":0,\"totalThoughts\":1,\"nextThoughtNeeded\":true}"
            "{\"thought\":\"a\",\"thoughtNumber\":1,\"totalThoughts\":1,\"nextThoughtNeeded\":\"perhaps\"}"
            "{\"thought\":\"a\",\"thoughtNumber\":1,\"totalThoughts\":1,\"nextThoughtNeeded\":true,\"revisesThought\":-1}"))
    ;; a thought that is refused was never had
    (fiveam:is (null (chatbot-thoughts bot)))
    (fiveam:is (string= "" (get-output-stream-string log)))))

(fiveam:test test-sequential-thinking-appears-in-provider-declarations
  (let ((bot (make-instance 'chatbot)))
    (mapc (lambda (functions)
            (let* ((declaration (find "sequentialThinking" functions
                                      :test #'equal
                                      :key (lambda (item) (mcp-val "name" item))))
                   (json (cl-json:encode-json-to-string (mcp-val "parameters" declaration))))
              (fiveam:is (not (null declaration)))
              ;; OpenAI's limit
              (fiveam:is (<= (length (mcp-val "description" declaration)) 1024))
              (mapc (lambda (property)
                      (fiveam:is (search (format nil "\"~A\":{" property) json)))
                    '("thought" "thoughtNumber" "totalThoughts" "nextThoughtNeeded" "isRevision"
                      "revisesThought" "branchFromThought" "branchId"))))
          (list (mcp-val "functionDeclarations" (first (generate-content-request-tools bot)))
                (interaction-request-tools bot)
                (mapcar (lambda (item) (mcp-val "function" item)) (openai-request-tools bot))))))
