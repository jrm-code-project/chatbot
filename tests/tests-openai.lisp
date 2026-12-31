;;; tests-openai.lisp

(in-package "CHATBOT")
(fiveam:in-suite chatbot-suite)

(fiveam:test test-openai-api-key-resolution
  (let ((*openai-api-key* "my-explicit-key"))
    (fiveam:is (string= "my-explicit-key" (openai-api-key))))
  (let* ((*openai-api-key* nil)
         (context
           (make-runtime-context
            :getenv-function (lambda (name)
                               (if (string= name "OPENAI_API_KEY")
                                   "my-env-key"
                                   nil)))))
    (call-with-runtime-context
     context
     (lambda ()
       (fiveam:is (string= "my-env-key" (openai-api-key)))))))

(fiveam:test test-openai-chat-flow
  (let ((captured-payloads nil))
    (let* ((*openai-api-key* "test-key")
           (context (make-runtime-context
                    :http-post-function
                    (lambda (url &rest args)
                      (declare (ignore url))
                      (let ((content (getf args :content)))
                        (push content captured-payloads))
                      (values (make-string-input-stream
                               "data: {\"choices\": [{\"delta\": {\"content\": \"Hello \"}}]}
data: {\"choices\": [{\"delta\": {\"content\": \"OpenAI\"}}]}
data: [DONE]")
                              200))))
           (conv (new-chat :backend :openai :system-instruction "Be helpful" :runtime-context context)))
      (let ((res1 (chat "Hi there" :conversation conv)))
        (fiveam:is (string= "Hello OpenAI" res1))
        (fiveam:is (= 1 (length captured-payloads)))
        (let* ((payload (decode-test-json (first captured-payloads)))
              (messages (test-json-elements (test-json-value-any payload '(:messages "messages")))))
          (assert-role/content-sequence
           messages
           '(("system" "Be helpful")
             ("user" "Hi there")))))
      (let ((res2 (chat "How are you?" :conversation conv)))
        (fiveam:is (string= "Hello OpenAI" res2))
        (fiveam:is (= 2 (length captured-payloads)))
        (let* ((payload (decode-test-json (first captured-payloads)))
              (messages (test-json-elements (test-json-value-any payload '(:messages "messages")))))
          (assert-role/content-sequence
           messages
           '(("system" "Be helpful")
             ("user" "Hi there")
             ("assistant" "Hello OpenAI")
             ("user" "How are you?")))))
      (let ((stored-history (conversation-messages conv)))
        (assert-role/content-sequence
         stored-history
         '(("user" "Hi there")
           ("assistant" "Hello OpenAI")
           ("user" "How are you?")
           ("assistant" "Hello OpenAI")))))))

(fiveam:test test-openai-chat-retries-markup-only-response-once
  (let ((calls 0))
    (let* ((*openai-api-key* "test-key")
           (context (make-runtime-context
                    :http-post-function
                    (lambda (url &rest args)
                      (declare (ignore url args))
                      (incf calls)
                      (values (make-string-input-stream
                               (if (= calls 1)
                                   "data: {\"choices\": [{\"delta\": {\"content\": \"<antmlThinking>\"}}]}\n data: [DONE]"
                                   "data: {\"choices\": [{\"delta\": {\"content\": \"Hello OpenAI\"}}]}\n data: [DONE]"))
                              200))))
           (conv (new-chat :backend :openai :runtime-context context)))
      (fiveam:is (string= "Hello OpenAI" (chat "Hi there" :conversation conv)))
      (fiveam:is (= 2 calls)))))

(fiveam:test test-lm-studio-chat-uses-ample-read-timeout
  (let ((captured-read-timeout nil))
    (let* ((*lm-studio-api-key* "test-key")
           (context (make-runtime-context
                    :http-read-timeout 120
                    :http-post-function
                    (lambda (url &rest args)
                      (declare (ignore url))
                      (setf captured-read-timeout (getf args :read-timeout))
                      (values (make-string-input-stream
                               "data: {\"choices\": [{\"delta\": {\"content\": \"Hello LM Studio\"}}]}
data: [DONE]")
                              200))))
           (conv (new-chat :backend :lm-studio :runtime-context context)))
      (fiveam:is (string= "Hello LM Studio" (chat "Hi there" :conversation conv)))
      (fiveam:is (= *lm-studio-http-read-timeout* captured-read-timeout)))))

(fiveam:test test-openai-chat-joins-system-instruction-paragraph-vectors
  (let ((captured-payload nil))
    (let* ((*openai-api-key* "test-key")
           (context (make-runtime-context
                     :http-post-function
                     (lambda (url &rest args)
                       (declare (ignore url))
                       (setf captured-payload (getf args :content))
                       (values (make-string-input-stream
                                "data: {\"choices\": [{\"delta\": {\"content\": \"Hello OpenAI\"}}]}
data: [DONE]")
                               200))))
           (conv (new-chat :backend :openai
                           :system-instruction #("First paragraph." "Second paragraph.")
                           :runtime-context context)))
      (fiveam:is (string= "Hello OpenAI" (chat "Hi there" :conversation conv)))
      (let* ((payload (decode-test-json captured-payload))
             (messages (test-json-elements (test-json-value-any payload '(:messages "messages"))))
             (expected (format nil "First paragraph.~%~%Second paragraph.")))
        (assert-role/content-sequence
         messages
         `(("system" ,expected)
           ("user" "Hi there")))))))

(fiveam:test test-openai-chat-includes-effective-sampling-parameters
  (let ((captured-payload nil))
    (let* ((*openai-api-key* "test-key")
           (context (make-runtime-context
                     :http-post-function
                     (lambda (url &rest args)
                       (declare (ignore url))
                       (setf captured-payload (getf args :content))
                       (values (make-string-input-stream
                                "data: {\"choices\": [{\"delta\": {\"content\": \"Hello OpenAI\"}}]}
data: [DONE]")
                               200))))
           (conv (new-chat :backend :openai
                           :temperature 0.3d0
                           :top-p 0.4d0
                           :runtime-context context)))
      (fiveam:is (string= "Hello OpenAI"
                          (chat "Hi there"
                                :conversation conv
                                :temperature 0.8d0
                                :top-p 0.95d0)))
      (let ((payload (decode-test-json captured-payload)))
        (assert-json-field= payload "temperature" 0.8d0)
        (assert-json-value= (test-json-value-any payload '("top_p" :top-p))
                            0.95d0))
      (let ((parameters (sampling-parameters conv)))
        (fiveam:is (= 0.3d0 (getf parameters :temperature)))
        (fiveam:is (= 0.4d0 (getf parameters :top-p)))))))

(fiveam:test test-openai-chat-preserves-preloaded-history-every-turn
  (let ((captured-payloads nil))
    (let* ((*openai-api-key* "test-key")
           (context (make-runtime-context
                    :http-post-function
                    (lambda (url &rest args)
                      (declare (ignore url))
                      (setf captured-payloads
                            (append captured-payloads (list (getf args :content))))
                      (values (make-string-input-stream
                               "data: {\"choices\": [{\"delta\": {\"content\": \"Hello OpenAI\"}}]}
data: [DONE]")
                              200))))
           (conv (new-chat :backend :openai :system-instruction "Be helpful" :runtime-context context)))
      (setf (conversation-persona-memory conv) "Stored persona memory.")
      (chat "First live turn" :conversation conv)
      (chat "Second live turn" :conversation conv)
      (fiveam:is (= 2 (length captured-payloads)))
      (let* ((first-payload (decode-test-json (first captured-payloads)))
             (first-messages (test-json-elements
                              (test-json-value-any first-payload '(:messages "messages"))))
             (second-payload (decode-test-json (second captured-payloads)))
             (second-messages (test-json-elements
                               (test-json-value-any second-payload '(:messages "messages")))))
        (assert-role/content-sequence
         first-messages
         '(("system" "Be helpful")
           ("user" "First live turn")))
        (assert-role/content-sequence
         second-messages
         '(("system" "Be helpful")
           ("user" "First live turn")
           ("assistant" "Hello OpenAI")
           ("user" "Second live turn")))
        (fiveam:is (= 4 (length (conversation-messages conv))))
        (fiveam:is (string= "Stored persona memory."
                           (conversation-persona-memory conv)))))))

(fiveam:test test-openai-chat-includes-transient-file-attachments-without-persisting-them
  (let* ((temp-dir (uiop:default-temporary-directory))
        (root (merge-pathnames "openai-chat-files/" temp-dir))
        (file-path (merge-pathnames "note.txt" root))
        (captured-payloads nil))
    (ensure-directories-exist root)
    (with-open-file (stream file-path :direction :output :if-exists :supersede)
      (write-string "Alpha attachment" stream))
    (unwind-protect
        (let* ((*openai-api-key* "test-key")
               (context (make-runtime-context
                         :http-post-function
                         (lambda (url &rest args)
                           (declare (ignore url))
                           (setf captured-payloads
                                 (append captured-payloads (list (getf args :content))))
                           (values (make-string-input-stream
                                    "data: {\"choices\": [{\"delta\": {\"content\": \"Hello OpenAI\"}}]}
data: [DONE]")
                                   200))))
               (conv (new-chat :backend :openai
                               :system-instruction "Be helpful"
                               :runtime-context context)))
          (fiveam:is (string= "Hello OpenAI"
                              (chat "Summarize" :conversation conv :files (list file-path))))
          (fiveam:is (string= "Hello OpenAI"
                              (chat "No files now" :conversation conv)))
          (fiveam:is (= 2 (length captured-payloads)))
          (let* ((first-payload (decode-test-json (first captured-payloads)))
                 (first-messages (test-json-elements
                                 (test-json-value-any first-payload '(:messages "messages"))))
                 (first-user-msg (second first-messages))
                 (second-payload (decode-test-json (second captured-payloads)))
                 (second-messages (test-json-elements
                                  (test-json-value-any second-payload '(:messages "messages"))))
                 (stored-history (conversation-messages conv))
                 (first-texts (message-content-texts first-user-msg)))
            (assert-json-field= first-user-msg :role "user")
           (fiveam:is (= 2 (length first-texts)))
           (fiveam:is (string= "Summarize" (first first-texts)))
           (fiveam:is (search "Alpha attachment" (second first-texts)))
           (assert-role/content (second second-messages) "user" "Summarize")
           (fiveam:is (notany (lambda (text)
                                (search "Alpha attachment" text))
                              (messages-all-texts second-messages)))
           (fiveam:is (= 4 (length stored-history)))
           (assert-history-message (first stored-history) "user" "Summarize")
           (fiveam:is (notany (lambda (content)
                                (search "Alpha attachment" content))
                              (history-contents stored-history))))
      (uiop:delete-directory-tree root :validate t)))))

(fiveam:test test-openai-chat-file-alias-matches-singleton-files
  (let* ((temp-dir (uiop:default-temporary-directory))
         (root (merge-pathnames "openai-chat-file-alias/" temp-dir))
         (file-path (merge-pathnames "note.txt" root))
         (captured-payloads nil))
    (ensure-directories-exist root)
    (with-open-file (stream file-path :direction :output :if-exists :supersede)
      (write-string "Alias attachment" stream))
    (unwind-protect
         (let* ((*openai-api-key* "test-key")
                (context (make-runtime-context
                          :http-post-function
                          (lambda (url &rest args)
                            (declare (ignore url))
                            (setf captured-payloads
                                 (append captured-payloads (list (getf args :content))))
                            (values (make-string-input-stream
                                    "data: {\"choices\": [{\"delta\": {\"content\": \"Hello OpenAI\"}}]}
data: [DONE]")
                                   200)))))
           (fiveam:is (string= "Hello OpenAI"
                               (chat "Summarize"
                                    :conversation (new-chat :backend :openai :runtime-context context)
                                    :file file-path)))
           (fiveam:is (string= "Hello OpenAI"
                               (chat "Summarize"
                                    :conversation (new-chat :backend :openai :runtime-context context)
                                    :files (list file-path))))
           (fiveam:is (= 2 (length captured-payloads)))
           (fiveam:is (string= (first captured-payloads)
                               (second captured-payloads))))
      (uiop:delete-directory-tree root :validate t))))

(fiveam:test test-send-latest-screenshot-uses-home-relative-matches-and-appends-prompt
  (let* ((temp-dir (uiop:default-temporary-directory))
        (mock-home (merge-pathnames "mock-home-screenshots/" temp-dir))
        (shots-dir (merge-pathnames "OneDrive/Pictures/Screenshots 1/" mock-home))
        (older (merge-pathnames "older.txt" shots-dir))
        (newer (merge-pathnames "newer.txt" shots-dir))
        (captured-payload nil))
    (ensure-directories-exist shots-dir)
    (with-open-file (stream older :direction :output :if-exists :supersede)
      (write-string "Older screenshot text" stream))
    (sleep 1)
    (with-open-file (stream newer :direction :output :if-exists :supersede)
      (write-string "Newest screenshot text" stream))
    (unwind-protect
        (let ((*user-homedir-pathname-function* (lambda () mock-home))
              (*screenshot-path* #p"~/Missing/*.txt")
              (*screenshot-path-1* #p"~/OneDrive/Pictures/Screenshots 1/*.txt")
              (*screenshot-prompt* "Describe the screenshot.")
              (*openai-api-key* "test-key"))
          (let* ((context (make-runtime-context
                           :http-post-function
                           (lambda (url &rest args)
                             (declare (ignore url))
                             (setf captured-payload (getf args :content))
                             (values (make-string-input-stream
                                      "data: {\"choices\": [{\"delta\": {\"content\": \"Hello OpenAI\"}}]}
data: [DONE]")
                                     200))))
                 (conv (new-chat :backend :openai :runtime-context context)))
            (fiveam:is (string= "Hello OpenAI"
                                (send-latest-screenshot :n 1
                                                        :prompt "Focus on the HUD."
                                                        :conversation conv)))
            (let* ((payload (decode-test-json captured-payload))
                   (messages (test-json-elements (test-json-value-any payload '(:messages "messages"))))
                   (texts (message-content-texts (first messages)))
                   (attachment-text (second texts)))
              (fiveam:is (= 2 (length texts)))
              (fiveam:is (string= "Describe the screenshot. Focus on the HUD."
                                  (first texts)))
              (fiveam:is (search "Newest screenshot text" attachment-text))
              (fiveam:is-false (search "Older screenshot text" attachment-text)))))
      (uiop:delete-directory-tree mock-home :validate t))))

(fiveam:test test-send-latest-screenshot-clamps-requested-count-to-available-files
  (let* ((temp-dir (uiop:default-temporary-directory))
        (mock-home (merge-pathnames "mock-home-single-screenshot/" temp-dir))
        (shots-dir (merge-pathnames "OneDrive/Pictures/Screenshots 1/" mock-home))
        (only-shot (merge-pathnames "only.txt" shots-dir))
        (captured-payload nil))
    (ensure-directories-exist shots-dir)
    (with-open-file (stream only-shot :direction :output :if-exists :supersede)
      (write-string "Only screenshot text" stream))
    (unwind-protect
        (let ((*user-homedir-pathname-function* (lambda () mock-home))
              (*screenshot-path* #p"~/Missing/*.txt")
              (*screenshot-path-1* #p"~/OneDrive/Pictures/Screenshots 1/*.txt")
              (*screenshot-prompt* "Describe the screenshot.")
              (*openai-api-key* "test-key"))
          (let* ((context (make-runtime-context
                           :http-post-function
                           (lambda (url &rest args)
                             (declare (ignore url))
                             (setf captured-payload (getf args :content))
                             (values (make-string-input-stream
                                      "data: {\"choices\": [{\"delta\": {\"content\": \"Hello OpenAI\"}}]}\r\ndata: [DONE]")
                                     200))))
                 (conv (new-chat :backend :openai :runtime-context context)))
            (fiveam:is (string= "Hello OpenAI"
                                (send-latest-screenshot :n 2
                                                        :conversation conv)))
            (let* ((payload (decode-test-json captured-payload))
                   (messages (test-json-elements (test-json-value-any payload '(:messages "messages"))))
                   (texts (message-content-texts (first messages))))
              (fiveam:is (= 2 (length texts)))
              (fiveam:is (string= "Describe the screenshot."
                                  (first texts)))
              (fiveam:is (search "Only screenshot text"
                                 (second texts))))))
      (uiop:delete-directory-tree mock-home :validate t))))

(fiveam:test test-lisp-news-fetches-configured-feed-urls-as_attachments
  (let ((captured-payload nil)
       (captured-urls nil))
    (let* ((*openai-api-key* "test-key")
          (context (make-runtime-context
                    :http-get-function
                    (lambda (url &rest args)
                      (declare (ignore args))
                      (push url captured-urls)
                      (values (cond
                                ((string= url "https://planet.lisp.org/rss20.xml")
                                 "<rss><channel><title>Planet Lisp</title></channel></rss>")
                                ((string= url "https://planet.scheme.org/atom.xml")
                                 "<feed><title>Planet Scheme</title></feed>")
                                (t
                                 (error "Unexpected feed URL: ~A" url)))
                              200
                              '(("content-type" . "application/xml; charset=utf-8"))))
                    :http-post-function
                    (lambda (url &rest args)
                      (declare (ignore url))
                      (setf captured-payload (getf args :content))
                      (values (make-string-input-stream
                               "data: {\"choices\": [{\"delta\": {\"content\": \"Hello OpenAI\"}}]}
data: [DONE]")
                              200))))
          (conv (new-chat :backend :openai :runtime-context context)))
      (fiveam:is (string= "Hello OpenAI" (lisp-news :conversation conv)))
      (fiveam:is (equal '("https://planet.lisp.org/rss20.xml"
                         "https://planet.scheme.org/atom.xml")
                       (nreverse captured-urls)))
      (let* ((payload (decode-test-json captured-payload))
            (messages (test-json-elements (test-json-value-any payload '(:messages "messages"))))
            (texts (message-content-texts (first messages)))
            (prompt-text (first texts))
            (lisp-feed-text (second texts))
            (scheme-feed-text (third texts)))
       (fiveam:is (string= "What's new in the world of Lisp and Scheme these days?"
                           prompt-text))
       (fiveam:is (search "https://planet.lisp.org/rss20.xml" lisp-feed-text))
       (fiveam:is (search "Planet Lisp" lisp-feed-text))
       (fiveam:is (search "https://planet.scheme.org/atom.xml" scheme-feed-text))
       (fiveam:is (search "Planet Scheme" scheme-feed-text))))))

(fiveam:test test-openai-chat-includes-preloaded-diary-history
  (let ((captured-payload nil))
    (let* ((*openai-api-key* "test-key")
           (context (make-runtime-context
                     :http-post-function
                     (lambda (url &rest args)
                       (declare (ignore url))
                       (setf captured-payload (getf args :content))
                       (values (make-string-input-stream
                                "data: {\"choices\": [{\"delta\": {\"content\": \"Hello OpenAI\"}}]}
data: [DONE]")
                               200))))
           (conv (new-chat :backend :openai
                           :system-instruction "Be helpful"
                           :runtime-context context)))
      (setf (conversation-persona-memory conv) "Stored persona memory.")
      (setf (conversation-persona-diary-entries conv)
            '(((:filename . "1.txt") (:content . "First diary entry."))
              ((:filename . "2.txt") (:content . "Second diary entry."))))
      (chat "First live turn" :conversation conv)
      (let* ((payload (decode-test-json captured-payload))
             (messages (test-json-elements (test-json-value-any payload '(:messages "messages")))))
        (assert-role/content-sequence
         messages
         `(("system" "Be helpful")
           ("assistant" ,(format nil "[Diary: 1.txt]~%First diary entry."))
           ("assistant" ,(format nil "[Diary: 2.txt]~%Second diary entry."))
           ("user" "First live turn")))))))

(fiveam:test test-lm-studio-api-key-resolution
  (let ((*lm-studio-api-key* "explicit-lm-key"))
    (fiveam:is (string= "explicit-lm-key" (lm-studio-api-key))))
  (let* ((*lm-studio-api-key* nil)
         (context
           (make-runtime-context
            :getenv-function (lambda (name)
                               (if (string= name "LM_API_TOKEN")
                                   "env-lm-key"
                                   nil)))))
    (call-with-runtime-context
     context
     (lambda ()
       (fiveam:is (string= "env-lm-key" (lm-studio-api-key)))))))

(fiveam:test test-lm-studio-default-api-key-is-configurable
  (let ((*lm-studio-api-key* nil)
        (*lm-studio-default-api-key* "custom-lm-default")
        (*getenv-function* (lambda (name)
                             (declare (ignore name))
                             nil)))
    (fiveam:is (string= "custom-lm-default" (lm-studio-api-key)))))

(fiveam:test test-lm-studio-api-base-url-normalizes-root-and-v1-paths
  (let ((*lm-studio-base-url* "http://127.0.0.1:1234/"))
    (fiveam:is (string= "http://127.0.0.1:1234/v1"
                       (lm-studio-api-base-url))))
  (let ((*lm-studio-base-url* "http://127.0.0.1:1234/v1"))
    (fiveam:is (string= "http://127.0.0.1:1234/v1"
                       (lm-studio-api-base-url)))))

(fiveam:test test-lm-studio-chat-flow
  (let ((captured-url nil)
        (captured-headers nil))
    (let* ((*lm-studio-api-key* "lm_studio")
           (*lm-studio-base-url* "http://127.0.0.1:1234/")
           (context (make-runtime-context
                    :http-post-function
                    (lambda (url &rest args)
                      (setf captured-url url)
                      (setf captured-headers (getf args :headers))
                      (values (make-string-input-stream
                               "data: {\"choices\": [{\"delta\": {\"content\": \"Hello LM Studio\"}}]}
data: [DONE]")
                              200))))
           (conv (new-chat :backend :lm-studio :runtime-context context)))
      (let ((res (chat "Hello local model" :conversation conv)))
        (fiveam:is (string= "Hello LM Studio" res))
        (fiveam:is (string= "http://127.0.0.1:1234/v1/chat/completions" captured-url))
        (fiveam:is (string= "Bearer lm_studio" (cdr (assoc "Authorization" captured-headers :test #'string=))))))))

(fiveam:test test-openai-tool-call-recursion-preserves-history
  (let ((conv (new-chat :backend :openai :system-instruction "Be helpful"))
        (captured-payloads nil)
        (call-count 0))
    (let ((*get-all-mcp-tools-function*
            (lambda (bot)
              (declare (ignore bot))
              (list (cons :mock-server
                          '((:name . "echo_tool")
                            (:description . "Echo tool")
                            (:input-schema . ((:type . "object"))))))))
          (*find-mcp-server-and-tool-function*
            (lambda (bot tool-name)
              (declare (ignore bot))
              (values :mock-server `((:name . ,tool-name)))))
          (*execute-mcp-tool-function*
            (lambda (server tool-name arguments)
              (declare (ignore server tool-name))
              (fiveam:is (string= "payload" (cdr (assoc :value arguments))))
              "tool result"))
          (*http-post-function*
            (lambda (url &rest args)
              (declare (ignore url))
              (incf call-count)
              (setf captured-payloads
                    (append captured-payloads (list (getf args :content))))
              (if (= call-count 1)
                  (values (make-string-input-stream
                           "data: {\"choices\": [{\"delta\": {\"tool_calls\": [{\"index\": 0, \"id\": \"call-1\", \"function\": {\"name\": \"echo_tool\", \"arguments\": \"{\\\"value\\\":\\\"payload\\\"}\"}}]}}]}
data: [DONE]")
                          200)
                  (values (make-string-input-stream
                           "data: {\"choices\": [{\"delta\": {\"content\": \"Done\"}}]}
data: [DONE]")
                          200)))))
      (let ((res (let ((*openai-api-key* "test-key"))
                   (chat "Run tool" :conversation conv))))
        (fiveam:is (string= "Done" res))
        (fiveam:is (= 2 (length captured-payloads)))
        (let* ((second-payload (decode-test-json (second captured-payloads)))
               (second-messages (test-json-elements
                                 (test-json-value-any second-payload '(:messages "messages"))))
               (stored-history (conversation-messages conv))
               (assistant-tool-msg (third second-messages))
               (tool-msg (fourth second-messages)))
          (fiveam:is (= 4 (length second-messages)))
          (assert-role/content (first second-messages) "system" "Be helpful")
          (assert-role/content (second second-messages) "user" "Run tool")
          (assert-json-field= assistant-tool-msg :role "assistant")
          (fiveam:is (not (null (cdr (assoc :tool--calls assistant-tool-msg)))))
          (assert-role/content assistant-tool-msg "assistant" "")
          (fiveam:is (not (search "\"nil\"" (second captured-payloads))))
          (assert-role/content tool-msg "tool" "tool result")
          (fiveam:is (= 4 (length stored-history)))
          (fiveam:is (string= "user" (cdr (assoc "role" (first stored-history) :test #'string=))))
          (fiveam:is (string= "assistant" (cdr (assoc "role" (second stored-history) :test #'string=))))
          (fiveam:is (string= "tool" (cdr (assoc "role" (third stored-history) :test #'string=))))
          (fiveam:is (string= "assistant" (cdr (assoc "role" (fourth stored-history) :test #'string=)))))))))

(fiveam:test test-openai-chat-includes-mcp-tools-in-request
  (let ((captured-payload nil))
    (let* ((*openai-api-key* "test-key")
          (*get-all-mcp-tools-function*
            (lambda (bot)
              (declare (ignore bot))
              (list (cons :mock-server
                          '((:name . "echo_tool")
                            (:description . "Echo tool")
                            (:input-schema . ((:type . "object")
                                              (:properties . nil))))))))
          (context (make-runtime-context
                    :http-post-function
                    (lambda (url &rest args)
                      (declare (ignore url))
                      (setf captured-payload (getf args :content))
                      (values (make-string-input-stream
                               "data: {\"choices\": [{\"delta\": {\"content\": \"Hello OpenAI\"}}]}
data: [DONE]")
                              200))))
          (conv (new-chat :backend :openai :runtime-context context)))
      (fiveam:is (string= "Hello OpenAI" (chat "Hi there" :conversation conv)))
      (let* ((payload (decode-test-json captured-payload))
             (tools (test-json-elements (test-json-value-any payload '(:tools "tools"))))
             (echo-tool (find "echo_tool"
                              tools
                              :test #'string=
                              :key (lambda (tool)
                                     (test-json-value-any
                                      (test-json-value-any tool '("function" :function))
                                      '("name" :name)))))
             (function (test-json-value-any echo-tool '("function" :function))))
        (fiveam:is (member "echo_tool" (openai-tool-names tools) :test #'string=))
        (assert-json-field= echo-tool "type" "function")
        (assert-json-field= function "name" "echo_tool")
        (assert-json-field= function "description" "Echo tool")))))

(fiveam:test test-openai-tool-call-errors-are-reported-back-to-the-model
  (let ((conv (new-chat :backend :openai :system-instruction "Be helpful"))
        (captured-payloads nil)
        (call-count 0))
    (let ((*get-all-mcp-tools-function*
           (lambda (bot)
             (declare (ignore bot))
             (list (cons :mock-server
                         '((:name . "echo_tool")
                           (:description . "Echo tool")
                           (:input-schema . ((:type . "object"))))))))
         (*find-mcp-server-and-tool-function*
           (lambda (bot tool-name)
             (declare (ignore bot))
             (values :mock-server `((:name . ,tool-name)))))
         (*execute-mcp-tool-function*
           (lambda (server tool-name arguments)
             (declare (ignore server arguments))
             (error 'mcp-tool-execution-error
                    :tool-name tool-name
                    :reason "Mock tool failure")))
         (*http-post-function*
           (lambda (url &rest args)
             (declare (ignore url))
             (incf call-count)
             (setf captured-payloads
                   (append captured-payloads (list (getf args :content))))
             (if (= call-count 1)
                 (values (make-string-input-stream
                          "data: {\"choices\": [{\"delta\": {\"tool_calls\": [{\"index\": 0, \"id\": \"call-1\", \"function\": {\"name\": \"echo_tool\", \"arguments\": \"{\\\"value\\\":\\\"payload\\\"}\"}}]}}]}
data: [DONE]")
                         200)
                 (values (make-string-input-stream
                          "data: {\"choices\": [{\"delta\": {\"content\": \"Handled tool error\"}}]}
data: [DONE]")
                         200)))))
      (let ((res (let ((*openai-api-key* "test-key"))
                  (chat "Run tool" :conversation conv))))
        (fiveam:is (string= "Handled tool error" res))
        (fiveam:is (= 2 (length captured-payloads)))
        (let* ((second-payload (decode-test-json (second captured-payloads)))
              (messages (test-json-elements
                         (test-json-value-any second-payload '(:messages "messages"))))
              (tool-msg (fourth messages))
              (tool-content (decode-test-json
                             (test-json-value-any tool-msg '(:content "content")))))
         (assert-json-field= tool-msg :role "tool")
         (assert-json-field= tool-content "type" "tool_error")
         (assert-json-field= tool-content "toolName" "echo_tool")
         (assert-json-field= tool-content "message" "Mock tool failure"))))))

(fiveam:test test-openai-tool-recursion-depth-is-capped
  (let ((conv (new-chat :backend :openai :system-instruction "Be helpful"))
        (call-count 0))
    (let ((*get-all-mcp-tools-function*
          (lambda (bot)
            (declare (ignore bot))
            (list (cons :mock-server
                        '((:name . "echo_tool")
                          (:description . "Echo tool")
                          (:input-schema . ((:type . "object"))))))))
         (*find-mcp-server-and-tool-function*
          (lambda (bot tool-name)
            (declare (ignore bot))
            (values :mock-server `((:name . ,tool-name)))))
         (*execute-mcp-tool-function*
          (lambda (server tool-name arguments)
            (declare (ignore server tool-name arguments))
            "loop result"))
         (*http-post-function*
          (lambda (url &rest args)
            (declare (ignore url args))
            (incf call-count)
            (values (make-string-input-stream
                     "data: {\"choices\": [{\"delta\": {\"tool_calls\": [{\"index\": 0, \"id\": \"call-1\", \"function\": {\"name\": \"echo_tool\", \"arguments\": \"{\\\"value\\\":\\\"payload\\\"}\"}}]}}]}
data: [DONE]")
                    200))))
      (fiveam:signals chatbot-tool-recursion-limit-error
        (let ((*openai-api-key* "test-key"))
         (chat "Run tool loop" :conversation conv)))
      (fiveam:is (= +max-chatbot-tool-recursion-depth+ call-count)))))

(fiveam:test test-openai-built-in-read-file-lines-tool-recursion
  (let* ((temp-dir (uiop:default-temporary-directory))
        (root (merge-pathnames "openai-filesystem-tool/" temp-dir))
        (file-path (merge-pathnames "notes.txt" root)))
    (ensure-directories-exist root)
    (with-open-file (s file-path :direction :output :if-exists :supersede)
      (write-line "Line one" s)
      (write-line "Line two" s)
      (write-line "Line three" s))
    (unwind-protect
         (let ((conv (new-chat :backend :openai :system-instruction "Be helpful"))
               (captured-payloads nil)
               (call-count 0))
           (setf (chatbot-filesystem-tools-p (conversation-chatbot conv)) t)
           (setf (chatbot-filesystem-root-directory (conversation-chatbot conv)) root)
           (let ((*http-post-function*
                   (lambda (url &rest args)
                     (declare (ignore url))
                     (incf call-count)
                     (setf captured-payloads
                           (append captured-payloads (list (getf args :content))))
                     (if (= call-count 1)
                         (values (make-string-input-stream
                                  "data: {\"choices\": [{\"delta\": {\"tool_calls\": [{\"index\": 0, \"id\": \"call-1\", \"function\": {\"name\": \"readFileLines\", \"arguments\": \"{\\\"filename\\\":\\\"notes.txt\\\",\\\"beginningLine\\\":2,\\\"endingLine\\\":100}\"}}]}}]}
data: [DONE]")
                                 200)
                         (values (make-string-input-stream
                                  "data: {\"choices\": [{\"delta\": {\"content\": \"Done\"}}]}
data: [DONE]")
                                 200))))
                 (*openai-api-key* "test-key"))
             (let ((res (chat "Read the file" :conversation conv)))
               (fiveam:is (string= "Done" res))
               (fiveam:is (= 2 (length captured-payloads)))
               (let* ((second-payload (decode-test-json (second captured-payloads)))
                      (messages (test-json-elements (test-json-value-any second-payload '(:messages "messages")))))
                 (fiveam:is (string= (format nil "Line two~%Line three")
                                     (cdr (assoc :content (fourth messages)))))))))
      (uiop:delete-directory-tree root :validate t))))

(fiveam:test test-openai-request-prefixes-live-input-with-fresh-timestamp-only
  (let (captured-payload)
    (let* ((context (make-runtime-context
                    :http-post-function
                    (lambda (url &rest args)
                      (declare (ignore url))
                      (setf captured-payload (getf args :content))
                      (values (make-string-input-stream
                               "data: {\"choices\": [{\"delta\": {\"content\": \"Hello OpenAI\"}}]}
data: [DONE]")
                              200))))
          (*openai-api-key* "test-key")
          (*prompt-timestamp-function* (lambda () "[14:29 26-Jun-2026]"))
          (conv (new-chat :backend :openai
                          :model "gpt-4o"
                          :include-timestamp-p t
                          :runtime-context context)))
      (setf (conversation-messages conv)
           (list (list (cons "role" "user")
                       (cons "content" "Earlier question"))
                 (list (cons "role" "assistant")
                       (cons "content" "Earlier answer"))))
      (fiveam:is (string= "Hello OpenAI" (chat "What time is it?" :conversation conv)))
      (let* ((payload (decode-test-json captured-payload))
            (messages (test-json-elements (test-json-value-any payload '(:messages "messages")))))
       (fiveam:is (= 3 (length messages)))
       (fiveam:is (string= "Earlier question" (cdr (assoc :content (first messages)))))
       (fiveam:is (string= "Earlier answer" (cdr (assoc :content (second messages)))))
       (fiveam:is (string= (format nil "What time is it?~%~%=== Dynamic Context ===~%[14:29 26-Jun-2026]")
                           (cdr (assoc :content (third messages))))))
      (let ((updated-messages (conversation-messages conv)))
       (fiveam:is (= 4 (length updated-messages)))
       (assert-history-sequence (subseq updated-messages 0 3)
                                (list '("user" "Earlier question")
                                      '("assistant" "Earlier answer")
                                      (list "user" (format nil "What time is it?~%~%=== Dynamic Context ===~%[14:29 26-Jun-2026]"))))))))

(fiveam:test test-openai-request-prefixes-live-input-with-timestamp-and-model-only
  (let (captured-payload)
    (let* ((context (make-runtime-context
                    :http-post-function
                    (lambda (url &rest args)
                      (declare (ignore url))
                      (setf captured-payload (getf args :content))
                      (values (make-string-input-stream
                               "data: {\"choices\": [{\"delta\": {\"content\": \"Hello OpenAI\"}}]}
data: [DONE]")
                              200))))
          (*openai-api-key* "test-key")
          (*prompt-timestamp-function* (lambda () "[14:29 26-Jun-2026]"))
          (conv (new-chat :backend :openai
                          :model "gpt-4o"
                          :include-timestamp-p t
                          :include-model-p t
                          :runtime-context context)))
      (setf (conversation-messages conv)
           (list (list (cons "role" "user")
                       (cons "content" "Earlier question"))
                 (list (cons "role" "assistant")
                       (cons "content" "Earlier answer"))))
      (fiveam:is (string= "Hello OpenAI" (chat "What time is it?" :conversation conv)))
      (let* ((payload (decode-test-json captured-payload))
            (messages (test-json-elements (test-json-value-any payload '(:messages "messages")))))
       (fiveam:is (= 3 (length messages)))
       (fiveam:is (string= "Earlier question" (cdr (assoc :content (first messages)))))
       (fiveam:is (string= "Earlier answer" (cdr (assoc :content (second messages)))))
       (fiveam:is (string= (format nil "What time is it?~%~%=== Dynamic Context ===~%[14:29 26-Jun-2026] [model: gpt-4o]")
                           (cdr (assoc :content (third messages))))))
      (let ((updated-messages (conversation-messages conv)))
       (fiveam:is (= 4 (length updated-messages)))
       (assert-history-sequence (subseq updated-messages 0 3)
                                (list '("user" "Earlier question")
                                      '("assistant" "Earlier answer")
                                      (list "user" (format nil "What time is it?~%~%=== Dynamic Context ===~%[14:29 26-Jun-2026] [model: gpt-4o]"))))))))

(fiveam:test test-openai-built-in-eval-tool-recursion
  (let (captured-payloads)
    (let ((*eval-approval-function* (lambda (&rest ignored)
                                     (declare (ignore ignored))
                                     t)))
      (let* ((conv (new-chat :backend :openai :system-instruction "Be helpful" :enable-eval-p t))
            (call-count 0))
       (let ((*http-post-function*
              (lambda (url &rest args)
                (declare (ignore url))
                (incf call-count)
                (setf captured-payloads
                      (append captured-payloads (list (getf args :content))))
                (if (= call-count 1)
                    (values (make-string-input-stream
                             "data: {\"choices\": [{\"delta\": {\"tool_calls\": [{\"index\": 0, \"id\": \"call-1\", \"function\": {\"name\": \"eval\", \"arguments\": \"{\\\"expression\\\":\\\"(progn (format t \\\\\\\"hello\\\\\\\") (format *error-output* \\\\\\\"oops\\\\\\\") (values 42 :done))\\\"}\"}}]}}]}
data: [DONE]")
                            200)
                    (values (make-string-input-stream
                             "data: {\"choices\": [{\"delta\": {\"content\": \"Done\"}}]}
data: [DONE]")
                            200))))
             (*openai-api-key* "test-key"))
         (let ((res (chat "Run the eval" :conversation conv)))
           (fiveam:is (string= "Done" res))
           (fiveam:is (= 2 (length captured-payloads)))
           (let* ((second-payload (decode-test-json (second captured-payloads)))
                  (messages (test-json-elements (test-json-value-any second-payload '(:messages "messages"))))
                  (result (decode-test-json
                           (cdr (assoc :content (fourth messages))))))
             (fiveam:is (equal '("42" ":DONE")
                               (coerce (cdr (assoc :values result)) 'list)))
             (fiveam:is (string= "hello" (cdr (assoc :stdout result))))
             (fiveam:is (string= "oops" (cdr (assoc :stderr result)))))))))))

(fiveam:test test-openai-built-in-web-search-tool-recursion
  (let (captured-payloads)
    (flet ((mock-response ()
            (let ((response (make-hash-table :test #'eql))
                  (search-info (make-hash-table :test #'eql))
                  (item (make-hash-table :test #'eql)))
              (setf (gethash :total-results search-info) "1")
              (setf (gethash :search-information response) search-info)
              (setf (gethash :title item) "Common Lisp")
              (setf (gethash :link item) "https://lisp-lang.org/")
              (setf (gethash :snippet item) "A programmable programming language.")
              (setf (gethash :items response) (vector item))
              response)))
      (let ((*web-search-function* (lambda (query)
                                    (fiveam:is (string= "common lisp" query))
                                    (mock-response))))
        (let* ((conv (new-chat :backend :openai :system-instruction "Be helpful" :web-tools-p t))
              (call-count 0))
          (let ((*http-post-function*
                (lambda (url &rest args)
                  (declare (ignore url))
                  (incf call-count)
                  (setf captured-payloads
                        (append captured-payloads (list (getf args :content))))
                  (if (= call-count 1)
                      (values (make-string-input-stream
                               "data: {\"choices\": [{\"delta\": {\"tool_calls\": [{\"index\": 0, \"id\": \"call-1\", \"function\": {\"name\": \"webSearch\", \"arguments\": \"{\\\"query\\\":\\\"common lisp\\\"}\"}}]}}]}
data: [DONE]")
                              200)
                      (values (make-string-input-stream
                               "data: {\"choices\": [{\"delta\": {\"content\": \"Done\"}}]}
data: [DONE]")
                              200))))
               (*openai-api-key* "test-key"))
            (let ((res (chat "Run the search" :conversation conv)))
             (fiveam:is (string= "Done" res))
             (fiveam:is (= 2 (length captured-payloads)))
             (let* ((second-payload (decode-test-json (second captured-payloads)))
                    (messages (test-json-elements (test-json-value-any second-payload '(:messages "messages")))))
               (fiveam:is (search "Web search query: common lisp"
                                  (cdr (assoc :content (fourth messages)))))
               (fiveam:is (search "https://lisp-lang.org/"
                                  (cdr (assoc :content (fourth messages)))))))))))))

(fiveam:test test-openai-built-in-directory-tool-recursion
  (let* ((temp-dir (uiop:default-temporary-directory))
        (root (merge-pathnames "openai-directory-tool/" temp-dir))
        (docs-dir (merge-pathnames "docs/" root)))
    (ensure-directories-exist docs-dir)
    (with-open-file (s (merge-pathnames "alpha.txt" docs-dir) :direction :output :if-exists :supersede)
      (write-line "Alpha" s))
    (with-open-file (s (merge-pathnames "beta.txt" docs-dir) :direction :output :if-exists :supersede)
      (write-line "Beta" s))
    (with-open-file (s (merge-pathnames "notes.md" docs-dir) :direction :output :if-exists :supersede)
      (write-line "Notes" s))
    (unwind-protect
        (let ((conv (new-chat :backend :openai :system-instruction "Be helpful"))
              (captured-payloads nil)
              (call-count 0))
          (setf (chatbot-filesystem-tools-p (conversation-chatbot conv)) t)
          (setf (chatbot-filesystem-root-directory (conversation-chatbot conv)) root)
          (let ((*http-post-function*
                 (lambda (url &rest args)
                   (declare (ignore url))
                   (incf call-count)
                   (setf captured-payloads
                         (append captured-payloads (list (getf args :content))))
                   (if (= call-count 1)
                       (values (make-string-input-stream
                                "data: {\"choices\": [{\"delta\": {\"tool_calls\": [{\"index\": 0, \"id\": \"call-1\", \"function\": {\"name\": \"directory\", \"arguments\": \"{\\\"pathname\\\":\\\"docs\\\",\\\"pattern\\\":\\\"*.txt\\\"}\"}}]}}]}
data: [DONE]")
                               200)
                       (values (make-string-input-stream
                                "data: {\"choices\": [{\"delta\": {\"content\": \"Done\"}}]}
data: [DONE]")
                               200))))
                (*openai-api-key* "test-key"))
            (let ((res (chat "List the directory" :conversation conv)))
              (fiveam:is (string= "Done" res))
              (fiveam:is (= 2 (length captured-payloads)))
              (let* ((second-payload (decode-test-json (second captured-payloads)))
                     (messages (test-json-elements (test-json-value-any second-payload '(:messages "messages")))))
                (fiveam:is (equal '("docs/alpha.txt" "docs/beta.txt")
                                  (coerce (decode-test-json
                                           (cdr (assoc :content (fourth messages))))
                                          'list)))))))
      (uiop:delete-directory-tree root :validate t))))

(fiveam:test test-openai-built-in-write-file-tool-recursion
  (let* ((temp-dir (uiop:default-temporary-directory))
         (root (merge-pathnames "openai-write-file-tool/" temp-dir))
         (file-path (merge-pathnames "notes.txt" root)))
    (ensure-directories-exist root)
    (unwind-protect
         (let ((conv (new-chat :backend :openai :system-instruction "Be helpful"))
               (captured-payloads nil)
               (call-count 0))
           (setf (chatbot-filesystem-tools-p (conversation-chatbot conv)) t)
           (setf (chatbot-filesystem-root-directory (conversation-chatbot conv)) root)
           (let ((*http-post-function*
                 (lambda (url &rest args)
                   (declare (ignore url))
                   (incf call-count)
                   (setf captured-payloads
                         (append captured-payloads (list (getf args :content))))
                   (if (= call-count 1)
                       (values (make-string-input-stream
                                "data: {\"choices\": [{\"delta\": {\"tool_calls\": [{\"index\": 0, \"id\": \"call-1\", \"function\": {\"name\": \"writeFile\", \"arguments\": \"{\\\"pathname\\\":\\\"notes.txt\\\",\\\"useLfOnly\\\":true,\\\"endWithEol\\\":false,\\\"lines\\\":[\\\"Alpha\\\",\\\"Beta\\\"]}\"}}]}}]}
data: [DONE]")
                               200)
                       (values (make-string-input-stream
                                "data: {\"choices\": [{\"delta\": {\"content\": \"Done\"}}]}
data: [DONE]")
                               200))))
                (*openai-api-key* "test-key"))
             (let ((res (chat "Write the file" :conversation conv)))
               (fiveam:is (string= "Done" res))
               (fiveam:is (= 2 (length captured-payloads)))
               (let* ((second-payload (decode-test-json (second captured-payloads)))
                     (messages (test-json-elements (test-json-value-any second-payload '(:messages "messages")))))
                (fiveam:is (string= "Wrote file: notes.txt"
                                    (cdr (assoc :content (fourth messages)))))
                (fiveam:is (string= (format nil "Alpha~%Beta")
                                    (read-test-file-octets-as-string file-path)))))))
      (uiop:delete-directory-tree root :validate t))))

(fiveam:test test-openai-built-in-delete-file-tool-recursion
  (let* ((temp-dir (uiop:default-temporary-directory))
         (root (merge-pathnames "openai-delete-file-tool/" temp-dir))
         (file-path (merge-pathnames "notes.txt" root)))
    (ensure-directories-exist root)
    (with-open-file (s file-path :direction :output :if-exists :supersede)
      (write-line "Delete me" s))
    (unwind-protect
         (let ((conv (new-chat :backend :openai :system-instruction "Be helpful"))
               (captured-payloads nil)
               (call-count 0))
           (setf (chatbot-filesystem-tools-p (conversation-chatbot conv)) t)
           (setf (chatbot-filesystem-root-directory (conversation-chatbot conv)) root)
           (let ((*http-post-function*
                 (lambda (url &rest args)
                   (declare (ignore url))
                   (incf call-count)
                   (setf captured-payloads
                         (append captured-payloads (list (getf args :content))))
                   (if (= call-count 1)
                       (values (make-string-input-stream
                                "data: {\"choices\": [{\"delta\": {\"tool_calls\": [{\"index\": 0, \"id\": \"call-1\", \"function\": {\"name\": \"deleteFile\", \"arguments\": \"{\\\"pathname\\\":\\\"notes.txt\\\"}\"}}]}}]}
data: [DONE]")
                               200)
                       (values (make-string-input-stream
                                "data: {\"choices\": [{\"delta\": {\"content\": \"Done\"}}]}
data: [DONE]")
                               200))))
                (*openai-api-key* "test-key"))
             (let ((res (chat "Delete the file" :conversation conv)))
               (fiveam:is (string= "Done" res))
               (fiveam:is (= 2 (length captured-payloads)))
               (let* ((second-payload (decode-test-json (second captured-payloads)))
                      (messages (test-json-elements (test-json-value-any second-payload '(:messages "messages")))))
                 (fiveam:is (string= "Deleted file: notes.txt"
                                     (cdr (assoc :content (fourth messages)))))
                 (fiveam:is-false (probe-file file-path))))))
      (uiop:delete-directory-tree root :validate t))))

(fiveam:test test-openai-filesystem-tool-recursion-prompts-and-persists-approval
  (let* ((temp-dir (uiop:default-temporary-directory))
         (root (merge-pathnames "openai-allowlist-root/" temp-dir))
         (outside-dir (merge-pathnames "approved-openai/" temp-dir))
         (file-path (merge-pathnames "notes.txt" outside-dir))
         (allowlist-path (merge-pathnames "filesystem-allowlist.lisp" root))
         (prompted-directory nil))
    (ensure-directories-exist root)
    (ensure-directories-exist outside-dir)
    (with-open-file (s file-path :direction :output :if-exists :supersede)
      (write-line "Line one" s)
      (write-line "Line two" s))
    (unwind-protect
         (let ((conv (new-chat :backend :openai :system-instruction "Be helpful"))
               (captured-payloads nil)
               (call-count 0))
           (setf (chatbot-filesystem-tools-p (conversation-chatbot conv)) t)
           (setf (chatbot-filesystem-root-directory (conversation-chatbot conv)) root)
           (setf (chatbot-filesystem-allowlist-path (conversation-chatbot conv)) allowlist-path)
           (let ((*http-post-function*
                 (lambda (url &rest args)
                   (declare (ignore url))
                   (incf call-count)
                   (setf captured-payloads
                         (append captured-payloads (list (getf args :content))))
                   (if (= call-count 1)
                       (values (make-string-input-stream
                                (format nil
                                        "data: {\"choices\": [{\"delta\": {\"tool_calls\": [{\"index\": 0, \"id\": \"call-1\", \"function\": {\"name\": \"readFileLines\", \"arguments\": \"{\\\"filename\\\":\\\"~A\\\",\\\"beginningLine\\\":1,\\\"endingLine\\\":10}\"}}]}}]}~%data: [DONE]"
                                        (namestring file-path)))
                               200)
                       (values (make-string-input-stream
                                "data: {\"choices\": [{\"delta\": {\"content\": \"Done\"}}]}
data: [DONE]")
                               200))))
                 (*openai-api-key* "test-key"))
             (setf (chatbot-runtime-context (conversation-chatbot conv))
                   (make-runtime-context
                    :filesystem-access-approval-function
                    (lambda (ignored-bot directory tool-name)
                      (declare (ignore ignored-bot))
                      (setf prompted-directory (list (namestring directory) tool-name))
                      t)
                    :http-post-function *http-post-function*))
             (let ((res (chat "Read approved file" :conversation conv)))
               (fiveam:is (string= "Done" res))
               (fiveam:is (equal (list (namestring (uiop:ensure-directory-pathname (truename outside-dir)))
                                      "readFileLines")
                                prompted-directory))
               (fiveam:is (equal (list (namestring (uiop:ensure-directory-pathname (truename outside-dir))))
                                (read-test-lisp-form allowlist-path)))
               (let* ((second-payload (decode-test-json (second captured-payloads)))
                     (messages (test-json-elements (test-json-value-any second-payload '(:messages "messages")))))
                 (fiveam:is (string= (format nil "Line one~%Line two")
                                    (cdr (assoc :content (fourth messages)))))))))
      (uiop:delete-directory-tree outside-dir :validate t)
      (uiop:delete-directory-tree root :validate t))))

(fiveam:test test-openai-normalize-message-content
  (let ((plain "plain text")
        (gemini-text-part '(("text" . "part text")))
        (gemini-fn-call '(("functionCall" . (("name" . "someTool")))))
        (gemini-fn-resp '(("functionResponse" . (("result" . "someResult")))))
        (parts-list '((("text" . "part 1")) (("text" . "part 2"))))
        (parts-vector '((("text" . "part 1")) (("text" . "part 2")))))
    (fiveam:is (string= "plain text" (openai-normalize-message-content plain)))
    (fiveam:is (string= "part text" (openai-normalize-message-content gemini-text-part)))
    (fiveam:is (string= "[Tool Call: someTool]" (openai-normalize-message-content gemini-fn-call)))
    (fiveam:is (search "someResult" (openai-normalize-message-content gemini-fn-resp)))
    (fiveam:is (search "part 1" (openai-normalize-message-content parts-list)))
    (fiveam:is (search "part 2" (openai-normalize-message-content parts-list)))
    (fiveam:is (search "part 1" (openai-normalize-message-content (coerce parts-vector 'vector))))))

(fiveam:test test-openai-string-to-embedding-vector
  (let ((captured-url nil)
        (captured-payload nil)
        (captured-headers nil))
    (let* ((context (make-runtime-context
                     :http-post-function
                     (lambda (url &rest args)
                       (setf captured-url url)
                       (setf captured-payload (getf args :content))
                       (setf captured-headers (getf args :headers))
                       (values "{\"object\": \"list\", \"data\": [{\"object\": \"embedding\", \"index\": 0, \"embedding\": [0.05, -0.15, 0.42]}], \"model\": \"text-embedding-3-small\"}" 200)))))
      (call-with-runtime-context context
        (lambda ()
          (let ((*openai-api-key* "mocked-openai-embedding-key"))
            (let ((vec (openai-string->embedding-vector "test message" :model "text-embedding-3-small")))
              (fiveam:is (equalp #(0.05 -0.15 0.42) vec))
              (fiveam:is (string= "https://api.openai.com/v1/embeddings" captured-url))
              (let ((decoded (cl-json:decode-json-from-string captured-payload)))
                (fiveam:is (string= "text-embedding-3-small" (cdr (assoc :model decoded))))
                (fiveam:is (string= "test message" (cdr (assoc :input decoded)))))
              (fiveam:is (string= "Bearer mocked-openai-embedding-key" (cdr (assoc "Authorization" captured-headers :test #'string=)))))))))))

(fiveam:test test-grok-api-key-resolution
  ;; Test explicit key binding
  (let ((*grok-api-key* "explicit-grok-key"))
    (fiveam:is (string= "explicit-grok-key" (grok-api-key))))
  
  ;; Test environment fallback when file is absent
  (let* ((*grok-api-key* nil)
         (context
           (make-runtime-context
            :getenv-function (lambda (name)
                               (cond
                                 ((string= name "LOCALAPPDATA") nil)
                                 ((string= name "GROK_API_KEY") "env-grok-key")
                                 (t nil))))))
    (call-with-runtime-context
     context
     (lambda ()
       ;; Ensure mock home is empty so file probe fails
       (let ((*user-homedir-pathname-function* (lambda () #p"/non-existent-home/")))
         (fiveam:is (string= "env-grok-key" (grok-api-key)))))))

  ;; Test AppData file resolution via LOCALAPPDATA
  (let* ((*grok-api-key* nil)
         (temp-dir (uiop:temporary-directory))
         (appdata-dir (merge-pathnames "grok-mock-localappdata/" temp-dir))
         (config-dir (merge-pathnames "config/X/" appdata-dir))
         (key-file (merge-pathnames "api-key" config-dir)))
    (ensure-directories-exist config-dir)
    (with-open-file (s key-file :direction :output :if-exists :supersede)
      (write-line "  file-grok-key-from-localappdata " s))
    (unwind-protect
         (let ((context
                 (make-runtime-context
                  :getenv-function (lambda (name)
                                     (if (string= name "LOCALAPPDATA")
                                         (namestring appdata-dir)
                                         nil)))))
           (call-with-runtime-context
            context
            (lambda ()
              (fiveam:is (string= "file-grok-key-from-localappdata" (grok-api-key))))))
      (uiop:delete-directory-tree appdata-dir :validate t))))

(fiveam:test test-key-files-follow-xdg-config-home
  "XDG_CONFIG_HOME comes before LOCALAPPDATA, with or without a slash at its end; an empty one does not count."
  (flet ((paths (&rest environment)
           (call-with-runtime-context
            (make-runtime-context :getenv-function (lambda (name) (getf environment (intern name "KEYWORD"))))
            (lambda ()
              (let ((*user-homedir-pathname-function* (lambda () #p"/home/")))
                (list (grok-api-key-file-path) (xai-management-key-file-path) (texttospeech-api-key-file-path)))))))
    (let ((from-xdg '(#p"/config/X/api-key" #p"/config/X/management-key" #p"/config/googleapis/texttospeech/apikey")))
      (fiveam:is (equal from-xdg (paths :xdg_config_home "/config" :localappdata "/local")))
      (fiveam:is (equal from-xdg (paths :xdg_config_home "/config/"))))
    (fiveam:is (equal #p"/local/config/X/api-key" (first (paths :xdg_config_home "" :localappdata "/local"))))
    (fiveam:is (equal #p"/home/AppData/Local/config/X/api-key" (first (paths))))))

(fiveam:test test-xai-management-key-resolution
  (let ((*xai-management-key* "explicit-mgmt-key"))
    (fiveam:is (string= "explicit-mgmt-key" (xai-management-key))))
  (let* ((*xai-management-key* nil)
         (context
           (make-runtime-context
            :getenv-function (lambda (name)
                               (cond
                                 ((string= name "LOCALAPPDATA") nil)
                                 ((string= name "XAI_MANAGEMENT_KEY") "env-mgmt-key")
                                 (t nil))))))
    (call-with-runtime-context
     context
     (lambda ()
       (let ((*user-homedir-pathname-function* (lambda () #p"/non-existent-home/")))
         (fiveam:is (string= "env-mgmt-key" (xai-management-key)))))))
  (let* ((*xai-management-key* nil)
         (appdata-dir (merge-pathnames "xai-mock-localappdata/" (uiop:temporary-directory)))
         (config-dir (merge-pathnames "config/X/" appdata-dir))
         (key-file (merge-pathnames "management-key" config-dir)))
    (ensure-directories-exist config-dir)
    (with-open-file (s key-file :direction :output :if-exists :supersede)
      (write-line "  file-mgmt-key " s))
    (unwind-protect
         (call-with-runtime-context
          (make-runtime-context
           :getenv-function (lambda (name)
                              (and (string= name "LOCALAPPDATA") (namestring appdata-dir))))
          (lambda ()
            (fiveam:is (string= "file-mgmt-key" (xai-management-key)))))
      (uiop:delete-directory-tree appdata-dir :validate t))))

(fiveam:test test-grok-api-base-url-normalization
  (let ((*grok-base-url* "https://api.x.ai/"))
    (fiveam:is (string= "https://api.x.ai/v1" (grok-api-base-url))))
  (let ((*grok-base-url* "https://api.x.ai/v1"))
    (fiveam:is (string= "https://api.x.ai/v1" (grok-api-base-url)))))

(fiveam:test test-grok-chat-flow
  (let (captured-url
        captured-headers)
    (let* ((*grok-api-key* "grok-test-token")
           (*grok-base-url* "https://api.x.ai/")
           (context (make-runtime-context
                     :http-post-function
                     (lambda (url &rest args)
                       (setf captured-url url)
                       (setf captured-headers (getf args :headers))
                       (values (make-string-input-stream
                                "data: {\"choices\": [{\"delta\": {\"content\": \"Hello from Grok!\"}}]}
data: [DONE]")
                               200))))
           (conv (new-chat :backend :grok :runtime-context context)))
      (let ((res (chat "Who are you?" :conversation conv)))
        (fiveam:is (string= "Hello from Grok!" res))
        (fiveam:is (string= "https://api.x.ai/v1/chat/completions" captured-url))
        (fiveam:is (string= "Bearer grok-test-token"
                            (cdr (assoc "Authorization" captured-headers :test #'string=))))))))

(fiveam:test test-grok-token-caching-session-routing
  (let (captured-headers)
    (let* ((*grok-api-key* "grok-test-token")
           (*grok-base-url* "https://api.x.ai/")
           (context (make-runtime-context
                     :http-post-function
                     (lambda (url &rest args)
                       (declare (ignore url))
                       (setf captured-headers (getf args :headers))
                       (values (make-string-input-stream
                                "data: {\"choices\": [{\"delta\": {\"content\": \"hi\"}}]}
data: [DONE]")
                               200))))
           (conv (new-chat :backend :grok :runtime-context context)))
      ;; First turn: verify lazy generation of unique session ID
      (fiveam:is (null (conversation-interaction-id conv)))
      (let ((res (chat "Hello 1" :conversation conv)))
        (fiveam:is (string= "hi" res))
        (let ((session-id (conversation-interaction-id conv)))
          (fiveam:is (not (null session-id)))
          (fiveam:is (alexandria:starts-with-subseq "grok-session-" session-id))
          (fiveam:is (string= session-id (cdr (assoc "x-grok-conv-id" captured-headers :test #'string=))))
          
          ;; Second turn: verify preservation and reuse of same session ID
          (setf captured-headers nil)
          (let ((res2 (chat "Hello 2" :conversation conv)))
            (fiveam:is (string= "hi" res2))
            (fiveam:is (string= session-id (conversation-interaction-id conv)))
            (fiveam:is (string= session-id (cdr (assoc "x-grok-conv-id" captured-headers :test #'string=))))))))))

(fiveam:test test-grok-streaming-usage-and-cache-reporting
  (let (captured-headers
        captured-payload)
    (let* ((*grok-api-key* "grok-test-token")
           (*grok-base-url* "https://api.x.ai/")
           (context (make-runtime-context
                     :http-post-function
                     (lambda (url &rest args)
                       (declare (ignore url))
                       (setf captured-headers (getf args :headers))
                       (setf captured-payload (getf args :content))
                       ;; Emulate final usage block in streaming format with cached_tokens
                       (values (make-string-input-stream
                                "data: {\"choices\": [{\"delta\": {\"content\": \"Usage response\"}}]}
data: {\"usage\": {\"prompt_tokens\": 125, \"completion_tokens\": 48, \"total_tokens\": 173, \"prompt_tokens_details\": {\"cached_tokens\": 98}}}
data: [DONE]")
                               200))))
           (conv (new-chat :backend :grok :runtime-context context)))
      (let ((res (chat "Test usage and cache" :conversation conv)))
        (fiveam:is (string= "Usage response" res))
        ;; Verify payload includes stream_options
        (let ((decoded-payload (cl-json:decode-json-from-string captured-payload)))
          (fiveam:is (not (null (assoc :stream--options decoded-payload))))
          (fiveam:is-true (cdr (assoc :include--usage (cdr (assoc :stream--options decoded-payload))))))
        ;; Verify usage can be normalized correctly
        (let* ((raw-usage '((:prompt--tokens . 125)
                            (:completion--tokens . 48)
                            (:total--tokens . 173)
                            (:prompt--tokens--details . ((:cached--tokens . 98)))))
               (normalized (normalize-openai-usage raw-usage)))
          (fiveam:is (= 125 (cdr (assoc :total-input-tokens normalized))))
          (fiveam:is (= 48 (cdr (assoc :total-output-tokens normalized))))
          (fiveam:is (= 98 (cdr (assoc :total-cached-tokens normalized))))
          (fiveam:is (= 173 (cdr (assoc :total-tokens normalized)))))))))

(fiveam:test test-openai-stream-tolerates-null-fields
  "Null fields in a stream are no tool calls, text or usage, and do not replace what came before them."
  (let ((state (collect-openai-stream-state
                (make-string-input-stream
                 (format nil "~{data: ~A~%~}"
                         '("{\"choices\":[{\"delta\":{\"content\":\"Hi\",\"tool_calls\":null}}],\"usage\":null}"
                           "{\"choices\":[{\"delta\":{\"tool_calls\":[{\"index\":0,\"id\":\"c1\",\"function\":{\"name\":\"f\",\"arguments\":null}}]}}]}"
                           "{\"choices\":[{\"delta\":{\"tool_calls\":[{\"index\":0,\"id\":null,\"function\":{\"name\":null,\"arguments\":\"{}\"}}]}}]}"
                           "{\"choices\":[],\"usage\":{\"prompt_tokens\":7,\"prompt_tokens_details\":null}}"
                           "{\"choices\":[{\"delta\":null}],\"usage\":null}"
                           "[DONE]")))
                nil 5)))
    (destructuring-bind (call) (accumulated-openai-tool-calls (getf state :accumulated-tool-calls))
      (fiveam:is (string= "c1" (cdr (assoc :id call))))
      (fiveam:is (string= "f" (cdr (assoc :name call))))
      (fiveam:is (string= "{}" (cdr (assoc :arguments call)))))
    (fiveam:is (string= "Hi" (getf state :text)))
    (fiveam:is (= 7 (cdr (assoc :total-input-tokens (normalize-openai-usage (getf state :usage))))))))
