;;; tests-google.lisp

(in-package "CHATBOT")
(fiveam:in-suite chatbot-suite)

(fiveam:test test-google-chat-flow
  (let ((captured-url nil)
        (captured-headers nil)
        (captured-content nil))
    (let* ((*gemini-base-url* "https://example.test/gemini")
           (context (make-runtime-context
                    :gemini-api-key-function (lambda () "mocked-google-api-key")
                    :http-post-function
                    (lambda (url &rest args)
                      (setf captured-url url)
                      (setf captured-headers (getf args :headers))
                      (setf captured-content (getf args :content))
                      (values "{\"candidates\": [{\"content\": {\"parts\": [{\"text\": \"Hello from Google non-streaming\"}], \"role\": \"model\"}}]}" 200))))
           (conv (new-chat :backend :google :system-instruction "Be concise" :runtime-context context)))
      (let* ((callback-called nil)
            (res (chat "Hi Google"
                       :conversation conv
                       :callback (lambda (text)
                                   (setf callback-called text)))))
        (fiveam:is (string= "Hello from Google non-streaming" res))
        (fiveam:is (string= "Hello from Google non-streaming" callback-called))
        (fiveam:is (string= "https://example.test/gemini/models/gemini-3.5-flash:generateContent" captured-url))
        (fiveam:is (string= "mocked-google-api-key" (cdr (assoc "x-goog-api-key" captured-headers :test #'string=))))
        (fiveam:is (string= "application/json" (cdr (assoc "Content-Type" captured-headers :test #'string=))))
        (let* ((payload (cl-json:decode-json-from-string captured-content))
              (contents (mcp-val :contents payload)))
          (fiveam:is (= 1 (length contents)))
          (assert-google-message-texts (first contents) "user" '("Hi Google"))
          (assert-google-system-instruction-texts payload '("Be concise")))))))

(fiveam:test test-google-chat-preserves-system-instruction-paragraph-vectors
  (let ((captured-content nil))
    (let* ((*gemini-base-url* "https://example.test/gemini")
          (context (make-runtime-context
                    :gemini-api-key-function (lambda () "mocked-google-api-key")
                    :http-post-function
                    (lambda (url &rest args)
                      (declare (ignore url))
                      (setf captured-content (getf args :content))
                      (values "{\"candidates\": [{\"content\": {\"parts\": [{\"text\": \"Hello from Google non-streaming\"}], \"role\": \"model\"}}]}" 200))))
          (conv (new-chat :backend :google
                          :system-instruction #("First paragraph." "Second paragraph.")
                          :runtime-context context)))
      (fiveam:is (string= "Hello from Google non-streaming"
                         (chat "Hi Google" :conversation conv)))
      (let* ((payload (cl-json:decode-json-from-string captured-content))
             (parts (message-part-texts (mcp-val :system-instruction payload))))
        (fiveam:is (equal '("First paragraph." "Second paragraph.")
                          parts)))))) 

(fiveam:test test-google-chat-includes-generation-config
  (let ((captured-content nil))
    (let* ((*gemini-base-url* "https://example.test/gemini")
           (context (make-runtime-context
                     :gemini-api-key-function (lambda () "mocked-google-api-key")
                     :http-post-function
                     (lambda (url &rest args)
                       (declare (ignore url))
                       (setf captured-content (getf args :content))
                       (values "{\"candidates\": [{\"content\": {\"parts\": [{\"text\": \"Hello from Google non-streaming\"}], \"role\": \"model\"}}]}" 200))))
           (conv (new-chat :backend :google
                           :temperature 0.6d0
                           :top-p 0.85d0
                           :runtime-context context)))
      (fiveam:is (string= "Hello from Google non-streaming"
                          (chat "Hi Google" :conversation conv)))
      (let ((generation-config (test-json-value-any (decode-test-json captured-content)
                                                    '("generationConfig" :generation-config))))
        (assert-json-field= generation-config "temperature" 0.6d0)
        (assert-json-value= (test-json-value-any generation-config '("topP" "top_p" :top-p))
                            0.85d0)))))

(fiveam:test test-google-chat-flow-supports-models-prefix
  (let ((captured-url nil))
    (let ((*gemini-base-url* "https://example.test/gemini"))
      (let* ((context (make-runtime-context
                       :gemini-api-key-function (lambda () "mocked-google-api-key")
                       :http-post-function
                       (lambda (url &rest args)
                         (declare (ignore args))
                         (setf captured-url url)
                         (values "{\"candidates\": [{\"content\": {\"parts\": [{\"text\": \"Hello from Google non-streaming\"}], \"role\": \"model\"}}]}" 200))))
             (conv (new-chat :backend :google
                             :model "models/gemini-prefixed-model"
                             :runtime-context context)))
        (fiveam:is (string= "Hello from Google non-streaming"
                            (chat "Hi Google" :conversation conv)))
        (fiveam:is (string= "https://example.test/gemini/models/gemini-prefixed-model:generateContent"
                            captured-url))))))

(fiveam:test test-google-chat-dollar-prefix-overrides-model-for-one-turn
  (let ((captured-urls nil)
        (captured-payloads nil)
        (call-count 0))
    (let* ((*gemini-base-url* "https://example.test/gemini")
          (context (make-runtime-context
                   :gemini-api-key-function (lambda () "mocked-google-api-key")
                   :http-post-function
                   (lambda (url &rest args)
                     (incf call-count)
                     (push url captured-urls)
                     (push (getf args :content) captured-payloads)
                     (values
                      (if (= call-count 1)
                          "{\"candidates\": [{\"content\": {\"parts\": [{\"text\": \"First reply\"}], \"role\": \"model\"}}]}"
                          "{\"candidates\": [{\"content\": {\"parts\": [{\"text\": \"Second reply\"}], \"role\": \"model\"}}]}")
                      200))))
          (conv (new-chat :backend :google :runtime-context context)))
      (fiveam:is (string= "First reply" (chat "$First turn" :conversation conv)))
      (fiveam:is (string= "Second reply" (chat "Second turn" :conversation conv)))
      (fiveam:is (equal '("https://example.test/gemini/models/gemini-pro-latest:generateContent"
                         "https://example.test/gemini/models/gemini-3.5-flash:generateContent")
                       (nreverse captured-urls)))
      (let* ((first-payload (decode-test-json (second captured-payloads)))
             (first-contents (google-payload-contents first-payload))
             (second-payload (decode-test-json (first captured-payloads)))
             (second-contents (google-payload-contents second-payload))
             (stored-history (conversation-messages conv)))
        (assert-google-message-texts (first first-contents) "user" '("First turn"))
        (assert-google-message-texts (third second-contents) "user" '("Second turn"))
        (assert-history-message (first stored-history) "user" "First turn")
        (fiveam:is (string= "gemini-3.5-flash" (chatbot-model (conversation-chatbot conv))))))))

(fiveam:test test-google-chat-preserves-preloaded-history-every-turn
  (let ((captured-payloads nil))
    (let* ((context (make-runtime-context
                    :gemini-api-key-function (lambda () "mocked-google-api-key")
                    :http-post-function
                    (lambda (url &rest args)
                      (declare (ignore url))
                      (setf captured-payloads
                            (append captured-payloads (list (getf args :content))))
                      (values "{\"candidates\": [{\"content\": {\"parts\": [{\"text\": \"Hello from Google non-streaming\"}], \"role\": \"model\"}}]}" 200))))
           (conv (new-chat :backend :google :system-instruction "Be concise" :runtime-context context)))
      (setf (conversation-persona-memory conv) "Stored persona memory.")
      (chat "First live turn" :conversation conv)
      (chat "Second live turn" :conversation conv)
      (fiveam:is (= 2 (length captured-payloads)))
      (let* ((first-payload (decode-test-json (first captured-payloads)))
             (first-contents (google-payload-contents first-payload))
             (second-payload (decode-test-json (second captured-payloads)))
             (second-contents (google-payload-contents second-payload)))
        (fiveam:is (= 1 (length first-contents)))
        (assert-google-message-texts (first first-contents) "user" '("First live turn"))
        (fiveam:is (= 3 (length second-contents)))
        (assert-google-message-texts (first second-contents) "user" '("First live turn"))
        (assert-google-message-texts (second second-contents)
                                    "model"
                                    '("Hello from Google non-streaming"))
        (assert-google-message-texts (third second-contents) "user" '("Second live turn"))
        (fiveam:is (= 4 (length (conversation-messages conv))))
        (fiveam:is (string= "Stored persona memory."
                           (conversation-persona-memory conv)))))))

(fiveam:test test-google-chat-auto-cache-skips-empty-prefix-without-error
  (let ((captured-payload nil)
        (captured-urls nil))
    (let* ((*gemini-base-url* "https://example.test/gemini")
           (context
             (make-runtime-context
              :gemini-api-key-function (lambda () "mocked-google-api-key")
              :http-post-function
              (lambda (url &rest args)
                (push url captured-urls)
                (setf captured-payload (getf args :content))
                (values "{\"candidates\": [{\"content\": {\"parts\": [{\"text\": \"Hello from Google non-streaming\"}], \"role\": \"model\"}}]}" 200))))
           (conv (new-chat :backend :google
                           :content-cache-policy :auto
                           :content-cache-min-tokens 1
                           :runtime-context context)))
      (fiveam:is (string= "Hello from Google non-streaming"
                         (chat "First live turn" :conversation conv)))
      (fiveam:is (= 1 (length captured-urls)))
      (fiveam:is-false (search "/cachedContents" (first captured-urls)))
      (let ((payload (decode-test-json captured-payload)))
        (fiveam:is-false (test-json-value-any payload '("cachedContent" :cached-content)))
        (assert-google-message-texts (first (google-payload-contents payload))
                                    "user"
                                    '("First live turn"))))))

(fiveam:test test-google-content-cache-bindings-use-shared-http-seams
  (let ((create-url nil)
        (create-payload nil)
        (get-url nil)
        (list-url nil)
        (patch-url nil)
        (patch-payload nil)
        (delete-url nil))
    (let* ((*gemini-base-url* "https://example.test/gemini")
           (context
             (make-runtime-context
              :gemini-api-key-function (lambda () "mocked-google-api-key")
              :http-post-function
              (lambda (url &rest args)
                (setf create-url url
                      create-payload (getf args :content))
                (values "{\"name\":\"cachedContents/cache-1\",\"ttl\":\"3600s\"}" 200))
              :http-get-function
              (lambda (url &rest args)
                (declare (ignore args))
                (cond
                  ((search "pageSize=10&pageToken=next-page" url)
                   (setf list-url url)
                   (values "{\"cachedContents\":[{\"name\":\"cachedContents/cache-1\"}]}" 200))
                  (t
                   (setf get-url url)
                   (values "{\"name\":\"cachedContents/cache-1\",\"ttl\":\"3600s\"}" 200))))
              :http-patch-function
              (lambda (url &rest args)
                (setf patch-url url
                      patch-payload (getf args :content))
                (values "{\"name\":\"cachedContents/cache-1\",\"ttl\":\"1800s\"}" 200))
              :http-delete-function
              (lambda (url &rest args)
                (declare (ignore args))
                (setf delete-url url)
                (values "" 204))))
           (conv (new-chat :backend :google
                           :system-instruction "Cache this stable prefix."
                           :content-cache-policy :auto
                           :content-cache-min-tokens 1
                           :runtime-context context)))
      (setf (conversation-persona-memory conv) "Stored persona memory.")
      (call-with-runtime-context
       context
       (lambda ()
         (let ((created (create-google-content-cache conv))
               (fetched (get-google-content-cache "cachedContents/cache-1"))
               (listed (list-google-content-caches :page-size 10 :page-token "next-page"))
               (updated (update-google-content-cache-ttl "cachedContents/cache-1" 1800))
               (deleted (delete-google-content-cache "cachedContents/cache-1")))
           (fiveam:is (string= "cachedContents/cache-1" (cached-content-response-name created)))
           (fiveam:is (string= "cachedContents/cache-1" (cached-content-response-name fetched)))
           (fiveam:is (string=
                       "cachedContents/cache-1"
                       (cached-content-response-name
                        (first (test-json-elements
                                (test-json-value-any listed '("cachedContents" :cached-contents)))))))
           (fiveam:is (string= "1800s" (test-json-value-any updated '("ttl" :ttl))))
           (fiveam:is-true deleted))))
      (fiveam:is (string= "https://example.test/gemini/cachedContents" create-url))
      (fiveam:is (string= "https://example.test/gemini/cachedContents/cache-1" get-url))
      (fiveam:is (string= "https://example.test/gemini/cachedContents?pageSize=10&pageToken=next-page" list-url))
      (fiveam:is (string= "https://example.test/gemini/cachedContents/cache-1?updateMask=ttl" patch-url))
      (fiveam:is (string= "https://example.test/gemini/cachedContents/cache-1" delete-url))
      (let ((create-json (decode-test-json create-payload))
            (patch-json (decode-test-json patch-payload)))
        (assert-json-value= (test-json-value-any create-json '("ttl" :ttl)) "3600s")
        (fiveam:is (equal '("Cache this stable prefix.")
                          (message-part-texts (test-json-value-any create-json '("systemInstruction" :system-instruction)))))
        (assert-json-value= (test-json-value-any patch-json '("ttl" :ttl)) "1800s")))))

(fiveam:test test-google-chat-auto-creates-and-reuses-explicit-content-cache
  (let ((captured-urls nil)
        (captured-payloads nil))
    (let* ((*gemini-base-url* "https://example.test/gemini")
           (context
             (make-runtime-context
              :gemini-api-key-function (lambda () "mocked-google-api-key")
              :http-post-function
              (lambda (url &rest args)
                (push url captured-urls)
                (push (getf args :content) captured-payloads)
                (if (search "/cachedContents" url)
                    (values "{\"name\":\"cachedContents/cache-1\",\"ttl\":\"3600s\"}" 200)
                    (values "{\"candidates\": [{\"content\": {\"parts\": [{\"text\": \"Hello from Google non-streaming\"}], \"role\": \"model\"}}]}" 200)))))
           (conv (new-chat :backend :google
                           :system-instruction "Be concise"
                           :content-cache-policy :auto
                           :content-cache-min-tokens 1
                           :runtime-context context)))
      (setf (conversation-persona-memory conv) "Stored persona memory.")
      (fiveam:is (string= "Hello from Google non-streaming"
                         (chat "First live turn" :conversation conv)))
      (fiveam:is (string= "Hello from Google non-streaming"
                         (chat "Second live turn" :conversation conv)))
      (fiveam:is (= 3 (length captured-urls)))
      (fiveam:is (= 1 (count-if (lambda (url) (search "/cachedContents" url)) captured-urls)))
      (fiveam:is (string= "cachedContents/cache-1" (conversation-cached-content-name conv)))
      (fiveam:is (string= "cachedContents/cache-1"
                         (cached-content-response-name (conversation-cached-content-metadata conv))))
      (let* ((first-cache-payload (decode-test-json (third captured-payloads)))
             (first-turn-payload (decode-test-json (second captured-payloads)))
             (second-turn-payload (decode-test-json (first captured-payloads)))
             (first-turn-contents (google-payload-contents first-turn-payload))
             (second-turn-contents (google-payload-contents second-turn-payload)))
        (assert-json-value= (test-json-value-any first-turn-payload '("cachedContent" :cached-content))
                            "cachedContents/cache-1")
        (fiveam:is-false (test-json-value-any first-turn-payload '("systemInstruction" :system-instruction)))
        (fiveam:is (= 1 (length first-turn-contents)))
        (assert-google-message-texts (first first-turn-contents) "user" '("First live turn"))
        (fiveam:is (equal '("Be concise")
                          (message-part-texts (test-json-value-any first-cache-payload '("systemInstruction" :system-instruction)))))
        (assert-json-value= (test-json-value-any second-turn-payload '("cachedContent" :cached-content))
                            "cachedContents/cache-1")
        (fiveam:is-false (test-json-value-any second-turn-payload '("systemInstruction" :system-instruction)))
        (assert-google-message-texts (first second-turn-contents) "user" '("First live turn"))
        (assert-google-message-texts (second second-turn-contents) "model" '("Hello from Google non-streaming"))
        (assert-google-message-texts (third second-turn-contents) "user" '("Second live turn"))))))

(defun call-with-rejected-google-content-cache (rejection-body function)
  "Runs FUNCTION with a context whose cachedContents create answers 400 with REJECTION-BODY.
FUNCTION receives the conversation and a thunk returning the captured URLs, oldest first."
  (let ((captured-urls nil)
        (captured-payloads nil)
        (*google-content-cache-unsupported-models* (make-hash-table :test #'equal)))
    (let* ((*gemini-base-url* "https://example.test/gemini")
           (context
             (make-runtime-context
              :gemini-api-key-function (lambda () "mocked-google-api-key")
              :http-post-function
              (lambda (url &rest args)
                (push url captured-urls)
                (unless (search "/cachedContents" url)
                  (push (getf args :content) captured-payloads))
                (if (search "/cachedContents" url)
                    (values rejection-body 400)
                    (values "{\"candidates\": [{\"content\": {\"parts\": [{\"text\": \"Uncached reply\"}], \"role\": \"model\"}}]}" 200)))))
           (conv (new-chat :backend :google
                           :system-instruction "Be concise"
                           :content-cache-policy :auto
                           :content-cache-min-tokens 1
                           :runtime-context context)))
      (setf (conversation-persona-memory conv) "Stored persona memory.")
      (funcall function conv (lambda () (reverse captured-urls)))
      ;; No generateContent request may reference a cache.
      (dolist (payload captured-payloads)
        (fiveam:is-false (test-json-value-any (decode-test-json payload)
                                              '("cachedContent" :cached-content)))))))

(fiveam:test test-google-chat-continues-without-cache-when-model-rejects-explicit-caching
  (call-with-rejected-google-content-cache
   "{\"error\": {\"code\": 400, \"message\": \"Model does not support explicit caching.\", \"status\": \"INVALID_ARGUMENT\"}}"
   (lambda (conv urls)
     (fiveam:is (string= "Uncached reply" (chat "First live turn" :conversation conv)))
     (fiveam:is (string= "Uncached reply" (chat "Second live turn" :conversation conv)))
     (fiveam:is (null (conversation-cached-content-name conv)))
     ;; The rejection is remembered for the model, so only the first turn tries to create a cache.
     (fiveam:is (= 1 (count-if (lambda (url) (search "/cachedContents" url)) (funcall urls))))
     (fiveam:is (= 3 (length (funcall urls)))))))

(fiveam:test test-google-chat-retries-explicit-cache-after-prefix-too-small-rejection
  (call-with-rejected-google-content-cache
   "{\"error\": {\"code\": 400, \"message\": \"Cached content is too small. total_token_count=12, min_total_token_count=1024\", \"status\": \"INVALID_ARGUMENT\"}}"
   (lambda (conv urls)
     (fiveam:is (string= "Uncached reply" (chat "First live turn" :conversation conv)))
     (fiveam:is (string= "Uncached reply" (chat "Second live turn" :conversation conv)))
     (fiveam:is (null (conversation-cached-content-name conv)))
     ;; A too-small prefix is not a model limitation, so each turn tries again.
     (fiveam:is (= 2 (count-if (lambda (url) (search "/cachedContents" url)) (funcall urls))))
     (fiveam:is (= 4 (length (funcall urls)))))))

(fiveam:test test-google-chat-rebuilds-explicit-content-cache-when-somewhat-stale
  (let ((captured-urls nil)
        (captured-payloads nil)
        (cache-events nil))
    (flet ((utc-rfc3339 (universal-time)
             (multiple-value-bind (second minute hour day month year)
                 (decode-universal-time universal-time 0)
               (format nil "~4,'0D-~2,'0D-~2,'0DT~2,'0D:~2,'0D:~2,'0DZ"
                       year month day hour minute second))))
      (let* ((*gemini-base-url* "https://example.test/gemini")
             (context
               (make-runtime-context
                :gemini-api-key-function (lambda () "mocked-google-api-key")
                :http-post-function
                (lambda (url &rest args)
                  (push url captured-urls)
                  (push (getf args :content) captured-payloads)
                  (if (search "/cachedContents" url)
                      (progn
                        (push (list :create url) cache-events)
                        (values "{\"name\":\"cachedContents/cache-2\",\"ttl\":\"3600s\",\"expireTime\":\"2030-01-01T00:00:00Z\"}" 200))
                      (progn
                        (push (list :chat url) cache-events)
                        (values "{\"candidates\": [{\"content\": {\"parts\": [{\"text\": \"Hello from Google non-streaming\"}], \"role\": \"model\"}}]}" 200))))
                :http-delete-function
                (lambda (url &rest args)
                  (declare (ignore args))
                  (push (list :delete url) cache-events)
                  (values "" 204))))
             (conv (new-chat :backend :google
                             :system-instruction "Be concise"
                             :content-cache-policy :auto
                             :content-cache-min-tokens 1
                             :runtime-context context)))
        (setf (conversation-persona-memory conv) "Stored persona memory.")
        (let ((descriptor (google-cacheable-prefix-descriptor conv)))
          (setf (conversation-cached-content-name conv) "cachedContents/cache-1")
          (setf (conversation-cached-content-key conv) (getf descriptor :fingerprint))
          (setf (conversation-cached-content-metadata conv)
                `(("name" . "cachedContents/cache-1")
                  ("ttl" . "3600s")
                  ("expireTime" . ,(utc-rfc3339 (+ (get-universal-time) 120)))))
          (setf (conversation-turns-since-cache-reload conv) 5))
        (fiveam:is (string= "Hello from Google non-streaming"
                            (chat "First live turn" :conversation conv)))
        (fiveam:is (= 2 (length captured-urls)))
        (fiveam:is (= 1 (count-if (lambda (url) (search "/cachedContents" url)) captured-urls)))
        (fiveam:is (string= "cachedContents/cache-2" (conversation-cached-content-name conv)))
        (fiveam:is (equal `((:delete "https://example.test/gemini/cachedContents/cache-1")
                            (:create "https://example.test/gemini/cachedContents")
                            (:chat "https://example.test/gemini/models/gemini-3.5-flash:generateContent"))
                          (nreverse cache-events)))
        (assert-json-value= (test-json-value-any (decode-test-json (first captured-payloads))
                                                 '("cachedContent" :cached-content))
                            "cachedContents/cache-2")))))

(fiveam:test test-google-chat-rebuilds-explicit-content-cache-when-previous-cache-already-gone
  (let ((cache-events nil))
    (let* ((*gemini-base-url* "https://example.test/gemini")
           (context
             (make-runtime-context
              :gemini-api-key-function (lambda () "mocked-google-api-key")
              :http-post-function
              (lambda (url &rest args)
                (declare (ignore args))
                (if (search "/cachedContents" url)
                    (progn
                      (push (list :create url) cache-events)
                      (values "{\"name\":\"cachedContents/cache-2\",\"ttl\":\"3600s\",\"expireTime\":\"2030-01-01T00:00:00Z\"}" 200))
                    (progn
                      (push (list :chat url) cache-events)
                      (values "{\"candidates\": [{\"content\": {\"parts\": [{\"text\": \"Hello from Google non-streaming\"}], \"role\": \"model\"}}]}" 200))))
              :http-delete-function
              (lambda (url &rest args)
                (declare (ignore args))
                (push (list :delete url) cache-events)
                (values "" 404))))
           (conv (new-chat :backend :google
                           :system-instruction "Be concise"
                           :content-cache-policy :auto
                           :content-cache-min-tokens 1
                           :runtime-context context)))
      (setf (conversation-persona-memory conv) "Stored persona memory.")
      (let ((descriptor (google-cacheable-prefix-descriptor conv)))
        (setf (conversation-cached-content-name conv) "cachedContents/cache-1")
        (setf (conversation-cached-content-key conv) (getf descriptor :fingerprint))
        (setf (conversation-cached-content-metadata conv)
              '(("name" . "cachedContents/cache-1")
                ("ttl" . "3600s")
                ("expireTime" . "2000-01-01T00:00:00Z"))))
      (fiveam:is (string= "Hello from Google non-streaming"
                          (chat "First live turn" :conversation conv)))
      (fiveam:is (string= "cachedContents/cache-2" (conversation-cached-content-name conv)))
      (fiveam:is (equal `((:delete "https://example.test/gemini/cachedContents/cache-1")
                          (:create "https://example.test/gemini/cachedContents")
                          (:chat "https://example.test/gemini/models/gemini-3.5-flash:generateContent"))
                        (nreverse cache-events))))))

(fiveam:test test-google-chat-rebuilds-explicit-content-cache-when-delete-signals-missing-403
  (let ((cache-events nil))
    (let* ((*gemini-base-url* "https://example.test/gemini")
           (context
             (make-runtime-context
              :gemini-api-key-function (lambda () "mocked-google-api-key")
              :http-post-function
              (lambda (url &rest args)
                (declare (ignore args))
                (if (search "/cachedContents" url)
                    (progn
                      (push (list :create url) cache-events)
                      (values "{\"name\":\"cachedContents/cache-2\",\"ttl\":\"3600s\",\"expireTime\":\"2030-01-01T00:00:00Z\"}" 200))
                    (progn
                      (push (list :chat url) cache-events)
                      (values "{\"candidates\": [{\"content\": {\"parts\": [{\"text\": \"Hello from Google non-streaming\"}], \"role\": \"model\"}}]}" 200))))
              :http-delete-function
              (lambda (url &rest args)
                (declare (ignore args))
                (push (list :delete url) cache-events)
                (error "An HTTP request to \"~A\" returned 403 forbidden.~%~%{\"error\":{\"code\":403,\"message\":\"CachedContent not found (or permission denied)\",\"status\":\"PERMISSION_DENIED\"}}"
                       url))))
           (conv (new-chat :backend :google
                           :system-instruction "Be concise"
                           :content-cache-policy :auto
                           :content-cache-min-tokens 1
                           :runtime-context context)))
      (setf (conversation-persona-memory conv) "Stored persona memory.")
      (let ((descriptor (google-cacheable-prefix-descriptor conv)))
        (setf (conversation-cached-content-name conv) "cachedContents/cache-1")
        (setf (conversation-cached-content-key conv) (getf descriptor :fingerprint))
        (setf (conversation-cached-content-metadata conv)
              '(("name" . "cachedContents/cache-1")
                ("ttl" . "3600s")
                ("expireTime" . "2000-01-01T00:00:00Z"))))
      (fiveam:is (string= "Hello from Google non-streaming"
                          (chat "First live turn" :conversation conv)))
      (fiveam:is (string= "cachedContents/cache-2" (conversation-cached-content-name conv)))
      (fiveam:is (equal `((:delete "https://example.test/gemini/cachedContents/cache-1")
                          (:create "https://example.test/gemini/cachedContents")
                          (:chat "https://example.test/gemini/models/gemini-3.5-flash:generateContent"))
                        (nreverse cache-events))))))

(fiveam:test test-google-chat-postpones-cache-reload-until-5-turns-pass
  (let ((cache-events nil))
    (flet ((utc-rfc3339 (universal-time)
             (multiple-value-bind (second minute hour day month year)
                 (decode-universal-time universal-time 0)
               (format nil "~4,'0D-~2,'0D-~2,'0DT~2,'0D:~2,'0D:~2,'0DZ"
                       year month day hour minute second))))
      (let* ((*gemini-base-url* "https://example.test/gemini")
             (context
               (make-runtime-context
                :gemini-api-key-function (lambda () "mocked-google-api-key")
                :http-post-function
                (lambda (url &rest args)
                  (declare (ignore args))
                  (if (search "/cachedContents" url)
                      (progn
                        (push (list :create url) cache-events)
                        (values "{\"name\":\"cachedContents/cache-2\",\"ttl\":\"3600s\",\"expireTime\":\"2030-01-01T00:00:00Z\"}" 200))
                      (progn
                        (push (list :chat url) cache-events)
                        (values "{\"candidates\": [{\"content\": {\"parts\": [{\"text\": \"Hello from Google non-streaming\"}], \"role\": \"model\"}}]}" 200))))
                :http-delete-function
                (lambda (url &rest args)
                  (declare (ignore args))
                  (push (list :delete url) cache-events)
                  (values "" 204))))
             (conv (new-chat :backend :google
                             :system-instruction "Be concise"
                             :content-cache-policy :auto
                             :content-cache-min-tokens 1
                             :runtime-context context)))
        (setf (conversation-persona-memory conv) "Stored persona memory.")
        (let ((descriptor (google-cacheable-prefix-descriptor conv)))
          (setf (conversation-cached-content-name conv) "cachedContents/cache-1")
          (setf (conversation-cached-content-key conv) (getf descriptor :fingerprint))
          (setf (conversation-cached-content-metadata conv)
                `(("name" . "cachedContents/cache-1")
                  ("ttl" . "3600s")
                  ("expireTime" . ,(utc-rfc3339 (+ (get-universal-time) 120)))))) ; somewhat stale (120 seconds left)
        
        ;; At turn start: turns-since-cache-reload = 0. Cache is stale, but we have existing cache.
        ;; First turn
        (chat "Turn 1" :conversation conv)
        (fiveam:is (= 1 (conversation-turns-since-cache-reload conv)))
        (fiveam:is (equal `((:chat "https://example.test/gemini/models/gemini-3.5-flash:generateContent"))
                          (nreverse cache-events)))
        (setf cache-events nil)
        
        ;; Second turn
        (chat "Turn 2" :conversation conv)
        (fiveam:is (= 2 (conversation-turns-since-cache-reload conv)))
        (fiveam:is (equal `((:chat "https://example.test/gemini/models/gemini-3.5-flash:generateContent"))
                          (nreverse cache-events)))
        (setf cache-events nil)
        
        ;; Third turn
        (chat "Turn 3" :conversation conv)
        (fiveam:is (= 3 (conversation-turns-since-cache-reload conv)))
        
        ;; Fourth turn
        (chat "Turn 4" :conversation conv)
        (fiveam:is (= 4 (conversation-turns-since-cache-reload conv)))
        
        ;; Fifth turn
        (chat "Turn 5" :conversation conv)
        (fiveam:is (= 5 (conversation-turns-since-cache-reload conv)))
        (fiveam:is (equal `((:chat "https://example.test/gemini/models/gemini-3.5-flash:generateContent")
                            (:chat "https://example.test/gemini/models/gemini-3.5-flash:generateContent")
                            (:chat "https://example.test/gemini/models/gemini-3.5-flash:generateContent"))
                          (nreverse cache-events)))
        (setf cache-events nil)
        
        ;; Sixth turn: turns-since-cache-reload = 5. Cache is stale. Now it should reload!
        (chat "Turn 6" :conversation conv)
        (fiveam:is (= 1 (conversation-turns-since-cache-reload conv))) ; reset to 0 upon reload, then incremented to 1 by applying the turn result
        (fiveam:is (string= "cachedContents/cache-2" (conversation-cached-content-name conv)))
        (fiveam:is (equal `((:delete "https://example.test/gemini/cachedContents/cache-1")
                            (:create "https://example.test/gemini/cachedContents")
                            (:chat "https://example.test/gemini/models/gemini-3.5-flash:generateContent"))
                          (nreverse cache-events)))))))

(fiveam:test test-google-chat-reloads-cache-when-model-mismatch-even-within-5-turns
  (let ((cache-events nil))
    (flet ((utc-rfc3339 (universal-time)
             (multiple-value-bind (second minute hour day month year)
                 (decode-universal-time universal-time 0)
               (format nil "~4,'0D-~2,'0D-~2,'0DT~2,'0D:~2,'0D:~2,'0DZ"
                       year month day hour minute second))))
      (let* ((*gemini-base-url* "https://example.test/gemini")
             (context
               (make-runtime-context
                :gemini-api-key-function (lambda () "mocked-google-api-key")
                :http-post-function
                (lambda (url &rest args)
                  (declare (ignore args))
                  (if (search "/cachedContents" url)
                      (progn
                        (push (list :create url) cache-events)
                        (values "{\"name\":\"cachedContents/cache-2\",\"model\":\"models/gemini-pro-latest\",\"ttl\":\"3600s\",\"expireTime\":\"2030-01-01T00:00:00Z\"}" 200))
                      (progn
                        (push (list :chat url) cache-events)
                        (values "{\"candidates\": [{\"content\": {\"parts\": [{\"text\": \"Hello from Google non-streaming\"}], \"role\": \"model\"}}]}" 200))))
                :http-delete-function
                (lambda (url &rest args)
                  (declare (ignore args))
                  (push (list :delete url) cache-events)
                  (values "" 204))))
             (conv (new-chat :backend :google
                             :system-instruction "Be concise"
                             :content-cache-policy :auto
                             :content-cache-min-tokens 1
                             :runtime-context context)))
        (setf (conversation-persona-memory conv) "Stored persona memory.")
        (let ((descriptor (google-cacheable-prefix-descriptor conv)))
          (setf (conversation-cached-content-name conv) "cachedContents/cache-1")
          (setf (conversation-cached-content-key conv) (getf descriptor :fingerprint))
          (setf (conversation-cached-content-metadata conv)
                `(("name" . "cachedContents/cache-1")
                  ("model" . "models/gemini-3.5-flash")
                  ("ttl" . "3600s")
                  ("expireTime" . ,(utc-rfc3339 (+ (get-universal-time) 120)))))) ; somewhat stale

        ;; At turn start: turns-since-cache-reload = 0.
        ;; First turn uses dollar-prefix override for model (gemini-pro-latest).
        ;; Under the dollar-prefix cache-bypass policy, using the elevated model
        ;; must not use or replace the cache (meaning no create/delete events happen,
        ;; and the cache name is untouched).
        (chat "$gemini-pro-latest Turn 1" :conversation conv)
        (fiveam:is (= 1 (conversation-turns-since-cache-reload conv)))
        (fiveam:is (string= "cachedContents/cache-1" (conversation-cached-content-name conv)))
        (fiveam:is (equal `((:chat "https://example.test/gemini/models/gemini-pro-latest:generateContent"))
                          (nreverse cache-events)))))))

(fiveam:test test-google-chat-recovers-gracefully-when-cache-not-found-on-chat
  (let ((chat-events nil)
        (chat-payloads nil))
    (let* ((*gemini-base-url* "https://example.test/gemini")
           (context
             (make-runtime-context
              :gemini-api-key-function (lambda () "mocked-google-api-key")
              :http-post-function
              (lambda (url &rest args)
                (let ((payload (getf args :content)))
                  (push payload chat-payloads)
                  (if (search "/cachedContents" url)
                      (progn
                        (push (list :create url) chat-events)
                        (values "{\"name\":\"cachedContents/cache-1\",\"ttl\":\"3600s\",\"expireTime\":\"2030-01-01T00:00:00Z\"}" 200))
                      (progn
                        (push (list :chat url) chat-events)
                        (if (and payload (search "cache-1" payload))
                            ;; First attempt fails with 404 CachedContent not found (or permission denied)
                            (error "An HTTP request to \"~A\" returned 404 not found.~%~%{\"error\":{\"code\":404,\"message\":\"CachedContent not found\",\"status\":\"NOT_FOUND\"}}" url)
                            ;; Second attempt succeeds without the cached content reference
                            (values "{\"candidates\": [{\"content\": {\"parts\": [{\"text\": \"Hello without cache\"}], \"role\": \"model\"}}]}" 200))))))))
           (conv (new-chat :backend :google
                           :system-instruction "Be concise"
                           :content-cache-policy :auto
                           :content-cache-min-tokens 1
                           :runtime-context context)))
      (setf (conversation-persona-memory conv) "Stored persona memory.")
      ;; Pre-seed with existing cache
      (let ((descriptor (google-cacheable-prefix-descriptor conv)))
        (setf (conversation-cached-content-name conv) "cachedContents/cache-1")
        (setf (conversation-cached-content-key conv) (getf descriptor :fingerprint))
        (setf (conversation-cached-content-metadata conv)
              '(("name" . "cachedContents/cache-1")
                ("ttl" . "3600s")
                ("expireTime" . "2030-01-01T00:00:00Z"))))
      (fiveam:is (string= "Hello without cache"
                          (chat "First live turn" :conversation conv)))
      ;; The cache state should be completely cleared after recovering from the error
      (fiveam:is (null (conversation-cached-content-name conv)))
      (fiveam:is (equal `((:chat "https://example.test/gemini/models/gemini-3.5-flash:generateContent")
                          (:chat "https://example.test/gemini/models/gemini-3.5-flash:generateContent"))
                        (nreverse chat-events))))))

(fiveam:test test-google-chat-recovers-gracefully-when-permission-denied-on-chat
  (let ((chat-events nil)
        (chat-payloads nil))
    (let* ((*gemini-base-url* "https://example.test/gemini")
           (context
             (make-runtime-context
              :gemini-api-key-function (lambda () "mocked-google-api-key")
              :http-post-function
              (lambda (url &rest args)
                (let ((payload (getf args :content)))
                  (push payload chat-payloads)
                  (if (search "/cachedContents" url)
                      (progn
                        (push (list :create url) chat-events)
                        (values "{\"name\":\"cachedContents/cache-1\",\"ttl\":\"3600s\",\"expireTime\":\"2030-01-01T00:00:00Z\"}" 200))
                      (progn
                        (push (list :chat url) chat-events)
                        (if (and payload (search "cache-1" payload))
                            ;; First attempt fails with 403 PERMISSION_DENIED
                            (error "An HTTP request to \"~A\" returned 403 forbidden.~%~%{\"error\":{\"code\":403,\"message\":\"The caller does not have permission\",\"status\":\"PERMISSION_DENIED\"}}" url)
                            ;; Second attempt succeeds without the cached content reference
                            (values "{\"candidates\": [{\"content\": {\"parts\": [{\"text\": \"Hello without cache\"}], \"role\": \"model\"}}]}" 200))))))))
           (conv (new-chat :backend :google
                           :system-instruction "Be concise"
                           :content-cache-policy :auto
                           :content-cache-min-tokens 1
                           :runtime-context context)))
      (setf (conversation-persona-memory conv) "Stored persona memory.")
      ;; Pre-seed with existing cache
      (let ((descriptor (google-cacheable-prefix-descriptor conv)))
        (setf (conversation-cached-content-name conv) "cachedContents/cache-1")
        (setf (conversation-cached-content-key conv) (getf descriptor :fingerprint))
        (setf (conversation-cached-content-metadata conv)
              '(("name" . "cachedContents/cache-1")
                ("ttl" . "3600s")
                ("expireTime" . "2030-01-01T00:00:00Z"))))
      (fiveam:is (string= "Hello without cache"
                          (chat "First live turn" :conversation conv)))
      ;; The cache state should be completely cleared after recovering from the error
      (fiveam:is (null (conversation-cached-content-name conv)))
      (fiveam:is (equal `((:chat "https://example.test/gemini/models/gemini-3.5-flash:generateContent")
                          (:chat "https://example.test/gemini/models/gemini-3.5-flash:generateContent"))
                        (nreverse chat-events))))))

(fiveam:test test-google-chat-moves-tools-into-cached-content
  (let* ((tool '((:name . "lookup_time")
                 (:description . "Looks up the current time")
                 (:input-schema . ((:type . "object")
                                   (:properties . nil)))))
         (captured-urls nil)
         (captured-payloads nil))
    (let* ((*gemini-base-url* "https://example.test/gemini")
           (*get-all-mcp-tools-function*
             (lambda (ignored-bot)
               (declare (ignore ignored-bot))
               (list (cons nil tool))))
           (context
             (make-runtime-context
              :gemini-api-key-function (lambda () "mocked-google-api-key")
              :http-post-function
              (lambda (url &rest args)
                (push url captured-urls)
                (push (getf args :content) captured-payloads)
                (if (search "/cachedContents" url)
                    (values "{\"name\":\"cachedContents/cache-1\",\"ttl\":\"3600s\"}" 200)
                    (values "{\"candidates\": [{\"content\": {\"parts\": [{\"text\": \"Hello from Google non-streaming\"}], \"role\": \"model\"}}]}" 200)))))
           (conv (new-chat :backend :google
                           :system-instruction "Be concise"
                           :content-cache-policy :auto
                           :content-cache-min-tokens 1
                           :runtime-context context)))
      (setf (conversation-persona-memory conv) "Stored persona memory.")
      (fiveam:is (string= "Hello from Google non-streaming"
                         (chat "First live turn" :conversation conv)))
      (let* ((cache-payload (decode-test-json (second captured-payloads)))
             (turn-payload (decode-test-json (first captured-payloads)))
             (cache-tools (google-payload-tools cache-payload))
             (request-tools (google-payload-tools turn-payload)))
        (fiveam:is (= 1 (count-if (lambda (url) (search "/cachedContents" url)) captured-urls)))
        (fiveam:is (= 1 (length cache-tools)))
        (fiveam:is (member "lookup_time"
                           (google-tool-names cache-tools)
                           :test #'string=))
        (fiveam:is-false request-tools)
        (assert-json-value= (test-json-value-any turn-payload '("cachedContent" :cached-content))
                            "cachedContents/cache-1")))))

(fiveam:test test-google-chat-reuses-cache-despite-tool-order-churn
  (let ((captured-urls nil)
        (captured-payloads nil)
        (tool-call-count 0))
    (let* ((*gemini-base-url* "https://example.test/gemini")
           (*get-all-mcp-tools-function*
             (lambda (ignored-bot)
               (declare (ignore ignored-bot))
               (incf tool-call-count)
               (let ((alpha '((:name . "alpha_tool")
                              (:description . "Alpha tool")
                              (:input-schema . ((:type . "object")
                                                (:properties . nil)))))
                     (beta '((:name . "beta_tool")
                             (:description . "Beta tool")
                             (:input-schema . ((:type . "object")
                                               (:properties . nil))))))
                 (if (oddp tool-call-count)
                     (list (cons nil beta) (cons nil alpha))
                     (list (cons nil alpha) (cons nil beta))))))
           (context
             (make-runtime-context
              :gemini-api-key-function (lambda () "mocked-google-api-key")
              :http-post-function
              (lambda (url &rest args)
                (push url captured-urls)
                (push (getf args :content) captured-payloads)
                (if (search "/cachedContents" url)
                    (values "{\"name\":\"cachedContents/cache-1\",\"ttl\":\"3600s\"}" 200)
                    (values "{\"candidates\": [{\"content\": {\"parts\": [{\"text\": \"Hello from Google non-streaming\"}], \"role\": \"model\"}}]}" 200)))))
           (conv (new-chat :backend :google
                           :system-instruction "Be concise"
                           :content-cache-policy :auto
                           :content-cache-min-tokens 1
                           :runtime-context context)))
      (setf (conversation-persona-memory conv) "Stored persona memory.")
      (fiveam:is (string= "Hello from Google non-streaming"
                         (chat "First live turn" :conversation conv)))
      (fiveam:is (string= "Hello from Google non-streaming"
                         (chat "Second live turn" :conversation conv)))
      (fiveam:is (= 1 (count-if (lambda (url) (search "/cachedContents" url)) captured-urls)))
      (fiveam:is (string= "cachedContents/cache-1" (conversation-cached-content-name conv)))
      (let* ((cache-payload (decode-test-json (third captured-payloads)))
             (cache-tools (google-payload-tools cache-payload)))
        (fiveam:is
         (equal '("alpha_tool" "beta_tool")
                (remove-if-not
                 (lambda (name)
                   (member name '("alpha_tool" "beta_tool") :test #'string=))
                 (google-tool-names cache-tools))))))))

(fiveam:test test-google-chat-includes-transient-file-attachments-without-persisting-them
  (let* ((temp-dir (uiop:default-temporary-directory))
        (root (merge-pathnames "google-chat-files/" temp-dir))
        (file-path (merge-pathnames "note.txt" root))
        (captured-payloads nil))
    (ensure-directories-exist root)
    (with-open-file (stream file-path :direction :output :if-exists :supersede)
      (write-string "Alpha attachment" stream))
    (unwind-protect
        (let* ((context (make-runtime-context
                         :gemini-api-key-function (lambda () "mocked-google-api-key")
                         :http-post-function
                         (lambda (url &rest args)
                           (declare (ignore url))
                           (setf captured-payloads
                                 (append captured-payloads (list (getf args :content))))
                           (values "{\"candidates\": [{\"content\": {\"parts\": [{\"text\": \"Hello from Google non-streaming\"}], \"role\": \"model\"}}]}"
                                   200))))
               (conv (new-chat :backend :google :runtime-context context)))
          (fiveam:is (string= "Hello from Google non-streaming"
                              (chat "Summarize" :conversation conv :files (list file-path))))
          (fiveam:is (string= "Hello from Google non-streaming"
                              (chat "No files now" :conversation conv)))
          (fiveam:is (= 2 (length captured-payloads)))
          (let* ((first-payload (decode-test-json (first captured-payloads)))
                (first-message (first (google-payload-contents first-payload)))
                (first-parts (google-message-parts first-message))
                (inline-data-part (find-if (lambda (part)
                                             (test-json-value-any part '("inlineData" :inline-data)))
                                           first-parts))
                (inline-data (and inline-data-part
                                  (test-json-value-any inline-data-part
                                                       '("inlineData" :inline-data))))
                (second-payload (decode-test-json (second captured-payloads)))
                (second-message (first (google-payload-contents second-payload)))
                (second-parts (google-message-parts second-message))
                (stored-history (conversation-messages conv)))
            (fiveam:is (= 2 (length first-parts)))
            (assert-json-field= first-message :role "user")
            (assert-json-field= (first first-parts) "text" "Summarize")
            (assert-json-field= inline-data "mimeType" "text/plain")
            (assert-google-message-texts second-message "user" '("Summarize"))
            (fiveam:is (notany (lambda (part)
                                 (test-json-value-any part '("inlineData" :inline-data)))
                               second-parts))
            (fiveam:is (= 4 (length stored-history)))
            (assert-history-message (first stored-history) "user" "Summarize")
            (fiveam:is (notany (lambda (content)
                                 (search "Alpha attachment" content))
                               (history-contents stored-history))))
      (uiop:delete-directory-tree root :validate t)))))

(fiveam:test test-google-chat-continues-without-persona
  (let ((captured-payloads nil)
        (call-count 0))
    (let* ((context (make-runtime-context
                    :gemini-api-key-function (lambda () "mocked-google-api-key")
                    :http-post-function
                    (lambda (url &rest args)
                      (declare (ignore url))
                      (incf call-count)
                      (setf captured-payloads
                            (append captured-payloads (list (getf args :content))))
                      (values
                       (if (= call-count 1)
                           "{\"candidates\": [{\"content\": {\"parts\": [{\"text\": \"First reply\"}], \"role\": \"model\"}}]}"
                           "{\"candidates\": [{\"content\": {\"parts\": [{\"text\": \"Second reply\"}], \"role\": \"model\"}}]}")
                       200))))
           (conv (new-chat :backend :google :system-instruction "Be concise" :runtime-context context)))
      (fiveam:is (string= "First reply" (chat "First turn" :conversation conv)))
      (fiveam:is (string= "Second reply" (chat "Second turn" :conversation conv)))
      (fiveam:is (= 2 (length captured-payloads)))
      (let* ((first-payload (decode-test-json (first captured-payloads)))
             (first-contents (google-payload-contents first-payload))
             (second-payload (decode-test-json (second captured-payloads)))
             (second-contents (google-payload-contents second-payload)))
        (fiveam:is (= 1 (length first-contents)))
        (assert-google-message-texts (first first-contents) "user" '("First turn"))
        (fiveam:is (= 3 (length second-contents)))
        (assert-google-message-texts (first second-contents) "user" '("First turn"))
        (assert-google-message-texts (second second-contents) "model" '("First reply"))
        (assert-google-message-texts (third second-contents) "user" '("Second turn"))
        (fiveam:is (= 4 (length (conversation-messages conv))))))))

(fiveam:test test-google-persona-handshake-defers-context-until-followup
  (let* ((directory (merge-pathnames (format nil "google-handshake-~A/" (gensym))
                                     (uiop:default-temporary-directory)))
         (*minions-data-directory* directory)
         (*texttospeech-enabled-p* nil)
         (*fact-cards-enabled-p* t)
         (lookups 0)
         (requests nil)
         (context (make-runtime-context
                   :gemini-api-key-function (lambda () "mock-key")
                   :http-get-function (lambda (&rest args)
                                        (declare (ignore args))
                                        (incf lookups)
                                        (error "Offline"))
                   :http-post-function
                   (lambda (url &rest args)
                     (push (decode-test-json (getf args :content)) requests)
                     (if (search "/cachedContents" url)
                         (values "{\"name\":\"cachedContents/full\",\"ttl\":\"3600s\"}" 200)
                         (values "{\"candidates\":[{\"content\":{\"parts\":[{\"text\":\"Here!\"}]}}]}" 200)))))
         (profile (merge-pathnames "handshake.md" directory))
         (full (merge-pathnames "system-instructions.md" directory)))
    (ensure-directories-exist directory)
    (unwind-protect
         (flet ((fresh ()
                  (new-chat :backend :google :persona-name "Echo" :runtime-context context
                            :system-instruction-path full :system-instruction "Full persona"
                            :enable-eval-p t :content-cache-min-tokens 1)))
           (with-open-file (out profile :direction :output) (write-line "Greet as Echo" out))
           (let ((conv (fresh)))
             (setf (conversation-persona-diary-entries conv)
                   '(((:filename . "1.txt") (:content . "Prior entry"))))
             (fiveam:is (string= "Here!" (chat "Hey, you there?" :conversation conv)))
             (fiveam:is (zerop lookups))
             (fiveam:is (= 1 (length requests)))
             (let ((greeting (first requests)))
               (assert-google-system-instruction-texts greeting '("Greet as Echo"))
               (fiveam:is (equal '("Hey, you there?") (google-payload-texts greeting)))
               (fiveam:is-false (google-payload-tools greeting))
               (fiveam:is-false (json-object-field greeting :cached-content)))
             (chat "What did I say?" :conversation conv)
             (fiveam:is (plusp lookups))
             (fiveam:is (= 3 (length requests)))
             (assert-google-system-instruction-texts (second requests) '("Full persona"))
             (fiveam:is-true (google-payload-tools (second requests)))
             (fiveam:is (equal (list (format nil "[Diary: 1.txt]~%Prior entry"))
                               (google-payload-texts (second requests))))
             (fiveam:is (equal "cachedContents/full" (json-object-field (first requests) :cached-content)))
             (fiveam:is (equal '("Hey, you there?" "Here!" "What did I say?")
                               (google-payload-texts (first requests)))))
           (flet ((full-request? (input &rest options)
                    (apply #'chat input :conversation (fresh) options)
                    (equal "cachedContents/full" (json-object-field (first requests) :cached-content))))
             (fiveam:is (full-request? "Help"))
             (fiveam:is (full-request? "Hello Echo, read the file."))
             (fiveam:is (full-request? "Hi Echo!" :extra "Give a detailed status report."))
             (fiveam:is (full-request? "Hi Echo!" :file profile))
             (delete-file profile)
             (fiveam:is (full-request? "Hi Echo!"))))
      (uiop:delete-directory-tree directory :validate t))))

;; Runs FUNCTION on a chat maker for a persona with a handshake.md, a function returning the decoded
;; requests so far, oldest first, and one that queues the model's next tool call by name.
(defun call-with-compact-persona (function)
  (let* ((directory (merge-pathnames (format nil "google-compact-~A/" (gensym))
                                     (uiop:default-temporary-directory)))
         (full (merge-pathnames "system-instructions.md" directory))
         (*minions-data-directory* directory)
         (*texttospeech-enabled-p* nil)
         (*fact-cards-enabled-p* nil)
         (requests nil)
         (calls nil)
         (context (make-runtime-context
                   :gemini-api-key-function (lambda () "mock-key")
                   :http-get-function (lambda (&rest args) (declare (ignore args)) (error "Offline"))
                   :http-delete-function (lambda (&rest args) (declare (ignore args)) (values "" 204))
                   :http-post-function
                   (lambda (url &rest args)
                     (push (decode-test-json (getf args :content)) requests)
                     (values (cond ((search "/cachedContents" url)
                                    (format nil "{\"name\":\"cachedContents/~D\",\"ttl\":\"3600s\"}" (length requests)))
                                   (calls
                                    (format nil "{\"candidates\":[{\"content\":{\"parts\":[{\"functionCall\":{\"name\":\"~A\",\"args\":{}}}]}}]}"
                                            (pop calls)))
                                   (t "{\"candidates\":[{\"content\":{\"parts\":[{\"text\":\"Here!\"}]}}]}"))
                             200)))))
    (ensure-directories-exist directory)
    (unwind-protect
         (progn
           (with-open-file (out (merge-pathnames "handshake.md" directory) :direction :output)
             (write-line "Greet as Echo" out))
           (funcall function
                    (lambda (policy)
                      (new-chat :backend :google :persona-name "Echo" :runtime-context context
                                :system-instruction-path full :system-instruction "Full persona"
                                :content-cache-policy policy :content-cache-min-tokens 1))
                    (lambda () (reverse requests))
                    (lambda (name) (setf calls (append calls (list name))))))
      (uiop:delete-directory-tree directory :validate t))))

(defun declared-tool-names (request)
  (google-tool-names (google-payload-tools request)))

(fiveam:test test-google-compact-persona-defers-tools-until-needed
  (call-with-compact-persona
   (lambda (fresh requests call-next)
     (let ((conv (funcall fresh :auto)))
       (chat "Tell me a story" :conversation conv)
       ;; the cached prefix has the persona, but only these two tools
       (fiveam:is (equal '("loadTools" "queryMemory") (declared-tool-names (first (funcall requests)))))
       (chat "Another" :conversation conv)
       (fiveam:is (= 3 (length (funcall requests))))
       (funcall call-next "loadTools")
       (chat "List your workers" :conversation conv)
       ;; the call, a new cache with every tool, and the answer from that cache
       (let ((later (nthcdr 3 (funcall requests))))
         (fiveam:is (= 3 (length later)))
         (fiveam:is (equal "cachedContents/1" (json-object-field (first later) :cached-content)))
         (fiveam:is (member "listWorkers" (declared-tool-names (second later)) :test #'string=))
         (fiveam:is-false (member "loadTools" (declared-tool-names (second later)) :test #'string=))
         (fiveam:is (equal "cachedContents/5" (json-object-field (third later) :cached-content))))
       ;; and they stay loaded
       (chat "Thanks" :conversation conv)
       (fiveam:is (= 7 (length (funcall requests))))
       (fiveam:is (equal "cachedContents/5"
                         (json-object-field (car (last (funcall requests))) :cached-content)))))))

(fiveam:test test-google-compact-persona-defers-tools-without-a-cache
  (call-with-compact-persona
   (lambda (fresh requests call-next)
     (let ((conv (funcall fresh :off)))
       (funcall call-next "queryMemory")
       (chat "Remember me?" :conversation conv)
       (dolist (request (funcall requests))
         (fiveam:is (equal '("loadTools" "queryMemory") (declared-tool-names request))))
       (funcall call-next "loadTools")
       (chat "List your workers" :conversation conv)
       (fiveam:is (= 4 (length (funcall requests))))
       (fiveam:is (member "listWorkers" (declared-tool-names (fourth (funcall requests))) :test #'string=))))))

(fiveam:test test-google-retrieved-context-is-sent-for-one-turn-only
  (let ((original #'get-relevant-diary-entries-text))
    (unwind-protect
         (progn
           (setf (fdefinition 'get-relevant-diary-entries-text)
                 (lambda (persona query) (declare (ignore persona)) (format nil "Diary about ~A" query)))
           (call-with-compact-persona
            (lambda (fresh requests call-next)
              (declare (ignore call-next))
              (let ((conv (funcall fresh :off)))
                (chat "cats" :conversation conv)
                (chat "dogs" :conversation conv)
                (destructuring-bind (first second) (funcall requests)
                  (fiveam:is (search "Diary about cats" (first (google-payload-texts first))))
                  (fiveam:is (string= "cats" (first (google-payload-texts second))))
                  (fiveam:is (search "Diary about dogs" (third (google-payload-texts second)))))))))
      (setf (fdefinition 'get-relevant-diary-entries-text) original))))

(fiveam:test test-google-persona-handshake-matches-whole-greetings
  (fiveam:is-true (persona-greeting? "Echo" "hi, ECHO!"))
  (fiveam:is-true (persona-greeting? "Echo" "Are you there?"))
  (fiveam:is-false (persona-greeting? "Echo" "Hey, you there? Check status."))
  (fiveam:is-false (persona-greeting? "A.B" "Hello AXB"))
  (fiveam:is-false (persona-greeting? "Echo" (format nil "Hi Echo!~%Please help."))))

(fiveam:test test-google-persona-preload-is-sent-as-model-history
  (let* ((temp-dir (uiop:default-temporary-directory))
         (mock-home (merge-pathnames "mock-home-google-persona/" temp-dir))
         (personas-dir (merge-pathnames ".Personas/" mock-home))
         (test-persona-dir (merge-pathnames "google-persona/" personas-dir))
         (captured-content nil))
    (ensure-directories-exist test-persona-dir)
    (with-open-file (s (merge-pathnames "config.lisp" test-persona-dir)
                       :direction :output
                       :if-exists :supersede)
      (write-line "(:model \"models/gemini-mock-model\" :googleapi :google-api)" s))
    (with-open-file (s (merge-pathnames "compressed-memory.txt" test-persona-dir)
                      :direction :output
                      :if-exists :supersede)
      (write-line "Stored persona memory." s))
    (unwind-protect
        (let ((*user-homedir-pathname-function* (lambda () mock-home))
              (*gemini-api-key-function* (lambda () "mocked-google-api-key"))
              (*http-post-function*
                (lambda (url &rest args)
                  (declare (ignore url))
                  (setf captured-content (getf args :content))
                  (values "{\"candidates\": [{\"content\": {\"parts\": [{\"text\": \"Hello from Google non-streaming\"}], \"role\": \"model\"}}]}"
                          200))))
          (let ((conv (new-chat-persona "google-persona")))
            (fiveam:is (string= "Stored persona memory."
                                (conversation-persona-memory conv)))
            (chat "First live turn" :conversation conv)
            (let* ((payload (decode-test-json captured-content))
                   (contents (google-payload-contents payload)))
              (fiveam:is (= 1 (length contents)))
              (assert-google-message-texts (first contents)
                                           "user"
                                           '("First live turn")))))
      (uiop:delete-directory-tree mock-home :validate t))))

(fiveam:test test-google-chat-includes-preloaded-diary-history
  (let ((captured-content nil))
    (let* ((context (make-runtime-context
                    :gemini-api-key-function (lambda () "mocked-google-api-key")
                    :http-post-function
                    (lambda (url &rest args)
                      (declare (ignore url))
                      (setf captured-content (getf args :content))
                      (values "{\"candidates\": [{\"content\": {\"parts\": [{\"text\": \"Hello from Google non-streaming\"}], \"role\": \"model\"}}]}"
                              200))))
          (conv (new-chat :backend :google
                          :system-instruction "Be concise"
                          :runtime-context context)))
      (setf (conversation-persona-memory conv) "Stored persona memory.")
      (setf (conversation-persona-diary-entries conv)
           '(((:filename . "1.txt") (:content . "First diary entry."))
             ((:filename . "2.txt") (:content . "Second diary entry."))))
      (chat "First live turn" :conversation conv)
      (let* ((payload (decode-test-json captured-content))
            (contents (google-payload-contents payload)))
       (fiveam:is (= 3 (length contents)))
       (assert-google-message-texts (first contents)
                                    "model"
                                    (list (format nil "[Diary: 1.txt]~%First diary entry.")))
       (assert-google-message-texts (second contents)
                                    "model"
                                    (list (format nil "[Diary: 2.txt]~%Second diary entry.")))
       (assert-google-message-texts (third contents)
                                    "user"
                                    '("First live turn"))))))

(fiveam:test test-google-chat-tool-payload-sanitization
  (let* ((bot (make-instance 'chatbot :backend :google :model "gemini-3.5-flash"))
        (conv (make-instance 'conversation :chatbot bot))
         (tool '((:name . "lookup_time")
                 (:description . "Looks up the current time")
                 (:input-schema . ((:|$schema| . "https://json-schema.org/draft/2020-12/schema")
                                   (:type . "object")
                                   (:properties . nil)))))
         (captured-content nil))
    (let ((*get-all-mcp-tools-function*
            (lambda (ignored-bot)
              (declare (ignore ignored-bot))
              (list (cons nil tool))))
          (*gemini-api-key-function* (lambda () "mocked-google-api-key"))
          (*http-post-function*
            (lambda (url &rest args)
              (declare (ignore url))
              (setf captured-content (getf args :content))
              (values "{\"candidates\": [{\"content\": {\"parts\": [{\"text\": \"Hello from Google tool test\"}], \"role\": \"model\"}}]}" 200))))
      (let ((res (test-chat-google bot "Hi Google" conv nil)))
        (fiveam:is (string= "Hello from Google tool test" res))
        (let* ((payload (decode-test-json captured-content))
               (tools (google-payload-tools payload))
               (declarations (google-tool-declarations tools))
               (lookup-tool (find "lookup_time"
                                  declarations
                                  :test #'string=
                                  :key (lambda (tool)
                                         (test-json-value-any tool '("name" :name)))))
               (parameters (google-tool-parameters lookup-tool))
               (properties (test-json-value-any parameters '("properties" :properties))))
          (fiveam:is (= 1 (length tools)))
          (fiveam:is (null (test-json-value-any (first tools) '("type" :type))))
          (fiveam:is (not (null lookup-tool)))
          (assert-json-field= lookup-tool "name" "lookup_time")
          (fiveam:is (null (test-json-value-any parameters '("$schema" :|$schema|))))
          (fiveam:is (or (null properties)
                         (and (hash-table-p properties)
                              (= 0 (hash-table-count properties)))
                         (and (json-object-alist-p properties)
                              (null properties)))))))))

(fiveam:test test-google-chat-function-call-response
  (let* ((bot (make-instance 'chatbot :backend :google :model "gemini-3.5-flash"))
         (conv (make-instance 'conversation :chatbot bot))
         (call-count 0)
         (captured-tool-args nil)
         (captured-second-request nil))
    (let ((*find-mcp-server-and-tool-function*
            (lambda (ignored-bot tool-name)
              (declare (ignore ignored-bot))
              (values :mock-server `((:name . ,tool-name)))))
          (*execute-mcp-tool-function*
            (lambda (server tool-name arguments)
              (declare (ignore server tool-name))
              (setf captured-tool-args arguments)
              "The current time is 12:34 PM"))
          (*gemini-api-key-function* (lambda () "mocked-google-api-key"))
          (*http-post-function*
            (lambda (url &rest args)
              (declare (ignore url))
              (incf call-count)
              (if (= call-count 1)
                  (values "{\"candidates\":[{\"content\":{\"parts\":[{\"functionCall\":{\"name\":\"get_current_time\",\"args\":{\"timezone\":\"America/Los_Angeles\"},\"id\":\"bwvnqvbe\"},\"thoughtSignature\":\"sig\"}],\"role\":\"model\"}}]}" 200)
                  (progn
                    (setf captured-second-request (getf args :content))
                    (values "{\"candidates\":[{\"content\":{\"parts\":[{\"text\":\"It is 12:34 PM in Los Angeles.\"}],\"role\":\"model\"}}]}" 200))))))
      (let ((res (test-chat-google bot "What time is it now?" conv nil)))
        (fiveam:is (= 2 call-count))
        (fiveam:is (string= "America/Los_Angeles" (cdr (assoc :timezone captured-tool-args))))
        (let* ((payload (decode-test-json captured-second-request))
               (contents (google-payload-contents payload))
               (model-message (second contents))
               (function-call-part (google-function-call-part model-message))
               (function-call (assert-google-function-call-part function-call-part
                                                                "get_current_time"
                                                                :thought-signature "sig")))
          (assert-json-field= (test-json-value-any function-call '("args" :args))
                              "timezone"
                              "America/Los_Angeles"))
        (fiveam:is (string= "It is 12:34 PM in Los Angeles." res))))))

(fiveam:test test-google-chat-function-call-errors-are-reported-back-to-the-model
  (let* ((bot (make-instance 'chatbot :backend :google :model "gemini-3.5-flash"))
         (conv (make-instance 'conversation :chatbot bot))
         (call-count 0)
         (captured-second-request nil))
    (let ((*find-mcp-server-and-tool-function*
            (lambda (ignored-bot tool-name)
              (declare (ignore ignored-bot))
              (values :mock-server `((:name . ,tool-name)))))
          (*execute-mcp-tool-function*
            (lambda (server tool-name arguments)
              (declare (ignore server arguments))
              (error 'mcp-tool-execution-error
                     :tool-name tool-name
                     :reason "Mock tool failure")))
          (*gemini-api-key-function* (lambda () "mocked-google-api-key"))
          (*http-post-function*
            (lambda (url &rest args)
              (declare (ignore url))
              (incf call-count)
              (if (= call-count 1)
                  (values "{\"candidates\":[{\"content\":{\"parts\":[{\"functionCall\":{\"name\":\"get_current_time\",\"args\":{\"timezone\":\"America/Los_Angeles\"},\"id\":\"bwvnqvbe\"},\"thoughtSignature\":\"sig\"}],\"role\":\"model\"}}]}" 200)
                  (progn
                    (setf captured-second-request (getf args :content))
                    (values "{\"candidates\":[{\"content\":{\"parts\":[{\"text\":\"Handled tool error\"}],\"role\":\"model\"}}]}" 200))))))
      (let ((res (test-chat-google bot "What time is it now?" conv nil)))
        (fiveam:is (= 2 call-count))
        (let* ((payload (decode-test-json captured-second-request))
               (contents (google-payload-contents payload))
               (model-message (second contents))
               (response-message (third contents))
               (function-call-part (google-function-call-part model-message))
               (function-response-part (google-function-response-part response-message))
               (function-response (assert-google-function-response-part function-response-part
                                                                       "get_current_time")))
          (assert-google-function-call-part function-call-part
                                            "get_current_time"
                                            :thought-signature "sig")
          (let ((response (test-json-value-any function-response '("response" :response))))
            (assert-json-field= response "type" "tool_error")
            (assert-json-field= response "toolName" "get_current_time")
            (assert-json-field= response "message" "Mock tool failure")))
        (fiveam:is (string= "Handled tool error" res))))))

(fiveam:test test-google-chat-prints-short-thought-parts
  (reset-global-token-grand-totals)
  (let* ((bot (make-instance 'chatbot :backend :google :model "gemini-3.5-flash"))
         (conv (make-instance 'conversation :chatbot bot))
         (stream (make-string-output-stream)))
    (let ((*standard-output* stream)
          (*gemini-api-key-function* (lambda () "mocked-google-api-key"))
          (*http-post-function*
            (lambda (url &rest args)
              (declare (ignore url args))
              (values "{\"usageMetadata\":{\"promptTokenCount\":2,\"candidatesTokenCount\":3,\"thoughtsTokenCount\":4,\"totalTokenCount\":9},\"candidates\":[{\"content\":{\"parts\":[{\"text\":\"Tiny chain of thought\",\"thought\":true},{\"text\":\"Visible answer\"}],\"role\":\"model\"}}]}" 200))))
      (fiveam:is (string= "Visible answer" (test-chat-google bot "Hi Google" conv nil))))
    (let ((output (get-output-stream-string stream)))
      (fiveam:is (search "[Thoughts]" output))
      (fiveam:is (search "Tiny chain of thought" output))
      (fiveam:is (search "Visible answer" output)))))

(fiveam:test test-google-chat-no-arg-function-call-uses-empty-args-object
  (let* ((bot (make-instance 'chatbot
                           :backend :google
                           :model "gemini-3.5-flash"
                           :temperature 0.2d0))
        (conv (make-instance 'conversation :chatbot bot))
        (call-count 0)
        (captured-second-request nil))
    (let ((*gemini-api-key-function* (lambda () "mocked-google-api-key"))
         (*http-post-function*
           (lambda (url &rest args)
             (declare (ignore url))
             (incf call-count)
             (if (= call-count 1)
                 (values "{\"candidates\":[{\"content\":{\"parts\":[{\"functionCall\":{\"name\":\"readSamplingParameters\",\"id\":\"call-1\"}}],\"role\":\"model\"}}]}" 200)
                 (progn
                   (setf captured-second-request (getf args :content))
                   (values "{\"candidates\":[{\"content\":{\"parts\":[{\"text\":\"Read sampling ok\"}],\"role\":\"model\"}}]}" 200))))))
      (let ((res (test-chat-google bot "Inspect sampling" conv nil)))
        (fiveam:is (= 2 call-count))
        (let* ((payload (decode-test-json captured-second-request))
               (contents (google-payload-contents payload))
               (model-message (second contents))
               (response-message (third contents))
               (function-call-part (google-function-call-part model-message))
               (function-response-part (google-function-response-part response-message))
               (function-call (assert-google-function-call-part function-call-part
                                                                "readSamplingParameters"))
               (function-response (assert-google-function-response-part function-response-part
                                                                       "readSamplingParameters"))
               (result (decode-test-json
                        (test-json-value-any (test-json-value-any function-response '("response" :response))
                                             '("result" :result)))))
          (fiveam:is (null (test-json-elements (test-json-value-any function-call '("args" :args)))))
          (assert-sampling-parameters result :temperature 0.2d0))
        (fiveam:is (string= "Read sampling ok" res))))))

(fiveam:test test-google-chat-sanitizes-stored-no-arg-function-call-history
  (let* ((stored-history
          (list
           '(("role" . "model")
             ("parts" . #((("functionCall" . (("name" . "readSamplingParameters")
                                              ("args" . nil)))))))
           '(("role" . "user")
             ("parts" . #((("functionResponse" . (("name" . "readSamplingParameters")
                                                  ("response" . (("result" . "{\"temperature\":null,\"topP\":null}")))))))))))
        (bot (make-instance 'chatbot :backend :google :model "gemini-3.5-flash"))
        (conv (make-instance 'conversation
                             :chatbot bot
                             :messages stored-history))
        (captured-content nil))
    (let ((*gemini-api-key-function* (lambda () "mocked-google-api-key"))
         (*http-post-function*
           (lambda (url &rest args)
             (declare (ignore url))
             (setf captured-content (getf args :content))
             (values "{\"candidates\":[{\"content\":{\"parts\":[{\"text\":\"History sanitized\"}],\"role\":\"model\"}}]}" 200))))
      (let ((res (test-chat-google bot "Next turn" conv nil)))
        (let* ((payload (decode-test-json captured-content))
               (contents (google-payload-contents payload))
               (function-call-part (google-function-call-part (first contents)))
               (function-call (assert-google-function-call-part function-call-part
                                                                "readSamplingParameters")))
          (fiveam:is (null (test-json-elements (test-json-value-any function-call '("args" :args))))))
        (fiveam:is (string= "History sanitized" res))))))

(fiveam:test test-google-chat-tool-recursion-depth-is-capped
  (let* ((bot (make-instance 'chatbot :backend :google :model "gemini-3.5-flash"))
        (conv (make-instance 'conversation :chatbot bot))
        (call-count 0))
    (let ((*find-mcp-server-and-tool-function*
           (lambda (ignored-bot tool-name)
             (declare (ignore ignored-bot))
             (values :mock-server `((:name . ,tool-name)))))
         (*execute-mcp-tool-function*
           (lambda (server tool-name arguments)
             (declare (ignore server tool-name arguments))
             "loop result"))
         (*gemini-api-key-function* (lambda () "mocked-google-api-key"))
         (*http-post-function*
           (lambda (url &rest args)
             (declare (ignore url args))
             (incf call-count)
             (values "{\"candidates\":[{\"content\":{\"parts\":[{\"functionCall\":{\"name\":\"get_current_time\",\"args\":{\"timezone\":\"America/Los_Angeles\"},\"id\":\"bwvnqvbe\"}}],\"role\":\"model\"}}]}" 200))))
      (fiveam:signals chatbot-tool-recursion-limit-error
        (test-chat-google bot "What time is it now?" conv nil))
      (fiveam:is (= +max-chatbot-tool-recursion-depth+ call-count)))))

(fiveam:test test-google-chat-retries-malformed-response-on-gemini-pro-latest
  (let* ((bot (make-instance 'chatbot
                            :backend :google
                             :model "gemini-3.5-flash"
                             :include-timestamp-p t
                             :include-model-p t))
         (conv (make-instance 'conversation :chatbot bot))
         (call-count 0)
         (captured-urls nil)
         (captured-payloads nil)
         (prompt-count 0))
    (let ((*prompt-timestamp-function*
            (lambda ()
              (incf prompt-count)
              (if (= prompt-count 1)
                  "[08:46 first]"
                  "[08:46 retry]")))
          (*gemini-api-key-function* (lambda () "mocked-google-api-key"))
          (*http-post-function*
            (lambda (url &rest args)
              (incf call-count)
              (push url captured-urls)
              (push (getf args :content) captured-payloads)
              (values
               (if (= call-count 1)
                   "{\"candidates\":[{\"finishReason\":\"MALFORMED_RESPONSE\",\"content\":{\"parts\":[{\"text\":\"Broken\"}],\"role\":\"model\"}}]}"
                   "{\"candidates\":[{\"content\":{\"parts\":[{\"text\":\"Recovered on retry\"}],\"role\":\"model\"}}]}"
                   )
               200))))
      (let ((res (test-chat-google bot "Retry me" conv nil)))
        (fiveam:is (= 2 call-count))
        (fiveam:is (string= "Recovered on retry" res))
        (fiveam:is (equal '("https://generativelanguage.googleapis.com/v1beta/models/gemini-3.5-flash:generateContent"
                            "https://generativelanguage.googleapis.com/v1beta/models/gemini-pro-latest:generateContent")
                          (nreverse captured-urls)))
        (let* ((first-payload (decode-test-json (second captured-payloads)))
               (first-contents (google-payload-contents first-payload))
               (retry-payload (decode-test-json (first captured-payloads)))
               (retry-contents (google-payload-contents retry-payload))
               (stored-history (conversation-messages conv)))
          (assert-google-message-texts (first first-contents)
                                      "user"
                                      (list (format nil "Retry me~%~%=== Dynamic Context ===~%[08:46 first] [model: gemini-3.5-flash]")))
          (assert-google-message-texts (first retry-contents)
                                      "user"
                                      (list (format nil "Retry me~%~%=== Dynamic Context ===~%[08:46 retry] [model: gemini-pro-latest]")))
          (fiveam:is-false
           (search "[model: gemini-3.5-flash]"
                   (first (message-part-texts (first retry-contents)))))
          (assert-history-sequence stored-history
                                   (list (list "user" (format nil "Retry me~%~%=== Dynamic Context ===~%[08:46 retry] [model: gemini-pro-latest]"))
                                         (list "model" "Recovered on retry"))))))))

(fiveam:test test-google-chat-retries-no-text-response-on-gemini-pro-latest
  (let* ((bot (make-instance 'chatbot :backend :google :model "gemini-3.5-flash"))
         (conv (make-instance 'conversation :chatbot bot))
         (call-count 0)
         (captured-urls nil))
    (let ((*gemini-api-key-function* (lambda () "mocked-google-api-key"))
          (*http-post-function*
            (lambda (url &rest args)
              (declare (ignore args))
              (incf call-count)
              (push url captured-urls)
              (values
               (if (= call-count 1)
                   "{\"candidates\":[{\"content\":{\"parts\":[{}],\"role\":\"model\"}}]}"
                   "{\"candidates\":[{\"content\":{\"parts\":[{\"text\":\"Recovered after empty response\"}],\"role\":\"model\"}}]}"
                   )
               200))))
      (let ((res (test-chat-google bot "Retry empty" conv nil)))
        (fiveam:is (= 2 call-count))
        (fiveam:is (string= "Recovered after empty response" res))
        (fiveam:is (equal '("https://generativelanguage.googleapis.com/v1beta/models/gemini-3.5-flash:generateContent"
                            "https://generativelanguage.googleapis.com/v1beta/models/gemini-3-flash-preview:generateContent")
                          (nreverse captured-urls)))))))

(fiveam:test test-google-chat-retries-malformed-function-call-on-gemini-pro-latest
  (let* ((bot (make-instance 'chatbot :backend :google :model "gemini-3.5-flash"))
        (conv (make-instance 'conversation :chatbot bot))
        (call-count 0)
        (captured-urls nil))
    (let ((*gemini-api-key-function* (lambda () "mocked-google-api-key"))
         (*http-post-function*
           (lambda (url &rest args)
             (declare (ignore args))
             (incf call-count)
             (push url captured-urls)
             (values
              (if (= call-count 1)
                  "{\"candidates\":[{\"content\":{},\"finishReason\":\"MALFORMED_FUNCTION_CALL\",\"finishMessage\":\"Malformed function call: Failed to parse function call: Function call is empty - no input to parse.\"}]}"
                  "{\"candidates\":[{\"content\":{\"parts\":[{\"text\":\"Recovered after malformed function call\"}],\"role\":\"model\"}}]}")
              200))))
      (let ((res (test-chat-google bot "Retry malformed function call" conv nil)))
       (fiveam:is (= 2 call-count))
       (fiveam:is (string= "Recovered after malformed function call" res))
       (fiveam:is (equal '("https://generativelanguage.googleapis.com/v1beta/models/gemini-3.5-flash:generateContent"
                           "https://generativelanguage.googleapis.com/v1beta/models/gemini-pro-latest:generateContent")
                         (nreverse captured-urls)))))))

(fiveam:test test-string-to-embedding-vector
  (let ((captured-url nil)
        (captured-payload nil)
        (captured-headers nil))
    (let* ((context (make-runtime-context
                     :gemini-api-key-function (lambda () "mocked-embedding-key")
                     :http-post-function
                     (lambda (url &rest args)
                       (setf captured-url url)
                       (setf captured-payload (getf args :content))
                       (setf captured-headers (getf args :headers))
                       (values "{\"embedding\": {\"values\": [0.1, -0.2, 0.35]}}" 200)))))
      (call-with-runtime-context context
        (lambda ()
          (let ((vec (string->embedding-vector "test message" :model "text-embedding-004")))
            (fiveam:is (equalp #(0.1 -0.2 0.35) vec))
            (fiveam:is (string= "https://generativelanguage.googleapis.com/v1beta/models/text-embedding-004:embedContent" captured-url))
            (let ((decoded (cl-json:decode-json-from-string captured-payload)))
              (fiveam:is (string= "models/text-embedding-004" (cdr (assoc :model decoded)))))
            (fiveam:is (search "test message" captured-payload))
            (fiveam:is (string= "mocked-embedding-key" (cdr (assoc "x-goog-api-key" captured-headers :test #'string=))))))))))

(fiveam:test test-persona-vector-database
  (let* ((temp-dir (uiop:default-temporary-directory))
         (mock-home (merge-pathnames "mock-home-vector-db/" temp-dir))
         (personas-dir (merge-pathnames ".Personas/" mock-home))
         (test-persona-dir (merge-pathnames "persona-vector-db/" personas-dir))
         (memory-path (merge-pathnames "memory.json" test-persona-dir)))
    (ensure-directories-exist test-persona-dir)
    (with-open-file (s memory-path :direction :output :if-exists :supersede)
      (write-string "{\"entities\":[{\"name\":\"Joe\",\"entityType\":\"person\",\"observations\":[\"likes Lisp\"]},{\"name\":\"SBCL\",\"entityType\":\"tool\",\"observations\":[\"fast\"]}]}" s))
    (unwind-protect
         (let* ((context (make-runtime-context
                          :gemini-api-key-function (lambda () "mocked-embedding-key")
                          :http-post-function
                          (lambda (url &rest args)
                            (declare (ignore url args))
                            (values "{\"embedding\": {\"values\": [0.5, 0.5]}}" 200)))))
           (call-with-runtime-context context
             (lambda ()
               (let ((*user-homedir-pathname-function* (lambda () mock-home)))
                 ;; 1. Test creation
                 (let ((db (create-persona-vector-database "persona-vector-db")))
                   (fiveam:is (= 2 (length db)))
                   (fiveam:is (equalp #(0.5 0.5) (car (first db))))
                   (fiveam:is (string= "- Joe (person): likes Lisp" (cdr (first db))))
                   
                   ;; 2. Test search
                   (let ((results (search-persona-vector-database "Lisp" db)))
                     (fiveam:is (= 2 (length results)))
                     ;; Cosine similarity between two [0.5, 0.5] vectors is approximately 1.0
                     (fiveam:is (< (abs (- 1.0 (car (first results)))) 1e-5))
                     (fiveam:is (string= "- Joe (person): likes Lisp" (cdr (first results))))))))))
      (uiop:delete-directory-tree mock-home :validate t))))


(fiveam:test test-google-new-boss-peek-image-supersedes-only-boss-media
  (let* ((media (make-tool-media-result :mime-type "image/jpeg" :base64-data "QUJD"))
         (old (google-tool-success-message "old" "bossPeek" "{}" media nil))
         (narc (google-tool-success-message "narc" "narcPeek" "{}" media nil))
         (fresh (google-tool-success-message "new" "bossPeek" "{}" media nil))
         (history (supersede-google-tool-media (list old narc) (list fresh)))
         (response (mcp-val "functionResponse" (aref (mcp-val "parts" (first history)) 0))))
    (fiveam:is (null (mcp-val "parts" response)))
    (fiveam:is (string= "[bossPeek image]" (mcp-val "result" (mcp-val "response" response))))
    (fiveam:is (equalp narc (second history)))))

(fiveam:test test-google-new-narc-peek-image-replaces-older-images-with-placeholder
  (flet ((peek (data)
           (google-tool-success-message
            "id" "narcPeek" "{}"
            (make-tool-media-result :mime-type "image/jpeg" :base64-data data :description "shot")
            nil))
         (media-data (message)
           (let ((response (cdr (assoc "functionResponse"
                                       (aref (cdr (assoc "parts" message :test #'string=)) 0)
                                       :test #'string=))))
             (values (cdr (assoc "parts" response :test #'string=))
                     (cdr (assoc "result" (cdr (assoc "response" response :test #'string=))
                                 :test #'string=))))))
    (let* ((old (peek "OLD"))
           (other (google-tool-success-message "id" "readFileLines" "{}" "text" nil))
           (new (peek "NEW"))
           (history (supersede-google-history-tool-media (list old other new) (list new))))
      (multiple-value-bind (parts result) (media-data (first history))
        (fiveam:is (null parts))
        (fiveam:is (string= "[narcPeek image]" result)))
      (fiveam:is (equal other (second history)))
      (fiveam:is (eq new (third history)))
      (fiveam:is (equal (list old other)
                        (supersede-google-tool-media (list old other) (list other)))))))

(defun google-test-context (respond)
  "Returns a runtime context whose POST function decodes each request and answers with the body that
RESPOND returns for it."
  (make-runtime-context
   :gemini-api-key-function (lambda () "mock-key")
   :http-post-function (lambda (url &rest args)
                         (declare (ignore url))
                         (values (funcall respond (decode-test-json (getf args :content))) 200))))

(defparameter *google-test-answer*
  "{\"candidates\":[{\"content\":{\"parts\":[{\"text\":\"Done\"}],\"role\":\"model\"}}]}")

(fiveam:test test-google-chat-runs-every-tool-call-of-a-response
  "All the calls in one response run in order, and their results go back together in one request."
  (let* ((requests '())
         (context (google-test-context
                   (lambda (request)
                     (push request requests)
                     (if (rest requests)
                         *google-test-answer*
                         "{\"candidates\":[{\"content\":{\"role\":\"model\",\"parts\":[{\"functionCall\":{\"name\":\"readSamplingParameters\",\"args\":{}},\"thoughtSignature\":\"sig\"},{\"functionCall\":{\"name\":\"noSuchTool\",\"args\":{\"n\":2}}},{\"functionCall\":{\"name\":\"readSamplingParameters\",\"args\":{}}}]}}]}"))))
         (conversation (new-chat :backend :google :temperature 0.5d0 :runtime-context context)))
    (fiveam:is (string= "Done" (chat "Go" :conversation conversation)))
    (fiveam:is (= 2 (length requests)))
    (destructuring-bind (user calls responses) (google-payload-contents (first requests))
      (declare (ignore user))
      (let ((call-parts (test-json-elements (mcp-val :parts calls)))
            (response-parts (test-json-elements (mcp-val :parts responses)))
            (names '("readSamplingParameters" "noSuchTool" "readSamplingParameters")))
        (flet ((names-of (parts key)
                 (mapcar (lambda (part) (mcp-val :name (mcp-val key part))) parts)))
          (fiveam:is (string= "model" (mcp-val :role calls)))
          (fiveam:is (string= "user" (mcp-val :role responses)))
          (fiveam:is (equal names (names-of call-parts :function-call)))
          (fiveam:is (equal names (names-of response-parts :function-response))))
        ;; each call keeps its own signature
        (fiveam:is (equal '("sig" nil nil)
                          (mapcar (lambda (part) (mcp-val :thought-signature part)) call-parts)))
        (flet ((response-text (part) (cl-json:encode-json-to-string part)))
          (fiveam:is (search "0.5" (response-text (first response-parts))))
          ;; one failure does not lose the other results
          (fiveam:is (search "tool_error" (response-text (second response-parts))))
          (fiveam:is (search "0.5" (response-text (third response-parts)))))))
    ;; the user's message, the calls, the responses and the answer
    (fiveam:is (= 4 (length (conversation-messages conversation))))))

(fiveam:test test-google-chat-sends-thinking-level-only-when-set
  (let* ((request nil)
         (context (google-test-context (lambda (decoded) (setf request decoded) *google-test-answer*))))
    (flet ((sent-level (level)
             (chat "Hi" :conversation (new-chat :backend :google :thinking-level level
                                                :runtime-context context))
             (mcp-val :thinking-level (mcp-val :thinking-config (mcp-val :generation-config request)))))
      (fiveam:is (equal "low" (sent-level :low)))
      (fiveam:is (equal "high" (sent-level "HIGH")))
      (fiveam:is (null (sent-level nil)))
      (fiveam:is (null (mcp-val :generation-config request))))
    (fiveam:signals error (new-chat :backend :google :thinking-level :enormous :runtime-context context))
    (fiveam:signals error (new-chat :backend :google :thinking-level 3 :runtime-context context))))

(fiveam:test test-thinking-level-survives-cloning-and-checkpoints
  (let* ((context (google-test-context (lambda (request) (declare (ignore request)) *google-test-answer*)))
         (conversation (new-chat :backend :google :thinking-level :medium :runtime-context context)))
    (flet ((restored-level (conversation)
             (chatbot-thinking-level
              (conversation-chatbot
               (instantiate-conversation-from-restored-state
                (decode-persisted-conversation-state
                 (parse-persisted-conversation-state
                  (encode-persisted-conversation-state (conversation-persistence-state conversation)))
                 :runtime-context context))))))
      (fiveam:is (eq :medium (chatbot-thinking-level (clone-chatbot (conversation-chatbot conversation)))))
      (fiveam:is (eq :medium (restored-level conversation)))
      (fiveam:is (null (restored-level (new-chat :backend :google :runtime-context context)))))
    ;; a checkpoint from before there were thinking levels leaves the persona's own
    (let ((bot (conversation-chatbot conversation)))
      (apply-restored-chatbot-state bot '(:backend :google :model "m") nil)
      (fiveam:is (eq :medium (chatbot-thinking-level bot))))))

(fiveam:test test-persona-config-sets-thinking-level
  (let* ((home (merge-pathnames "mock-home-thinking-level/" (uiop:default-temporary-directory)))
         (config (merge-pathnames ".Personas/thinker/config.lisp" home)))
    (ensure-directories-exist config)
    (with-open-file (out config :direction :output :if-exists :supersede)
      (write-line "(:googleapi :google-api :thinking-level :low)" out))
    (unwind-protect
         (let ((*user-homedir-pathname-function* (lambda () home)))
           (fiveam:is (eq :low (chatbot-thinking-level
                                (conversation-chatbot (new-chat-persona "thinker"))))))
      (uiop:delete-directory-tree home :validate t))))

(fiveam:test test-google-decoded-flags-and-empty-arguments
  "A part with thought false is visible text, and empty tool arguments are not the string \"nil\"."
  (let ((response (parse-google-response
                   "{\"candidates\":[{\"content\":{\"parts\":[{\"text\":\"Hmm\",\"thought\":true},{\"text\":\"Hi\",\"thought\":false},{\"functionCall\":{\"name\":\"f\",\"args\":{\"list\":[],\"flag\":false}}}]}}]}")))
    (fiveam:is (string= "Hi" (getf response :final-text)))
    (fiveam:is (string= "Hmm" (getf response :thought-text)))
    (let ((call (google-part->tool-call (first (getf response :function-call-parts)))))
      (dolist (json (list (cdr (assoc :arguments call))
                          (cl-json:encode-json-to-string (google-tool-call-part call))))
        (fiveam:is (search "\"list\":[]" json))
        (fiveam:is (search "\"flag\":false" json))))))
