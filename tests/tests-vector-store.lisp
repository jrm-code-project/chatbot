;;; -*- Lisp -*-
;;; tests-vector-store.lisp - FiveAM tests for the chatbot's use of vector-db and the ChromaDB importer
;;;
;;; The store itself is tested by the system "vector-db/tests".

(in-package "CHATBOT")

(fiveam:in-suite chatbot-suite)

(defun call-with-test-vector-store (receiver)
  "Calls RECEIVER with a LISP-VECTOR-STORE in a new temporary directory, deleted afterwards."
  (let ((directory (uiop:ensure-directory-pathname
                    (merge-pathnames (format nil "chatbot-test-vectors-~36R"
                                             (random (expt 36 12) (make-random-state t)))
                                     (uiop:default-temporary-directory)))))
    (unwind-protect (funcall receiver (make-lisp-vector-store directory))
      (ignore-errors
       (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore)))))

(defmacro with-test-vector-store ((store) &body body)
  "Evaluates BODY with STORE bound to an empty temporary LISP-VECTOR-STORE."
  `(call-with-test-vector-store (lambda (,store) ,@body)))

(defun response-id (collection)
  "Returns the id in the response alist COLLECTION."
  (cdr (assoc :id collection)))

(fiveam:test test-vector-store-query-of-empty-collection
  "The response for a collection without records yields no results."
  (with-test-vector-store (store)
    (fiveam:is (null (extract-store-query-results
                      (store-query store (response-id (ensure-collection store "V_Memory"))
                                   '((1.0))))))))

(fiveam:test test-default-vector-store-directory
  "The default store is the one for *VECTOR-STORE-DIRECTORY*, and is kept while that stays the same."
  (let ((*default-vector-store* nil)
        (*vector-store-directory* #p"/nowhere/vectors/"))
    (let ((store (default-vector-store)))
      (fiveam:is (equal *vector-store-directory* (vector-db:get-directory store)))
      (fiveam:is (eq store (default-vector-store)))
      (let ((*vector-store-directory* #p"/nowhere/else/"))
        (fiveam:is (not (eq store (default-vector-store))))))))

(fiveam:test test-vector-store-uses-the-chatbots-log-and-embeddings
  "vector-db's warnings go to the chatbot's log, and documents are embedded with Gemini."
  (with-test-vector-store (store)
    (let ((context (make-test-backend-runtime-context nil))
          (log (make-string-output-stream)))
      (setf (runtime-context-http-post-function context)
            (lambda (url &rest arguments)
              (declare (ignore arguments))
              (fiveam:is (search "gemini-embedding-2:embedContent" url))
              "{\"embedding\": {\"values\": [0.5, 2.0]}}"))
      (call-with-logging-settings
       (lambda ()
         (let ((id (response-id (ensure-collection store "V_Memory"))))
           (store-add store id '("m") :documents '("V likes Lisp."))
           (fiveam:is (equalp '(#(0.5 2.0))
                              (cdr (assoc :embeddings
                                          (store-get store id :include '("embeddings"))))))
           (fiveam:is (eq :error (nth-value 1 (store-count store "no such"))))))
       :context context :logging-enabled-p t :log-level :warn :log-stream log)
      (let ((text (get-output-stream-string log)))
        (fiveam:is (search "CHATBOT WARN" text))
        (fiveam:is (search "operation: store-count" text))))))

(fiveam:test test-import-from-chromadb
  "An import from a ChromaDB server keeps timestamps, false and the distance."
  (with-test-vector-store (target)
    (let ((context (make-test-backend-runtime-context nil))
          (requests 0))
      (setf (runtime-context-http-get-function context)
            (lambda (url &rest arguments)
              (declare (ignore arguments))
              (if (search "/heartbeat" url)
                  "{\"nanosecond heartbeat\": 1}"
                  "[{\"id\": \"u\", \"name\": \"V_Facts\", \"metadata\": null, \"configuration_json\": {\"hnsw\": {\"space\": \"cosine\"}}}]"))
            (runtime-context-http-post-function context)
            (lambda (url &rest arguments)
              (declare (ignore url))
              (let ((content (getf arguments :content)))
                (cond ((search "embeddings" content)
                       (incf requests)
                       "{\"ids\": [\"f\"], \"embeddings\": [[0.012345678806304932, -1.5e-05]], \"documents\": [\"Fact\"], \"metadatas\": [{\"turn_timestamp\": 3991234567.8901, \"seen\": false}]}")
                      ((search "\"offset\":0" content) "{\"ids\": [\"f\"]}")
                      (t "{\"ids\": []}")))))
      (call-with-runtime-context context
        (lambda ()
          (fiveam:is (= 1 (import-vector-store! (make-instance 'chroma-store) target
                                                :stream (make-broadcast-stream))))))
      (fiveam:is (= 1 requests))
      (let* ((vector-db:*metadata-false-value* :false)
             (records (store-get target "V_Facts" :include '("metadatas" "embeddings"))))
        (fiveam:is (equal '((:seen . :false) (:turn--timestamp . 3.9912345678901d9))
                          (first (cdr (assoc :metadatas records)))))
        (fiveam:is (equalp '(#(0.012345679 -1.5e-5)) (cdr (assoc :embeddings records)))))
      (fiveam:is (equal '((:hnsw\:space . "cosine"))
                        (cdr (assoc :metadata (store-get-collection target "V_Facts"))))))))

(fiveam:test test-import-from-unavailable-chromadb-fails
  "An import signals an error, and does not pass for an empty one, when the server is down."
  (with-test-vector-store (target)
    (call-with-runtime-context (make-test-backend-runtime-context nil)
      (lambda ()
        (fiveam:signals vector-store-error (import-chromadb! :target target))))))

(fiveam:test test-persona-memories-without-chromadb
  "A persona's diary and memories are saved and recalled with no ChromaDB request."
  (with-test-vector-store (store)
    (let ((context (make-test-backend-runtime-context nil)))
      (setf (runtime-context-vector-store context) store
            (runtime-context-http-post-function context)
            (lambda (url &rest arguments)
              (declare (ignore arguments))
              (if (search "embedContent" url)
                  "{\"embedding\": {\"values\": [0.6, 0.8]}}"
                  (error "Unexpected POST URL: ~A" url))))
      (call-with-runtime-context context
        (lambda ()
          (persist-turn-fact-card "V" (fact-card-test-turn "hi" "hello" 7) "A dense fact.")
          (store-add store (response-id (ensure-collection store "V_Memory")) '("m")
                     :documents '("V likes Lisp.") :metadatas '(((:entity . "V"))))
          (fiveam:is (equal '(7) (mapcar (rcurry #'getf :turn-timestamp)
                                         (retrieve-relevant-turn-fact-cards "V" "query"))))
          (let ((text (get-relevant-memories-text "V" "What does V like?")))
            (fiveam:is (search "Entity: V" text))
            (fiveam:is (search "Memory: V likes Lisp." text))))))))

(fiveam:test test-chat-turn-embeds-its-query-once
  "The diary, memory and fact card searches of one turn share one embedding, and the next turn makes its own."
  (with-test-vector-store (store)
    (let* ((embedded '())
           ;; the suite's own backends would replace the store by a mock
           (*chat-backends* (alexandria:plist-hash-table
                             (list :google #'google-chat-backend-handler)))
           (sent nil)
           (context (make-runtime-context
                     :gemini-api-key-function (lambda () "mock-key")
                     :http-post-function
                     (lambda (url &rest arguments)
                       (let ((content (getf arguments :content)))
                         (cond ((search "embedContent" url)
                                (push content embedded)
                                "{\"embedding\": {\"values\": [0.6, 0.8]}}")
                               (t (setf sent content)
                                  (values "{\"candidates\":[{\"content\":{\"parts\":[{\"text\":\"Yes\"}]}}]}" 200))))))))
      (setf (runtime-context-vector-store context) store)
      (mapc (lambda (collection document)
              (store-add store (response-id (ensure-collection store collection)) '("r")
                         :embeddings '((0.6 0.8)) :documents (list document)
                         :metadatas '(((:turn--timestamp . 7)))))
            '("V_Diary" "V_Memory" "V_Facts")
            '("A diary entry." "A memory." "A fact card."))
      (let ((conversation (new-chat :backend :google :persona-name "V" :content-cache-policy :off
                                    :runtime-context context)))
        (chat "What does V like?" :conversation conversation)
        (fiveam:is (= 1 (length embedded)))
        (mapc (lambda (document) (fiveam:is (search document sent)))
              '("A diary entry." "A memory." "A fact card."))
        (chat "What does V like?" :conversation conversation)
        (fiveam:is (= 2 (length embedded)))
        (fiveam:is (null *query-embedding-cache*))))))

(fiveam:test test-query-embedding-failure-is-not-remembered
  (let* ((attempts 0)
         (context (make-runtime-context
                   :gemini-api-key-function (lambda () "mock-key")
                   :http-post-function (lambda (&rest arguments)
                                         (declare (ignore arguments))
                                         (if (= 1 (incf attempts))
                                             (error "400 Bad Request")
                                             "{\"embedding\": {\"values\": [0.5]}}")))))
    (call-with-runtime-context context
      (lambda ()
        (let ((*query-embedding-cache* (make-hash-table :test 'equal)))
          (fiveam:signals error (query-embedding-vector "q"))
          (fiveam:is (equalp #(0.5) (query-embedding-vector "q")))
          (fiveam:is (equalp #(0.5) (query-embedding-vector "q")))
          (fiveam:is (= 2 attempts)))))))
