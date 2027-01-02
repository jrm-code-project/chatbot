;;; tests-knowledge-graph.lisp - the knowledge graph in memory.json, and the built-in tools for it

(in-package "CHATBOT")
(fiveam:in-suite chatbot-suite)

(defparameter *test-graph-lines*
  (list "{\"type\":\"entity\",\"name\":\"Joe\",\"entityType\":\"person\",\"observations\":[\"likes Lisp\",\"uses Emacs\"]}"
        "{\"type:\":\"entity\",\"name\":\"Typo\",\"entityType\":\"person\",\"observations\":[]}"
        "{\"type\": \"entity\", \"name\": \"SBCL\", \"createdAt\": {\"year\": 1999, \"by\": [null, true, {}, []]}, \"entityType\": \"tool\", \"observations\": [\"fast\"]}"
        "not JSON at all"
        "{\"type\":\"relation\",\"from\":\"Joe\",\"to\":\"SBCL\",\"relationType\":\"uses\"}"
        "{\"type\":\"relation\",\"from\":\"Joe\",\"to\":\"Nobody\",\"relationType\":\"knows\"}")
  "The lines of a memory file with a dangling relation, spacing and a field that the tools do not write, and two
lines that they cannot read.")

(defun write-test-lines (path lines)
  "Makes LINES the contents of the file PATH."
  (with-open-file (stream path :direction :output :if-exists :supersede :external-format :utf-8)
    (mapc (lambda (line) (write-line line stream)) lines)))

(defun read-test-lines (path)
  "Returns the lines of the file PATH."
  (uiop:read-file-lines path :external-format :utf-8))

(defun call-with-test-graph (receiver &optional (lines *test-graph-lines*))
  "Calls RECEIVER with a chatbot whose knowledge graph is a temporary file of LINES, and the file's pathname."
  (let* ((directory (uiop:ensure-directory-pathname
                     (merge-pathnames (format nil "chatbot-test-graph-~36R" (random (expt 36 12) (make-random-state t)))
                                      (uiop:default-temporary-directory))))
         (path (merge-pathnames "memory.json" directory)))
    (ensure-directories-exist path)
    (write-test-lines path lines)
    (unwind-protect
         (funcall receiver
                  (make-instance 'chatbot
                                 :knowledge-graph-path path
                                 :runtime-context (make-runtime-context :logging-enabled-p nil))
                  path)
      (uiop:delete-directory-tree directory :validate t))))

(defun call-graph-tool (bot tool-name json)
  "Returns what TOOL-NAME returns to BOT for the arguments JSON, as a model writes them."
  (execute-chatbot-tool-by-name-json-arguments bot tool-name json "test"))

(defun graph-tool-error (bot tool-name json)
  "Returns the message that TOOL-NAME gives BOT for failing with JSON, or NIL if it does not fail."
  (handler-case (progn (call-graph-tool bot tool-name json) nil)
    (error (condition) (chatbot-tool-error-message condition))))

(fiveam:test test-knowledge-graph-changes-only-the-lines-it-must
  (call-with-test-graph
   (lambda (bot path)
     (fiveam:is (string= "{\"entities\":[{\"name\":\"Emacs\",\"entityType\":\"tool\",\"observations\":[\"old\"]}],\"skipped\":[\"Joe\"]}"
                         (call-graph-tool bot "create_entities" "{\"entities\":[{\"name\":\"Joe\",\"entityType\":\"x\",\"observations\":[\"lost\"]},{\"name\":\"Emacs\",\"entityType\":\"tool\",\"observations\":[\"old\",\"old\"]}]}")))
     (fiveam:is (equal (append *test-graph-lines*
                               '("{\"type\":\"entity\",\"name\":\"Emacs\",\"entityType\":\"tool\",\"observations\":[\"old\"]}"))
                       (read-test-lines path)))
     ;; the field that the tools do not know survives a change to its entity
     (fiveam:is (string= "{\"results\":[{\"entityName\":\"SBCL\",\"addedObservations\":[\"free\"]}]}"
                         (call-graph-tool bot "add_observations" "{\"observations\":[{\"entityName\":\"SBCL\",\"contents\":[\"fast\",\"free\"]}]}")))
     (let ((lines (read-test-lines path)))
       (fiveam:is (string= "{\"type\":\"entity\",\"name\":\"SBCL\",\"entityType\":\"tool\",\"observations\":[\"fast\",\"free\"],\"createdAt\":{\"year\":1999,\"by\":[null,true,{},[]]}}"
                           (third lines)))
       (fiveam:is (equal (remove (third *test-graph-lines*) *test-graph-lines*)
                         (remove (third lines) (butlast lines)))))
     (fiveam:is (null (uiop:directory-files (uiop:pathname-directory-pathname path) "*.lock")))
     (fiveam:is (null (uiop:directory-files (uiop:pathname-directory-pathname path) "*.tmp"))))))

(fiveam:test test-knowledge-graph-relations-and-deletions
  (call-with-test-graph
   (lambda (bot path)
     (fiveam:is (string= "{\"relations\":[{\"from\":\"SBCL\",\"to\":\"Joe\",\"relationType\":\"pleases\"}],\"skipped\":[{\"from\":\"Joe\",\"to\":\"SBCL\",\"relationType\":\"uses\"}]}"
                         (call-graph-tool bot "create_relations" "{\"relations\":[{\"from\":\"SBCL\",\"to\":\"Joe\",\"relationType\":\"pleases\"},{\"from\":\"Joe\",\"to\":\"SBCL\",\"relationType\":\"uses\"}]}")))
     (fiveam:is (string= "Deleted 1 of 2 relations. The rest matched nothing."
                         (call-graph-tool bot "delete_relations" "{\"relations\":[{\"from\":\"SBCL\",\"to\":\"Joe\",\"relationType\":\"pleases\"},{\"from\":\"SBCL\",\"to\":\"Joe\",\"relationType\":\"PLEASES\"}]}")))
     (fiveam:is (equal *test-graph-lines* (read-test-lines path)))
     (fiveam:is (string= "Deleted 1 of 3 observations. Entities not found: Nobody"
                         (call-graph-tool bot "delete_observations" "{\"deletions\":[{\"entityName\":\"Joe\",\"observations\":[\"uses Emacs\",\"uses vi\"]},{\"entityName\":\"Nobody\",\"observations\":[\"x\"]}]}")))
     (fiveam:is (string= "Observations deleted successfully"
                         (call-graph-tool bot "delete_observations" "{\"deletions\":[{\"entityName\":\"Joe\",\"observations\":[\"likes Lisp\"]}]}")))
     (fiveam:is (search "\"observations\":[]}" (first (read-test-lines path))))
     (fiveam:is (string= "Deleted 1 of 2 entities. Not found: Ann"
                         (call-graph-tool bot "delete_entities" "{\"entityNames\":[\"Joe\",\"Ann\"]}")))
     ;; the relations went with the entity, and what could not be read stayed
     (fiveam:is (equal (list (second *test-graph-lines*) (third *test-graph-lines*) (fourth *test-graph-lines*))
                       (read-test-lines path))))))

(fiveam:test test-knowledge-graph-queries
  (call-with-test-graph
   (lambda (bot path)
     (flet ((found (tool-name json)
              "Returns the names of the entities and the ends of the relations that TOOL-NAME finds for JSON."
              (let ((result (decode-json-verbatim (call-graph-tool bot tool-name json))))
                (flet ((values-of (key field)
                         (map 'list (lambda (fields) (cdr (assoc field fields :test #'string=)))
                              (cdr (assoc key result :test #'string=)))))
                  (list (values-of "entities" "name") (values-of "relations" "to"))))))
       (fiveam:is (equal '(("Joe") ("SBCL" "Nobody")) (found "search_nodes" "{\"query\":\"EMACS\"}")))
       (fiveam:is (equal '(("SBCL") ("SBCL")) (found "search_nodes" "{\"query\":\"Tool\"}")))
       (fiveam:is (equal '(("Joe" "SBCL") ("SBCL" "Nobody")) (found "search_nodes" "{\"query\":\"s\"}")))
       (fiveam:is (equal '(("Joe") ("SBCL" "Nobody")) (found "search_nodes" "{\"query\":\"s\",\"limit\":1}")))
       ;; the query is text and not a regular expression
       (fiveam:is (equal '(() ()) (found "search_nodes" "{\"query\":\"J.e\"}")))
       (fiveam:is (equal '(("SBCL") ("SBCL")) (found "open_nodes" "{\"names\":[\"SBCL\",\"sbcl\",\"Typo\"]}"))))
     (fiveam:is (string= "{\"entities\":[{\"name\":\"Joe\",\"entityType\":\"person\",\"observations\":[],\"observationCount\":2}],\"relations\":[{\"from\":\"Joe\",\"to\":\"SBCL\",\"relationType\":\"uses\"},{\"from\":\"Joe\",\"to\":\"Nobody\",\"relationType\":\"knows\"}]}"
                         (call-graph-tool bot "open_nodes" "{\"names\":[\"Joe\"],\"observationLimit\":0}")))
     (fiveam:is (equal *test-graph-lines* (read-test-lines path))))))

(fiveam:test test-knowledge-graph-failures-change-nothing
  (call-with-test-graph
   (lambda (bot path)
     (mapc (lambda (reason tool-name json)
             (fiveam:is (search reason (graph-tool-error bot tool-name json))))
           '("Entity with name Ann not found" "Entity with name Nobody not found"
             "entities must be a non-empty array of objects" "entities must be a non-empty array of objects"
             "observations is required" "observations must contain only strings" "entityType must be a non-empty string"
             "query must be a non-empty string" "limit must be at least 1")
           '("add_observations" "create_relations" "create_entities" "create_entities" "create_entities"
             "create_entities" "create_entities" "search_nodes" "search_nodes")
           '("{\"observations\":[{\"entityName\":\"Joe\",\"contents\":[\"new\"]},{\"entityName\":\"Ann\",\"contents\":[\"new\"]}]}"
             "{\"relations\":[{\"from\":\"SBCL\",\"to\":\"Joe\",\"relationType\":\"x\"},{\"from\":\"Joe\",\"to\":\"Nobody\",\"relationType\":\"x\"}]}"
             "{}"
             "{\"entities\":{\"name\":\"A\",\"entityType\":\"b\",\"observations\":[]}}"
             "{\"entities\":[{\"name\":\"A\",\"entityType\":\"b\"}]}"
             "{\"entities\":[{\"name\":\"A\",\"entityType\":\"b\",\"observations\":[1]}]}"
             "{\"entities\":[{\"name\":\"A\",\"observations\":[]}]}"
             "{\"query\":\"\"}"
             "{\"query\":\"a\",\"limit\":0}"))
     (fiveam:is (equal *test-graph-lines* (read-test-lines path))))))

(fiveam:test test-knowledge-graph-keeps-every-character
  (call-with-test-graph
   (lambda (bot path)
     (let ((text (coerce (list #\" #\\ #\/ #\Newline #\Tab (code-char 1) (code-char 233) (code-char #x2014) (code-char #x1F600))
                         'string)))
       ;; the emoji as a model may send it, in two escapes
       (call-graph-tool bot "create_entities"
                        "{\"entities\":[{\"name\":\"N\",\"entityType\":\"t\",\"observations\":[\"\\\"\\\\/\\n\\t\\u0001\\u00e9\\u2014\\ud83d\\ude00\"]}]}")
       (fiveam:is (string= (format nil "{\"type\":\"entity\",\"name\":\"N\",\"entityType\":\"t\",\"observations\":[\"\\\"\\\\/\\n\\t\\u0001~A\"]}"
                                   (subseq text 6))
                           (first (last (read-test-lines path)))))
       (fiveam:is (equal (list text)
                         (graph-entity/observations (find-graph-entity (load-graph path) "N"))))
       ;; and as itself
       (fiveam:is (search "deleted successfully"
                          (call-graph-tool bot "delete_observations"
                                           (format nil "{\"deletions\":[{\"entityName\":\"N\",\"observations\":[~A]}]}" (json-text text)))))))))

(fiveam:test test-knowledge-graph-threads-take-turns
  (call-with-test-graph
   (lambda (bot path)
     (mapc #'sb-thread:join-thread
           (mapcar (lambda (thread)
                     (sb-thread:make-thread
                      (lambda ()
                        (dotimes (index 10)
                          (call-graph-tool bot "add_observations"
                                           (format nil "{\"observations\":[{\"entityName\":\"Joe\",\"contents\":[\"~D-~D\"]}]}" thread index))))))
                   '(1 2 3 4)))
     (fiveam:is (= 42 (length (graph-entity/observations (find-graph-entity (load-graph path) "Joe"))))))))

(fiveam:test test-knowledge-graph-respects-the-lock-file
  (call-with-test-graph
   (lambda (bot path)
     (let ((lock (sibling-pathname path "lock"))
           (json "{\"entityNames\":[\"Joe\"]}"))
       (fiveam:is (string= "memory.json.lock" (file-namestring lock)))
       (write-test-lines lock '("another process"))
       ;; one that is too young to have been left behind is waited for
       (let ((*stale-graph-lock-seconds* 1000)
             (thread (sb-thread:make-thread (lambda () (call-graph-tool bot "delete_entities" json)))))
         (sleep 0.3)
         (fiveam:is (sb-thread:thread-alive-p thread))
         (fiveam:is (equal *test-graph-lines* (read-test-lines path)))
         (delete-file lock)
         (fiveam:is (string= "Entities deleted successfully" (sb-thread:join-thread thread))))
       (write-test-lines lock '("a process that crashed"))
       (let ((*stale-graph-lock-seconds* 0))
         (fiveam:is (search "Not found: Joe" (call-graph-tool bot "delete_entities" json))))
       (fiveam:is (null (probe-file lock)))))))

(fiveam:test test-knowledge-graph-belongs-to-the-persona
  (call-with-test-graph
   (lambda (bot path)
     (let* ((directory (uiop:pathname-directory-pathname path))
            (*default-knowledge-graph-path* (merge-pathnames "new/shared.json" directory))
            (other-bot (make-instance 'chatbot :runtime-context (chatbot-runtime-context bot)))
            (conversation (make-instance 'conversation :chatbot other-bot)))
       ;; a clone, such as an agentic loop's, shares the graph; a chatbot without one uses the common one
       (fiveam:is (equal path (knowledge-graph-path (clone-chatbot bot))))
       (fiveam:is (equal *default-knowledge-graph-path* (knowledge-graph-path other-bot)))
       (fiveam:is (string= "{\"entities\":[],\"relations\":[]}" (call-graph-tool other-bot "open_nodes" "{\"names\":[\"Joe\"]}")))
       (call-graph-tool other-bot "create_entities" "{\"entities\":[{\"name\":\"Common\",\"entityType\":\"t\",\"observations\":[]}]}")
       (fiveam:is (= 1 (length (read-test-lines *default-knowledge-graph-path*))))
       (fiveam:is (equal *test-graph-lines* (read-test-lines path)))
       ;; a directory without a memory.json changes nothing
       (attach-persona-knowledge-graph conversation (merge-pathnames "new/" directory))
       (fiveam:is (null (chatbot-knowledge-graph-path other-bot)))
       ;; the older format is one object
       (write-test-lines path '("{\"entities\": [{\"name\": \"Joe\", \"entityType\": \"person\", \"observations\": [\"likes Lisp\"]}],"
                                " \"relations\": [{\"from\": \"Joe\", \"to\": \"Lisp\", \"relationType\": \"likes\"}]}"))
       (attach-persona-knowledge-graph conversation directory)
       (fiveam:is (equal (truename path) (chatbot-knowledge-graph-path other-bot)))
       (fiveam:is (equal '("{\"type\":\"entity\",\"name\":\"Joe\",\"entityType\":\"person\",\"observations\":[\"likes Lisp\"]}"
                           "{\"type\":\"relation\",\"from\":\"Joe\",\"to\":\"Lisp\",\"relationType\":\"likes\"}")
                         (read-test-lines path)))))))

(fiveam:test test-knowledge-graph-tools-are-declared-once
  "A memory server that is still configured has tools of the same names."
  (let* ((bot (make-instance 'chatbot))
         (*get-all-mcp-tools-function*
           (lambda (bot)
             (declare (ignore bot))
             '((:server (:name . "open_nodes")) (:server (:name . "other_tool")))))
         (tools (get-all-chatbot-tools bot)))
    (flet ((sources (name)
             (mapcar #'car (remove name tools :test-not #'equal :key (lambda (pair) (mcp-val :name (cdr pair)))))))
      (fiveam:is (equal '(:built-in) (sources "open_nodes")))
      (fiveam:is (equal '(:server) (sources "other_tool")))
      (fiveam:is (null (sources "read_graph"))))
    (fiveam:is (every (lambda (tool) (<= (length (mcp-val :description tool)) 1024)) (builtin-knowledge-graph-tools)))
    (fiveam:is (search "\"entityType\":{\"type\":\"string\""
                       (cl-json:encode-json-to-string (generate-content-request-tools bot))))))

(fiveam:test test-knowledge-graph-observations-reach-the-vector-store
  "The observations that are copied to the vector store are found in the arguments of the built-in tools too."
  (flet ((extracted (tool-name json)
           (extract-observations-from-tool
            tool-name (normalize-builtin-tool-arguments (parse-json-or-error json)))))
    (fiveam:is (equal '((:entity-name "A" :entity-type "t" :text "x") (:entity-name "A" :entity-type "t" :text "y"))
                      (extracted "create_entities" "{\"entities\":[{\"name\":\"A\",\"entityType\":\"t\",\"observations\":[\"x\",\"y\"]}]}")))
    (fiveam:is (equal '((:entity-name "A" :text "x"))
                      (extracted "add_observations" "{\"observations\":[{\"entityName\":\"A\",\"contents\":[\"x\"]}]}")))))
