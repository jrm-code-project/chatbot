;;; -*- Lisp -*-
;;; knowledge-graph-tools.lisp - the tools with which a model reads and changes its knowledge graph

(in-package "CHATBOT")

(defparameter *default-knowledge-graph-path* nil
  "The memory file of the chatbots that have none of their own, or NIL for the usual one.")

(defun default-knowledge-graph-path ()
  "Returns the pathname of the memory file that is shared by the chatbots that have none of their own."
  (or *default-knowledge-graph-path*
      (merge-pathnames (make-pathname :directory '(:relative ".chatbot" "data") :name "memory" :type "json")
                       (funcall *user-homedir-pathname-function*))))

(defun knowledge-graph-path (bot)
  "Returns the pathname of the memory file that BOT's tools work on."
  (or (chatbot-knowledge-graph-path bot)
      (default-knowledge-graph-path)))

;;; Arguments

(defun graph-string-argument (arguments argument-name tool-name)
  "Returns the string ARGUMENT-NAME in ARGUMENTS."
  (normalize-builtin-tool-string-argument (cdr (schema-property-entry arguments argument-name))
                                          argument-name tool-name))

(defun graph-strings-argument (arguments argument-name tool-name)
  "Returns the array of strings ARGUMENT-NAME in ARGUMENTS as a list without duplicates."
  (let ((entry (schema-property-entry arguments argument-name)))
    (remove-duplicates (normalize-builtin-tool-string-sequence-argument
                        (not (null entry)) (json-lisp-value (cdr entry)) argument-name tool-name)
                       :test #'string=
                       :from-end t)))

(defun graph-objects-argument (arguments argument-name tool-name)
  "Returns the array of objects ARGUMENT-NAME in ARGUMENTS as a list of alists."
  (let* ((value (json-lisp-value (cdr (schema-property-entry arguments argument-name))))
         (objects (if (vectorp value) (coerce value 'list) value)))
    (unless (and (consp objects)
                 (every (lambda (object) (and (consp object) (consp (first object)))) objects))
      (error 'mcp-tool-execution-error
             :tool-name tool-name
             :reason (format nil "~A must be a non-empty array of objects." argument-name)))
    objects))

(defun graph-entities-argument (arguments argument-name tool-name)
  "Returns the GRAPH-ENTITYs that the array ARGUMENT-NAME in ARGUMENTS describes."
  (mapcar (lambda (object)
            (make-graph-entity :name (graph-string-argument object "name" tool-name)
                               :type (graph-string-argument object "entityType" tool-name)
                               :observations (graph-strings-argument object "observations" tool-name)))
          (graph-objects-argument arguments argument-name tool-name)))

(defun graph-relations-argument (arguments argument-name tool-name)
  "Returns the GRAPH-RELATIONs that the array ARGUMENT-NAME in ARGUMENTS describes."
  (mapcar (lambda (object)
            (make-graph-relation :from (graph-string-argument object "from" tool-name)
                                 :to (graph-string-argument object "to" tool-name)
                                 :type (graph-string-argument object "relationType" tool-name)))
          (graph-objects-argument arguments argument-name tool-name)))

(defun graph-observations-argument (arguments argument-name strings-name tool-name)
  "Returns the (entity-name . observations) that the array ARGUMENT-NAME in ARGUMENTS describes. Each of its
objects has the observations in the field STRINGS-NAME."
  (mapcar (lambda (object)
            (cons (graph-string-argument object "entityName" tool-name)
                  (graph-strings-argument object strings-name tool-name)))
          (graph-objects-argument arguments argument-name tool-name)))

;;; The tools. Each takes the pathname of the memory file, and returns the text for the model.

(defun field-vector (function items)
  "Returns the JSON array of what FUNCTION returns for each of ITEMS."
  (map 'vector function items))

(defun execute-create-entities-tool (path arguments tool-name)
  "Adds the entities in ARGUMENTS to the graph in PATH. Returns those that were new, and the names of the rest."
  (let ((entities (graph-entities-argument arguments "entities" tool-name)))
    (multiple-value-bind (added skipped)
        (update-graph! path (lambda (graph) (graph-with-entities graph entities)))
      (json-text `(("entities" . ,(field-vector #'entity-fields added))
                   ,@(when skipped
                       `(("skipped" . ,(coerce skipped 'vector)))))))))

(defun execute-create-relations-tool (path arguments tool-name)
  "Adds the relations in ARGUMENTS to the graph in PATH. Returns those that were new, and the rest."
  (let ((relations (graph-relations-argument arguments "relations" tool-name)))
    (multiple-value-bind (added skipped)
        (update-graph! path (lambda (graph) (graph-with-relations graph relations)))
      (json-text `(("relations" . ,(field-vector #'relation-fields added))
                   ,@(when skipped
                       `(("skipped" . ,(field-vector #'relation-fields skipped)))))))))

(defun execute-add-observations-tool (path arguments tool-name)
  "Adds the observations in ARGUMENTS to entities in the graph in PATH. Returns those that were new."
  (let* ((additions (graph-observations-argument arguments "observations" "contents" tool-name))
         (added (update-graph! path (lambda (graph) (graph-with-observations graph additions)))))
    (json-text `(("results" . ,(field-vector (lambda (addition)
                                               (destructuring-bind (name . observations) addition
                                                 `(("entityName" . ,name)
                                                   ("addedObservations" . ,(coerce observations 'vector)))))
                                             added))))))

(defun execute-delete-entities-tool (path arguments tool-name)
  "Deletes the entities in ARGUMENTS, and the relations that touch them, from the graph in PATH."
  (let* ((names (graph-strings-argument arguments "entityNames" tool-name))
         (deleted (update-graph! path (lambda (graph) (graph-without-entities graph names))))
         (missing (remove-if (lambda (name) (member name deleted :test #'string=)) names)))
    (if missing
        (format nil "Deleted ~D of ~D entities. Not found: ~{~A~^, ~}" (length deleted) (length names) missing)
        "Entities deleted successfully")))

(defun execute-delete-observations-tool (path arguments tool-name)
  "Deletes the observations in ARGUMENTS from entities in the graph in PATH."
  (let* ((deletions (graph-observations-argument arguments "deletions" "observations" tool-name))
         (requested (length (remove-duplicates
                             (mapcan (lambda (deletion)
                                       (destructuring-bind (name . observations) deletion
                                         (mapcar (lambda (observation) (cons name observation)) observations)))
                                     deletions)
                             :test #'equal))))
    (multiple-value-bind (count missing)
        (update-graph! path (lambda (graph) (graph-without-observations graph deletions)))
      (if (= count requested)
          "Observations deleted successfully"
          (format nil "Deleted ~D of ~D observations.~@[ Entities not found: ~{~A~^, ~}~]" count requested missing)))))

(defun execute-delete-relations-tool (path arguments tool-name)
  "Deletes the relations in ARGUMENTS from the graph in PATH."
  (let* ((relations (remove-duplicates (graph-relations-argument arguments "relations" tool-name)
                                       :test #'same-relation?))
         (count (update-graph! path (lambda (graph) (graph-without-relations graph relations))))
         (requested (length relations)))
    (if (= count requested)
        "Relations deleted successfully"
        (format nil "Deleted ~D of ~D relations. The rest matched nothing." count requested))))

(defun graph-nodes-text (entities relations arguments tool-name)
  "Returns the JSON text of ENTITIES, with as many observations as ARGUMENTS allow, and RELATIONS."
  (let ((limit (builtin-tool-count-argument arguments "observationLimit" tool-name :minimum 0)))
    (json-text `(("entities" . ,(field-vector (lambda (entity) (entity-fields entity limit)) entities))
                 ("relations" . ,(field-vector #'relation-fields relations))))))

(defun execute-search-nodes-tool (path arguments tool-name)
  "Returns the entities in the graph in PATH that have the query in ARGUMENTS in them."
  (multiple-value-bind (entities relations)
      (search-graph-nodes (load-graph path)
                          (graph-string-argument arguments "query" tool-name)
                          (builtin-tool-count-argument arguments "limit" tool-name))
    (graph-nodes-text entities relations arguments tool-name)))

(defun execute-open-nodes-tool (path arguments tool-name)
  "Returns the entities in the graph in PATH that ARGUMENTS name."
  (multiple-value-bind (entities relations)
      (open-graph-nodes (load-graph path)
                        (graph-strings-argument arguments "names" tool-name))
    (graph-nodes-text entities relations arguments tool-name)))
