;;; -*- Lisp -*-
;;; knowledge-graph.lisp - the entities, observations and relations that a chatbot keeps in a memory.json

(in-package "CHATBOT")

;;; The file is in the format of the MCP server @modelcontextprotocol/server-memory, which used to keep it:
;;; one JSON object to a line, each an entity or a relation. People edit these files too, so a line that
;;; no tool has changed is written back exactly as it was, whether or not it makes sense here.

(define-condition knowledge-graph-error (error)
  ((reason :initarg :reason :reader knowledge-graph-error-reason))
  (:report (lambda (condition stream)
             (write-string (knowledge-graph-error-reason condition) stream)))
  (:documentation "Signaled when a knowledge graph cannot be changed as asked. The file is then as it was."))

(defun signal-knowledge-graph-error (control &rest arguments)
  "Signals a KNOWLEDGE-GRAPH-ERROR for the reason that the format CONTROL and ARGUMENTS give."
  (error 'knowledge-graph-error :reason (apply #'format nil control arguments)))

;;; Records. A graph is a list of them, in the order of the file.

(defstruct (graph-record (:conc-name graph-record/))
  "One line of a memory file. TEXT is the line as the file has it, or NIL if the record is new or changed.
A record that is neither a GRAPH-ENTITY nor a GRAPH-RELATION is a line that could not be understood: the
tools do not see it, but it stays in the file. EXTRA is an alist of the fields that are not known here."
  (text nil :type (or null string) :read-only t)
  (extra nil :type list :read-only t))

(defstruct (graph-entity (:include graph-record) (:conc-name graph-entity/))
  "Something that the chatbot remembers: its NAME, its TYPE, and the OBSERVATIONS about it, which are strings."
  (name nil :type string :read-only t)
  (type nil :type string :read-only t)
  (observations nil :type list :read-only t))

(defstruct (graph-relation (:include graph-record) (:conc-name graph-relation/))
  "A relation of some TYPE, such as \"works for\", between the entities named FROM and TO."
  (from nil :type string :read-only t)
  (to nil :type string :read-only t)
  (type nil :type string :read-only t))

(defun graph-entities (graph)
  "Returns the entities in GRAPH."
  (remove-if-not #'graph-entity-p graph))

(defun graph-relations (graph)
  "Returns the relations in GRAPH."
  (remove-if-not #'graph-relation-p graph))

(defun unreadable-graph-records (graph)
  "Returns the records in GRAPH that are neither entities nor relations."
  (remove-if (lambda (record) (or (graph-entity-p record) (graph-relation-p record))) graph))

(defun find-graph-entity (graph name)
  "Returns the entity called NAME in GRAPH, the first if a hand-edited file has several, or NIL."
  (find name (graph-entities graph) :key #'graph-entity/name :test #'string=))

(defun same-relation? (left right)
  "Returns true if the relations LEFT and RIGHT say the same thing."
  (and (string= (graph-relation/from left) (graph-relation/from right))
       (string= (graph-relation/to left) (graph-relation/to right))
       (string= (graph-relation/type left) (graph-relation/type right))))

(defun relation-touches? (relation names)
  "Returns true if RELATION begins or ends at one of NAMES."
  (or (member (graph-relation/from relation) names :test #'string=)
      (member (graph-relation/to relation) names :test #'string=)))

;;; JSON

(defun entity-fields (entity &optional observation-limit)
  "Returns the JSON fields of ENTITY. With an OBSERVATION-LIMIT, they have at most that many of its
observations, and observationCount says how many there are."
  (let ((observations (graph-entity/observations entity)))
    `(("name" . ,(graph-entity/name entity))
      ("entityType" . ,(graph-entity/type entity))
      ("observations" . ,(coerce (if observation-limit
                                     (subseq observations 0 (min observation-limit (length observations)))
                                     observations)
                                 'vector))
      ,@(when observation-limit
          `(("observationCount" . ,(length observations)))))))

(defun relation-fields (relation)
  "Returns the JSON fields of RELATION."
  `(("from" . ,(graph-relation/from relation))
    ("to" . ,(graph-relation/to relation))
    ("relationType" . ,(graph-relation/type relation))))

(defgeneric graph-record-line (record)
  (:documentation "Returns the line that stands for RECORD in a memory file.")
  (:method ((record graph-record))
    (graph-record/text record))
  (:method ((record graph-entity))
    (or (graph-record/text record)
        (json-text `(("type" . "entity") ,@(entity-fields record) ,@(graph-record/extra record)))))
  (:method ((record graph-relation))
    (or (graph-record/text record)
        (json-text `(("type" . "relation") ,@(relation-fields record) ,@(graph-record/extra record))))))

(defun parse-graph-record (line)
  "Returns the record that LINE of a memory file holds."
  (let* ((value (ignore-errors (decode-json-verbatim line)))
         (fields (if (listp value) value '())))
    (labels ((field (name)
               (cdr (assoc name fields :test #'string=)))
             (strings? (names)
               (every (lambda (name) (stringp (field name))) names))
             (extra (names)
               (remove-if (lambda (entry) (member (car entry) (cons "type" names) :test #'string=)) fields)))
      (let ((observations (field "observations")))
        (cond ((and (equal (field "type") "entity")
                    (strings? '("name" "entityType"))
                    (vectorp observations)
                    (not (stringp observations))
                    (every #'stringp observations))
               (make-graph-entity :text line
                                  :name (field "name")
                                  :type (field "entityType")
                                  :observations (coerce observations 'list)
                                  :extra (extra '("name" "entityType" "observations"))))
              ((and (equal (field "type") "relation")
                    (strings? '("from" "to" "relationType")))
               (make-graph-relation :text line
                                    :from (field "from")
                                    :to (field "to")
                                    :type (field "relationType")
                                    :extra (extra '("from" "to" "relationType"))))
              (t
               (make-graph-record :text line)))))))

;;; Changes. Each of these returns a new graph first, and leaves the records that it does not change alone.

(defun graph-with-entities (graph entities)
  "Returns GRAPH with ENTITIES added, those that were added, and the names of those that were not, because
GRAPH or an earlier one of ENTITIES already had that name."
  (let* ((added (remove-if (lambda (entity) (find-graph-entity graph (graph-entity/name entity)))
                           (remove-duplicates entities :key #'graph-entity/name :test #'string= :from-end t)))
         (skipped (remove-if (lambda (entity) (member entity added)) entities)))
    (values (append graph added) added (mapcar #'graph-entity/name skipped))))

(defun require-graph-entity (graph name)
  "Returns the entity called NAME in GRAPH, or signals that there is none."
  (or (find-graph-entity graph name)
      (signal-knowledge-graph-error "Entity with name ~A not found" name)))

(defun graph-with-relations (graph relations)
  "Returns GRAPH with RELATIONS added, those that were added, and those that were not, because they were
there already. Signals an error if one begins or ends at an entity that is not in GRAPH."
  (mapc (lambda (relation)
          (require-graph-entity graph (graph-relation/from relation))
          (require-graph-entity graph (graph-relation/to relation)))
        relations)
  (let* ((known (graph-relations graph))
         (added (remove-if (lambda (relation) (member relation known :test #'same-relation?))
                           (remove-duplicates relations :test #'same-relation? :from-end t))))
    (values (append graph added)
            added
            (remove-if (lambda (relation) (member relation added)) relations))))

(defun graph-with-entity-observations (graph entity observations)
  "Returns GRAPH with a copy of its ENTITY that has OBSERVATIONS in place of its own."
  (substitute (make-graph-entity :name (graph-entity/name entity)
                                 :type (graph-entity/type entity)
                                 :observations observations
                                 :extra (graph-record/extra entity))
              entity
              graph))

(defun graph-with-observations (graph additions)
  "Returns GRAPH with ADDITIONS, a list of (entity-name . observations), and the additions without the
observations that were there already. Signals an error if an entity is not in GRAPH."
  (let next ((additions additions)
             (graph graph)
             (added '()))
    (if (endp additions)
        (values graph (reverse added))
        (destructuring-bind ((name . observations) . more) additions
          (let* ((entity (require-graph-entity graph name))
                 (known (graph-entity/observations entity))
                 (new (remove-if (lambda (observation) (member observation known :test #'string=))
                                 observations)))
            (next more
                  (if new
                      (graph-with-entity-observations graph entity (append known new))
                      graph)
                  (cons (cons name new) added)))))))

(defun graph-without-entities (graph names)
  "Returns GRAPH without the entities called NAMES and the relations that touch them, and those of NAMES
that it had."
  (flet ((named? (record)
           (and (graph-entity-p record)
                (member (graph-entity/name record) names :test #'string=)))
         (touching? (record)
           (and (graph-relation-p record)
                (relation-touches? record names))))
    (values (remove-if (lambda (record) (or (named? record) (touching? record))) graph)
            (remove-if-not (lambda (name) (find-graph-entity graph name)) names))))

(defun graph-without-observations (graph deletions)
  "Returns GRAPH without DELETIONS, a list of (entity-name . observations), and how many observations that
removed, and the names that are not in GRAPH."
  (let next ((deletions deletions)
             (graph graph)
             (count 0)
             (missing '()))
    (if (endp deletions)
        (values graph count (reverse missing))
        (destructuring-bind ((name . observations) . more) deletions
          (let ((entity (find-graph-entity graph name)))
            (if (null entity)
                (next more graph count (cons name missing))
                (let* ((known (graph-entity/observations entity))
                       (matched (remove-if-not (lambda (observation) (member observation known :test #'string=))
                                               observations)))
                  (next more
                        (if matched
                            (graph-with-entity-observations
                             graph entity
                             (remove-if (lambda (observation) (member observation matched :test #'string=)) known))
                            graph)
                        (+ count (length matched))
                        missing))))))))

(defun graph-without-relations (graph relations)
  "Returns GRAPH without RELATIONS, and how many of them it had."
  (let ((known (graph-relations graph)))
    (values (remove-if (lambda (record)
                         (and (graph-relation-p record)
                              (member record relations :test #'same-relation?)))
                       graph)
            (count-if (lambda (relation) (member relation known :test #'same-relation?)) relations))))

;;; Queries. Each returns the entities that it found, and every relation that touches one of them.

(defun entities-and-relations (graph entities)
  "Returns ENTITIES, which are in GRAPH, and the relations in GRAPH that touch them."
  (let ((names (mapcar #'graph-entity/name entities)))
    (values entities
            (remove-if-not (lambda (relation) (relation-touches? relation names))
                           (graph-relations graph)))))

(defun open-graph-nodes (graph names)
  "Returns the entities in GRAPH called NAMES, and the relations that touch them."
  (entities-and-relations graph
                          (remove-if-not (lambda (entity)
                                           (member (graph-entity/name entity) names :test #'string=))
                                         (graph-entities graph))))

(defun search-graph-nodes (graph query &optional limit)
  "Returns the entities in GRAPH that have QUERY in their name, type or observations, in any case, and the
relations that touch them. LIMIT is how many entities to return at most."
  (let* ((scanner (cl-ppcre:create-scanner (cl-ppcre:quote-meta-chars query) :case-insensitive-mode t))
         (found (remove-if-not (lambda (entity)
                                 (some (lambda (text) (cl-ppcre:scan scanner text))
                                       (list* (graph-entity/name entity)
                                              (graph-entity/type entity)
                                              (graph-entity/observations entity))))
                               (graph-entities graph))))
    (entities-and-relations graph (subseq found 0 (min (or limit (length found)) (length found))))))

;;; Files

(defun sibling-pathname (path type)
  "Returns the pathname of a file beside PATH, with its name followed by TYPE, such as memory.json.lock."
  (make-pathname :name (file-namestring path) :type type :defaults path))

(defun read-graph (path)
  "Returns the graph in the file PATH, which is empty if there is no such file."
  (when (probe-file path)
    (with-open-file (stream path :external-format :utf-8)
      (let next ((records '()))
        (let ((line (read-line stream nil)))
          (cond ((null line)
                 (reverse records))
                ((string= "" (string-trim '(#\Space #\Tab #\Return) line))
                 (next records))
                (t
                 (next (cons (parse-graph-record line) records)))))))))

(defun rename-over! (source target)
  "Renames the file SOURCE to TARGET, which it replaces in one step, so that there is always a whole file
there. Windows refuses while anyone is reading TARGET, so that is tried again for a second."
  (let next ((attempts 20))
    (unless (handler-case (rename-file source target)
              (file-error (condition)
                (when (zerop attempts)
                  (error condition))))
      (sleep 0.05)
      (next (1- attempts)))))

(defun write-graph! (path graph)
  "Makes GRAPH the contents of the file PATH."
  (let ((temporary (sibling-pathname (ensure-directories-exist path) "tmp")))
    (unwind-protect
         (progn
           (with-open-file (stream temporary :direction :output :if-exists :supersede :external-format :utf-8)
             (mapc (lambda (record) (write-line (graph-record-line record) stream)) graph))
           (rename-over! temporary path))
      (uiop:delete-file-if-exists temporary))))

(defun graph-object-records (object)
  "Returns the graph that OBJECT, a decoded JSON object with the arrays entities and relations, holds."
  (flet ((records (field type)
           (map 'list
                (lambda (fields)
                  (parse-graph-record
                   (json-text `(("type" . ,type) ,@(remove "type" fields :key #'car :test #'string=)))))
                (cdr (assoc field object :test #'string=)))))
    (append (records "entities" "entity") (records "relations" "relation"))))

(defun convert-graph-file! (path)
  "If the file PATH is one JSON object with entities and relations, which is an older format, rewrites it with
one record to a line. Returns true if it did."
  (let ((object (ignore-errors (decode-json-verbatim (uiop:read-file-string path :external-format :utf-8)))))
    (when (and (consp object)
               (or (assoc "entities" object :test #'string=) (assoc "relations" object :test #'string=)))
      (write-graph! path (graph-object-records object))
      t)))

(defvar *knowledge-graph-mutex* (sb-thread:make-mutex :name "knowledge graph")
  "Held by the thread that is reading or changing a memory file.")

(defparameter *stale-graph-lock-seconds* 30
  "The age at which a lock file must have been left behind by a process that crashed.")

(defun take-graph-lock! (lock)
  "Creates the file LOCK as soon as no other process has it. The MCP server used the same file for this."
  (let ((deadline (+ (get-universal-time) (* 2 *stale-graph-lock-seconds*))))
    (let next ()
      (let ((stream (open lock :direction :output :if-exists nil :if-does-not-exist :create)))
        (if stream
            (close stream)
            (let ((date (ignore-errors (file-write-date lock)))
                  (now (get-universal-time)))
              (cond ((and date (>= (- now date) *stale-graph-lock-seconds*))
                     (uiop:delete-file-if-exists lock))
                    ((> now deadline)
                     (signal-knowledge-graph-error "Another process is using the memory file: ~A is in the way."
                                                   (namestring lock)))
                    (t
                     (sleep 0.05)))
              (next)))))))

(defun load-graph (path)
  "Returns the graph in the file PATH, when no thread is changing it."
  (sb-thread:with-mutex (*knowledge-graph-mutex*)
    (read-graph path)))

(defun update-graph! (path change)
  "Replaces the graph in the file PATH with the first value that the function CHANGE returns for it, and
returns the other values. Nothing is written if CHANGE signals an error or returns the same records."
  (sb-thread:with-mutex (*knowledge-graph-mutex*)
    (let ((lock (sibling-pathname (ensure-directories-exist path) "lock")))
      (take-graph-lock! lock)
      (unwind-protect
           (let ((graph (read-graph path)))
             (destructuring-bind (changed &rest results) (multiple-value-list (funcall change graph))
               (unless (equal graph changed)
                 (write-graph! path changed))
               (values-list results)))
        (uiop:delete-file-if-exists lock)))))
