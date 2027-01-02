;;; -*- Lisp -*-
;;; thinking-tools.lisp - a tool with which the model thinks a problem through one step at a time

(in-package "CHATBOT")

(defparameter *maximum-retained-thoughts* 1000
  "How many thoughts a chatbot keeps. After that, each new one pushes out the oldest.")

(defstruct (thought (:conc-name thought/))
  "One step of the model's reasoning, as it gave it to sequentialThinking.
NUMBER counts from 1, and TOTAL is how many the model expects to need. REVISES is the number of an earlier
thought that this one reconsiders, and BRANCH-FROM that of one from which this one sets out on the branch
named BRANCH-ID."
  (text nil :type string :read-only t)
  (number nil :type (integer 1) :read-only t)
  (total nil :type (integer 1) :read-only t)
  (next-needed? nil :type boolean :read-only t)
  (revision? nil :type boolean :read-only t)
  (revises nil :type (or null (integer 1)) :read-only t)
  (branch-from nil :type (or null (integer 1)) :read-only t)
  (branch-id nil :type (or null string) :read-only t))

(defun thought-branches (thoughts)
  "Returns the names of the branches in THOUGHTS, which are the latest first, in the order that they began."
  (remove-duplicates (remove nil (mapcar #'thought/branch-id
                                         (remove nil (reverse thoughts) :key #'thought/branch-from)))
                     :test #'string=
                     :from-end t))

(defun retain-thought (thoughts thought)
  "Returns THOUGHTS, which are the latest first, with THOUGHT added and without those too old to keep."
  (let ((all (cons thought thoughts)))
    (subseq all 0 (min (length all) *maximum-retained-thoughts*))))

(defun thought-heading (thought)
  "Returns the heading of THOUGHT in the log, such as THOUGHT 3/5 (revises thought 2)."
  (let ((revises (thought/revises thought))
        (branch-from (thought/branch-from thought)))
    (format nil "THOUGHT ~D/~D~A"
            (thought/number thought)
            (thought/total thought)
            (cond (revises
                   (format nil " (revises thought ~D)" revises))
                  ((thought/revision? thought)
                   " (revision)")
                  (branch-from
                   (format nil " (branches from thought ~D~@[ as ~A~])" branch-from (thought/branch-id thought)))
                  (t "")))))

(defun thinking-boolean-argument (arguments argument-name tool-name &key required?)
  "Returns the boolean ARGUMENT-NAME in ARGUMENTS, or NIL if it is absent and not REQUIRED?."
  (let ((entry (schema-property-entry arguments argument-name)))
    (when (or entry required?)
      (normalize-builtin-tool-boolean-argument (not (null entry)) (cdr entry) argument-name tool-name))))

(defun arguments-thought (arguments tool-name)
  "Returns the THOUGHT that ARGUMENTS describe, or signals that TOOL-NAME failed.
A thought numbered beyond the expected total raises the total."
  (let ((number (builtin-tool-count-argument arguments "thoughtNumber" tool-name :required? t))
        (branch-id (cdr (schema-property-entry arguments "branchId"))))
    (make-thought
     :text (normalize-builtin-tool-string-argument (cdr (schema-property-entry arguments "thought"))
                                                   "thought" tool-name)
     :number number
     :total (max number (builtin-tool-count-argument arguments "totalThoughts" tool-name :required? t))
     :next-needed? (thinking-boolean-argument arguments "nextThoughtNeeded" tool-name :required? t)
     :revision? (thinking-boolean-argument arguments "isRevision" tool-name)
     :revises (builtin-tool-count-argument arguments "revisesThought" tool-name)
     :branch-from (builtin-tool-count-argument arguments "branchFromThought" tool-name)
     :branch-id (when branch-id
                  (normalize-builtin-tool-string-argument branch-id "branchId" tool-name)))))

(defun execute-sequential-thinking-tool (bot arguments tool-name)
  "Logs the thought in ARGUMENTS, adds it to those of BOT, and returns as JSON text how far along BOT is."
  (let* ((thought (arguments-thought arguments tool-name))
         (thoughts (retain-thought (chatbot-thoughts bot) thought)))
    (log-prefixed-message (thought-heading thought) (thought/text thought))
    (setf (chatbot-thoughts bot) thoughts)
    (cl-json:encode-json-to-string
     `(("thoughtNumber" . ,(thought/number thought))
       ("totalThoughts" . ,(thought/total thought))
       ("nextThoughtNeeded" . ,(if (thought/next-needed? thought) +json-true+ +json-false+))
       ("branches" . ,(coerce (thought-branches thoughts) 'vector))
       ("thoughtHistoryLength" . ,(length thoughts))))))
