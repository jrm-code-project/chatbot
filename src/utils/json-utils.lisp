;;; -*- Lisp -*-
;;; json-utils.lisp - JSON encoding, schema, and plist helpers

(in-package "CHATBOT")

(defmethod cl-json:encode-json ((object (eql t)) &optional (stream *standard-output*))
  (write-string "true" stream)
  nil)

(defmethod cl-json:encode-json ((object (eql :false)) &optional (stream *standard-output*))
  (write-string "false" stream)
  nil)

(defvar *cl-json-write-json-chars* #'cl-json::write-json-chars
  "CL-JSON's own WRITE-JSON-CHARS, as it was before this file replaced it.")

(defun split-surrogates (string)
  "Returns STRING with each character beyond U+FFFF, such as an emoji, as the pair of surrogates that stands for
it in the escapes of JSON. This undoes JOIN-SURROGATES."
  (if (find-if (lambda (char) (> (char-code char) #xFFFF)) string)
      (with-output-to-string (stream)
        (map nil
             (lambda (char)
               (let ((offset (- (char-code char) #x10000)))
                 (cond ((minusp offset)
                        (write-char char stream))
                       (t
                        (write-char (code-char (+ #xD800 (ash offset -10))) stream)
                        (write-char (code-char (+ #xDC00 (logand offset #x3FF))) stream)))))
             string))
      string))

;;; CL-JSON writes the emoji U+1F600 as \u1F600, which every reader takes for U+1F60 and the digit 0. All the
;;; strings and keys that it encodes go through this function.
(setf (fdefinition 'cl-json::write-json-chars)
      (lambda (string stream)
        (funcall *cl-json-write-json-chars* (split-surrogates string) stream)))

(define-condition malformed-json-error (error)
  ((context :initarg :context :reader malformed-json-error-context)
   (payload :initarg :payload :reader malformed-json-error-payload)
   (reason :initarg :reason :reader malformed-json-error-reason))
  (:report (lambda (condition stream)
             (format stream "Invalid ~A JSON payload: ~A~%Payload: ~A"
                     (malformed-json-error-context condition)
                     (malformed-json-error-reason condition)
                     (malformed-json-error-payload condition)))))

(defun empty-json-object ()
  "Returns an empty JSON object value compatible with cl-json."
  (make-hash-table :test 'equal))

(defun json-key-name (key)
  "Normalizes a JSON object key to a lowercase string for comparisons."
  (string-downcase
   (typecase key
     (string key)
     (symbol (symbol-name key))
     (t (princ-to-string key)))))

(defun json-key-string (key)
  "Converts a Lisp key to the JSON field name to emit."
  (typecase key
    (string key)
    (symbol
     (let* ((groups (cl-ppcre:split "--" (string-downcase (symbol-name key))))
            (normalized-groups
              (mapcar (lambda (group)
                        (let ((parts (cl-ppcre:split "-" group)))
                          (if (null parts)
                              ""
                              (with-output-to-string (s)
                                (write-string (or (car parts) "") s)
                                (dolist (part (cdr parts))
                                  (when (> (length part) 0)
                                    (write-string (string-capitalize part) s)))))))
                      groups)))
       (format nil "~{~A~^_~}" normalized-groups)))
    (t (princ-to-string key))))

(defun json-object-alist-p (value)
  "Returns true when VALUE is an alist-style JSON object."
  (and (listp value)
       (every (lambda (entry)
                (and (consp entry)
                     (not (consp (car entry)))
                     (or (symbolp (car entry))
                         (stringp (car entry)))))
              value)))

(defun json-lisp-value (value)
  "Returns VALUE, a decoded JSON value, with JSON's true as T, and its false and null as NIL. JSONX has all
three decoded as objects, which count as true, so a flag or an optional field must not be tested without this."
  (cond
    ((eq value +json-true+) t)
    ((or (eq value +json-false+) (eq value +json-null+)) nil)
    (t value)))

(defun json-field (object key)
  "Returns the JSON-LISP-VALUE of the field KEY, a keyword, in OBJECT, a decoded JSON object. A null in place
of OBJECT has no fields."
  (json-lisp-value (cdr (assoc key (json-lisp-value object)))))

(defun json-encodable-value (value &optional empty)
  "Converts VALUE into a shape that cl-json will emit with JSON object semantics. EMPTY replaces every NIL.
Give #() for a VALUE that was decoded from JSON: there NIL was an empty array or object, and as it stands
it would be emitted as the string \"nil\"."
  (cond
    ((null value) empty)
    ((stringp value) value)
    ((vectorp value) (map 'vector (lambda (element) (json-encodable-value element empty)) value))
    ((hash-table-p value)
     (let ((result (make-hash-table :test 'equal)))
       (maphash (lambda (key nested-value)
                  (setf (gethash (json-key-string key) result)
                        (json-encodable-value nested-value empty)))
                value)
       result))
    ((json-object-alist-p value)
     (let ((result (make-hash-table :test 'equal)))
       (dolist (entry value result)
         (setf (gethash (json-key-string (car entry)) result)
               (json-encodable-value (cdr entry) empty)))))
    ((listp value)
     (mapcar (lambda (element) (json-encodable-value element empty)) value))
    (t value)))

(defun json-schema-type-union? (value)
  "Returns true when VALUE, found under \"type\" in a decoded JSON schema, is a list of type names such as
[\"boolean\", \"string\"]. It is false for the schema of a property that happens to be named \"type\"."
  (and (typep value 'sequence)
       (not (stringp value))
       (plusp (length value))
       (every #'stringp value)))

(defun json-schema-union-type (type-names)
  "Returns the one type name that stands for the union TYPE-NAMES: the first that is not \"null\", if any.
Gemini accepts only a single type, and a value of any one of the types satisfies the tool."
  (or (find "null" type-names :test-not #'string=)
      "null"))

(defun sanitize-gemini-schema (schema)
  "Converts tool schemas into Gemini-compatible JSON objects. A \"type\" that is a list of types becomes a
single type."
  (labels ((object-value (key-name value)
             (cond
               ((and (string= key-name "properties")
                     (null value))
                (empty-json-object))
               ((and (string= key-name "type")
                     (json-schema-type-union? value))
                (json-schema-union-type value))
               (t (sanitize-gemini-schema value))))
           (copy-object-entries (result entries)
             (dolist (entry entries result)
               (let* ((key (car entry))
                      (value (cdr entry))
                      (key-name (json-key-name key)))
                 (unless (string= key-name "$schema")
                   (when (or (not (null value))
                             (string= key-name "properties"))
                     (setf (gethash (json-key-string key) result)
                           (object-value key-name value))))))))
    (cond
      ((stringp schema)
       schema)
      ((vectorp schema)
       (map 'vector #'sanitize-gemini-schema schema))
      ((hash-table-p schema)
       (let ((result (make-hash-table :test 'equal))
             (entries nil))
         (maphash (lambda (key value)
                    (push (cons key value) entries))
                  schema)
         (copy-object-entries result (nreverse entries))))
      ((json-object-alist-p schema)
       (copy-object-entries (make-hash-table :test 'equal) schema))
      ((listp schema)
       (remove nil (mapcar #'sanitize-gemini-schema schema)))
      (t schema))))

(defun gemini-tool-parameters (input-schema)
  "Returns a Gemini-compatible function parameter schema."
  (let ((schema (if input-schema
                    (sanitize-gemini-schema input-schema)
                    '((:type . "object")))))
    (cond
      ((hash-table-p schema)
       (let ((type-name (gethash "type" schema))
             (properties (gethash "properties" schema)))
         (when (and (stringp type-name)
                    (string= (string-downcase type-name) "object")
                    (null properties))
           (setf (gethash "properties" schema) (empty-json-object)))
         schema))
      ((json-object-alist-p schema)
       (sanitize-gemini-schema schema))
      (t
       (let ((fallback (make-hash-table :test 'equal)))
         (setf (gethash "type" fallback) "object")
         (setf (gethash "properties" fallback) (empty-json-object))
         fallback)))))

(defun safe-getf (plist indicator &optional default)
  "Safely retrieves the value associated with indicator in plist,
even if the plist is malformed."
  (if (not (listp plist))
      default
      (let ((tail plist))
        (loop
          (cond
            ((null tail) (return default))
            ((not (consp tail)) (return default))
            ((eq (car tail) indicator)
             (return (if (consp (cdr tail))
                         (cadr tail)
                         default)))
            (t
             (setf tail (cdr tail))
             (if (consp tail)
                 (setf tail (cdr tail))
                 (return default))))))))

(defun safe-parse-json (line)
  "Parses LINE as JSON, returning NIL on error."
  (handler-case
      (cl-json:decode-json-from-string line)
    (error () nil)))

(defun decode-json-verbatim (text)
  "Returns the JSON value that TEXT is, in a form that WRITE-JSON can write again: an object is an alist whose
keys are strings with the spelling of TEXT, and an array is a vector, so that NIL is always an empty object.
Signals an error if TEXT is malformed or has anything after the value."
  (let ((cl-json:*json-identifier-name-to-lisp* #'identity)
        (cl-json:*identifier-name-to-key* #'identity)
        (cl-json:*json-array-type* 'vector))
    (with-input-from-string (stream text)
      (let ((value (cl-json:decode-json stream)))
        (when (peek-char t stream nil)
          (error 'malformed-json-error :context "verbatim" :payload text :reason "There is text after the value."))
        value))))

(defun write-json-string (string stream)
  "Writes STRING to STREAM as JSON, with its characters as themselves except for those that must be escaped.
CL-JSON escapes every character beyond ASCII, which makes a file that people also read and edit illegible."
  (write-char #\" stream)
  (map nil
       (lambda (char)
         (let ((code (char-code char))
               (escape (cdr (assoc char '((#\" . "\\\"") (#\\ . "\\\\") (#\Newline . "\\n") (#\Return . "\\r")
                                          (#\Tab . "\\t") (#\Backspace . "\\b") (#\Page . "\\f"))))))
           (cond (escape (write-string escape stream))
                 ((or (< code 32) (<= #xD800 code #xDFFF)) (format stream "\\u~(~4,'0x~)" code))
                 (t (write-char char stream)))))
       string)
  (write-char #\" stream))

(defgeneric write-json (value stream)
  (:documentation "Writes VALUE, which is in the form that DECODE-JSON-VERBATIM returns, to STREAM as JSON.")
  (:method (value stream)
    (cl-json:encode-json value stream))
  (:method ((value string) stream)
    (write-json-string value stream))
  (:method ((value vector) stream)
    (write-char #\[ stream)
    (let next ((index 0))
      (when (< index (length value))
        (when (plusp index) (write-char #\, stream))
        (write-json (aref value index) stream)
        (next (1+ index))))
    (write-char #\] stream))
  (:method ((value list) stream)
    (write-char #\{ stream)
    (let next ((fields value))
      (unless (endp fields)
        (destructuring-bind ((key . field) . more) fields
          (write-json-string key stream)
          (write-char #\: stream)
          (write-json field stream)
          (when more (write-char #\, stream))
          (next more))))
    (write-char #\} stream)))

(defun json-text (value)
  "Returns the JSON text of VALUE, which is in the form that DECODE-JSON-VERBATIM returns."
  (with-output-to-string (stream)
    (write-json value stream)))

(defun join-surrogates (value)
  "Returns VALUE, decoded JSON, with each pair of surrogates in its strings as the one character it stands for.
CL-JSON leaves two characters where a model wrote an emoji as \\ud83d\\ude00."
  (cond ((stringp value)
         (if (find-if (lambda (char) (<= #xD800 (char-code char) #xDBFF)) value)
             (cl-ppcre:regex-replace-all
              (format nil "([~A-~A])([~A-~A])" (code-char #xD800) (code-char #xDBFF) (code-char #xDC00) (code-char #xDFFF))
              value
              (lambda (match high low)
                (declare (ignore match))
                (string (code-char (+ #x10000
                                      (ash (- (char-code (char high 0)) #xD800) 10)
                                      (- (char-code (char low 0)) #xDC00)))))
              :simple-calls t)
             value))
        ((vectorp value) (map 'vector #'join-surrogates value))
        ((consp value) (cons (join-surrogates (car value)) (join-surrogates (cdr value))))
        (t value)))

(defun parse-json-or-error (line &key (context "JSON"))
  "Parses LINE as JSON or signals MALFORMED-JSON-ERROR with CONTEXT."
  (handler-case
      (cl-json:decode-json-from-string line)
    (error (e)
      (error 'malformed-json-error
             :context context
             :payload line
             :reason (princ-to-string e)))))

(defun extract-first-json-object-string (text)
  "Returns the first balanced JSON object substring in TEXT, or NIL."
  (let ((start (position #\{ text)))
    (when start
      (loop with depth = 0
            with in-string-p = nil
            with escape-p = nil
            for index from start below (length text)
            for char = (char text index)
            do (cond
                 (escape-p
                  (setf escape-p nil))
                 (in-string-p
                  (cond
                    ((char= char #\\)
                     (setf escape-p t))
                    ((char= char #\")
                     (setf in-string-p nil))))
                 ((char= char #\")
                  (setf in-string-p t))
                 ((char= char #\{)
                  (incf depth))
                 ((char= char #\})
                  (decf depth)
                  (when (= depth 0)
                    (return (subseq text start (1+ index))))))))))

(defun parse-structured-json-response-or-error (line &key (context "JSON"))
  "Parses a strict structured JSON response from LINE, tolerating provider wrappers."
  (let ((trimmed (string-trim '(#\Space #\Tab #\Return #\Linefeed) line)))
    (handler-case
        (cl-json:decode-json-from-string trimmed)
      (error (original-error)
        (let ((candidate (and (stringp trimmed)
                              (extract-first-json-object-string trimmed))))
          (if candidate
              (handler-case
                  (cl-json:decode-json-from-string candidate)
                (error ()
                  (error 'malformed-json-error
                         :context context
                         :payload line
                         :reason (princ-to-string original-error))))
              (error 'malformed-json-error
                     :context context
                     :payload line
                     :reason (princ-to-string original-error))))))))

(defun json-object-keys (payload)
  "Returns PAYLOAD object keys normalized to lowercase strings."
  (mapcar (lambda (entry)
            (json-key-name (car entry)))
          payload))

(defun ensure-json-object-only-keys (payload required-keys optional-keys context)
  "Signals an error unless PAYLOAD contains exactly the allowed keys for CONTEXT."
  (let* ((actual-keys (json-object-keys payload))
         (allowed-keys (append required-keys optional-keys))
         (missing-keys (remove-if (lambda (key)
                                    (member key actual-keys :test #'string=))
                                  required-keys))
         (unexpected-keys (remove-if (lambda (key)
                                       (member key allowed-keys :test #'string=))
                                     actual-keys)))
    (when missing-keys
      (error "Invalid ~A payload: missing required keys ~{~A~^, ~}." context missing-keys))
    (when unexpected-keys
      (error "Invalid ~A payload: unexpected keys ~{~A~^, ~}." context unexpected-keys))
    payload))

(defun require-non-empty-json-string (value field-name context)
  "Returns VALUE when it is a non-empty string for CONTEXT, otherwise signals an error."
  (unless (and (stringp value)
               (string/= "" (string-trim '(#\Space #\Tab #\Return #\Linefeed) value)))
    (error "Invalid ~A payload: field ~A must be a non-empty string." context field-name))
  value)
