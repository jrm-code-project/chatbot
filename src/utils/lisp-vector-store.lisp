;;; -*- Lisp -*-
;;; lisp-vector-store.lisp - the chatbot's own LISP-VECTOR-STORE, and how the system vector-db is set up

(in-package "CHATBOT")

;;; The chatbot keeps each persona's diary, memory, fact card and skill embeddings in a vector store.
;;; The stores themselves are in the system "vector-db".
;;; DJOS (ql-djos.lisp) sets *VECTOR-STORE-DIRECTORY* when it has loaded the component of this name.

(setf vector-db:*embedding-function*
      (lambda (document) (string->embedding-vector document :model "gemini-embedding-2"))
      vector-db:*log-function*
      (lambda (message context) (log-message :warn message :context context)))

(defparameter *vector-store-directory* nil
  "Seam to override the directory of the default vector store.")

(defun configured-vector-store-directory ()
  "Returns the vector store directory that CHATBOT_VECTOR_STORE_DIR names, or NIL."
  (let ((configured (funcall *getenv-function* "CHATBOT_VECTOR_STORE_DIR")))
    (when (and configured (string/= configured ""))
      (uiop:ensure-directory-pathname configured))))

(defun vector-store-directory ()
  "Returns the directory of the default vector store."
  (or *vector-store-directory*
      (configured-vector-store-directory)
      (merge-pathnames (make-pathname :directory '(:relative ".chatbot" "data" "vectors"))
                       (funcall *user-homedir-pathname-function*))))

(defvar *default-vector-store* nil
  "The LISP-VECTOR-STORE that DEFAULT-VECTOR-STORE returned last, kept for its in-memory images.")

(defun default-vector-store ()
  "Returns the store for VECTOR-STORE-DIRECTORY."
  (let ((directory (vector-store-directory))
        (cached *default-vector-store*))
    (if (and cached (equal directory (vector-db:get-directory cached)))
        cached
        (setf *default-vector-store* (make-lisp-vector-store directory)))))

(defun current-vector-store (&optional context)
  "Returns the vector store of CONTEXT, by default the active runtime context. A context without one
of its own uses DEFAULT-VECTOR-STORE."
  (let ((resolved (resolve-runtime-context context)))
    (or (and resolved (runtime-context-vector-store resolved))
        (default-vector-store))))
