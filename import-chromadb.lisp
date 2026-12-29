;;; -*- Lisp -*-
;;; import-chromadb.lisp - copies the ChromaDB server's collections into the chatbot's own store
;;;
;;; Usage, with the ChromaDB server running: sbcl --non-interactive --load import-chromadb.lisp
;;; It only reads from the server and skips what is already copied, so it can be run again.

(let ((quicklisp-init (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname))))
  (when (probe-file quicklisp-init)
    (load quicklisp-init)))

(push (uiop:getcwd) asdf:*central-registry*)
(ql:quickload "chatbot/chromadb" :silent t)

(in-package "CHATBOT")

(format t "Importing ~A into ~A~%" (chroma-url "") (vector-store-directory))
(handler-case (format t "Copied ~:D records.~%" (import-chromadb!))
  (error (condition)
    (format t "~&Import failed: ~A~%" condition)
    (uiop:quit 1)))
(uiop:quit 0)
