;;; -*- Lisp -*-
;;; import.lisp - copies ChromaDB into the default vector store

(in-package "CHATBOT")

(defun import-chromadb! (&key (target (default-vector-store)) (batch-size 100))
  "Copies everything on the ChromaDB server that *CHROMA-HOST* and *CHROMA-PORT* name into TARGET, by
default the chatbot's own store. The server is only read. See IMPORT-VECTOR-STORE!."
  (import-vector-store! (make-instance 'chroma-store) target :batch-size batch-size))
