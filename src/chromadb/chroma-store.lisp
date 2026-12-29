;;; -*- Lisp -*-
;;; chroma-store.lisp - the VECTOR-STORE protocol on top of a ChromaDB server

(in-package "CHATBOT")

(defclass chroma-store (vector-store)
  ()
  (:documentation "The collections of the ChromaDB server that *CHROMA-HOST* and *CHROMA-PORT* name.
When the server does not answer, operations return (values nil :host-unavailable)."))

(defmethod store-alive? ((store chroma-store) &key)
  (chroma-alive-p))

(defmethod store-list-collections ((store chroma-store) &key)
  (chroma-list-collections))

(defmethod store-get-collection ((store chroma-store) name &key)
  (chroma-get-collection name))

(defmethod store-create-collection ((store chroma-store) name &key metadata get-or-create)
  (chroma-create-collection name :metadata metadata :get-or-create get-or-create))

(defmethod store-delete-collection ((store chroma-store) name &key)
  (chroma-delete-collection name))

(defmethod store-count ((store chroma-store) collection-id &key)
  (chroma-count collection-id))

(defmethod store-add ((store chroma-store) collection-id ids &key embeddings metadatas documents)
  (chroma-add collection-id ids :embeddings embeddings :metadatas metadatas :documents documents))

(defmethod store-get ((store chroma-store) collection-id &rest arguments &key &allow-other-keys)
  (apply #'chroma-get collection-id arguments))

(defmethod store-query ((store chroma-store) collection-id query-embeddings
                        &rest arguments &key &allow-other-keys)
  (apply #'chroma-query collection-id query-embeddings arguments))

(defmethod store-delete ((store chroma-store) collection-id &rest arguments &key &allow-other-keys)
  (apply #'chroma-delete collection-id arguments))
