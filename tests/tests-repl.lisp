;;; tests-repl.lisp - tests for REPL input as turns of the conversation

(in-package "CHATBOT")
(fiveam:in-suite chatbot-suite)

(defun call-with-repl-conversation (receiver &key (backend :repl-test))
  "Calls RECEIVER with a fresh conversation that is the current default, on a BACKEND which
answers \"reply\", or signals an error when the message is \"fail\"."
  (let* ((context (make-runtime-context))
         (bot (make-instance 'chatbot :backend backend :model "test" :runtime-context context))
         (conversation (make-instance 'conversation :chatbot bot))
         (*chat-backends* (alexandria:copy-hash-table *chat-backends*)))
    (setf (gethash :repl-test *chat-backends*)
          (lambda (input &key conversation &allow-other-keys)
            (when (equal input "fail") (error "service down"))
            (make-chat-turn-result
             "reply"
             :messages (append (conversation-messages conversation)
                               (list (test-message "user" input) (test-message "model" "reply")))
             :conversation conversation)))
    (setf (current-default-conversation context) conversation)
    (call-with-runtime-context context (lambda () (funcall receiver conversation)))))

(defun repl-transcript (conversation)
  "Returns the (role content) pairs of CONVERSATION."
  (mapcar (lambda (message)
            (list (cdr (assoc "role" message :test #'string=))
                  (cdr (assoc "content" message :test #'string=))))
          (conversation-messages conversation)))

(defun call-with-test-debugger (thunk)
  "Calls THUNK so that an unhandled error calls *DEBUGGER-HOOK* directly. FiveAM's handlers and
SBCL's --non-interactive would otherwise see the error before the debugger does."
  (handler-bind ((error (lambda (condition)
                          (funcall *debugger-hook* condition *debugger-hook*))))
    (funcall thunk)))

(defun evaluate-in-test-repl (form)
  "Evaluates FORM as a REPL would. Entering the debugger returns :ABORTED, as its ABORT
restart would."
  (block nil
    (let ((*debugger-hook* (lambda (condition hook)
                             (declare (ignore condition hook))
                             (return :aborted))))
      (call-with-test-debugger
       (lambda () (call-with-repl-recording form (lambda () (eval form))))))))

(fiveam:test test-repl-recording-values
  "A form is recorded as the user's message and all its values as the response, in one turn."
  (call-with-repl-conversation
   (lambda (conversation)
     (fiveam:is (equal '(3 1) (multiple-value-list (evaluate-in-test-repl '(floor 10 3)))))
     (fiveam:is (equal '(("user" "(floor 10 3)") ("model" "=> 3, 1"))
                       (repl-transcript conversation)))
     (fiveam:is (= 1 (length (partition-messages-into-turns
                              (conversation-messages conversation))))))))

(fiveam:test test-repl-recording-debugger
  "An evaluation that enters the debugger is recorded with its error; a handled error is not."
  (call-with-repl-conversation
   (lambda (conversation)
     (fiveam:is (eq :aborted (evaluate-in-test-repl '(error "oops ~D" 7))))
     (fiveam:is (eq :fine (evaluate-in-test-repl
                           '(handler-case (error "hidden") (error () :fine)))))
     (destructuring-bind (form error handled value) (repl-transcript conversation)
       (fiveam:is (equal '("user" "(error \"oops ~D\" 7)") form))
       (fiveam:is (equal "model" (first error)))
       (fiveam:is (search "oops 7" (second error)))
       (fiveam:is (search "handler-case" (second handled)))
       (fiveam:is (equal '("model" "=> :FINE") value))))))

(fiveam:test test-repl-recording-continued-error
  "An evaluation continued from the debugger still has one turn, with its error; the hook that
was there is called, and finds the turn already recorded."
  (call-with-repl-conversation
   (lambda (conversation)
     (let* ((seen nil)
            (*debugger-hook* (lambda (condition hook)
                               (declare (ignore condition hook))
                               (setf seen (length (conversation-messages conversation)))
                               (continue))))
       (fiveam:is (eq :done (call-with-test-debugger
                             (lambda ()
                               (call-with-repl-recording
                                "(go-on)" (lambda () (cerror "Go on." "stop") :done))))))
       (fiveam:is (= 2 seen))
       (fiveam:is (= 2 (length (conversation-messages conversation))))
       (fiveam:is (search "stop" (second (second (repl-transcript conversation)))))))))

(fiveam:test test-repl-recording-chat
  "A chat on the default conversation, however deep in the form, is not recorded twice, and one
that fails leaves nothing. An error after a chat, and a chat elsewhere, are recorded."
  (let ((*standard-output* (make-broadcast-stream)))
    (call-with-repl-conversation
     (lambda (conversation)
       (evaluate-in-test-repl '(length (chat "hi")))
       (fiveam:is (equal '(("user" "hi") ("model" "reply")) (repl-transcript conversation)))
       (fiveam:is (eq :aborted (evaluate-in-test-repl '(chat "fail"))))
       (fiveam:is (= 2 (length (conversation-messages conversation))))
       (evaluate-in-test-repl '(ignore-errors (chat "fail")))
       (fiveam:is (= 4 (length (conversation-messages conversation))))
       (evaluate-in-test-repl '(progn (chat "hi") (error "later")))
       (fiveam:is (= 8 (length (conversation-messages conversation))))
       (evaluate-in-test-repl
        `(chat "hi" :conversation ,(make-instance 'conversation
                                                  :chatbot (conversation-chatbot conversation))))
       (fiveam:is (= 10 (length (conversation-messages conversation))))
       (evaluate-in-test-repl '(defun repl-test-chatter () (chat "x")))
       (fiveam:is (= 12 (length (conversation-messages conversation))))))))

(fiveam:test test-repl-recording-targets-conversation-at-entry
  "A form that makes another conversation the default belongs to the one it was typed in."
  (call-with-repl-conversation
   (lambda (conversation)
     (let ((new (make-instance 'conversation :chatbot (conversation-chatbot conversation))))
       (call-with-repl-recording "(switch)"
                                 (lambda () (setf (current-default-conversation) new) :ok))
       (fiveam:is (= 2 (length (conversation-messages conversation))))
       (fiveam:is (null (conversation-messages new)))))))

(fiveam:test test-repl-recording-without-conversation
  "Without a conversation, or for blank text, evaluation is unaffected and silent."
  (call-with-repl-conversation
   (lambda (conversation)
     (call-with-repl-recording (format nil " ~%") (lambda () nil))
     (fiveam:is (null (conversation-messages conversation)))
     (setf (current-default-conversation) nil)
     (fiveam:is (string= "" (with-output-to-string (*error-output*)
                              (fiveam:is (= 3 (evaluate-in-test-repl '(+ 1 2)))))))
     (fiveam:is (null (conversation-messages conversation))))))

(fiveam:test test-repl-recording-reaches-gemini-interactions
  "Gemini Interactions sends the whole history after a recorded turn; Grok keeps its cache id."
  (flet ((id-after (backend)
           (call-with-repl-conversation
            (lambda (conversation)
              (setf (conversation-interaction-id conversation) "id")
              (evaluate-in-test-repl '(+ 1 2))
              (conversation-interaction-id conversation))
            :backend backend)))
    (fiveam:is (null (id-after :gemini)))
    (fiveam:is (equal "id" (id-after :grok)))))

(defvar *repl-test-variable* 1 "A bound variable for TEST-REPL-PROSE.")

(define-symbol-macro repl-test-symbol-macro 1)

(fiveam:test test-repl-prose
  "Free-form text is told from Lisp without reading it."
  (let ((package (find-package "CHATBOT")))
    (dolist (text (list "Hello" "Hey, you there? #.(error \"oops\")" "what's a thunk?"
                        "3 blind mice" (format nil "two~%lines") "don't"))
      (fiveam:is (eq t (repl-prose? text package)) "~S is prose" text))
    (dolist (text '("" "  " "(+ 1 2)" " (car x" "'a" "\"a b\"" "#'car" ":key" "`(a b)" "; note"
                    "12" "-1.5e3" "3/4" "1." "*repl-test-variable*" "t" "nil" "cl:*package*"
                    "*" "+++" "/" "repl-test-symbol-macro"
                    "|a b|"))
      (fiveam:is-false (repl-prose? text package) "~S is Lisp" text))))

(fiveam:test test-slynk-mrepl-eval
  "The SLY listener sends prose to CHAT as literal data and records everything else."
  (call-with-repl-conversation
   (lambda (conversation)
     (let ((evaluated nil))
       (flet ((original (repl string)
                (declare (ignore repl))
                (push string evaluated)
                (list 1 2)))
         (slynk-mrepl-eval #'original nil (format nil "say \"#.(boom)\" ~%"))
         (fiveam:is (null (conversation-messages conversation)))
         (fiveam:is (equal '(chat "say \"#.(boom)\"") (read-from-string (first evaluated))))
         (fiveam:is (equal '(1 2) (slynk-mrepl-eval #'original nil (format nil "(foo)~%"))))
         (fiveam:is (equal '(("user" "(foo)") ("model" "=> 1, 2"))
                           (repl-transcript conversation))))))))
