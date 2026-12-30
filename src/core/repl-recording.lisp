;;; -*- Lisp -*-
;;; repl-recording.lisp - what the user evaluates at a REPL, as turns of the conversation

(in-package "CHATBOT")

(defparameter *repl-value-max-length* 2000
  "The most characters of any one returned value's or error message's printed
representation that a REPL evaluation records in the conversation history.")

(defclass repl-evaluation ()
  ((conversation :initarg :conversation :reader get-conversation
                 :documentation "The conversation that was current when the input was entered.")
   (input :initarg :input :reader get-input
          :documentation "The text recorded as the user's message.")
   (recorded :initform nil :accessor recorded?
             :documentation "True once this evaluation has its turn in the conversation.")
   (chat-state :initform nil :accessor get-chat-state
               :documentation "NIL, :CHATTING while CHAT is running on the conversation, or
:CHATTED once it has completed there and so stored a turn itself."))
  (:documentation "One input that a REPL is evaluating."))

(defvar *repl-evaluation* nil
  "The innermost REPL-EVALUATION in progress in this thread, or NIL.")

(defun call-noting-repl-chat (conversation thunk)
  "Calls THUNK, which runs a chat turn on CONVERSATION, and returns its values. A REPL
evaluation being recorded in the same conversation learns of it, because the turn that
CHAT stores already is the record of that evaluation."
  (let ((evaluation *repl-evaluation*))
    (if (and evaluation (eq conversation (get-conversation evaluation)))
        (let ((previous (get-chat-state evaluation))
              (completed nil))
          (setf (get-chat-state evaluation) :chatting)
          (unwind-protect
               (multiple-value-prog1 (funcall thunk)
                 (setf completed t))
            (setf (get-chat-state evaluation) (if completed :chatted previous))))
        (funcall thunk))))

(defun forget-server-side-history! (conversation)
  "Makes the next turn of a Gemini Interactions CONVERSATION send its whole history.
While it has an interaction id only new input is sent, and the server would never see
messages that were added here."
  (when (eq (chatbot-backend (conversation-chatbot conversation)) :gemini)
    (setf (conversation-interaction-id conversation) nil)))

(defun record-repl-turn (input-string result-string &optional conversation)
  "Records a REPL evaluation (form and returned value) directly into the conversation history
as a completed user/model turn without invoking the LLM backend."
  (when (and (stringp input-string) (stringp result-string))
    (let ((context (resolve-chat-entry-context conversation)))
      (execute-chat-entry-shell
       conversation
       context
       (lambda (active-conversation active-context)
         (declare (ignore active-context))
         (let* ((current-messages (conversation-messages active-conversation))
                (user-msg (tag-message-starting-new-turn
                           (list (cons "role" "user")
                                 (cons "content" input-string))
                           current-messages))
                (messages-with-user (append current-messages (list user-msg)))
                (model-msg (tag-message-continuing-turn
                            (list (cons "role" "model")
                                  (cons "content" result-string))
                            messages-with-user)))
           (setf (conversation-messages active-conversation)
                 (append messages-with-user (list model-msg)))
           (forget-server-side-history! active-conversation)
           (values input-string result-string)))))))

(defun truncate-repl-text (text max-length)
  "Returns TEXT, or its first MAX-LENGTH characters followed by a marker saying how many
characters were omitted."
  (let ((omitted (- (length text) max-length)))
    (if (plusp omitted)
        (format nil "~A... [~D characters truncated]" (subseq text 0 max-length) omitted)
        text)))

(defun repl-value->string (value &optional (max-length *repl-value-max-length*))
  "Returns the readable (~S) printed representation of VALUE, truncated to MAX-LENGTH."
  (truncate-repl-text (prin1-to-string value) max-length))

(defun repl-values->string (values &optional (max-length *repl-value-max-length*))
  "Returns the text recorded in the conversation for a REPL evaluation that returned
the list VALUES. Each value is printed and truncated to MAX-LENGTH independently,
so one oversized value does not hide the others."
  (format nil "=> ~{~A~^, ~}"
          (mapcar (lambda (value) (repl-value->string value max-length)) values)))

(defun repl-condition->string (condition &optional (max-length *repl-value-max-length*))
  "Returns the text recorded in the conversation for a REPL evaluation that entered the
debugger with CONDITION."
  (format nil "Error (~A): ~A"
          (type-of condition)
          (truncate-repl-text (handler-case (princ-to-string condition)
                                (error () "its message cannot be printed"))
                              max-length)))

(defun trim-repl-input (string)
  "Returns STRING, the text typed at the SLY REPL, without leading or trailing whitespace."
  (string-trim '(#\Space #\Tab #\Newline #\Return) string))

(defun repl-input->string (input)
  "Returns the text recorded for INPUT, which is the text typed or the form read from it."
  (if (stringp input)
      (trim-repl-input input)
      (write-to-string input :escape t :readably nil :case :downcase :length nil :level nil)))

(defun record-repl-outcome! (evaluation result-string)
  "Records RESULT-STRING as the response to EVALUATION, unless it already has one. A failure
is reported, not signaled: bookkeeping must not break the user's REPL."
  (unless (recorded? evaluation)
    (setf (recorded? evaluation) t)
    (handler-case
        (record-repl-turn (get-input evaluation) result-string (get-conversation evaluation))
      (serious-condition (e)
        (format *error-output* "~&[V-HOOK-ERROR]: ~A~%" e)))))

(defun call-recording-repl-evaluation (evaluation thunk)
  "Calls THUNK and returns its values, recording them, or else the first error that enters
the debugger, as the response to EVALUATION."
  (let ((results
          (let* ((*repl-evaluation* evaluation)
                 (previous-hook *debugger-hook*)
                 (*debugger-hook*
                   (lambda (condition hook)
                     ;; an error inside CHAT concerns a message that was never answered
                     (unless (eq (get-chat-state evaluation) :chatting)
                       (record-repl-outcome! evaluation (repl-condition->string condition)))
                     (when previous-hook
                       (funcall previous-hook condition hook)))))
            (multiple-value-list (funcall thunk)))))
    (unless (eq (get-chat-state evaluation) :chatted)
      (record-repl-outcome! evaluation
                            (handler-case (repl-values->string results)
                              (error (e) (format nil "=> [unprintable value: ~A]" (type-of e))))))
    (values-list results)))

(defun call-with-repl-recording (input thunk)
  "Calls THUNK, which evaluates INPUT for a REPL, and returns its values.
INPUT, a form or the text typed, becomes a user message of the current default conversation.
The printed values become the response; when the evaluation enters the debugger, the error
message does instead, at once, so that the chatbot can be asked about it from the debugger.
Nothing is recorded without a default conversation, for blank text, or when the evaluation
was itself a CHAT on that conversation, which has stored its own turn.
The DJOS listener finds this function by name."
  (let* ((conversation (current-default-conversation))
         (text (and conversation
                    (handler-case (repl-input->string input)
                      (error () nil)))))
    (if (or (null text) (string= text ""))
        (funcall thunk)
        (call-recording-repl-evaluation
         (make-instance 'repl-evaluation :conversation conversation :input text)
         thunk))))

(defun repl-number-text? (text)
  "Returns true when TEXT is the whole of a decimal integer, ratio or float."
  (and (cl-ppcre:scan
        "(?i)^[+-]?(\\d+/\\d+|\\d+\\.?|\\d*\\.\\d+([esfdl][+-]?\\d+)?|\\d+\\.?[esfdl][+-]?\\d+)$"
        text)
       t))

(defun repl-prose? (text &optional (package *package*))
  "Returns true when TEXT, typed at a REPL, is a message for the chatbot and not Lisp.
It is decided before READ can intern words or run reader macros, as the DJOS listener does.
Prose starts with an ordinary character, not one of Lisp's syntax such as ( ' # or a colon.
It has several words, or is one word with a letter in it, other than a number, a
package-qualified symbol or a variable or symbol macro of PACKAGE."
  (let ((text (trim-repl-input text)))
    (and (string/= text "")
         (not (find (char text 0) ":\\|"))
         (null (get-macro-character (char text 0)))
         (or (and (find-if (lambda (char) (find char '(#\Space #\Tab #\Newline #\Return))) text) t)
             (not (or (find #\: text)
                      (repl-number-text? text)
                      (notany #'alpha-char-p text)
                      (multiple-value-bind (symbol status) (find-symbol (string-upcase text) package)
                        (and status
                             (or (boundp symbol)
                                 (nth-value 1 (macroexpand-1 symbol)))))))))))

(defun prose->chat-form-text (text)
  "Returns the text of a form that sends TEXT to the chatbot."
  (with-standard-io-syntax
    (format nil "(chatbot:chat ~S)" (coerce (trim-repl-input text) 'simple-string))))

(defun slynk-mrepl-package (repl)
  "Returns the package in which the SLY listener REPL reads."
  (let ((env (and (find-package "SLYNK") (find-symbol "ENV" "SLYNK"))))
    (or (and env
             (ignore-errors (cdr (assoc '*package* (slot-value repl env)))))
        *package*)))

(defun slynk-mrepl-eval (original repl string)
  "Evaluates STRING, typed at the SLY listener REPL, with ORIGINAL, Slynk's own evaluator, and
returns its list of values. Prose goes to the chatbot; anything else is recorded."
  (if (repl-prose? string (slynk-mrepl-package repl))
      (funcall original repl (prose->chat-form-text string))
      (multiple-value-list
       (call-with-repl-recording string
                                 (lambda () (values-list (funcall original repl string)))))))

(defun install-slynk-mrepl-hook ()
  "Advises slynk-mrepl:mrepl-eval-1 to send prose to the chatbot and to deposit evaluations,
with their values or errors, as synthetic turns."
  (when (find-package "SLYNK-MREPL")
    (let ((sym (find-symbol "MREPL-EVAL-1" "SLYNK-MREPL")))
      (when (and sym (fboundp sym) (not (get sym 'v-chatbot-hooked)))
        (let ((original (symbol-function sym)))
          (setf (symbol-function sym)
                (lambda (repl string) (slynk-mrepl-eval original repl string)))
          (setf (get sym 'v-chatbot-hooked) t)
          :hooked-v-chatbot)))))
