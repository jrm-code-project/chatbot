;;; -*- Lisp -*-
;;; shell-tools.lisp - built-in chatbot shell tool helpers

(in-package "CHATBOT")

(defparameter *powershell-program* "pwsh"
  "The PowerShell executable run by the powershell tool. \"pwsh\" is PowerShell 7;
use \"powershell\" for the Windows PowerShell 5.1 that ships with Windows.")

(defun powershell-command-line (command)
  "Returns the program and argument list that runs COMMAND in PowerShell, without
the user's profile or interactive prompts. Output is switched to UTF-8 first, because
the console's default code page is not decodable by Lisp, and PowerShell 7's color
escape codes are turned off (Windows PowerShell has no $PSStyle)."
  (list *powershell-program* "-NoProfile" "-NonInteractive" "-Command"
        (concatenate 'string
                     "[Console]::OutputEncoding = New-Object System.Text.UTF8Encoding $false; "
                     "if ($PSStyle) { $PSStyle.OutputRendering = 'PlainText' }; "
                     command)))

(defparameter *python-program* "python"
  "The Python interpreter run by the python tool.")

(defun python-command-line (args)
  "Returns the program and argument list that runs Python with ARGS, a list of strings.
UTF-8 mode is on, because the default Windows code page is not decodable by Lisp."
  (list* *python-program* "-X" "utf8" args))

(defparameter *command-tool-timeout-seconds* 120
  "How long a shell, powershell, python or gitCall tool call may run before it is killed, when the
call does not say.")

(defparameter *command-tool-maximum-timeout-seconds* 600
  "The longest timeout that a shell, powershell, python or gitCall tool call may ask for.")

(defun command-tool-timeout (arguments tool-name)
  "Returns the timeout in seconds for a tool call: the optional timeoutSeconds in
ARGUMENTS, limited to *COMMAND-TOOL-MAXIMUM-TIMEOUT-SECONDS*, or the default."
  (multiple-value-bind (foundp value) (builtin-tool-argument arguments "timeoutSeconds" :timeout-seconds)
    (if (and foundp value)
        (let ((seconds (normalize-builtin-tool-integer-argument value "timeoutSeconds" tool-name)))
          (unless (plusp seconds)
            (error 'mcp-tool-execution-error
                   :tool-name tool-name
                   :reason "timeoutSeconds must be positive."))
          (min seconds *command-tool-maximum-timeout-seconds*))
        *command-tool-timeout-seconds*)))

(defun kill-process-tree! (process)
  "Kills PROCESS. On Windows its descendants are killed too, since a shell's children
would otherwise outlive it."
  (when (uiop:os-windows-p)
    (ignore-errors
     (uiop:run-program (list "taskkill" "/T" "/F" "/PID"
                             (princ-to-string (uiop:process-info-pid process)))
                       :ignore-error-status t)))
  (when (uiop:process-alive-p process)
    (ignore-errors (uiop:terminate-process process :urgent t))))

(defun wait-for-process (process timeout)
  "Waits up to TIMEOUT seconds for PROCESS to finish. Returns its exit code, or NIL when
it is still running."
  (let ((deadline (+ (get-internal-real-time) (* timeout internal-time-units-per-second))))
    (let next ()
      (cond ((not (uiop:process-alive-p process)) (uiop:wait-process process))
            ((>= (get-internal-real-time) deadline) nil)
            (t (sleep 0.02)
               (next))))))

(defun delete-released-file! (file)
  "Deletes FILE, trying for up to three seconds, since on a busy Windows machine a file can
stay locked for a second or more after the process that wrote it exits. Gives up silently
after that: a background process left by the command may hold FILE open for as long as it
runs."
  (let ((deadline (+ (get-internal-real-time) (* 3 internal-time-units-per-second))))
    (let next ()
      (unless (or (ignore-errors (delete-file file))
                  (>= (get-internal-real-time) deadline))
        (sleep 0.02)
        (next)))))

(defparameter *command-tool-maximum-output-bytes* 20000
  "The most bytes of standard output, and of error output, that a shell, powershell,
python or gitCall tool call returns to the model.")

(defun read-command-output (file &optional (limit *command-tool-maximum-output-bytes*))
  "Returns the text that a command wrote to FILE, decoded as UTF-8 with ? for undecodable
bytes. When FILE is longer than LIMIT bytes, only its beginning and its end are kept,
with a marker between them saying how many bytes were left out. The rest is never read,
so that a huge file cannot exhaust memory."
  (with-open-file (stream file :element-type '(unsigned-byte 8))
    (flet ((text (start count)
             (let ((octets (make-array count :element-type '(unsigned-byte 8))))
               (file-position stream start)
               (sb-ext:octets-to-string octets
                                        :end (read-sequence octets stream)
                                        :external-format '(:utf-8 :replacement #\?)))))
      (let ((size (file-length stream)))
        (if (<= size limit)
            (text 0 size)
            (let* ((tail (floor limit 2))
                   (head (- limit tail)))
              (format nil "~A~%... [~D bytes truncated] ...~%~A"
                      (text 0 head)
                      (- size limit)
                      (text (- size tail) tail))))))))

(defun run-program-with-timeout (command-line directory timeout)
  "Runs COMMAND-LINE in DIRECTORY for at most TIMEOUT seconds. A string goes through the
system shell; a list is run directly. Returns the standard output, the error output and
the exit code. The exit code is NIL when the process was killed for running too long; the
output is then what it wrote until that point. Oversized output is truncated by
READ-COMMAND-OUTPUT. The process is also killed when the wait
is interrupted. Output goes through files, so a full pipe cannot block the process."
  (uiop:with-temporary-file (:pathname stdout-file :keep t)
    (uiop:with-temporary-file (:pathname stderr-file :keep t)
      (unwind-protect
           (let* ((process (uiop:launch-program command-line
                                                :directory directory
                                                :force-shell (stringp command-line)
                                                :output stdout-file
                                                :error-output stderr-file))
                  (exit-code (unwind-protect (wait-for-process process timeout)
                               (when (uiop:process-alive-p process)
                                 (kill-process-tree! process)
                                 (uiop:wait-process process)))))
             (values (read-command-output stdout-file)
                     (read-command-output stderr-file)
                     exit-code))
        (delete-released-file! stdout-file)
        (delete-released-file! stderr-file)))))

(defun command-exit-description (exit-code timeout)
  "Returns the exit status to report for a command run with TIMEOUT. EXIT-CODE is NIL
when the command was killed for running too long."
  (if exit-code
      (princ-to-string exit-code)
      (format nil "none (timed out and was killed after ~D second~:P)" timeout)))

(defparameter *busybox-program* "/linux/bin/busybox"
  "The static BusyBox that the busybox tool runs. It is on DJOS's Linux disk, mounted at /linux/.")

(defparameter *busybox-maximum-captured-characters* (* 1024 1024)
  "How much a busybox tool call may write to standard output, or to error output, before it is killed:
on DJOS the output is collected in the memory that everything else runs in.")

(defun busybox-available? ()
  "True on DJOS while its Linux disk is mounted and has BusyBox. Decided anew at each call."
  (and (member :djos *features*)
       (probe-file *busybox-program*)
       t))

(defun encode-djos-argument (argument)
  "Returns the UTF-8 bytes of ARGUMENT, each as one character, as DJOS passes a string to a program:
it takes the low 8 bits of each character."
  (map 'string #'code-char (sb-ext:string-to-octets argument :external-format :utf-8)))

(defun decode-djos-output (text)
  "Returns TEXT, in which DJOS gives each byte that a program wrote as one character, decoded as
UTF-8, or as it is when it is not UTF-8."
  (handler-case (sb-ext:octets-to-string (map '(vector (unsigned-byte 8)) #'char-code text)
                                         :external-format :utf-8)
    (error () text)))

(defun truncate-command-text (text &optional (limit *command-tool-maximum-output-bytes*))
  "Returns TEXT, without its middle when it is longer than LIMIT characters."
  (if (<= (length text) limit)
      text
      (let ((tail (floor limit 2)))
        (format nil "~A~%... [~D characters truncated] ...~%~A"
                (subseq text 0 (- limit tail))
                (- (length text) limit)
                (subseq text (- (length text) tail))))))

(defun run-djos-program-with-timeout (command-line directory timeout)
  "RUN-PROGRAM-WITH-TIMEOUT for a Linux program on DJOS, where UIOP cannot start one. COMMAND-LINE is
a list. A program that writes too much is killed as well, and the error output then says so. The
processes that the program started and left behind are killed when it ends."
  (flet ((djos (name &rest arguments) (apply #'uiop:symbol-call "DJOS-SYSTEM" name arguments))
         (make-text () (make-array 0 :element-type 'character :adjustable t :fill-pointer 0)))
    (let ((stdout (make-text))
          (stderr (make-text))
          (exit-code nil)
          (overflow? nil))
      (with-output-to-string (output stdout)
        (with-output-to-string (error-output stderr)
          (let ((process (djos "RUN-PROGRAM" (first command-line)
                               :arguments (mapcar #'encode-djos-argument (rest command-line))
                               :environment (list (format nil "PATH=~A" (string-right-trim "/" (directory-namestring *busybox-program*)))
                                                  "HOME=/data" "TERM=dumb")
                               :directory (namestring directory)
                               :wait nil :output output :error-output error-output))
                (deadline (+ (get-internal-real-time) (* timeout internal-time-units-per-second))))
            (unwind-protect
                 (let next ()
                   (cond ((not (djos "PROCESS-ALIVE?" process))
                          (setf exit-code (or (djos "PROCESS/EXIT-CODE" process)
                                              (+ 128 (djos "PROCESS/SIGNAL" process)))))
                         ((> (max (length stdout) (length stderr)) *busybox-maximum-captured-characters*)
                          (setf overflow? t
                                exit-code 137)) ; what a shell reports for SIGKILL
                         ((< (get-internal-real-time) deadline)
                          (sleep 0.02)
                          (next))))
              ;; a negative number is the process group
              (djos "SYS-KILL" process (- (djos "PROCESS/PID" process)) 9)
              (djos "PROCESS-WAIT" process)))))
      (values (truncate-command-text (decode-djos-output stdout))
              (format nil "~A~:[~;~&[killed: it wrote too much output]~]"
                      (truncate-command-text (decode-djos-output stderr)) overflow?)
              exit-code))))

(defun command-report (label command directory stdout stderr exit-code timeout)
  "Returns the text that tells the model how COMMAND ran."
  (format nil (concatenate 'string
                           "~&[~A Executed]~%"
                           "Command: ~A~%"
                           "Directory: ~A~%"
                           "Exit Code: ~A~@[~%"
                           "STDOUT:~%"
                           "~A~]~@[~%"
                           "STDERR:~%"
                           "~A~]")
          label command (namestring directory)
          (command-exit-description exit-code timeout)
          (and (string/= stdout "") stdout)
          (and (string/= stderr "") stderr)))

(defun delegated-command-result (label command directory stdout stderr exit-code timeout)
  "Returns what COMMAND wrote as the reply to the user's prompt. What a reader would
miss is added in brackets: a failure, or that there was no output."
  (declare (ignore label directory))
  (flet ((trim (text) (string-right-trim '(#\Space #\Tab #\Return #\Newline) text)))
    (let ((output (remove "" (list (trim stdout) (trim stderr)) :test #'string=)))
      (make-delegated-tool-result
       (format nil "~{~A~^~%~}"
               (append output
                       (cond ((not (eql exit-code 0))
                              (list (format nil "[~A: exit code ~A]" command
                                            (command-exit-description exit-code timeout))))
                             ((null output)
                              (list (format nil "[~A: no output]" command))))))))))

(defun run-approved-command (bot tool-name label command command-line timeout
                             &key (runner #'run-program-with-timeout) (reporter #'command-report))
  "Runs COMMAND-LINE for TOOL-NAME for at most TIMEOUT seconds, after checking that BOT
may run shell commands and that the user approves COMMAND, its readable form. A
COMMAND-LINE string goes through the system shell; a list is run directly. LABEL names
the interpreter in the returned report. RUNNER takes and returns what
RUN-PROGRAM-WITH-TIMEOUT does; REPORTER takes what COMMAND-REPORT does, and returns the
tool's result."
  (unless (chatbot-enable-shell-p bot)
    (error 'mcp-tool-execution-error
           :tool-name tool-name
           :reason (format nil "~A tool is not enabled." label)))
  (let ((dir (or (chatbot-scoped-directory bot)
                 (namestring (uiop:getcwd)))))
    (let ((approval (funcall *shell-approval-function* bot command tool-name)))
      (unless (and approval (not (stringp approval)))
        (error 'mcp-tool-execution-error
               :tool-name tool-name
               :reason (tool-approval-denied-reason
                        approval
                        (format nil "~A command execution denied by user." label)))))
    (multiple-value-bind (stdout stderr exit-code)
        (funcall runner command-line dir timeout)
      (funcall reporter label command dir stdout stderr exit-code timeout))))

(defun command-tool-argument (arguments tool-name)
  "Returns the required command string in ARGUMENTS."
  (normalize-builtin-tool-string-argument (or (mcp-val "command" arguments)
                                              (mcp-val :command arguments))
                                          "command"
                                          tool-name))

(defun execute-shell-tool (bot arguments tool-name)
  "Runs the built-in shell tool."
  (let ((command (command-tool-argument arguments tool-name)))
    (run-approved-command bot tool-name "Shell" command command
                          (command-tool-timeout arguments tool-name))))

(defun execute-powershell-tool (bot arguments tool-name)
  "Runs the built-in powershell tool."
  (let ((command (command-tool-argument arguments tool-name)))
    (run-approved-command bot tool-name "PowerShell" command (powershell-command-line command)
                          (command-tool-timeout arguments tool-name))))

(defun program-tool-arguments (arguments tool-name empty-reason)
  "Returns the required list of strings args in ARGUMENTS. EMPTY-REASON is the error when it is empty."
  (multiple-value-bind (foundp value) (builtin-tool-argument arguments "args" :args)
    (or (normalize-builtin-tool-string-sequence-argument foundp value "args" tool-name)
        (error 'mcp-tool-execution-error :tool-name tool-name :reason empty-reason))))

(defun execute-python-tool (bot arguments tool-name)
  "Runs the built-in python tool."
  (let ((args (program-tool-arguments arguments tool-name
                                      "args must not be empty; interactive Python is not available.")))
    (run-approved-command bot tool-name "Python"
                          (uiop:escape-command (cons *python-program* args))
                          (python-command-line args)
                          (command-tool-timeout arguments tool-name))))

(defun split-delegate-argument (args)
  "Returns ARGS without --delegate, and whether it was there: right after the command name, or before it.
Anywhere else it belongs to the command."
  (let ((position (position "--delegate" args :test #'string= :end (min 2 (length args)))))
    (if position
        (values (append (subseq args 0 position) (nthcdr (1+ position) args)) t)
        (values args nil))))

(defun execute-busybox-tool (bot arguments tool-name)
  "Runs the built-in busybox tool. With --delegate its output is the reply to the user's prompt."
  (unless (busybox-available?)
    (error 'mcp-tool-execution-error
           :tool-name tool-name
           :reason (format nil "There is no ~A; it needs DJOS with its Linux disk." *busybox-program*)))
  (let ((empty-reason "args must not be empty; name a BusyBox command."))
    (multiple-value-bind (args delegated?)
        (split-delegate-argument (program-tool-arguments arguments tool-name empty-reason))
      (when (endp args)
        (error 'mcp-tool-execution-error :tool-name tool-name :reason empty-reason))
      (run-approved-command bot tool-name "BusyBox"
                            (uiop:escape-sh-command (cons "busybox" args))
                            (cons *busybox-program* args)
                            (command-tool-timeout arguments tool-name)
                            :runner #'run-djos-program-with-timeout
                            :reporter (if delegated? #'delegated-command-result #'command-report)))))
