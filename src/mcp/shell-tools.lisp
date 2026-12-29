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

(defun run-approved-command (bot tool-name label command command-line)
  "Runs COMMAND-LINE for TOOL-NAME, after checking that BOT may run shell commands and
that the user approves COMMAND, its readable form. A COMMAND-LINE string goes through
the system shell; a list is run directly. LABEL names the interpreter in the returned
report."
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
        (uiop:run-program command-line
                          :directory dir
                          :force-shell (stringp command-line)
                          :output :string
                          :error-output :string
                          :ignore-error-status t)
      (format nil (concatenate 'string
                               "~&[~A Executed]~%"
                               "Command: ~A~%"
                               "Directory: ~A~%"
                               "Exit Code: ~D~@[~%"
                               "STDOUT:~%"
                               "~A~]~@[~%"
                               "STDERR:~%"
                               "~A~]")
              label command (namestring dir) exit-code
              (and (string/= stdout "") stdout)
              (and (string/= stderr "") stderr)))))

(defun command-tool-argument (arguments tool-name)
  "Returns the required command string in ARGUMENTS."
  (normalize-builtin-tool-string-argument (or (mcp-val "command" arguments)
                                              (mcp-val :command arguments))
                                          "command"
                                          tool-name))

(defun execute-shell-tool (bot arguments tool-name)
  "Runs the built-in shell tool."
  (let ((command (command-tool-argument arguments tool-name)))
    (run-approved-command bot tool-name "Shell" command command)))

(defun execute-powershell-tool (bot arguments tool-name)
  "Runs the built-in powershell tool."
  (let ((command (command-tool-argument arguments tool-name)))
    (run-approved-command bot tool-name "PowerShell" command (powershell-command-line command))))

(defun execute-python-tool (bot arguments tool-name)
  "Runs the built-in python tool."
  (multiple-value-bind (foundp value) (builtin-tool-argument arguments "args" :args)
    (let ((args (normalize-builtin-tool-string-sequence-argument foundp value "args" tool-name)))
      (when (endp args)
        (error 'mcp-tool-execution-error
               :tool-name tool-name
               :reason "args must not be empty; interactive Python is not available."))
      (run-approved-command bot tool-name "Python"
                            (uiop:escape-command (cons *python-program* args))
                            (python-command-line args)))))
