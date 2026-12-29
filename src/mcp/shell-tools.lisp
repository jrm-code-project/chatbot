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

(defun execute-command-tool (bot arguments tool-name label command-line-function)
  "Runs the command in ARGUMENTS for TOOL-NAME, after checking that BOT may run shell
commands and that the user approves. COMMAND-LINE-FUNCTION maps the command string to
what is launched: a string goes through the system shell, a list is run directly.
LABEL names the interpreter in the returned report."
  (unless (chatbot-enable-shell-p bot)
    (error 'mcp-tool-execution-error
           :tool-name tool-name
           :reason (format nil "~A tool is not enabled." label)))
  (let* ((command (normalize-builtin-tool-string-argument
                   (or (mcp-val "command" arguments)
                       (mcp-val :command arguments))
                   "command"
                   tool-name))
         (dir (or (chatbot-scoped-directory bot)
                  (namestring (uiop:getcwd)))))
    (let ((approval (funcall *shell-approval-function* bot command tool-name)))
      (unless (and approval (not (stringp approval)))
        (error 'mcp-tool-execution-error
               :tool-name tool-name
               :reason (tool-approval-denied-reason
                        approval
                        (format nil "~A command execution denied by user." label)))))
    (multiple-value-bind (stdout stderr exit-code)
        (let ((command-line (funcall command-line-function command)))
          (uiop:run-program command-line
                            :directory dir
                            :force-shell (stringp command-line)
                            :output :string
                            :error-output :string
                            :ignore-error-status t))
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

(defun execute-shell-tool (bot arguments tool-name)
  "Runs the built-in shell tool."
  (execute-command-tool bot arguments tool-name "Shell" #'identity))

(defun execute-powershell-tool (bot arguments tool-name)
  "Runs the built-in powershell tool."
  (execute-command-tool bot arguments tool-name "PowerShell" #'powershell-command-line))
