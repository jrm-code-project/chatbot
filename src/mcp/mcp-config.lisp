;;; -*- Lisp -*-
;;; mcp-config.lisp - MCP configuration discovery and definition loading

(in-package "CHATBOT")

(defun get-mcp-config-paths ()
  "Returns a list of candidate paths to the MCP configuration file."
  (let ((configured-path (current-mcp-config-path)))
    (if configured-path
        (list configured-path)
        (let* ((config-home (uiop:xdg-config-home))
               (paths (list (merge-pathnames "mcp/mcp.lisp" config-home))))
          (when (uiop:os-windows-p)
            (push (merge-pathnames "mcp/mcp.lisp" (uiop:pathname-parent-directory-pathname config-home))
                  paths))
          (nreverse paths)))))

(defun get-mcp-config-path ()
  "Returns the path to the MCP configuration file that exists, or the primary candidate."
  (let ((paths (get-mcp-config-paths)))
    (or (find-if #'probe-file paths)
        (car paths))))

(defun default-read-mcp-config ()
  "Reads and parses the MCP s-expression configuration file from candidate paths."
  (let ((paths (get-mcp-config-paths)))
    (dolist (path paths nil)
      (when (probe-file path)
        (handler-case
            (return-from default-read-mcp-config
              (with-open-file (stream path :direction :input)
                (read stream nil nil)))
          (error (e)
            (format *error-output* "Error reading MCP configuration from ~A: ~A~%" path e)))))))

(defun read-mcp-config ()
  "Reads MCP configuration, honoring the configured test seam when present."
  (if *read-mcp-config-function*
      (funcall *read-mcp-config-function*)
      (default-read-mcp-config)))

(defun parse-mcp-server-def (srv-raw)
  "Parses a raw server definition from the configuration file.
Supports two formats:
1. Standard plist format: (:name \"name\" :command \"command\" :args (\"args\"))
2. Custom nested list format: (\"name\" (:command \"command\") (:args \"args\"...))"
  (cond
    ((and (listp srv-raw) (keywordp (car srv-raw)))
     (let ((name (safe-getf srv-raw :name))
           (command (safe-getf srv-raw :command))
           (args (safe-getf srv-raw :args))
           (required-p (safe-getf srv-raw :required))
           (environment (safe-getf srv-raw :env))
           (system-instruction (safe-getf srv-raw :system-instruction)))
       (values name
               command
               (cond
                 ((null args) nil)
                 ((listp args) args)
                 (t (list args)))
               required-p
               environment
               system-instruction)))
    ((and (listp srv-raw) (stringp (car srv-raw)))
     (let* ((name (car srv-raw))
            (body (cdr srv-raw))
            (cmd-entry (assoc :command body))
            (args-entry (assoc :args body))
            (required-entry (assoc :required body))
            (env-entry (assoc :env body))
            (system-instruction-entry (assoc :system-instruction body))
            (command (and cmd-entry (cadr cmd-entry)))
            (args (and args-entry (cdr args-entry)))
            (required-p (and required-entry (cadr required-entry)))
            (environment (and env-entry (cdr env-entry)))
            (system-instruction (and system-instruction-entry (cadr system-instruction-entry))))
       (values name command args required-p environment system-instruction)))
    (t (values nil nil nil nil nil nil))))

(defun mcp-config-server-definitions (config)
  "Returns the raw MCP server definitions from CONFIG."
  (cond
    ((null config) nil)
    ((and (consp config)
          (consp (car config))
          (eq (car (car config)) :mcp-servers))
     (cdr (car config)))
    (t config)))
