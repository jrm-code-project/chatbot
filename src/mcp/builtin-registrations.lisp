;;; -*- Lisp -*-
;;; builtin-registrations.lisp - built-in chatbot tool registrations

(in-package "CHATBOT")

(define-builtin-tool "promptSubordinate" (bot arguments)
  (execute-prompt-subordinate-via-workers-tool bot arguments tool-name))

(define-builtin-tool "spawnMinion" (bot arguments)
  (execute-spawn-minion-via-workers-tool bot arguments tool-name))

(define-builtin-tool "listMinions" (bot arguments)
  (declare (ignore arguments))
  (execute-list-minions-via-workers-tool bot))

(define-builtin-tool "dismissMinion" (bot arguments)
  (execute-dismiss-minion-via-workers-tool bot arguments tool-name))

(define-builtin-tool "webSearch" (bot arguments)
  (execute-web-search-tool bot arguments tool-name))

(define-builtin-tool "hyperspecSearch" (bot arguments)
  (execute-hyperspec-search-tool bot arguments tool-name))

(define-builtin-tool "fetchUrl" (bot arguments)
  (execute-fetch-url-tool bot arguments tool-name))

(define-builtin-tool "getCurrentTime" (bot arguments)
  (execute-get-current-time-tool arguments tool-name))

(define-builtin-tool "convertTime" (bot arguments)
  (execute-convert-time-tool arguments tool-name))

(define-builtin-tool "getTimeAgo" (bot arguments)
  (execute-get-time-ago-tool arguments tool-name))

(define-builtin-tool "sequentialThinking" (bot arguments)
  (execute-sequential-thinking-tool bot arguments tool-name))

(macrolet ((define-knowledge-graph-tools (&rest tools)
             "Registers TOOLS, lists of a tool's name and the function that takes a memory file and the arguments."
             `(progn
                ,@(mapcar (lambda (tool)
                            (destructuring-bind (name function) tool
                              `(define-builtin-tool ,name (bot arguments)
                                 (,function (knowledge-graph-path bot) (join-surrogates arguments) tool-name))))
                          tools))))
  (define-knowledge-graph-tools
    ("create_entities" execute-create-entities-tool)
    ("create_relations" execute-create-relations-tool)
    ("add_observations" execute-add-observations-tool)
    ("delete_entities" execute-delete-entities-tool)
    ("delete_observations" execute-delete-observations-tool)
    ("delete_relations" execute-delete-relations-tool)
    ("search_nodes" execute-search-nodes-tool)
    ("open_nodes" execute-open-nodes-tool)))

(define-builtin-tool "narcPeek" (bot arguments)
  (execute-narc-peek-tool bot arguments tool-name))

(define-builtin-tool "bossPeek" (bot arguments)
  (execute-boss-peek-tool bot arguments tool-name))

(define-builtin-tool "narcType" (bot arguments)
  (execute-narc-type-tool bot arguments tool-name))

(define-builtin-tool "narcChord" (bot arguments)
  (execute-narc-chord-tool bot arguments tool-name))

(define-builtin-tool "narcPress" (bot arguments)
  (execute-narc-press-tool bot arguments tool-name))

(define-builtin-tool "narcRelease" (bot arguments)
  (execute-narc-release-tool bot arguments tool-name))

(define-builtin-tool "narcReleaseAll" (bot arguments)
  (execute-narc-release-all-tool bot arguments tool-name))

(define-builtin-tool "narcRawHid" (bot arguments)
  (execute-narc-raw-hid-tool bot arguments tool-name))

(define-builtin-tool "narcClick" (bot arguments)
  (execute-narc-click-tool bot arguments tool-name))

(define-builtin-tool "narcCalibrate" (bot arguments)
  (execute-narc-calibrate-tool bot arguments tool-name))

(define-builtin-tool "loadTools" (bot arguments)
  "Your tools are loaded. Call the one you need now.")

(define-builtin-tool "queryMemory" (bot arguments)
  (execute-query-memory-tool bot arguments tool-name))

(define-builtin-tool "gitCall" (bot arguments)
  (execute-git-call-tool bot arguments tool-name))

(define-builtin-tool "eval" (bot arguments)
  (execute-eval-tool bot arguments tool-name))

(define-builtin-tool "shell" (bot arguments)
  (execute-shell-tool bot arguments tool-name))

(define-builtin-tool "powershell" (bot arguments)
  (execute-powershell-tool bot arguments tool-name))

(define-builtin-tool "python" (bot arguments)
  (execute-python-tool bot arguments tool-name))

(define-builtin-tool "busybox" (bot arguments)
  (execute-busybox-tool bot arguments tool-name))

(define-builtin-tool "readSamplingParameters" (bot arguments)
  (declare (ignore arguments))
  (execute-read-sampling-parameters-tool bot))

(define-builtin-tool "startAgenticLoop" (bot arguments)
  (execute-start-agentic-loop-tool bot arguments tool-name))

(define-builtin-tool "listAgenticLoops" (bot arguments)
  (declare (ignore bot arguments))
  (execute-list-agentic-loops-tool))

(define-builtin-tool "readAgenticLoop" (bot arguments)
  (declare (ignore bot))
  (execute-read-agentic-loop-tool arguments tool-name))

(define-builtin-tool "abortAgenticLoop" (bot arguments)
  (declare (ignore bot))
  (execute-abort-agentic-loop-tool arguments tool-name))

(define-builtin-tool "resumeAgenticLoop" (bot arguments)
  (declare (ignore bot))
  (execute-resume-agentic-loop-tool arguments tool-name))

(define-builtin-tool "spawnWorker" (bot arguments)
  (execute-spawn-worker-tool bot arguments tool-name))

(define-builtin-tool "listWorkers" (bot arguments)
  (declare (ignore arguments))
  (execute-list-workers-tool bot))

(define-builtin-tool "readWorker" (bot arguments)
  (execute-read-worker-tool bot arguments tool-name))

(define-builtin-tool "promptWorker" (bot arguments)
  (execute-prompt-worker-tool bot arguments tool-name))

(define-builtin-tool "abortWorker" (bot arguments)
  (execute-abort-worker-tool bot arguments tool-name))

(define-builtin-tool "resumeWorker" (bot arguments)
  (execute-resume-worker-tool arguments tool-name))

(define-builtin-tool "setSamplingParameters" (bot arguments)
  (execute-set-sampling-parameters-tool bot arguments tool-name))

(define-builtin-tool "resetSamplingParameters" (bot arguments)
  (declare (ignore arguments))
  (execute-reset-sampling-parameters-tool bot))

(define-builtin-tool "readFileLines" (bot arguments)
  (execute-read-file-lines-tool bot arguments tool-name))

(define-builtin-tool "readSystemInstructions" (bot arguments)
  (declare (ignore arguments))
  (execute-read-system-instructions-tool bot))

(define-builtin-tool "insertSystemInstructionParagraph" (bot arguments)
  (execute-insert-system-instruction-paragraph-tool bot arguments tool-name))

(define-builtin-tool "updateSystemInstructionParagraph" (bot arguments)
  (execute-update-system-instruction-paragraph-tool bot arguments tool-name))

(define-builtin-tool "deleteSystemInstructionParagraph" (bot arguments)
  (execute-delete-system-instruction-paragraph-tool bot arguments tool-name))

(define-builtin-tool "replaceSystemInstructions" (bot arguments)
  (execute-replace-system-instructions-tool bot arguments tool-name))

(define-builtin-tool "directory" (bot arguments)
  (execute-directory-tool bot arguments tool-name))

(define-builtin-tool "writeFile" (bot arguments)
  (execute-write-file-tool bot arguments tool-name))

(define-builtin-tool "editFile" (bot arguments)
  (execute-edit-file-tool bot arguments tool-name))

(define-builtin-tool "deleteFile" (bot arguments)
  (execute-delete-file-tool bot arguments tool-name))

(define-builtin-tool "submitPlan" (bot arguments)
  (execute-submit-plan-tool bot arguments tool-name))

(define-builtin-tool "abortPlan" (bot arguments)
  (execute-abort-plan-tool bot arguments))

(define-builtin-tool "invokePlanner" (bot arguments)
  (execute-invoke-planner-via-workers-tool bot arguments "invokePlanner"))

(define-builtin-tool "loadSkill" (bot arguments)
  (execute-load-skill-tool bot arguments "loadSkill"))
