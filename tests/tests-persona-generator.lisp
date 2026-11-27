;;; tests-persona-generator.lisp

(in-package "CHATBOT")
(fiveam:in-suite chatbot-suite)

(defun fake-persona-llm (system-instruction user-prompt)
  (declare (ignore system-instruction))
  (format nil "- Generated body for a section, fairly long text. ~A" (length user-prompt)))

(fiveam:test test-random-persona-spec-is-seeded-and-honors-overrides
  (let ((a (random-persona-spec :seed 42))
        (b (random-persona-spec :seed 42))
        (c (random-persona-spec :seed 7 :swearing 5 :flirting 3 :gender :male :name "Gus")))
    (fiveam:is (string= (persona-spec-description a) (persona-spec-description b)))
    (fiveam:is (= 0 (get-flirting a)))
    (fiveam:is (= 5 (get-swearing c)))
    (fiveam:is (= 3 (get-flirting c)))
    (fiveam:is (eq :male (get-gender c)))
    (fiveam:is (string= "Gus" (get-name c)))))

(fiveam:test test-make-persona-spec-rejects-invalid-traits
  (fiveam:signals error (make-persona-spec :name "X" :swearing 6))
  (fiveam:signals error (make-persona-spec :name "X" :flirting 4))
  (fiveam:signals error (make-persona-spec :name "X" :gender :robot))
  (fiveam:signals error (make-persona-spec :name "")))

(fiveam:test test-validate-persona-section-text-enforces-swearing-level
  (let ((clean (make-persona-spec :name "Pat" :swearing 0))
        (salty (make-persona-spec :name "Sal" :swearing 5))
        (text "This is a long enough section that says: well shit, that is bad."))
    (fiveam:is (validate-persona-section-text clean text))
    (fiveam:is (null (validate-persona-section-text salty text)))))

(fiveam:test test-generate-persona-section-retries-with-feedback
  (let* ((spec (make-persona-spec :name "Pat" :swearing 0))
         (calls 0)
         (result (generate-persona-section
                  spec :who-you-are
                  (lambda (system prompt)
                    (declare (ignore system))
                    (incf calls)
                    (if (= calls 1)
                        "```
## Who You Are
Well shit, this one swears like a sailor.
```"
                        (progn
                          (fiveam:is (search "rejected" prompt))
                          "- A perfectly polite persona who never swears at all."))))))
    (fiveam:is (= 2 calls))
    (fiveam:is (string= "- A perfectly polite persona who never swears at all." result))))

(fiveam:test test-build-generated-persona-instructions-includes-fixed-boundaries
  (let* ((spec (make-persona-spec :name "Pat" :swearing 0 :flirting 3 :user-name "Chief"))
         (text (build-generated-persona-instructions spec #'fake-persona-llm)))
    (fiveam:is (search "# Pat - Persona System Prompt" text))
    (fiveam:is (search "Oh Sugar!" text))
    (fiveam:is (search "beyond second base" text))
    (fiveam:is (search "Never break character" text))
    (fiveam:is (search "you know you are an AI, not a human" text))
    (fiveam:is (search "\"Chief\"" text))
    (fiveam:is (search "## Voice and Verbal Style" text))))

(fiveam:test test-generate-persona-writes-files-and-refuses-overwrite
  (let* ((mock-home (merge-pathnames "mock-home-persona-generator/" (uiop:default-temporary-directory)))
         (spec (make-persona-spec :name "Gen-Test")))
    (unwind-protect
         (let ((*user-homedir-pathname-function* (lambda () mock-home)))
           (let ((directory (generate-persona! spec :llm-function #'fake-persona-llm)))
             (fiveam:is (probe-file (merge-pathnames "system-instructions.md" directory)))
             (fiveam:is (probe-file (merge-pathnames "config.lisp" directory))))
           (fiveam:signals error (generate-persona! spec :llm-function #'fake-persona-llm))
           (fiveam:finishes (generate-persona! spec :llm-function #'fake-persona-llm :force-p t)))
      (uiop:delete-directory-tree mock-home :validate t :if-does-not-exist :ignore))))
