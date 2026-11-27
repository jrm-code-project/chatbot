;;; tests-persona-wizard.lisp

(in-package "CHATBOT")
(fiveam:in-suite chatbot-suite)

(defun scripted-wizard-ask (answers &optional prompts-cell)
  (lambda (prompt)
    (when prompts-cell (push prompt (car prompts-cell)))
    (if answers
        (pop answers)
        (error "Wizard asked more questions than scripted: ~A" prompt))))

(fiveam:test test-parse-persona-age-never-allows-children
  (fiveam:is (eql 21 (parse-persona-age "21" nil)))
  (fiveam:is (eql 121 (parse-persona-age "121" nil)))
  (fiveam:is (null (parse-persona-age "17" nil)))
  (fiveam:is (null (parse-persona-age "7" t)))
  (fiveam:is (null (parse-persona-age "122" nil)))
  (fiveam:is (eql 5000 (parse-persona-age "5000" t)))
  (fiveam:is (eq :indeterminate (parse-persona-age "Ageless" nil)))
  (fiveam:is (null (parse-persona-age "ancient" nil)))
  (fiveam:is (string= "ancient" (parse-persona-age "ancient" t)))
  (fiveam:signals error (make-persona-spec :name "X" :age 12)))

(fiveam:test test-infer-persona-archetype-and-gender
  (fiveam:is (eq :goth (infer-persona-archetype "a goth chick")))
  (fiveam:is (eq :butler (infer-persona-archetype "a stuffy British butler")))
  (fiveam:is (eq :detective (infer-persona-archetype "a world weary hard-boiled detective")))
  (fiveam:is (eq :female (infer-persona-gender "a goth chick" :goth)))
  (fiveam:is (eq :male (infer-persona-gender "a stuffy British butler" :butler)))
  (fiveam:is (null (infer-persona-archetype "someone nice"))))

(fiveam:test test-persona-wizard-builds-spec-from-defaults-and-branches
  ;; Blank answers accept archetype defaults; alien branch skips education/class questions.
  (let* ((prompts (list nil))
         (spec (persona-wizard
                :seed 1
                :ask-function (scripted-wizard-ask
                               '("Chief" "Zorp" "an alien anthropologist" "roughly 40,000 years"
                                 "" ; gender: nothing inferred -> explicit pick
                                 "nonbinary"
                                 "" "" ; verbosity, sarcasm
                                 "" ; intellect
                                 "" "" "" "" ; temperament, humor, ai stance, ego
                                 "" "" "" "" ; relationship bluntness formality interests
                                 "" "" "" "" ; expressiveness initiative nurturing mannerisms
                                 "" "" ; region era
                                 "" ; swearing
                                 "" ; flirting
                                 "I count my fingers" "")
                               prompts))))
    (fiveam:is (string= "Chief" (get-user-name spec)))
    (fiveam:is (string= "Zorp" (get-name spec)))
    (fiveam:is (string= "roughly 40,000 years" (get-age spec)))
    (fiveam:is (eq :nonbinary (get-gender spec)))
    (fiveam:is (= 0 (get-flirting spec)))
    (fiveam:is (equal '("I count my fingers") (get-quirks spec)))
    (fiveam:is (null (find-if (lambda (p) (search "How educated" p)) (car prompts))))
    (fiveam:is (find-if (lambda (p) (search "Where do they come from" p)) (car prompts)))))

(fiveam:test test-persona-wizard-human-branch-reprompts-and-generates
  (let* ((mock-home (merge-pathnames "mock-home-persona-wizard/" (uiop:default-temporary-directory)))
         (prompts (list nil)))
    (unwind-protect
         (let* ((*user-homedir-pathname-function* (lambda () mock-home))
                (spec (persona-wizard
                       :seed 3 :generate-p t :llm-function #'fake-persona-llm
                       :ask-function (scripted-wizard-ask
                                      '("Boss" "Wizard-Test" "a stuffy British butler"
                                        "15" "70"
                                        "" "" "" "" "" "" "" "" ; verbosity..ego via defaults
                                        "" "" "" "" ; relationship..interests
                                        "" "" "" "" ; expressiveness..mannerisms
                                        "" "" ; region era
                                        "5" ; swearing 5
                                        "9" "3" ; invalid flirt then 3
                                        "2" "" ; quirk 2, no second
                                        "")
                                      prompts))))
           (fiveam:is (eql 70 (get-age spec)))
           (fiveam:is (eq :male (get-gender spec)))
           (fiveam:is (eq :modest (get-ego spec)))
           (fiveam:is (eq :servant (get-relationship spec)))
           (fiveam:is (eq :poker-faced (get-expressiveness spec)))
           (fiveam:is (equal '("addresses the user by title and surname") (get-mannerisms spec)))
           (fiveam:is (eq :formal (get-formality spec)))
           (fiveam:is (equal '("fine tea" "gardening") (get-interests spec)))
           (fiveam:is (search "Shatner" (persona-spec-description (make-persona-spec :name "Bill" :ego :shatner))
                              :test (function char-equal)))
           (fiveam:is (eq :erudite (get-education spec)))
           (fiveam:is (= 5 (get-swearing spec)))
           (fiveam:is (= 3 (get-flirting spec)))
           (fiveam:is (= 1 (length (get-quirks spec))))
           (fiveam:is (probe-file (merge-pathnames ".Personas/Wizard-Test/system-instructions.md" mock-home))))
      (uiop:delete-directory-tree mock-home :validate t :if-does-not-exist :ignore))))

(fiveam:test test-persona-wizard-skips-questions-inferred-from-concept
  (let* ((prompts (list nil))
         (infer-llm (lambda (system user)
                      (declare (ignore system))
                      (cond ((search "Description:" user)
                             "(:gender :female :region \"Seattle\" :ego :bogus :formality :casual :age 12)")
                            (t "- Hums sea shanties when thinking.
- Rates every snack out of ten.
- Refuses to say goodbye."))))
         (spec (persona-wizard
                :seed 1 :llm-function infer-llm :say-function #'identity
                :ask-function (scripted-wizard-ask
                               '("Boss" "Zed" "a 34 year old goth chick"
                                 "" "" "" "" "" "" "" "" ; verbosity..ego
                                 "" "" "" ; relationship..interests (formality inferred)
                                 "" "" "" "" ; expressiveness..mannerisms
                                 "" ; era
                                 "0" "0" "1" "")
                               prompts))))
    (fiveam:is (eql 34 (get-age spec)))
    (fiveam:is (eq :female (get-gender spec)))
    (fiveam:is (eq :casual (get-formality spec)))
    (fiveam:is (string= "Seattle" (get-region spec)))
    (fiveam:is (equal '("Hums sea shanties when thinking.") (get-quirks spec)))
    (fiveam:is (notany (lambda (p) (or (search "How old" p) (search "Where are they from" p)
                                       (search "formal is" p)))
                       (car prompts)))))
