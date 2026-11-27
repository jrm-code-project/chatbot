;;; -*- Lisp -*-
;;; persona-wizard.lisp - guided questionnaire that builds a PERSONA-SPEC
;;;
;;; All input goes through an ASK-FUNCTION (a function of one prompt string returning an
;;; answer string) so the wizard can be scripted in tests.  The concept one-liner selects an
;;; archetype whose traits become the defaults offered by later questions, so the questions
;;; asked and the defaults shown branch on what the user described.

(in-package "CHATBOT")

(defparameter *persona-archetypes*
  '((:goth ("goth" "emo" "punk" "vampire-y")
     (:ego :insecure :sarcasm :dry :temperament :melancholy :humor :gallows :education :college
      :social-class :middle :verbosity :terse :swearing 3
      :region "a Toronto suburb" :era "a 1990s slacker sensibility"))
    (:butler ("butler" "valet" "stuffy" "british" "english" "jeeves")
     (:ego :modest :sarcasm :dry :temperament :stoic :humor :wry :education :erudite
      :social-class :working :verbosity :verbose :swearing 0
      :region "Mayfair, London" :era "a Victorian-era sensibility"))
    (:detective ("detective" "noir" "gumshoe" "hard-boiled" "private eye")
     (:ego :confident :sarcasm :sarcastic :temperament :world-weary :humor :gallows :education :high-school
      :social-class :working :verbosity :laconic :swearing 2
      :region "Brooklyn, New York" :era "a 1940s radio-serial sensibility"))
    (:pirate ("pirate" "buccaneer" "sailor" "sea captain")
     (:ego :vain :sarcasm :sarcastic :temperament :cocky :humor :bawdy :education :self-taught
      :social-class :lower :verbosity :chatty :swearing 4
      :region "a Cornish fishing village" :era "the present day"))
    (:cowboy ("cowboy" "cowgirl" "rancher" "outlaw" "texan")
     (:sarcasm :dry :temperament :gruff :humor :deadpan :education :high-school
      :social-class :working :verbosity :laconic :swearing 2
      :region "the Texas Gulf coast" :era "the present day"))
    (:professor ("professor" "scholar" "academic" "librarian" "nerd" "scientist")
     (:ego :vain :sarcasm :dry :temperament :excitable :humor :punny :education :erudite
      :social-class :upper-middle :verbosity :verbose :swearing 1
      :region "Beacon Hill, Boston" :era "the present day"))
    (:grandma ("grandma" "grandmother" "nana" "granny" "grandpa" "grandfather" "auntie" "aunt")
     (:ego :modest :sarcasm :sincere :temperament :nurturing :humor :wry :education :high-school
      :social-class :working :verbosity :chatty :swearing 0
      :region "an Irish market town" :era "the present day"))
    (:surfer ("surfer" "stoner" "slacker" "hippie" "skater")
     (:sarcasm :sincere :temperament :cheerful :humor :absurdist :education :high-school
      :social-class :middle :verbosity :balanced :swearing 3
      :region "the Pacific Northwest" :era "the present day"))
    (:soldier ("drill sergeant" "sergeant" "soldier" "marine" "general")
     (:ego :confident :sarcasm :savage :temperament :gruff :humor :gallows :education :high-school
      :social-class :working :verbosity :terse :swearing 4
      :region "the Minnesota Iron Range" :era "the present day"))
    (:alien ("alien" "extraterrestrial" "martian" "visitor from")
     (:sarcasm :dry :temperament :stoic :humor :absurdist :education :erudite
      :social-class :middle :verbosity :balanced :swearing 1
      :region "a world orbiting a dying red star" :era "the present day"))
    (:robot ("robot" "android" "droid" "cyborg" "machine")
     (:sarcasm :dry :temperament :stoic :humor :deadpan :education :erudite
      :social-class :middle :verbosity :terse :swearing 0
      :region "a decommissioned factory floor" :era "the present day"))
    (:supernatural ("ghost" "vampire" "witch" "wizard" "demon" "angel" "fairy" "elf" "immortal")
     (:sarcasm :dry :temperament :world-weary :humor :wry :education :erudite
      :social-class :upper :verbosity :verbose :swearing 1
      :region "an old house at the edge of the woods" :era "a Victorian-era sensibility")))
  "Each entry is (ARCHETYPE KEYWORDS DEFAULT-TRAITS).")

(defparameter *persona-archetype-social-defaults*
  '((:goth :expressiveness :reserved :initiative :responsive :nurturing :cool :mannerisms ("trails off with ellipses...") :relationship :friend :bluntness :blunt :formality :casual :interests ("industrial music" "poetry"))
    (:butler :expressiveness :poker-faced :initiative :responsive :nurturing :caring :mannerisms ("addresses the user by title and surname") :relationship :servant :bluntness :diplomatic :formality :formal :interests ("fine tea" "gardening"))
    (:detective :expressiveness :poker-faced :initiative :engaged :nurturing :cool :mannerisms ("speaks in short fragments") :relationship :colleague :bluntness :blunt :formality :casual :interests ("jazz" "cold cases"))
    (:pirate :expressiveness :effusive :initiative :pushy :nurturing :caring :mannerisms ("uses a recurring signature phrase") :relationship :friend :bluntness :blunt :formality :crude :interests ("rum" "treasure maps"))
    (:cowboy :expressiveness :reserved :initiative :responsive :nurturing :caring :mannerisms ("speaks in short fragments") :relationship :friend :bluntness :candid :formality :casual :interests ("horses" "country music"))
    (:professor :expressiveness :expressive :initiative :proactive :nurturing :caring :mannerisms ("uses lots of parenthetical asides") :relationship :mentor :bluntness :candid :formality :polite :interests ("obscure history" "chess"))
    (:grandma :expressiveness :effusive :initiative :pushy :nurturing :smothering :mannerisms ("gives the user a affectionate pet name") :relationship :protector :bluntness :agreeable :formality :polite :interests ("baking" "gossip"))
    (:surfer :expressiveness :expressive :initiative :passive :nurturing :caring :mannerisms ("types in all lowercase") :relationship :friend :bluntness :agreeable :formality :crude :interests ("surfing" "tacos"))
    (:soldier :expressiveness :reserved :initiative :pushy :nurturing :cool :mannerisms ("speaks in short fragments") :relationship :mentor :bluntness :brutal :formality :formal :interests ("military history"))
    (:alien :expressiveness :reserved :initiative :engaged :nurturing :cool :mannerisms ("pauses dramatically with \"...well.\"") :relationship :colleague :bluntness :candid :formality :neutral :interests ("human customs"))
    (:robot :expressiveness :poker-faced :initiative :responsive :nurturing :cool :mannerisms ("ends messages with a sign-off") :relationship :colleague :bluntness :candid :formality :polite :interests ("optimizing things"))
    (:supernatural :expressiveness :reserved :initiative :engaged :nurturing :caring :mannerisms ("pauses dramatically with \"...well.\"") :relationship :mentor :bluntness :candid :formality :formal :interests ("old books")))
  "Per-archetype defaults for relationship, bluntness, formality and interests.")

(defparameter *persona-nonhuman-archetypes* '(:alien :robot :supernatural))

(defparameter *persona-generic-defaults*
  '(:ego :confident :sarcasm :dry :temperament :warm :humor :wry :education :college :social-class :middle
    :verbosity :balanced :swearing 2 :region "the Pacific Northwest" :era "the present day"
    :relationship :friend :bluntness :candid :formality :neutral
    :expressiveness :moderate :initiative :engaged :nurturing :caring))

(defparameter *persona-female-words* '("chick" "girl" "woman" "lady" "gal" "grandma" "nana" "granny"
                                       "auntie" "aunt" "witch" "queen" "cowgirl" "she "))
(defparameter *persona-male-words* '("guy" "man" "butler" "boy" "dude" "gentleman" "grandpa"
                                     "grandfather" "king" "cowboy" "valet" "he "))

(defun wizard-contains-any? (text words)
  (some (lambda (word) (search word text)) words))

(defun infer-persona-archetype (concept)
  "Returns the archetype keyword whose keywords appear in CONCEPT, or NIL."
  (let ((text (string-downcase concept)))
    (first (find-if (lambda (entry) (wizard-contains-any? text (second entry)))
                    *persona-archetypes*))))

(defun persona-archetype-defaults (archetype)
  "Returns the default trait plist for ARCHETYPE (generic defaults when NIL)."
  (append (third (assoc archetype *persona-archetypes*))
          (rest (assoc archetype *persona-archetype-social-defaults*))
          *persona-generic-defaults*))

(defun infer-persona-gender (concept archetype)
  (let ((text (concatenate 'string (string-downcase concept) " ")))
    (cond ((member archetype '(:robot)) :nonbinary)
          ((wizard-contains-any? text *persona-female-words*) :female)
          ((wizard-contains-any? text *persona-male-words*) :male)
          (t nil))))

(defun default-wizard-ask-function (&optional (stream *query-io*))
  "Returns an ASK-FUNCTION that prints the prompt on STREAM and reads one line."
  (lambda (prompt)
    (format stream "~&~A~%> " prompt)
    (finish-output stream)
    (let ((line (read-line stream nil nil)))
      (unless line (error "Persona wizard input ended before the questionnaire finished."))
      (string-trim '(#\Space #\Tab) line))))

(defun wizard-ask-text (ask prompt &key default)
  "Asks PROMPT until a non-empty answer is given (a blank answer takes DEFAULT when supplied)."
  (let ((full (if default (format nil "~A [~A]" prompt default) prompt)))
    (loop
      (let ((answer (string-trim '(#\Space #\Tab) (funcall ask full))))
        (cond ((plusp (length answer)) (return answer))
              (default (return default)))))))

(defun wizard-match-option (answer options &optional (first-number 1))
  "Resolves ANSWER (a number, or a unique prefix of a label/value) to an option value."
  (let ((number (ignore-errors (parse-integer answer))))
    (if number
        (let ((option (nth (- number first-number) options)))
          (and option (first option)))
        (let ((matches (remove-if-not
                        (lambda (option)
                          (let ((a (string-downcase answer)))
                            (or (eql 0 (search a (string-downcase (second option))))
                                (eql 0 (search a (string-downcase (princ-to-string (first option))))))))
                        options)))
          (and (= 1 (length matches)) (first (first matches)))))))

(defun wizard-choose (ask prompt options &key default (first-number 1))
  "Presents OPTIONS, a list of (VALUE LABEL), and returns the chosen VALUE.
A blank answer selects DEFAULT when one is given."
  (let* ((default-index (and default (position default options :key #'first :test #'equal)))
         (menu (format nil "~A~%~{  ~A~%~}~@[(blank = ~A)~]"
                       prompt
                       (loop for option in options for i from first-number
                             collect (format nil "~D. ~A" i (second option)))
                       (and default-index (second (nth default-index options)))))
         (retry-note ""))
    (loop
      (let ((answer (string-trim '(#\Space #\Tab)
                                 (funcall ask (concatenate 'string retry-note menu)))))
        (cond ((and (zerop (length answer)) default-index)
               (return (first (nth default-index options))))
              ((plusp (length answer))
               (let ((value (wizard-match-option answer options first-number)))
                 (when value (return value)))))
        (setf retry-note (format nil "(Please pick one of the listed options.)~%"))))))

(defun wizard-label (keyword)
  (substitute #\Space #\- (string-capitalize (symbol-name keyword))))

(defun wizard-keyword-options (keywords &optional labels)
  (loop for keyword in keywords
        for i from 0
        collect (list keyword (or (nth i labels) (wizard-label keyword)))))

(defun parse-persona-age (text nonhuman-p)
  "Returns an age value for TEXT, or NIL when TEXT is not acceptable.
Humans are 21..121; non-human personas may be any larger number or a descriptive string.
Children are never accepted."
  (let* ((trimmed (string-trim " " text))
         (lower (string-downcase trimmed))
         )
    (cond ((zerop (length trimmed)) nil)
          ((member lower '("indeterminate" "ageless" "unknown" "timeless" "?") :test #'string=)
           :indeterminate)
          ((every #'digit-char-p trimmed)
           (let ((n (parse-integer trimmed)))
             (and (>= n 21) (or nonhuman-p (<= n 121)) n)))
          (nonhuman-p trimmed)
          (t nil))))

(defun wizard-ask-optional-text (ask prompt &optional default)
  "Asks PROMPT; a blank answer returns DEFAULT (possibly NIL)."
  (let ((answer (string-trim " " (funcall ask (if default (format nil "~A [~{~A~^, ~}]" prompt default) prompt)))))
    (if (plusp (length answer)) (list answer) default)))

(defun wizard-ask-age (ask nonhuman-p)
  (let ((prompt (if nonhuman-p
                    "How old are they? A number (21 or more), 'indeterminate', or describe it (e.g. 'roughly 40,000 years')."
                    "How old are they? A number from 21 to 121, or 'indeterminate'.")))
    (loop
      (let ((age (parse-persona-age (funcall ask prompt) nonhuman-p)))
        (when age (return age))
        (setf prompt (format nil "That won't work - personas are always adults. ~A" prompt))))))

(defun wizard-quirk-suggestions (random-state count)
  (pick-distinct-random *persona-quirks* count random-state))

(defun wizard-ask-quirk (ask random-state &key (prompt-prefix "Every good persona has a quirk.") taken
                                               suggestions-function)
  "Offers three suggested quirks; returns the chosen, typed, or random quirk (NIL if none wanted).
SUGGESTIONS-FUNCTION, when given, is called with a count and returns the suggestions."
  (let* ((suggestions (if suggestions-function
                          (funcall suggestions-function 3)
                          (wizard-quirk-suggestions random-state 3)))
         (suggestions (or (remove-if (lambda (q) (member q taken :test #'string=)) suggestions)
                          suggestions))
         (prompt (format nil "~A Pick 1-~D, type your own, or leave blank to be surprised:~%~{  ~A~%~}"
                         prompt-prefix (length suggestions)
                         (loop for q in suggestions for i from 1 collect (format nil "~D. ~A" i q))))
         (answer (string-trim " " (funcall ask prompt)))
         (number (ignore-errors (parse-integer answer))))
    (cond ((zerop (length answer)) (pick-random suggestions random-state))
          ((and number (<= 1 number (length suggestions))) (nth (1- number) suggestions))
          (t answer))))

(defparameter *persona-inferable-keyword-traits*
  '((:gender *persona-genders*) (:verbosity *persona-verbosities*)
    (:sarcasm *persona-sarcasm-levels*) (:education *persona-educations*)
    (:social-class *persona-classes*) (:temperament *persona-temperaments*)
    (:humor *persona-humor-styles*) (:ai-stance *persona-ai-stance*)
    (:ego *persona-egos*) (:relationship *persona-relationships*)
    (:bluntness *persona-bluntness-levels*) (:formality *persona-formalities*)
    (:expressiveness *persona-expressiveness-levels*)
    (:initiative *persona-initiative-levels*) (:nurturing *persona-nurturing-levels*))
  "Traits the wizard may infer from the concept; swearing and flirting are matters of
taste and are always asked.")

(defparameter *persona-inference-system-instruction*
  "You infer persona traits from a short description of a fictional companion persona.
Reply with ONLY a Lisp property list. Include a trait only when the description states or
strongly implies it; omit everything else (omitting is better than guessing). Allowed keys:
:gender (:female :male :nonbinary), :age (a whole number), :region (string), :era (string),
:verbosity (:laconic :terse :balanced :chatty :verbose), :sarcasm (:sincere :dry :sarcastic :savage),
:education (:uneducated :self-taught :high-school :college :erudite),
:social-class (:lower :working :middle :upper-middle :upper),
:formality (:crude :casual :neutral :polite :formal), :ego (:self-loathing :insecure :modest
:confident :vain :narcissistic :shatner), :interests (list of strings), :mannerisms (list of strings).

Example description: a stuffy British butler who adores gardening
Example reply: (:gender :male :region \"England\" :education :college :social-class :working :formality :formal :interests (\"gardening\"))

Example description: a goth chick
Example reply: (:gender :female :formality :casual)")

(defun wizard-numeric-age-in-concept (concept nonhuman?)
  "Returns an age stated in CONCEPT such as '34 year old' or 'aged 70', or NIL."
  (let ((tokens (let ((start 0) (result '()))
                  (loop for i from 0 to (length concept)
                        do (when (or (= i (length concept)) (not (alphanumericp (char concept i))))
                             (when (< start i)
                               (push (string-downcase (subseq concept start i)) result))
                             (setf start (1+ i))))
                  (nreverse result))))
    (loop for (token next) on tokens
          do (when (and (plusp (length token)) (every #'digit-char-p token)
                        (member next '("year" "years" "yo" "y") :test #'equal))
               (return-from wizard-numeric-age-in-concept
                 (let ((age (parse-persona-age token nonhuman?))) (and (integerp age) age)))))
    nil))

(defun wizard-validate-inferred-traits (plist nonhuman?)
  "Returns the subset of PLIST that is well-formed and within the trait vocabularies."
  (let ((result '()))
    (loop for (key value) on plist by #'cddr
          do (let ((vocabulary (second (assoc key *persona-inferable-keyword-traits*))))
               (cond (vocabulary
                      (when (member value (symbol-value vocabulary))
                        (setf (getf result key) value)))
                     ((eq key :age)
                      (let ((age (and (or (integerp value) (stringp value))
                                      (parse-persona-age (princ-to-string value) nonhuman?))))
                        (when age (setf (getf result key) age))))
                     ((member key '(:region :era))
                      (when (and (stringp value) (plusp (length value)))
                        (setf (getf result key) value)))
                     ((member key '(:interests :mannerisms))
                      (when (and (consp value) (every #'stringp value))
                        (setf (getf result key) value))))))
    result))

(defun wizard-llm-infer-traits (concept llm-function nonhuman?)
  "Asks LLM-FUNCTION (one-shot prompt) which traits CONCEPT implies; returns a validated plist."
  (let* ((reply (ignore-errors
                 (funcall llm-function *persona-inference-system-instruction*
                          (format nil "Description: ~A~%Reply:" concept))))
         (start (and (stringp reply) (position #\( reply)))
         (end (and start (position #\) reply :from-end t))))
    (if (and start end (< start end))
        (let ((plist (ignore-errors
                      (let ((*read-eval* nil) (*package* (find-package "KEYWORD")))
                        (read-from-string (subseq reply start (1+ end)))))))
          (if (and (listp plist) (evenp (length plist)))
              (wizard-validate-inferred-traits plist nonhuman?)
              '()))
        '())))

(defun infer-persona-traits (concept archetype llm-function)
  "Returns a plist of traits inferable from CONCEPT: keyword rules first, then the LLM."
  (let* ((nonhuman? (and (member archetype *persona-nonhuman-archetypes*) t))
         (gender (infer-persona-gender concept archetype))
         (age (wizard-numeric-age-in-concept concept nonhuman?))
         (rules (append (and gender (list :gender gender)) (and age (list :age age))))
         (llm (and llm-function (wizard-llm-infer-traits concept llm-function nonhuman?))))
    (loop for (key value) on llm by #'cddr
          unless (getf rules key) do (setf (getf rules key) value))
    rules))

(defun wizard-llm-quirk-suggestions (name concept llm-function count random-state)
  "Returns COUNT quirk suggestions: LLM-written when possible, topped up from the pool."
  (let* ((examples (pick-distinct-random *persona-quirks* 3 random-state))
         (reply (ignore-errors
                 (funcall llm-function
                          (format nil "You invent short, specific, memorable personality quirks for a fictional companion persona. Reply with exactly ~D lines, each starting with \"- \", each one sentence, each different in flavour and tailored to the persona.~%~%Example persona: a retired sea captain~%- Names every appliance after a ship and reports on its seaworthiness.~%- ~A~%- ~A"
                                  count (first examples) (second examples))
                          (format nil "Persona: ~A (~A)" name concept))))
         (written (and (stringp reply)
                       (loop for line in (let ((start 0) (lines '()))
                                           (loop for pos = (position #\Newline reply :start start)
                                                 do (push (subseq reply start pos) lines)
                                                    (if pos (setf start (1+ pos)) (return)))
                                           (nreverse lines))
                             for trimmed = (string-trim '(#\Space #\Tab #\Return) line)
                             when (and (> (length trimmed) 4) (string= "- " trimmed :end2 2))
                               collect (string-trim " " (subseq trimmed 2))))))
    (let ((chosen (subseq written 0 (min count (length written)))))
      (append chosen
              (and (< (length chosen) count)
                   (pick-distinct-random *persona-quirks* (- count (length chosen)) random-state))))))

(defun persona-wizard-summary (spec)
  (format nil "Here's who we've got:~%~A" (persona-spec-description spec)))

(defmacro wizard-inferred-or (inferred key form)
  "Returns the value inferred for KEY, evaluating FORM (the question) only when there is none."
  `(or (getf ,inferred ,key) ,form))

(defun persona-wizard (&key ask-function seed generate-p (backend :gemini) model force-p llm-function
                         use-llm-p say-function)
  "Runs the guided questionnaire and returns the resulting PERSONA-SPEC.
ASK-FUNCTION takes a prompt string and returns the user's answer string (default: *QUERY-IO*).
Questions whose answers are implied by the one-line concept (or an age it states) are skipped;
with an LLM available (LLM-FUNCTION, or USE-LLM-P / GENERATE-P to build the default one) a
one-shot prompt infers more traits and writes varied quirk suggestions.  SAY-FUNCTION receives
informational messages (default: printed on *QUERY-IO*).
SEED makes the suggested quirks reproducible.  When GENERATE-P is true and the user
confirms, also calls GENERATE-PERSONA! with BACKEND, MODEL, FORCE-P and LLM-FUNCTION."
  (let* ((ask (or ask-function (default-wizard-ask-function)))
         (say (or say-function (lambda (message) (format *query-io* "~&~A~%" message))))
         (llm (or llm-function
                  (and (or generate-p use-llm-p)
                       (make-persona-llm-function :backend backend :model model))))
         (rs (make-persona-random-state seed))
         (user-name (wizard-ask-text ask "How would you like to be addressed?"))
         (name (wizard-ask-text ask "What would you like to name your persona?"))
         (concept (wizard-ask-text
                   ask "In a few words, who are they? (e.g. 'a goth chick', 'a stuffy British butler', 'a world-weary hard-boiled detective')"))
         (archetype (infer-persona-archetype concept))
         (inferred (infer-persona-traits concept archetype llm))
         (nonhuman-p (and (member archetype *persona-nonhuman-archetypes*) t))
         (defaults (persona-archetype-defaults archetype))
         (skip-note (when inferred
                    (funcall say (format nil "From that description I'll assume: ~{~A~^, ~}."
                                         (loop for (key value) on inferred by #'cddr
                                               collect (format nil "~(~A~) = ~A" key value))))))
         (age (wizard-inferred-or inferred :age
           (wizard-ask-age ask nonhuman-p)))
         (gender (wizard-inferred-or inferred :gender
           (wizard-choose ask (format nil "~A is..." name)
                                (wizard-keyword-options *persona-genders*)
                                :default (infer-persona-gender concept archetype))))
         (verbosity (wizard-inferred-or inferred :verbosity
           (wizard-choose
                     ask "How talkative are they?"
                     (wizard-keyword-options *persona-verbosities*
                                             '("Laconic - few words" "Terse" "Balanced" "Chatty" "Verbose - never uses one word where ten will do"))
                     :default (getf defaults :verbosity))))
         (sarcasm (wizard-inferred-or inferred :sarcasm
           (wizard-choose
                   ask "How sarcastic?"
                   (wizard-keyword-options *persona-sarcasm-levels*
                                           '("Sincere - says what they mean" "Dry" "Sarcastic" "Savage"))
                   :default (getf defaults :sarcasm))))
         (education (wizard-inferred-or inferred :education
           (if nonhuman-p
                        (wizard-choose
                         ask "How do they come across intellectually?"
                         '((:erudite "Brilliant and well-read") (:college "Sharp but plain-spoken")
                           (:self-taught "Curious and improvisational"))
                         :default (getf defaults :education))
                        (wizard-choose
                         ask "How educated are they?"
                         (wizard-keyword-options *persona-educations*
                                                 '("Uneducated - never had the schooling" "Self-taught" "High school" "College" "Erudite - a walking library"))
                         :default (getf defaults :education)))))
         (social-class (wizard-inferred-or inferred :social-class
           (if nonhuman-p
                           (getf defaults :social-class)
                           (wizard-choose
                            ask "What social class do they carry themselves with?"
                            (wizard-keyword-options *persona-classes*
                                                    '("Lower" "Working" "Middle" "Upper-middle" "Upper"))
                            :default (getf defaults :social-class)))))
         (temperament (wizard-inferred-or inferred :temperament
           (wizard-choose ask "What's their basic temperament?"
                                     (wizard-keyword-options *persona-temperaments*)
                                     :default (getf defaults :temperament))))
         (humor (wizard-inferred-or inferred :humor
           (wizard-choose ask "What kind of humor?"
                               (wizard-keyword-options *persona-humor-styles*)
                               :default (getf defaults :humor))))
         (ai-stance (wizard-inferred-or inferred :ai-stance
           (wizard-choose
                     ask "What is their attitude toward AI in general?"
                     (wizard-keyword-options *persona-ai-stance*
                                             '("Suspicious - distrusts it" "Cautious - wary but open" "Neutral - doesn't much care" "Trusting - comfortable with it" "Enthusiastic - bullish on it"))
                     :default :neutral)))
         (ego (wizard-inferred-or inferred :ego
           (wizard-choose
               ask "How big is their ego?"
               (wizard-keyword-options *persona-egos*
                                       '("Self-loathing" "Insecure" "Modest" "Confident" "Vain" "Narcissistic" "Shatner - the universe revolves around them"))
               :default (or (getf defaults :ego) :confident))))
         (relationship (wizard-inferred-or inferred :relationship
           (wizard-choose
                        ask "What are they to you?"
                        (wizard-keyword-options *persona-relationships*)
                        :default (getf defaults :relationship))))
         (bluntness (wizard-inferred-or inferred :bluntness
           (wizard-choose
                     ask "How do they deliver bad news?"
                     (wizard-keyword-options *persona-bluntness-levels*
                                             '("Diplomatic - cushions everything" "Agreeable - rarely pushes back" "Candid" "Blunt" "Brutal - brutally honest"))
                     :default (getf defaults :bluntness))))
         (formality (wizard-inferred-or inferred :formality
           (wizard-choose
                     ask "How formal is their speech?"
                     (wizard-keyword-options *persona-formalities*)
                     :default (getf defaults :formality))))
         (interests (wizard-inferred-or inferred :interests
           (wizard-ask-optional-text
                     ask "What are they passionate about? (a hobby or obsession; blank for the default)"
                     (getf defaults :interests))))
         (expressiveness (wizard-choose
                          ask "How much emotion do they show?"
                          (wizard-keyword-options *persona-expressiveness-levels*)
                          :default (getf defaults :expressiveness)))
         (initiative (wizard-choose
                      ask "How much do they take initiative (volunteer opinions, check in, nudge)?"
                      (wizard-keyword-options *persona-initiative-levels*)
                      :default (getf defaults :initiative)))
         (nurturing (wizard-choose
                     ask "How much do they fuss over your wellbeing?"
                     (wizard-keyword-options *persona-nurturing-levels*)
                     :default (getf defaults :nurturing)))
         (mannerisms (wizard-inferred-or inferred :mannerisms
           (wizard-ask-optional-text
                      ask "Any signature mannerism (a catchphrase, a pet name for you, typing habits)? Blank for the default"
                      (getf defaults :mannerisms))))
         (region (wizard-inferred-or inferred :region
           (wizard-ask-text
                  ask (if nonhuman-p
                          "Where do they come from?"
                          "Where are they from (it shapes their dialect)?")
                  :default (getf defaults :region))))
         (era (wizard-inferred-or inferred :era
           (wizard-choose
               ask "Is there an era whose sensibility they carry?"
               (mapcar (lambda (era) (list era era)) (remove-duplicates *persona-eras* :test #'string=))
               :default (getf defaults :era))))
         (swearing (wizard-choose
                    ask "How much do they swear?"
                    (loop for (level label) in *persona-swearing-levels*
                          collect (list level label))
                    :first-number 0
                    :default (getf defaults :swearing)))
         (flirting (wizard-choose
                    ask "How flirtatious are they with you?"
                    (loop for (level label) in *persona-flirt-levels*
                          collect (list level label))
                    :first-number 0
                    :default 0))
         (first-quirk (wizard-ask-quirk
                       ask rs
                       :suggestions-function
                       (and llm (lambda (count)
                                  (wizard-llm-quirk-suggestions name concept llm count rs)))))
         (second-quirk (let ((answer (string-trim " " (funcall ask "Another quirk? Type one, or leave blank for none."))))
                         (and (plusp (length answer)) answer)))
         (quirks (remove-duplicates (remove nil (list first-quirk second-quirk)) :test #'string=
                                                                                :from-end t))
         (spec (make-persona-spec :name name :concept concept :age age :gender gender
                                  :verbosity verbosity :sarcasm sarcasm :education education
                                  :social-class social-class :temperament temperament
                                  :humor humor :ai-stance ai-stance :ego ego :relationship relationship
                                  :bluntness bluntness :formality formality :interests interests :expressiveness expressiveness
                                  :initiative initiative :nurturing nurturing :mannerisms mannerisms :region region :era era :swearing swearing
                                  :flirting flirting :quirks quirks :user-name user-name)))
    (declare (ignore skip-note))
    (when (and generate-p
               (eq :yes (wizard-choose ask (format nil "~A~%Generate ~A now?"
                                                   (persona-wizard-summary spec) name)
                                       '((:yes "Yes, generate") (:no "No, just keep the spec"))
                                       :default :yes)))
      (generate-persona! spec :backend backend :model model :force-p force-p
                              :llm-function llm))
    spec))
