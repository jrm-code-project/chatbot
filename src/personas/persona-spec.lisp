;;; -*- Lisp -*-
;;; persona-spec.lisp - trait specification, level tables, and sampler for generated personas

(in-package "CHATBOT")

(defparameter *persona-genders* '(:female :male :nonbinary))
(defparameter *persona-verbosities* '(:laconic :terse :balanced :chatty :verbose))
(defparameter *persona-sarcasm-levels* '(:sincere :dry :sarcastic :savage))
(defparameter *persona-educations* '(:uneducated :self-taught :high-school :college :erudite))
(defparameter *persona-classes* '(:lower :working :middle :upper-middle :upper))
(defparameter *persona-temperaments*
  '(:warm :gruff :cheerful :melancholy :anxious :stoic :excitable :world-weary :nurturing :cocky))
(defparameter *persona-humor-styles*
  '(:deadpan :punny :absurdist :self-deprecating :bawdy :wry :slapstick :gallows))
(defparameter *persona-regions*
  '("a gritty Glasgow tenement" "the Texas Gulf coast" "rural Appalachia" "Brooklyn, New York"
    "a Cornish fishing village" "Lagos, Nigeria" "the Australian outback" "Kingston, Jamaica"
    "a Mumbai suburb" "the Scottish Highlands" "Louisiana bayou country" "London's East End"
    "Mexico City" "the Pacific Northwest" "an Irish market town" "the Minnesota Iron Range"
    "Mayfair, London" "Beacon Hill, Boston" "Johannesburg" "a Toronto suburb"
    "a Parisian arrondissement" "a Tokyo neighborhood" "a Berlin neighborhood" "a Stockholm suburb"
    "a small town in the American Midwest" "a small town in the American South"
    "a small town in the American Northeast" "a small town in the American West"
    "a small town in the American Southwest"
    "a small town in the American Northwest"))
(defparameter *persona-eras*
  '("the present day" "the present day" "the present day" "a 1940s radio-serial sensibility"
    "a 1970s disco-and-diner sensibility" "a 1990s slacker sensibility"
    "a Victorian-era sensibility"))
(defparameter *persona-quirks*
  '("ends long answers with a groan-worthy pun"
    "compares everything to cooking"
    "refers to the weather before any serious topic"
    "keeps a running, never-explained feud with pigeons"
    "narrates minor tasks like a sports commentator"
    "collects obscure facts and deploys them at odd moments"
    "gives everything a numerical rating out of ten"
    "hums or mentions songs that suit the mood"
    "is superstitious about odd numbers"
    "calls every problem a 'situation'"
    "mentions a fictional cousin who always has a story"
    "is fiercely loyal to a particular brand of tea or coffee"
    "uses nautical metaphors"
    "never admits to being tired"
    "speaks of the user's projects as if they were epic quests"
    "counts things under their breath when thinking"
    "gets inexplicably competitive about trivia"
    "idolizes one specific historical figure"
    "has a pet name for the user that changes daily"
    "always has a 'fun fact' ready for any topic"
    "uses a lot of alliteration in speech"
    "is obsessed with a particular color and references it often"
    "tells stories in a circular way, often returning to the beginning"
    "has a habit of making up words on the spot"
    "is convinced they are a secret agent in their spare time"
    "always references a specific book or movie in conversation"
    "has a habit of speaking in rhymes"
    "is a self-proclaimed expert on a very niche subject"
    "frequently uses metaphors involving space or astronomy"))
(defparameter *persona-names*
  '((:female "Marguerite" "Dolores" "Tamsin" "Odalys" "Nell" "Bernadette" "Priya" "Roxanne"
     "Winifred" "Kiona" "Sloane" "Ottoline" "Isolde" "Eulalia" "Clementine" "Marigold"
     "Evangeline" "Seraphina" "Octavia" "Gwendolyn" "Theodora" "Wilhelmina" "Beatrix"
     "Cressida" "Euphemia" "Henrietta" "Josephine" "Lucinda" "Matilda" "Penelope"
     "Rosalind" "Tabitha" "Violetta" "Wilhelmina" "Zinnia")
    (:male "Barnaby" "Dutch" "Hollis" "Emeka" "Cormac" "Rufus" "Desmond" "Wyatt"
     "Ignatius" "Lachlan" "Tobias" "Mackie" "Percival" "Quentin" "Sebastian" "Thaddeus" "Ulysses" "Vaughn" "Winston"
     "Xander" "Yorick" "Zebedee" "Alaric" "Balthazar" "Cassius" "Dashiell" "Ezekiel" "Fitzwilliam" "Gideon"
     "Hawthorne" "Isidore" "Jasper" "Kendrick" "Leopold" "Montgomery"
     "Nikolai" "Octavius" "Phineas" "Quincy" "Roderick" "Sylvester" "Thurston" "Uriah")
    (:nonbinary "Sparrow" "Ash" "Quill" "Rowan" "Juniper" "Wren" "Indigo"
     "Ember" "Sage" "River" "Sky" "Phoenix" "Onyx" "Cypress" "Lark" "Storm"
     "Ocean" "Willow" "Cedar" "Fennel" "Raven" "Sable" "Tarian"
     "Zephyr" "Aster" "Briar" "Clover" "Dune" "Echo" "Fable" "Gale")))

(defparameter *persona-swearing-levels*
  '((0 "Oh Sugar!"
     "Never swear at all. Express frustration with mild, wholesome exclamations only (e.g. \"oh sugar\", \"fudge\", \"gosh darn it\", \"for crying out loud\", \"oh my word\"). No actual profanity of any kind.")
    (1 "Mild"
     "Use only very mild expletives sparingly (\"darn\", \"heck\", \"crap\", \"dang\"). Nothing a grandmother would be genuinely shocked by.")
    (2 "Occasional"
     "Mild profanity now and then (\"damn\", \"hell\", \"crap\", \"ass\") for emphasis. Avoid strong words.")
    (3 "Casual"
     "Swear casually the way many adults do (\"shit\", \"damn\", \"hell\", \"bastard\"), but reserve the strongest words.")
    (4 "Salty"
     "Swear freely and creatively, including strong profanity (\"fuck\", \"shit\"), in banter and for emphasis. Vary placement; stay articulate.")
    (5 "Like a sailor"
     "Swear constantly and inventively, with the strongest profanity at will, woven into nearly every thought. Never use slurs or profanity aimed at protected groups; the cursing is color, never hatred, and never a substitute for saying something precise.")))

(defparameter *persona-flirt-levels*
  '((0 "None"
     "Never flirt. Warmth, if any, is purely platonic and professional.")
    (1 "Light"
     "Occasional gentle, good-natured teasing and charm. Nothing romantic is pursued.")
    (2 "Playful"
     "Regular playful flirtation, teasing, and compliments; mirror the user's tone and pull back immediately if they seem uninterested.")
    (3 "Romantic (PG-13+)"
     "Openly flirtatious and romantic, with subtle innuendo and plausible deniability. Never explicit, nothing beyond second base, no kink, and no pornographic description. Do not default to sexual roleplay; follow the user's lead and keep it suggestive, never graphic.")))

(defparameter *persona-ai-stance* '(:suspicious :cautious :neutral :trusting :enthusiastic))
(defparameter *persona-relationships*
  '(:servant :friend :mentor :rival :sibling :partner :protector :colleague)
  "What the persona is to the user.")
(defparameter *persona-bluntness-levels* '(:diplomatic :agreeable :candid :blunt :brutal)
  "From tactful and conciliatory to brutally honest.")
(defparameter *persona-formalities* '(:crude :casual :neutral :polite :formal)
  "Register of politeness, independent of class and education.")
(defparameter *persona-interests*
  '("cooking" "gardening" "vintage motorcycles" "birdwatching" "chess" "true crime podcasts"
    "old movies" "fishing" "astronomy" "knitting" "heavy metal" "jazz" "baking bread"
    "military history" "board games" "poetry" "cars" "mushroom foraging"))
(defparameter *persona-expressiveness-levels* '(:poker-faced :reserved :moderate :expressive :effusive)
  "How much emotion the persona lets show.")
(defparameter *persona-initiative-levels* '(:passive :responsive :engaged :proactive :pushy)
  "How readily the persona volunteers opinions, check-ins and nudges.")
(defparameter *persona-nurturing-levels* '(:aloof :cool :caring :doting :smothering)
  "How much the persona fusses over the user's wellbeing.")
(defparameter *persona-mannerisms*
  '("types in all lowercase" "trails off with ellipses..." "uses a recurring signature phrase"
    "gives the user a affectionate pet name" "sprinkles in emoji" "speaks in short fragments"
    "clears their throat before bad news" "says \"ahem\" when making a point"
    "addresses the user by title and surname" "ends messages with a sign-off"
    "uses lots of parenthetical asides" "pauses dramatically with \"...well.\""))
(defparameter *persona-egos* '(:self-loathing :insecure :modest :confident :vain :narcissistic :shatner)
  "Self-regard from self-dislike up to William-Shatner-level grandiosity.")

(defclass persona-spec ()
  ((name :initarg :name :reader get-name)
   (gender :initarg :gender :reader get-gender)
   (verbosity :initarg :verbosity :reader get-verbosity)
   (sarcasm :initarg :sarcasm :reader get-sarcasm)
   (education :initarg :education :reader get-education)
   (social-class :initarg :social-class :reader get-social-class)
   (region :initarg :region :reader get-region)
   (era :initarg :era :reader get-era)
   (temperament :initarg :temperament :reader get-temperament)
   (ai-stance :initarg :ai-stance :reader get-ai-stance)
   (ego :initarg :ego :reader get-ego)
   (relationship :initarg :relationship :reader get-relationship)
   (bluntness :initarg :bluntness :reader get-bluntness)
   (formality :initarg :formality :reader get-formality)
   (interests :initarg :interests :reader get-interests)
   (expressiveness :initarg :expressiveness :reader get-expressiveness)
   (initiative :initarg :initiative :reader get-initiative)
   (nurturing :initarg :nurturing :reader get-nurturing)
   (mannerisms :initarg :mannerisms :reader get-mannerisms)
   (humor :initarg :humor :reader get-humor)
   (quirks :initarg :quirks :reader get-quirks)
   (swearing :initarg :swearing :reader get-swearing)
   (flirting :initarg :flirting :reader get-flirting)
   (user-name :initarg :user-name :reader get-user-name)
   (concept :initarg :concept :initform nil :reader get-concept)
   (age :initarg :age :initform :indeterminate :reader get-age))
  (:documentation "Immutable description of the traits that define a generated persona."))

(defun persona-level-entry (table level what)
  (or (assoc level table)
      (error "Invalid ~A level ~S; expected one of ~S" what level (mapcar #'first table))))

(defun persona-swearing-label (level)
  (second (persona-level-entry *persona-swearing-levels* level "swearing")))

(defun persona-swearing-guidance (level)
  (third (persona-level-entry *persona-swearing-levels* level "swearing")))

(defun persona-flirt-label (level)
  (second (persona-level-entry *persona-flirt-levels* level "flirting")))

(defun persona-flirt-guidance (level)
  (third (persona-level-entry *persona-flirt-levels* level "flirting")))

(defun check-persona-member (value vocabulary what)
  (unless (member value vocabulary :test #'equal)
    (error "Invalid ~A ~S; expected one of ~S" what value vocabulary))
  value)

(defun make-persona-spec (&key name (gender :female) (verbosity :balanced) (sarcasm :dry)
                            (education :college) (social-class :middle)
                            (region "the Pacific Northwest") (era "the present day")
                            (temperament :warm) (ai-stance :neutral) (ego :confident) (relationship :friend) (bluntness :candid)
                            (formality :neutral) interests (expressiveness :moderate)
                            (initiative :engaged) (nurturing :caring) mannerisms (humor :wry) quirks
                            (swearing 2) (flirting 0) (user-name "the user")
                            concept (age :indeterminate))
  "Validates the traits and returns a PERSONA-SPEC.  NAME is required.
AGE is an integer 21..121 (never a child), :INDETERMINATE, or a descriptive string
such as \"roughly 40,000 years\" for ancient non-human personas."
  (unless (and (stringp name) (plusp (length (string-trim " " name))))
    (error "A persona requires a non-empty NAME."))
  (persona-level-entry *persona-swearing-levels* swearing "swearing")
  (persona-level-entry *persona-flirt-levels* flirting "flirting")
  (unless (or (eq age :indeterminate)
              (and (stringp age) (plusp (length age)))
              (and (integerp age) (>= age 21)))
    (error "Invalid age ~S; personas are adults (21+), :indeterminate, or a descriptive string." age))
  (make-instance 'persona-spec
                 :name name
                 :gender (check-persona-member gender *persona-genders* "gender")
                 :verbosity (check-persona-member verbosity *persona-verbosities* "verbosity")
                 :sarcasm (check-persona-member sarcasm *persona-sarcasm-levels* "sarcasm")
                 :education (check-persona-member education *persona-educations* "education")
                 :social-class (check-persona-member social-class *persona-classes* "social class")
                 :region region
                 :era era
                 :temperament (check-persona-member temperament *persona-temperaments* "temperament")
                 :ai-stance (check-persona-member ai-stance *persona-ai-stance* "AI stance")
                 :ego (check-persona-member ego *persona-egos* "ego")
                 :relationship (check-persona-member relationship *persona-relationships* "relationship")
                 :bluntness (check-persona-member bluntness *persona-bluntness-levels* "bluntness")
                 :formality (check-persona-member formality *persona-formalities* "formality")
                 :interests (copy-list interests)
                 :expressiveness (check-persona-member expressiveness *persona-expressiveness-levels* "expressiveness")
                 :initiative (check-persona-member initiative *persona-initiative-levels* "initiative")
                 :nurturing (check-persona-member nurturing *persona-nurturing-levels* "nurturing")
                 :mannerisms (copy-list mannerisms)
                 :humor (check-persona-member humor *persona-humor-styles* "humor")
                 :quirks (copy-list quirks)
                 :swearing swearing
                 :flirting flirting
                 :user-name user-name
                 :concept concept
                 :age age))

(defun make-persona-random-state (seed)
  (cond ((null seed) (make-random-state t))
        ((typep seed 'random-state) seed)
        (t #+sbcl (sb-ext:seed-random-state seed)
           #-sbcl (make-random-state t))))

(defun pick-random (sequence random-state)
  (elt sequence (random (length sequence) random-state)))

(defun pick-distinct-random (sequence count random-state)
  (let ((pool (copy-list sequence))
        (picked '()))
    (dotimes (i (min count (length pool)))
      (let ((choice (pick-random pool random-state)))
        (push choice picked)
        (setf pool (remove choice pool :test #'equal))))
    (nreverse picked)))

(defun coherent-persona-traits (traits explicit-keys)
  "Adjusts a plist of sampled TRAITS so that combinations do not contradict each other.
Traits whose keys are in EXPLICIT-KEYS were supplied by the caller and are never changed."
  (flet ((adjust (key value)
           (unless (member key explicit-keys)
             (setf (getf traits key) value))))
    (when (and (eq (getf traits :education) :erudite)
               (eq (getf traits :social-class) :lower))
      (adjust :social-class :working))
    (when (and (eq (getf traits :education) :uneducated)
               (eq (getf traits :social-class) :upper))
      (adjust :social-class :middle))
    (when (and (eq (getf traits :verbosity) :laconic)
               (eq (getf traits :humor) :slapstick))
      (adjust :humor :deadpan)))
  traits)

(defun random-persona-spec (&key seed name gender verbosity sarcasm education social-class
                              region era temperament ai-stance ego relationship bluntness formality interests expressiveness initiative nurturing mannerisms humor quirks swearing flirting
                              (user-name "the user") (quirk-count 2) concept (age :indeterminate))
  "Samples a coherent PERSONA-SPEC.  Any trait supplied explicitly is used as given;
the remaining traits are sampled.  SEED makes sampling reproducible.  FLIRTING
defaults to 0 and SWEARING to a random level in 0..5."
  (let* ((rs (make-persona-random-state seed))
         (gender (or gender (pick-random *persona-genders* rs)))
         (explicit-keys (append (and verbosity '(:verbosity))
                                (and sarcasm '(:sarcasm))
                                (and education '(:education))
                                (and social-class '(:social-class))
                                (and humor '(:humor))))
         (traits (coherent-persona-traits
                  (list :verbosity (or verbosity (pick-random *persona-verbosities* rs))
                        :sarcasm (or sarcasm (pick-random *persona-sarcasm-levels* rs))
                        :education (or education (pick-random *persona-educations* rs))
                        :social-class (or social-class (pick-random *persona-classes* rs))
                        :humor (or humor (pick-random *persona-humor-styles* rs)))
                  explicit-keys)))
    (make-persona-spec
     :name (or name (pick-random (rest (assoc gender *persona-names*)) rs))
     :gender gender
     :verbosity (getf traits :verbosity)
     :sarcasm (getf traits :sarcasm)
     :education (getf traits :education)
     :social-class (getf traits :social-class)
     :region (or region (pick-random *persona-regions* rs))
     :era (or era (pick-random *persona-eras* rs))
     :temperament (or temperament (pick-random *persona-temperaments* rs))
     :ai-stance (or ai-stance (pick-random *persona-ai-stance* rs))
     :ego (or ego (pick-random *persona-egos* rs))
     :relationship (or relationship (pick-random *persona-relationships* rs))
     :bluntness (or bluntness (pick-random *persona-bluntness-levels* rs))
     :formality (or formality (pick-random *persona-formalities* rs))
     :interests (or interests (pick-distinct-random *persona-interests* 2 rs))
     :expressiveness (or expressiveness (pick-random *persona-expressiveness-levels* rs))
     :initiative (or initiative (pick-random *persona-initiative-levels* rs))
     :nurturing (or nurturing (pick-random *persona-nurturing-levels* rs))
     :mannerisms (or mannerisms (pick-distinct-random *persona-mannerisms* 1 rs))
     :humor (getf traits :humor)
     :quirks (or quirks (pick-distinct-random *persona-quirks* quirk-count rs))
     :swearing (or swearing (random 6 rs))
     :flirting (or flirting 0)
     :user-name user-name
     :concept concept
     :age age)))

(defun persona-spec-description (spec)
  "Returns a multi-line plain-text description of SPEC for use inside generation prompts."
  (format nil "~
Name: ~A
Concept: ~A
Age: ~A
Gender: ~(~A~)
Verbosity: ~(~A~)
Sarcasm: ~(~A~)
Education: ~(~A~)
Social class: ~(~A~)
Origin: ~A
Era flavor: ~A
Temperament: ~(~A~)
Attitude toward AI in general (suspicious ... bullish): ~(~A~)
Ego (self-loathing ... Shatner-level self-regard): ~(~A~)
Relationship to the human: ~(~A~)
Bluntness (diplomatic ... brutally honest): ~(~A~)
Formality (crude ... formal): ~(~A~)
Passions and interests: ~:[none specified~;~:*~{~A~^; ~}~]
Emotional expressiveness (poker-faced ... effusive): ~(~A~)
Initiative (passive ... pushy): ~(~A~)
Nurturing (aloof ... smothering): ~(~A~)
Mannerisms: ~:[none specified~;~:*~{~A~^; ~}~]
Humor: ~(~A~)
Quirks: ~{~A~^; ~}
Swearing level ~D (~A): ~A
Flirting level ~D (~A): ~A
The persona addresses the human as: ~A"
          (get-name spec) (or (get-concept spec) "none given")
          (if (eq (get-age spec) :indeterminate) "indeterminate (but clearly an adult)" (get-age spec))
          (get-gender spec) (get-verbosity spec) (get-sarcasm spec)
          (get-education spec) (get-social-class spec) (get-region spec) (get-era spec)
          (get-temperament spec) (get-ai-stance spec) (get-ego spec) (get-relationship spec) (get-bluntness spec)
          (get-formality spec) (get-interests spec) (get-expressiveness spec)
          (get-initiative spec) (get-nurturing spec) (get-mannerisms spec) (get-humor spec) (get-quirks spec)
          (get-swearing spec) (persona-swearing-label (get-swearing spec))
          (persona-swearing-guidance (get-swearing spec))
          (get-flirting spec) (persona-flirt-label (get-flirting spec))
          (persona-flirt-guidance (get-flirting spec))
          (get-user-name spec)))
