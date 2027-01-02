;;; -*- Lisp -*-
;;; time-zones.lisp - the rules of the world's time zones, read from IANA's tzdata.zi
;;;
;;; tzdata.zi is the whole time zone database as one text file, in the input format of the program zic,
;;; which the manual page zic(8) describes. To update it, replace it with
;;; https://data.iana.org/time-zones/tzdb/tzdata.zi. LOCAL-TIME has a copy of the database too, but one that
;;; is years old, and governments change these rules several times a year.
;;;
;;; An instant is a Unix time here: seconds since 1970 UTC. A wall time is what some clock reads, as the
;;; seconds since it read the start of 1970.

(in-package "CHATBOT")

(defun time-zone-data-path ()
  "Returns the path of tzdata.zi."
  (asdf:system-relative-pathname "chatbot" "src/tools/tzdata.zi"))

(defstruct (time-zone-index (:conc-name time-zone-index/))
  "The lines of tzdata.zi, split into fields and sorted by what they are about.
RULES maps the name of a rule to the fields of its lines. ZONES maps the name of a zone, in any case, to
a cons of the name as IANA writes it and either the fields of its eras, the latest first, or the name of
the zone that it is a link to."
  (rules nil :type hash-table :read-only t)
  (zones nil :type hash-table :read-only t))

(defstruct (yearly-moment (:conc-name yearly-moment/))
  "A moment that comes once a year, such as 2:00 on the second Sunday of March.
DAY is a day of MONTH. If WEEKDAY (0 is Sunday) is not NIL, the moment is on that day of the week, the last
one up to DAY if DIRECTION is :ON-OR-BEFORE, or the first one from DAY if it is :ON-OR-AFTER. DAY is NIL for
the end of the month. SECONDS is the time of day by CLOCK, which is :WALL, :STANDARD (wall time without the
saving of summer time) or :UNIVERSAL."
  (month nil :type (integer 1 12) :read-only t)
  (day nil :type (or null (integer 1 31)) :read-only t)
  (weekday nil :type (or null (integer 0 6)) :read-only t)
  (direction nil :type (member nil :on-or-before :on-or-after) :read-only t)
  (seconds nil :type integer :read-only t)
  (clock nil :type (member :wall :standard :universal) :read-only t))

(defstruct (saving-rule (:conc-name saving-rule/))
  "Clocks are SAVING seconds ahead of standard time from MOMENT of each year from FIRST-YEAR to LAST-YEAR."
  (first-year nil :type integer :read-only t)
  (last-year nil :type integer :read-only t)
  (moment nil :type yearly-moment :read-only t)
  (saving nil :type integer :read-only t))

(defstruct (era (:conc-name era/))
  "A time during which a zone keeps to one standard time and one set of rules.
RULES is a list of SAVING-RULEs, or the seconds that clocks are ahead all the time. START is the wall time
at which the era begins, by the clocks of the one before, or NIL. END is the instant at which the next era
begins, or NIL."
  (standard-offset nil :type integer :read-only t)
  (rules nil :type (or integer list) :read-only t)
  (start nil :type (or null integer) :read-only t)
  (end nil :type (or null integer) :read-only t))

(defstruct (time-zone (:conc-name time-zone/))
  "A time zone with its IANA name and its ERAS, the earliest first."
  (name nil :type string :read-only t)
  (eras nil :type list :read-only t))

;;; The calendar

(defun date-wall-time (year month day)
  "Returns the wall time at the start of a date."
  (local-time:timestamp-to-unix
   (local-time:encode-timestamp 0 0 0 0 day month year :timezone local-time:+utc-zone+)))

(defun wall-time-year (wall-time)
  "Returns the year of WALL-TIME."
  (local-time:timestamp-year (local-time:unix-to-timestamp wall-time) :timezone local-time:+utc-zone+))

(defun wall-time-weekday (wall-time)
  "Returns the day of the week of WALL-TIME, from 0 for Sunday. The first day of 1970 was a Thursday."
  (mod (+ 4 (floor wall-time 86400)) 7))

(defun yearly-moment-wall-time (moment year)
  "Returns the time of MOMENT in YEAR, by the clock of MOMENT."
  (let* ((month (yearly-moment/month moment))
         (day (or (yearly-moment/day moment) (local-time:days-in-month month year)))
         (start (date-wall-time year month day))
         (weekday (yearly-moment/weekday moment))
         (days (if weekday
                   (- weekday (wall-time-weekday start))
                   0)))
    (+ start
       (yearly-moment/seconds moment)
       (* 86400 (if (eq (yearly-moment/direction moment) :on-or-before)
                    (- (mod (- days) 7))
                    (mod days 7))))))

;;; When clocks change

(defgeneric clock-offset (clock standard-offset saving)
  (:documentation "Returns how many seconds CLOCK is ahead of UTC.")
  (:method ((clock (eql :wall)) standard-offset saving)
    (+ standard-offset saving))
  (:method ((clock (eql :standard)) standard-offset saving)
    (declare (ignore saving))
    standard-offset)
  (:method ((clock (eql :universal)) standard-offset saving)
    (declare (ignore standard-offset saving))
    0))

(defun saving-rule-changes (rule year)
  "Returns the last few times up to the end of the year after YEAR when RULE takes effect, each as a cons of
the time by the clock of RULE and RULE itself."
  (let ((last-year (min (saving-rule/last-year rule) (1+ year))))
    (mapcar (lambda (change-year)
              (cons (yearly-moment-wall-time (saving-rule/moment rule) change-year) rule))
            (remove (saving-rule/first-year rule)
                    (list last-year (- last-year 1) (- last-year 2))
                    :test #'>))))

;; Whether a change of saving has happened yet can depend on the saving that it puts an end to, so this goes
;; through the changes in order.
(defun era-saving (era instant)
  "Returns how many seconds clocks are ahead of standard time at INSTANT in ERA."
  (let ((rules (era/rules era))
        (standard-offset (era/standard-offset era))
        (start (era/start era)))
    (if (integerp rules)
        rules
        (let ((year (wall-time-year instant)))
          (fold-left (lambda (saving change)
                       (destructuring-bind (time . rule) change
                         (let* ((clock (yearly-moment/clock (saving-rule/moment rule)))
                                (change-instant (- time (clock-offset clock standard-offset saving))))
                           (if (or (<= change-instant instant)
                                   ;; due when the era began, by the clocks of the time
                                   (and start (<= (+ change-instant standard-offset saving) start)))
                               (saving-rule/saving rule)
                               saving))))
                     0
                     (sort (mappend (rcurry #'saving-rule-changes year) rules) #'< :key #'car))))))

(defun era-offset (era instant)
  "Returns how many seconds clocks are ahead of UTC at INSTANT in ERA."
  (+ (era/standard-offset era) (era-saving era instant)))

(defun era-moment-instant (era moment year)
  "Returns the first instant at which the clocks of ERA reach MOMENT in YEAR."
  (let ((time (yearly-moment-wall-time moment year)))
    (flet ((instant-with-saving (saving)
             (- time (clock-offset (yearly-moment/clock moment) (era/standard-offset era) saving))))
      ;; clocks have never been more than two hours ahead, so the first guess is not too late
      (instant-with-saving
       (era-saving era (1- (instant-with-saving
                            (era-saving era (1- (instant-with-saving 7200))))))))))

(defun zone-offset (zone instant)
  "Returns how many seconds ZONE is east of UTC at INSTANT, and whether that is summer time."
  (let ((era (find-if (lambda (end) (or (null end) (< instant end)))
                      (time-zone/eras zone)
                      :key #'era/end)))
    (values (era-offset era instant)
            (/= (era-saving era instant) 0))))

(defun wall-time (zone instant)
  "Returns what clocks in ZONE read at INSTANT."
  (+ instant (nth-value 0 (zone-offset zone instant))))

(defun wall-time-instants (zone wall-time)
  "Returns the instants at which clocks in ZONE read WALL-TIME, the earliest first.
There is none if a clock change skips WALL-TIME, and there are two if a clock change repeats it."
  (let ((offsets (mapcar (lambda (days) (nth-value 0 (zone-offset zone (+ wall-time (* days 86400)))))
                         '(-1 1))))
    (sort (remove wall-time
                  (mapcar (curry #'- wall-time) (remove-duplicates offsets))
                  :key (curry #'wall-time zone)
                  :test-not #'=)
          #'<)))

;;; Reading tzdata.zi

(defun parse-zi-time (text)
  "Returns the seconds in TEXT, such as 2, -1:30 or 23:59:59, and the clock that its last letter stands for."
  (or (cl-ppcre:register-groups-bind (sign (#'parse-integer hours minutes seconds) clock)
          ("\\A(-)?(\\d+)(?::(\\d+))?(?::(\\d+))?([wsugz])?\\z" text)
        (return-from parse-zi-time
          (values (* (if sign -1 1)
                     (+ (* 3600 hours) (* 60 (or minutes 0)) (or seconds 0)))
                  (cond ((member clock '(nil "w") :test #'equal) :wall)
                        ((string= clock "s") :standard)
                        (t :universal)))))
      (error "Unreadable time in tzdata.zi: ~S" text)))

(defun parse-zi-name (text names)
  "Returns the position in NAMES of the first name that begins with TEXT."
  (or (position-if (curry #'starts-with-subseq text) names)
      (error "Unreadable name in tzdata.zi: ~S" text)))

(defun parse-zi-weekday (text)
  "Returns the day of the week that TEXT is short for, from 0 for Sunday."
  (parse-zi-name text '("Sunday" "Monday" "Tuesday" "Wednesday" "Thursday" "Friday" "Saturday")))

(defun parse-zi-day (text)
  "Returns the day, the weekday and the direction of a YEARLY-MOMENT for TEXT, such as 8, lastSu or Su>=8."
  (cond ((every #'digit-char-p text)
         (values (parse-integer text) nil nil))
        ((starts-with-subseq "last" text)
         (values nil (parse-zi-weekday (subseq text 4)) :on-or-before))
        (t
         (destructuring-bind (weekday day) (cl-ppcre:split "[<>]=" text)
           (values (parse-integer day)
                   (parse-zi-weekday weekday)
                   (if (find #\< text) :on-or-before :on-or-after))))))

(defun parse-zi-moment (month day time)
  "Returns the YEARLY-MOMENT for the fields MONTH, DAY and TIME."
  (multiple-value-bind (day weekday direction) (parse-zi-day day)
    (multiple-value-bind (seconds clock) (parse-zi-time time)
      (make-yearly-moment
       :month (1+ (parse-zi-name month '("January" "February" "March" "April" "May" "June" "July" "August"
                                         "September" "October" "November" "December")))
       :day day :weekday weekday :direction direction :seconds seconds :clock clock))))

(defun parse-zi-rule (fields)
  "Returns the SAVING-RULE for FIELDS, those of a rule line after the name."
  (destructuring-bind (first-year last-year type month day time saving letters) fields
    (declare (ignore type letters))
    (let ((first-year (parse-integer first-year)))
      (make-saving-rule :first-year first-year
                        :last-year (cond ((starts-with-subseq "o" last-year) first-year) ; only
                                         ((starts-with-subseq "ma" last-year) most-positive-fixnum)
                                         (t (parse-integer last-year)))
                        :moment (parse-zi-moment month day time)
                        :saving (nth-value 0 (parse-zi-time saving))))))

(defun parse-zi-era (index start fields)
  "Returns the ERA that begins at START for FIELDS, those of a zone line after the name or of a continuation
line. INDEX has the rules that FIELDS may name."
  (destructuring-bind (standard-offset rules format &optional year (month "January") (day "1") (time "0")) fields
    (declare (ignore format))
    (let ((standard-offset (nth-value 0 (parse-zi-time standard-offset)))
          (rules (if (string= rules "-")
                     0
                     (let ((rule-fields (gethash rules (time-zone-index/rules index))))
                       (if rule-fields
                           (mapcar #'parse-zi-rule rule-fields)
                           (nth-value 0 (parse-zi-time rules)))))))
      (flet ((era-with-end (end)
               (make-era :standard-offset standard-offset :rules rules :start start :end end)))
        (let ((endless (era-with-end nil)))
          (if year
              (era-with-end (era-moment-instant endless (parse-zi-moment month day time) (parse-integer year)))
              endless))))))

(defun parse-zi-eras (index era-fields)
  "Returns the ERAs for ERA-FIELDS, a list with the fields of each, the earliest first."
  (reverse
   (fold-left (lambda (eras fields)
                (let* ((previous (first eras))
                       (start (when previous
                                (let ((end (era/end previous)))
                                  (+ end (era-offset previous (1- end)))))))
                  (cons (parse-zi-era index start fields) eras)))
              nil
              era-fields)))

(defun read-time-zone-index (path)
  "Returns the TIME-ZONE-INDEX of the tzdata.zi at PATH."
  (let ((rules (make-hash-table :test 'equal))
        (zones (make-hash-table :test 'equalp))
        (zone-name nil))
    (flet ((add-era! (fields)
             (push fields (cdr (gethash zone-name zones)))))
      (mapc (lambda (line)
              (destructuring-bind (&optional (kind "#") name &rest fields) (cl-ppcre:split " +" line)
                (cond ((starts-with #\# kind))
                      ((string= kind "R")
                       (push fields (gethash name rules)))
                      ((string= kind "Z")
                       (setf zone-name name
                             (gethash name zones) (list name))
                       (add-era! fields))
                      ((string= kind "L")
                       (let ((link (first fields)))
                         (setf (gethash link zones) (cons link name))))
                      (t
                       (add-era! (list* kind name fields))))))
            (uiop:read-file-lines path)))
    (make-time-zone-index :rules rules :zones zones)))

(defvar *time-zone-index* nil
  "The TIME-ZONE-INDEX in use, or NIL to read it from TIME-ZONE-DATA-PATH when it is needed.")

(defun time-zone-index ()
  "Returns the TIME-ZONE-INDEX in use."
  (or *time-zone-index*
      (setf *time-zone-index* (read-time-zone-index (time-zone-data-path)))))

;;; Finding a zone

(defun canonical-time-zone-name (zone-name)
  "Returns ZONE-NAME, an IANA name in any case, as IANA writes it, or NIL if there is no such zone."
  (car (gethash zone-name (time-zone-index/zones (time-zone-index)))))

(defun find-time-zone (zone-name)
  "Returns the TIME-ZONE that has the IANA name ZONE-NAME, in any case, or NIL if there is none."
  (let* ((index (time-zone-index))
         (canonical-name (canonical-time-zone-name zone-name)))
    (when canonical-name
      (let next ((name canonical-name))
        (let ((source (cdr (gethash name (time-zone-index/zones index)))))
          (if (stringp source)
              (next source)
              (make-time-zone :name canonical-name
                              :eras (parse-zi-eras index (reverse source)))))))))
