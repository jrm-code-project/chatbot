;;; -*- Lisp -*-
;;; time-tools.lisp - the time of day, past times and time zone conversion, computed in this process

(in-package "CHATBOT")

(defun default-current-unix-time ()
  "Returns the present instant in seconds since 1970 UTC."
  (local-time:timestamp-to-unix (local-time:now)))

(defparameter *current-unix-time-function* #'default-current-unix-time
  "Function of no arguments that returns the present instant as a Unix time, for the time tools.")

(defparameter +earliest-unix-time+ -62135596800
  "The start of the year 1 UTC, before which the time tools give no times.")

(defparameter +elapsed-time-arguments+
  '(("daysAgo" . 86400) ("hoursAgo" . 3600) ("minutesAgo" . 60) ("secondsAgo" . 1))
  "The arguments of getTimeAgo that say how long ago, each with the seconds in its unit.")

;;; The zone of this machine

#+(and sbcl win32 (not djos))
(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; Part of Windows since version 1903. Without it, LOCAL-TIME-ZONE-NAME falls back to UTC.
  (ignore-errors (sb-alien:load-shared-object "icu.dll")))

(defgeneric host-time-zone-name (platform)
  (:documentation "Returns the IANA name of the time zone that this machine is set to, by the means of PLATFORM.
Returns NIL or signals an error if there is no telling.")
  #+(and sbcl win32 (not djos))
  (:method ((platform (eql :windows)))
    "Asks the ICU library of Windows, since Windows itself has names of its own for the zones."
    (sb-alien:with-alien ((buffer (array (sb-alien:unsigned 16) 128))
                          (status sb-alien:int 0))
      (let ((length (sb-alien:alien-funcall
                     (sb-alien:extern-alien "ucal_getHostTimeZone"
                                            (function (sb-alien:signed 32)
                                                      (* (sb-alien:unsigned 16))
                                                      (sb-alien:signed 32)
                                                      (* sb-alien:int)))
                     (sb-alien:cast buffer (* (sb-alien:unsigned 16)))
                     128
                     (sb-alien:addr status))))
        ;; a positive status is an error, and a negative one a warning
        (when (and (<= status 0) (< 0 length 128))
          (map 'string
               (lambda (index) (code-char (sb-alien:deref buffer index)))
               (iota length))))))
  (:method ((platform (eql :djos)))
    "DJOS keeps local time in UTC."
    "UTC")
  (:method ((platform (eql :unix)))
    "Reads the name off the file in the zoneinfo directory that /etc/localtime is a link to."
    (let* ((file (namestring (truename "/etc/localtime")))
           (directory "/zoneinfo/")
           (start (search directory file)))
      (when start
        (subseq file (+ start (length directory)))))))

(defun host-platform ()
  "Returns how HOST-TIME-ZONE-NAME is to find the zone of this machine: :DJOS, :WINDOWS or :UNIX."
  (cond ((member :djos *features*) :djos)
        ((uiop:os-windows-p) :windows)
        (t :unix)))

(defun local-time-zone-name ()
  "Returns the IANA name of the time zone of this machine, or UTC if there is no telling."
  (or (ignore-errors (canonical-time-zone-name (host-time-zone-name (host-platform))))
      "UTC"))

;;; What the tools return

(defun format-wall-time (wall-time format)
  "Returns WALL-TIME as text. FORMAT is one of LOCAL-TIME's."
  (local-time:format-timestring nil (local-time:unix-to-timestamp wall-time)
                                :format format :timezone local-time:+utc-zone+))

(defun format-utc-offset (offset)
  "Returns OFFSET, in seconds east of UTC, as text such as -07:00. Only offsets of long ago have seconds."
  (multiple-value-bind (minutes seconds) (floor (abs offset) 60)
    (multiple-value-bind (hours minutes) (floor minutes 60)
      (format nil "~:[+~;-~]~2,'0D:~2,'0D~[~:;~:*:~2,'0D~]" (minusp offset) hours minutes seconds))))

(defun zone-time-fields (zone instant)
  "Returns the JSON fields that tell a model what INSTANT, a Unix time, is in ZONE."
  (multiple-value-bind (offset dst?) (zone-offset zone instant)
    (let ((wall-time (+ instant offset)))
      `(("timezone" . ,(time-zone/name zone))
        ("datetime" . ,(concatenate 'string
                                    (format-wall-time wall-time
                                                      '((:year 4) #\- (:month 2) #\- (:day 2) #\T
                                                        (:hour 2) #\: (:min 2) #\: (:sec 2)))
                                    (format-utc-offset offset)))
        ("dayOfWeek" . ,(format-wall-time wall-time '(:long-weekday)))
        ("isDst" . ,(if dst? +json-true+ +json-false+))))))

(defun format-time-difference (seconds)
  "Returns SECONDS as signed hours, such as +3.0h or -5.75h."
  (let ((hours (/ seconds 3600)))
    (if (integerp hours)
        (format nil "~@D.0h" hours)
        (format nil "~Ah" (string-right-trim "0" (format nil "~,2@F" hours))))))

(defun time-conversion-fields (source-zone target-zone instant)
  "Returns the JSON fields that tell a model what INSTANT, a Unix time, is in SOURCE-ZONE and in TARGET-ZONE."
  `(("source" . ,(zone-time-fields source-zone instant))
    ("target" . ,(zone-time-fields target-zone instant))
    ("timeDifference" . ,(format-time-difference (- (wall-time target-zone instant)
                                                    (wall-time source-zone instant))))))

;;; The tools

(defun signal-time-tool-error (tool-name control &rest arguments)
  "Signals that TOOL-NAME failed, for the reason that the format CONTROL and ARGUMENTS give."
  (error 'mcp-tool-execution-error
         :tool-name tool-name
         :reason (apply #'format nil control arguments)))

(defun time-tool-argument (arguments argument-name)
  "Returns the value of ARGUMENT-NAME in ARGUMENTS, or NIL if it is absent or null.
ARGUMENTS decoded from JSON have TARGET-TIMEZONE where the model wrote targetTimezone."
  (cdr (schema-property-entry arguments argument-name)))

(defun time-zone-argument (arguments argument-name tool-name)
  "Returns the zone that ARGUMENT-NAME names in ARGUMENTS, or that of this machine if it is absent."
  (let* ((value (time-tool-argument arguments argument-name))
         (zone-name (if value
                        (normalize-builtin-tool-string-argument value argument-name tool-name)
                        (local-time-zone-name))))
    (or (find-time-zone zone-name)
        (signal-time-tool-error tool-name
                                "~A must be an IANA time zone name such as America/New_York, and ~S is not one."
                                argument-name zone-name))))

(defun clock-time-seconds (text)
  "Returns the seconds from midnight to TEXT, a 24-hour time such as 09:30, or NIL if TEXT is not one."
  (cl-ppcre:register-groups-bind ((#'parse-integer hour minute))
      ("\\A(\\d{1,2}):(\\d{2})\\z" text)
    (when (and (< hour 24) (< minute 60))
      (+ (* hour 3600) (* minute 60)))))

(defun elapsed-seconds-argument (arguments tool-name)
  "Returns the total of the +ELAPSED-TIME-ARGUMENTS+ in ARGUMENTS, to the nearest second."
  (fold-left (lambda (total entry)
               (destructuring-bind (argument-name . unit) entry
                 (let ((count (or (normalize-builtin-tool-real-argument
                                   (time-tool-argument arguments argument-name) argument-name tool-name
                                   :allow-nil-p t)
                                  0)))
                   (when (minusp count)
                     (signal-time-tool-error tool-name "~A must not be negative." argument-name))
                   (+ total (round (* count unit))))))
             0
             +elapsed-time-arguments+))

(defun execute-get-current-time-tool (arguments tool-name)
  "Returns the time now in the requested zone as JSON text."
  (cl-json:encode-json-to-string
   (zone-time-fields (time-zone-argument arguments "timezone" tool-name)
                     (funcall *current-unix-time-function*))))

(defun execute-get-time-ago-tool (arguments tool-name)
  "Returns, as JSON text, the time in the requested zone when the requested span of time had yet to pass.
The span is time that really passes: over a clock change, five hours ago is not what the clock read less five."
  (let ((zone (time-zone-argument arguments "timezone" tool-name))
        (instant (- (funcall *current-unix-time-function*)
                    (elapsed-seconds-argument arguments tool-name))))
    (when (< instant +earliest-unix-time+)
      (signal-time-tool-error tool-name "That is before the year 1."))
    (cl-json:encode-json-to-string (zone-time-fields zone instant))))

(defun execute-convert-time-tool (arguments tool-name)
  "Returns, as JSON text, a time of today in the source zone together with what it is in the target zone.
A time that a clock change repeats has a laterOccurrence too. One that a clock change skips is an error."
  (let* ((source-zone (time-zone-argument arguments "sourceTimezone" tool-name))
         (target-zone (time-zone-argument arguments "targetTimezone" tool-name))
         (time (normalize-builtin-tool-string-argument (time-tool-argument arguments "time") "time" tool-name))
         (seconds (or (clock-time-seconds time)
                      (signal-time-tool-error tool-name "time must be HH:MM in 24-hour form, and ~S is not."
                                              time)))
         (now (funcall *current-unix-time-function*))
         (wall-now (wall-time source-zone now))
         (midnight (- wall-now (mod wall-now 86400))))
    (destructuring-bind (&optional instant later-instant)
        (wall-time-instants source-zone (+ midnight seconds))
      (unless instant
        (signal-time-tool-error tool-name "There is no ~A in ~A on ~A: a clock change skips it."
                                time
                                (time-zone/name source-zone)
                                (format-wall-time wall-now '((:year 4) #\- (:month 2) #\- (:day 2)))))
      (cl-json:encode-json-to-string
       `(,@(time-conversion-fields source-zone target-zone instant)
         ,@(when later-instant
             `(("laterOccurrence"
                . (("note" . "A clock change repeats this time. The source and target above are its first occurrence, and these its second.")
                   ,@(time-conversion-fields source-zone target-zone later-instant))))))))))
