;;; tests-time.lisp - the built-in time tools

(in-package "CHATBOT")
(fiveam:in-suite chatbot-suite)

(defun test-unix-time (year month day hour minute)
  "Returns the Unix time of a UTC date and time."
  (+ (date-wall-time year month day) (* hour 3600) (* minute 60)))

(defun call-time-tool (now tool-name arguments)
  "Returns the decoded result of calling TOOL-NAME with ARGUMENTS when the time is NOW, a Unix time.
ARGUMENTS go through JSON, as those of a model do: decoding it changes how their names are spelled."
  (let ((*current-unix-time-function* (constantly now)))
    (decode-test-json (execute-chatbot-tool-by-name-json-arguments
                       (make-instance 'chatbot) tool-name (cl-json:encode-json-to-string arguments) "test"))))

(defun time-tool-error (now tool-name arguments)
  "Returns the reason that TOOL-NAME gives for failing with ARGUMENTS at NOW, or NIL if it does not fail."
  (handler-case (progn (call-time-tool now tool-name arguments) nil)
    (mcp-tool-execution-error (condition) (mcp-tool-execution-error-reason condition))))

(defun assert-zone-time (result timezone datetime day-of-week dst?)
  "Asserts that RESULT is what the time tools say of one time in one zone."
  (assert-json-field= result "timezone" timezone)
  (assert-json-field= result "datetime" datetime)
  (assert-json-field= result "dayOfWeek" day-of-week)
  (assert-json-field= result "isDst" dst?))

(fiveam:test test-get-current-time
  (let ((now (test-unix-time 2026 7 1 20 0)))
    (assert-zone-time (call-time-tool now "getCurrentTime" '(("timezone" . "America/Los_Angeles")))
                      "America/Los_Angeles" "2026-07-01T13:00:00-07:00" "Wednesday" t)
    (assert-zone-time (call-time-tool now "getCurrentTime" '(("timezone" . "Asia/Kathmandu")))
                      "Asia/Kathmandu" "2026-07-02T01:45:00+05:45" "Thursday" nil)
    (assert-zone-time (call-time-tool now "getCurrentTime" '(("timezone" . "UTC")))
                      "UTC" "2026-07-01T20:00:00+00:00" "Wednesday" nil)))

(fiveam:test test-time-tools-encode-dst-as-json-booleans
  (let ((*current-unix-time-function* (constantly (test-unix-time 2026 7 1 20 0)))
        (bot (make-instance 'chatbot)))
    (fiveam:is (search "\"isDst\":true"
                       (execute-chatbot-tool-by-name bot "getCurrentTime" '(("timezone" . "Europe/Paris")))))
    (fiveam:is (search "\"isDst\":false"
                       (execute-chatbot-tool-by-name bot "getCurrentTime" '(("timezone" . "Asia/Tokyo")))))))

(fiveam:test test-time-zone-defaults-to-that-of-this-machine
  (let ((now (test-unix-time 2026 7 1 20 0)))
    (let ((*features* (cons :djos *features*)))
      (mapc (lambda (arguments)
              (assert-zone-time (call-time-tool now "getCurrentTime" arguments)
                                "UTC" "2026-07-01T20:00:00+00:00" "Wednesday" nil))
            (list (empty-json-object) (list (cons "timezone" +json-null+)))))
    ;; some providers send no arguments at all as an empty string, and some as an empty object
    (mapc (lambda (json)
            (fiveam:is (search (local-time-zone-name)
                               (remove #\\ (execute-chatbot-tool-by-name-json-arguments
                                            (make-instance 'chatbot) "getCurrentTime" json "test")))))
          '("" "{}"))
    (fiveam:is (not (null (find-time-zone (local-time-zone-name)))))
    (assert-json-field= (call-time-tool now "getCurrentTime" (empty-json-object))
                        "timezone" (local-time-zone-name))
    ;; LOCAL-TIME-ZONE-NAME hides a failure to ask Windows
    (when (eq (host-platform) :windows)
      (fiveam:is (string= (host-time-zone-name :windows) (local-time-zone-name))))))

(fiveam:test test-time-zone-rules
  "The rules include changes that LOCAL-TIME's own copy of them lacks."
  (flet ((offset (zone-name &rest date)
           (multiple-value-list (zone-offset (find-time-zone zone-name) (apply #'test-unix-time date)))))
    ;; in 2026 British Columbia stayed on summer time for good
    (fiveam:is (equal '(-28800 nil) (offset "America/Vancouver" 2025 12 1 12 0)))
    (fiveam:is (equal -25200 (first (offset "America/Vancouver" 2026 12 1 12 0))))
    ;; the rules have no last year
    (fiveam:is (equal '(-14400 t) (offset "America/New_York" 2090 7 1 12 0)))
    (fiveam:is (equal '(-18000 nil) (offset "America/New_York" 2090 12 1 12 0)))
    ;; the time of New York's own meridian, until the railways' standard time of 1883
    (fiveam:is (equal '(-17762 nil) (offset "America/New_York" 1883 11 18 16 59)))
    (fiveam:is (equal '(-18000 nil) (offset "America/New_York" 1883 11 18 17 0)))
    ;; summer time began in La Rioja at the moment that its standard time changed, and the two cancelled out
    (fiveam:is (equal '(-10800 nil) (offset "America/Argentina/La_Rioja" 1999 10 3 2 59)))
    (fiveam:is (equal '(-10800 t) (offset "America/Argentina/La_Rioja" 1999 10 3 3 0)))
    ;; a link, a name in another case, and no such name
    (fiveam:is (equal (offset "Asia/Kolkata" 2026 7 1 0 0) (offset "Asia/Calcutta" 2026 7 1 0 0)))
    (fiveam:is (string= "America/New_York" (time-zone/name (find-time-zone "america/new_york"))))
    (fiveam:is (null (find-time-zone "America")))))

(fiveam:test test-every-time-zone-is-readable
  (let ((instant (test-unix-time 2026 7 1 20 0)))
    (maphash (lambda (name entry)
               (declare (ignore entry))
               (fiveam:is (<= -43200 (zone-offset (find-time-zone name) instant) 50400)))
             (time-zone-index/zones (time-zone-index)))))

(fiveam:test test-format-utc-offset
  (mapc (lambda (offset text)
          (fiveam:is (string= text (format-utc-offset offset))))
        '(0 -25200 20700 -17762)
        '("+00:00" "-07:00" "+05:45" "-04:56:02")))

(fiveam:test test-convert-time
  (let* ((now (test-unix-time 2026 7 1 20 0))
         (result (call-time-tool now "convertTime" '(("time" . "16:30")
                                                     ("sourceTimezone" . "America/New_York")
                                                     ("targetTimezone" . "Asia/Tokyo")))))
    (assert-zone-time (test-json-value-any result '("source"))
                      "America/New_York" "2026-07-01T16:30:00-04:00" "Wednesday" t)
    (assert-zone-time (test-json-value-any result '("target"))
                      "Asia/Tokyo" "2026-07-02T05:30:00+09:00" "Thursday" nil)
    (assert-json-field= result "timeDifference" "+13.0h")
    (fiveam:is (null (test-json-value-any result '("laterOccurrence"))))
    ;; today is the source's: it is already Thursday in Tokyo
    (assert-zone-time (test-json-value-any
                       (call-time-tool now "convertTime" '(("time" . "9:05")
                                                           ("sourceTimezone" . "Asia/Tokyo")
                                                           ("targetTimezone" . "UTC")))
                       '("source"))
                      "Asia/Tokyo" "2026-07-02T09:05:00+09:00" "Thursday" nil)))

(fiveam:test test-format-time-difference
  (mapc (lambda (seconds text)
          (fiveam:is (string= text (format-time-difference seconds))))
        '(0 10800 -57600 20700 -12600 1800)
        '("+0.0h" "+3.0h" "-16.0h" "+5.75h" "-3.5h" "+0.5h")))

(fiveam:test test-convert-time-when-clocks-change
  (let ((arguments '(("sourceTimezone" . "America/New_York") ("targetTimezone" . "UTC"))))
    (fiveam:is (search "2026-03-08: a clock change skips it"
                       (time-tool-error (test-unix-time 2026 3 8 20 0) "convertTime"
                                        (acons "time" "02:30" arguments))))
    (let* ((result (call-time-tool (test-unix-time 2026 11 1 20 0) "convertTime"
                                   (acons "time" "01:30" arguments)))
           (later (test-json-value-any result '("laterOccurrence"))))
      (assert-zone-time (test-json-value-any result '("source"))
                        "America/New_York" "2026-11-01T01:30:00-04:00" "Sunday" t)
      (assert-json-field= result "timeDifference" "+4.0h")
      (assert-zone-time (test-json-value-any later '("source"))
                        "America/New_York" "2026-11-01T01:30:00-05:00" "Sunday" nil)
      (assert-zone-time (test-json-value-any later '("target"))
                        "UTC" "2026-11-01T06:30:00+00:00" "Sunday" nil)
      (assert-json-field= later "timeDifference" "+5.0h"))))

(fiveam:test test-get-time-ago
  (let ((now (test-unix-time 2026 11 1 12 0)))
    (flet ((ago (&rest spans)
             (call-time-tool now "getTimeAgo" (acons "timezone" "America/New_York" spans))))
      (assert-zone-time (ago)
                        "America/New_York" "2026-11-01T07:00:00-05:00" "Sunday" nil)
      ;; the clock read seven hours less, because it was set back in between
      (assert-zone-time (ago '("hoursAgo" . 8))
                        "America/New_York" "2026-11-01T00:00:00-04:00" "Sunday" t)
      (assert-zone-time (ago '("daysAgo" . 1) '("hoursAgo" . 1.5d0) '("minutesAgo" . 2) '("secondsAgo" . 3))
                        "America/New_York" "2026-10-31T06:27:57-04:00" "Saturday" t))))

(fiveam:test test-time-tools-reject-bad-arguments
  (let ((now (test-unix-time 2026 7 1 20 0)))
    (mapc (lambda (zone-name)
            (fiveam:is (search "is not one" (time-tool-error now "getCurrentTime"
                                                             `(("timezone" . ,zone-name))))))
          '("Mars/Olympus_Mons" "America" "../local-time.asd" "/etc/localtime" "C:/Windows/win.ini"
            "America/*" "leapseconds" "UTC
"))
    (fiveam:is (search "non-empty" (time-tool-error now "getCurrentTime" '(("timezone" . "")))))
    (mapc (lambda (time)
            (fiveam:is (search "HH:MM" (time-tool-error now "convertTime" `(("time" . ,time))))))
          '("24:00" "12:60" "noon" "4:30 PM" "12:30:15"))
    (fiveam:is (search "time must be" (time-tool-error now "convertTime" (empty-json-object))))
    (fiveam:is (search "negative" (time-tool-error now "getTimeAgo" '(("daysAgo" . -1)))))
    (fiveam:is (search "year 1" (time-tool-error now "getTimeAgo" '(("daysAgo" . 1000000)))))))

(fiveam:test test-time-tools-appear-in-provider-declarations
  (let* ((bot (make-instance 'chatbot))
         (google-functions (mcp-val "functionDeclarations" (first (generate-content-request-tools bot))))
         (openai-functions (mapcar (lambda (item) (mcp-val "function" item)) (openai-request-tools bot))))
    (mapc (lambda (functions)
            (mapc (lambda (tool-name properties)
                    (let* ((declaration (find tool-name functions
                                              :test #'equal
                                              :key (lambda (item) (mcp-val "name" item))))
                           (json (cl-json:encode-json-to-string (mcp-val "parameters" declaration))))
                      (fiveam:is (not (null declaration)))
                      (mapc (lambda (property)
                              (fiveam:is (search (format nil "\"~A\":{" property) json)))
                            properties)))
                  '("getCurrentTime" "convertTime" "getTimeAgo")
                  '(("timezone")
                    ("time" "sourceTimezone" "targetTimezone")
                    ("timezone" "daysAgo" "hoursAgo" "minutesAgo" "secondsAgo"))))
          (list google-functions (interaction-request-tools bot) openai-functions))))
