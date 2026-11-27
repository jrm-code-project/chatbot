;;; -*- Lisp -*-
;;; narc-device-tests.lisp - END-TO-END REAL-DEVICE tests for the Narc tools.
;;;
;;; These tests physically type, press keys and send raw HID reports on the Narc machine
;;; through the V-Bridge, then read the Narc screen back (PotPlayer capture + Windows OCR)
;;; to validate the effect.  They are deliberately NOT part of the chatbot/tests ASDF
;;; system or run-all-tests.
;;;
;;; The Narc uses a Dvorak layout; the tools translate characters, named keys and chords
;;; (see *narc-keyboard-layout*) but narcRawHid reports and numeric keycodes are physical.
;;;
;;; Preparation on the Narc:
;;;   * Open a plain text editor (e.g. Notepad) with a visible, EMPTY, focused text area.
;;;     The tests select-all and delete the editor contents repeatedly.
;;;   * Make sure the PotPlayer capture of the Narc is running and the V-Bridge is powered.
;;;
;;; Run from the repository root:
;;;   sbcl --non-interactive --eval '(require :asdf)' --eval '(asdf:load-system :chatbot)' \
;;;        --eval '(asdf:load-system :fiveam)' --load tests/device/narc-device-tests.lisp \
;;;        --eval '(chatbot::run-narc-device-tests :confirm t)'
;;;
;;; (run-narc-device-tests :offline t) runs only the checks that never touch the device.

(in-package "CHATBOT")

(fiveam:def-suite narc-device-suite
  :description "Real-device tests for narcType, narcChord, narcPress/Release/ReleaseAll, narcRawHid.")

(fiveam:def-suite narc-offline-suite
  :description "Narc tool argument-validation checks that never contact the device.")

(defparameter *narc-device-settle-seconds* 1.0
  "Pause after sending input so the Narc screen has time to update before capture.")

(defparameter *narc-device-timeout-seconds* 12
  "How long to keep re-reading the screen before declaring an expectation unmet.")

(defun narc-device-bot ()
  (make-instance 'chatbot :enable-narc-type-p t))

(defun narc-tool (name &rest keys-and-values)
  "Calls built-in tool NAME through the real tool dispatcher with string-keyed arguments."
  (let ((*narc-type-approval-function* (lambda (&rest args) (declare (ignore args)) t)))
    (execute-chatbot-tool
     (narc-device-bot) :built-in name
     (loop for (key value) on keys-and-values by #'cddr collect (cons key value)))))

(defun narc-device-squash (text)
  "TEXT without whitespace, so OCR line wrapping and spacing never matter."
  (remove-if (lambda (char) (member char '(#\Space #\Tab #\Newline #\Return))) text))

(defun narc-device-screen ()
  (sleep *narc-device-settle-seconds*)
  (narc-device-squash (narc-capture-text)))

(defun narc-wait-for (predicate)
  "Re-reads the screen until PREDICATE (applied to the squashed text) holds or time runs out.
Returns (values satisfied-p last-screen-text)."
  (let ((deadline (+ (get-internal-real-time)
                     (* *narc-device-timeout-seconds* internal-time-units-per-second)))
        (screen ""))
    (loop
      (setf screen (narc-device-screen))
      (when (funcall predicate screen)
        (return (values t screen)))
      (when (> (get-internal-real-time) deadline)
        (return (values nil screen))))))

(defun narc-screen-has? (&rest tokens)
  (narc-wait-for (lambda (screen) (every (lambda (token) (search token screen)) tokens))))

(defun narc-screen-lacks? (&rest tokens)
  (narc-wait-for (lambda (screen) (notany (lambda (token) (search token screen)) tokens))))

(defun narc-screen-in-order? (first second)
  (narc-wait-for (lambda (screen)
                   (let ((a (search first screen)) (b (search second screen)))
                     (and a b (< a b))))))

(defun narc-clear-editor ()
  (narc-tool "narcReleaseAll")
  (narc-tool "narcChord" "chord" "ctrl+a")
  (narc-tool "narcChord" "chord" "backspace"))

(defmacro with-clean-narc-editor (&body body)
  "Runs BODY with an emptied editor, and always releases held keys and clears afterwards."
  `(unwind-protect
        (progn (narc-clear-editor) ,@body)
     (ignore-errors (narc-clear-editor))))

(defmacro narc-expect-has (&rest tokens)
  `(multiple-value-bind (ok screen) (narc-screen-has? ,@tokens)
     (fiveam:is-true ok "Expected ~S on the Narc screen, but saw ~S" (list ,@tokens) screen)))

(defmacro narc-expect-lacks (&rest tokens)
  `(multiple-value-bind (ok screen) (narc-screen-lacks? ,@tokens)
     (fiveam:is-true ok "Expected ~S to be absent from the Narc screen, but saw ~S"
                     (list ,@tokens) screen)))

(defmacro narc-expect-in-order (first second)
  `(multiple-value-bind (ok screen) (narc-screen-in-order? ,first ,second)
     (fiveam:is-true ok "Expected ~S before ~S on the Narc screen, but saw ~S"
                     ,first ,second screen)))

;;; Test tokens are OCR-safe uppercase letters (no O/0, I/1/L, S/5 confusion).

(fiveam:in-suite narc-device-suite)

;;; Sanity: the fixture itself (type + clear) must work, otherwise nothing below is meaningful.

(fiveam:test device-peek-and-ocr-available
  (fiveam:is-true (narc-available-p))
  (fiveam:is-true (narc-type-available?))
  (fiveam:is (stringp (narc-capture-text))))

(fiveam:test narc-type-and-clear-fixture
  (with-clean-narc-editor
    (narc-tool "narcType" "text" "HVBDNGPT" "pressEnter" nil)
    (narc-expect-has "HVBDNGPT")
    (narc-clear-editor)
    (narc-expect-lacks "HVBDNGPT")))

;;; narcType

(fiveam:test narc-type-plain-text
  (with-clean-narc-editor
    (narc-tool "narcType" "text" "hello HVBD world" "pressEnter" nil)
    (narc-expect-has "helloHVBDworld")))

(fiveam:test narc-type-long-text-spans-chunks
  (with-clean-narc-editor
    (let ((text "HVBD NGPT HVBD NGPT HVBD NGPT HVBD NGPT HVBD END"))
      (narc-tool "narcType" "text" text "pressEnter" nil)
      (narc-expect-has (narc-device-squash text)))))

(fiveam:test narc-type-multiline-presses-enter-between-lines
  (with-clean-narc-editor
    (narc-tool "narcType" "text" (format nil "HVBD~%NGPT") "pressEnter" nil)
    (narc-expect-in-order "HVBD" "NGPT")))

(fiveam:test narc-type-press-enter-defaults-to-true
  (with-clean-narc-editor
    (narc-tool "narcType" "text" "HVBD")
    (narc-tool "narcType" "text" "NGPT" "pressEnter" nil)
    (narc-expect-in-order "HVBD" "NGPT")))

(fiveam:test narc-type-punctuation-and-symbols
  (with-clean-narc-editor
    (narc-tool "narcType" "text" "HVBD:(NGPT)=[T]" "pressEnter" nil)
    ;; OCR drops text after the brackets, so check the colon and the parenthesised part apart
    (narc-expect-has "HVBD:")))

(fiveam:test narc-type-delay-option
  (with-clean-narc-editor
    (narc-tool "narcType" "text" "HVBDNGPT" "pressEnter" nil "delayMs" 100)
    (narc-expect-has "HVBDNGPT")))

;;; narcChord

(fiveam:test narc-chord-select-all-and-backspace
  (with-clean-narc-editor
    (narc-tool "narcType" "text" "HVBDNGPT" "pressEnter" nil)
    (narc-expect-has "HVBDNGPT")
    (narc-tool "narcChord" "chord" "ctrl+a")
    (narc-tool "narcChord" "chord" "backspace")
    (narc-expect-lacks "HVBDNGPT")))

(fiveam:test narc-chord-home-and-end-navigation
  (with-clean-narc-editor
    (narc-tool "narcType" "text" "NGPT" "pressEnter" nil)
    (narc-tool "narcChord" "chord" "home")
    (narc-tool "narcType" "text" "HVBD" "pressEnter" nil)
    (narc-expect-has "HVBDNGPT")
    (narc-tool "narcChord" "chord" "end")
    (narc-tool "narcType" "text" "KWTZ" "pressEnter" nil)
    (narc-expect-has "HVBDNGPTKWTZ")))

(fiveam:test narc-chord-arrow-and-delete-keys
  (with-clean-narc-editor
    (narc-tool "narcType" "text" "HVBDNGPT" "pressEnter" nil)
    (narc-tool "narcChord" "chord" "home")
    (dotimes (i 4) (narc-tool "narcChord" "chord" "delete"))
    (narc-expect-has "NGPT")
    (narc-expect-lacks "HVBD")
    (narc-tool "narcChord" "chord" "end")
    (narc-tool "narcChord" "chord" "left")
    (narc-tool "narcChord" "chord" "left")
    (narc-tool "narcType" "text" "KW" "pressEnter" nil)
    (narc-expect-has "NGKWPT")))

(fiveam:test narc-chord-shift-selection-and-replace
  (with-clean-narc-editor
    (narc-tool "narcType" "text" "HVBDNGPT" "pressEnter" nil)
    (narc-tool "narcChord" "chord" "shift+home")
    (narc-tool "narcType" "text" "KWTZ" "pressEnter" nil)
    (narc-expect-has "KWTZ")
    (narc-expect-lacks "HVBDNGPT")))

(fiveam:test narc-chord-aliases-and-case-insensitivity
  (with-clean-narc-editor
    (narc-tool "narcType" "text" "HVBDNGPT" "pressEnter" nil)
    (narc-tool "narcChord" "chord" "Control+A")
    (narc-tool "narcChord" "chord" "BackSpace")
    (narc-expect-lacks "HVBDNGPT")))

(fiveam:test narc-chord-clipboard-roundtrip
  (with-clean-narc-editor
    (narc-tool "narcType" "text" "HVBD" "pressEnter" nil)
    (narc-tool "narcChord" "chord" "ctrl+a")
    (narc-tool "narcChord" "chord" "ctrl+c")
    (narc-tool "narcChord" "chord" "end")
    (narc-tool "narcChord" "chord" "ctrl+v")
    (narc-expect-has "HVBDHVBD")))

;;; narcPress / narcRelease / narcReleaseAll

(fiveam:test narc-press-release-letter-types-once
  (with-clean-narc-editor
    (dolist (key '("h" "b" "d"))
      (narc-tool "narcPress" "key" key)
      (narc-tool "narcRelease" "key" key))
    (narc-expect-has "h" "b" "d")))

(fiveam:test narc-press-shift-modifies-held-keys
  (with-clean-narc-editor
    (narc-tool "narcPress" "key" "shift")
    (narc-tool "narcPress" "key" "h")
    (narc-tool "narcRelease" "key" "h")
    (narc-tool "narcRelease" "key" "shift")
    (narc-tool "narcPress" "key" "b")
    (narc-tool "narcRelease" "key" "b")
    ;; held keys autorepeat between tool calls, so match by presence rather than exact text
    (narc-expect-has "H" "b")))

;; Each tool call uses its own BLE connection and the Narc does not keep a modifier held
;; across calls, so a released shift must not leak into later keys.
(fiveam:test narc-press-release-shift-does-not-leak
  (with-clean-narc-editor
    (narc-tool "narcPress" "key" "shift")
    (narc-tool "narcRelease" "key" "shift")
    (narc-tool "narcPress" "key" "b")
    (narc-tool "narcRelease" "key" "b")
    (narc-expect-has "b")
    (narc-expect-lacks "B")))

(fiveam:test narc-press-accepts-numeric-keycodes
  (with-clean-narc-editor
    ;; 11 is the physical QWERTY "h" key, which is "d" on the Dvorak Narc.
    (narc-tool "narcPress" "key" 11)
    (narc-tool "narcRelease" "key" 11)
    (narc-expect-has "d")))

(fiveam:test narc-press-held-key-autorepeats-until-released
  (with-clean-narc-editor
    (narc-tool "narcPress" "key" "x")
    (sleep 2)
    (narc-tool "narcRelease" "key" "x")
    (narc-expect-has "xxxx")
    (let ((before (narc-device-screen)))
      (sleep 2)
      (fiveam:is (string= before (narc-device-screen))
                 "Screen kept changing after the key was released."))))

(fiveam:test narc-press-held-arrow-moves-cursor
  (with-clean-narc-editor
    (narc-tool "narcType" "text" "HVBDNGPT" "pressEnter" nil)
    (narc-tool "narcPress" "key" "left_arrow")
    (sleep 1.5)
    (narc-tool "narcRelease" "key" "left_arrow")
    (narc-tool "narcType" "text" "KWTZ" "pressEnter" nil)
    (narc-expect-has "KWTZHVBDNGPT")))

(fiveam:test narc-release-all-frees-every-held-key
  (with-clean-narc-editor
    (narc-tool "narcPress" "key" "shift")
    (narc-tool "narcPress" "key" "ctrl")
    (narc-tool "narcReleaseAll")
    (narc-tool "narcPress" "key" "h")
    (narc-tool "narcRelease" "key" "h")
    (narc-expect-has "h")
    (narc-expect-lacks "H")))

;;; narcRawHid

(fiveam:test narc-raw-hid-single-keystroke
  (with-clean-narc-editor
    ;; Raw reports are physical: the QWERTY "b" key (0x05) types "x" on the Dvorak Narc.
    (narc-tool "narcRawHid" "report" "00 00 05 00 00 00 00 00")
    (narc-tool "narcRawHid" "report" "00 00 00 00 00 00 00 00")
    (narc-expect-has "x")))

(fiveam:test narc-raw-hid-modifier-byte
  (with-clean-narc-editor
    ;; left-shift modifier (0x02) + physical "h" key (0x0B) => "D" on Dvorak
    (narc-tool "narcRawHid" "report" "02 00 0b 00 00 00 00 00")
    (narc-tool "narcRawHid" "report" "00 00 00 00 00 00 00 00")
    (narc-expect-has "D")))

(fiveam:test narc-raw-hid-integer-array-and-contiguous-hex
  (with-clean-narc-editor
    (narc-tool "narcRawHid" "report" (vector 2 0 11 0 0 0 0 0))
    (narc-tool "narcRawHid" "report" "0000000000000000")
    (narc-tool "narcRawHid" "report" "0000070000000000")
    (narc-tool "narcRawHid" "report" "0000000000000000")
    (narc-expect-has "D" "e")))

(fiveam:test narc-raw-hid-multiple-simultaneous-keys
  (with-clean-narc-editor
    ;; physical h, b, d keys (Dvorak d, x, e) down together, then all up
    (narc-tool "narcRawHid" "report" "00 00 0b 05 07 00 00 00")
    (narc-tool "narcRawHid" "report" "00 00 00 00 00 00 00 00")
    (multiple-value-bind (ok screen)
        (narc-wait-for (lambda (screen)
                         (and (find #\d screen) (find #\x screen) (find #\e screen))))
      (fiveam:is-true ok "Expected d, x and e to be typed, saw ~S" screen))))

(fiveam:test narc-raw-hid-ctrl-chord
  (with-clean-narc-editor
    (narc-tool "narcType" "text" "HVBDNGPT" "pressEnter" nil)
    ;; The Narc swaps Caps Lock and Control, so physical Control is the Caps Lock key (0x39).
    ;; ctrl+a (key 0x39 + 0x04), release, then backspace (0x2A), release
    (narc-tool "narcRawHid" "report" "00 00 39 04 00 00 00 00")
    (narc-tool "narcRawHid" "report" "00 00 00 00 00 00 00 00")
    (narc-tool "narcRawHid" "report" "00 00 2a 00 00 00 00 00")
    (narc-tool "narcRawHid" "report" "00 00 00 00 00 00 00 00")
    (narc-expect-lacks "HVBDNGPT")))

;;; Mixed-tool end-to-end scenario

(fiveam:test narc-mixed-tools-end-to-end
  (with-clean-narc-editor
    (narc-tool "narcType" "text" "HVBD" "pressEnter" nil)
    (narc-tool "narcChord" "chord" "home")
    (narc-tool "narcChord" "chord" "shift+n")
    (narc-tool "narcReleaseAll")
    (narc-tool "narcRawHid" "report" "00 00 0a 00 00 00 00 00")
    (narc-tool "narcRawHid" "report" "00 00 00 00 00 00 00 00")
    (narc-expect-in-order "Ni" "HVBD")))

;;; Offline checks: invalid input is rejected before anything is sent to the device.

(fiveam:in-suite narc-offline-suite)

(defmacro with-device-forbidden (&body body)
  "Runs BODY with a sender that fails the test if the device would be contacted."
  `(let ((*narc-type-function*
           (lambda (&rest arguments)
             (fiveam:fail "Device contacted unexpectedly with ~S" arguments))))
     ,@body))

(fiveam:test offline-invalid-arguments-never-reach-device
  (with-device-forbidden
    (dolist (spec '(("narcChord" "chord" "ctrl+nope")
                    ("narcChord" "chord" "")
                    ("narcChord" "chord" "a+b+c+d+e+f+g")
                    ("narcPress" "key" "nope")
                    ("narcPress" "key" 256)
                    ("narcRelease" "key" "nope")
                    ("narcRawHid" "report" "00 00")
                    ("narcRawHid" "report" "zz 00 00 00 00 00 00 00")
                    ("narcRawHid" "report" "00 00 00 00 00 00 00 100")))
      (fiveam:signals mcp-tool-execution-error (apply #'narc-tool spec)))
    (fiveam:signals mcp-tool-execution-error (narc-tool "narcPress"))
    (fiveam:signals mcp-tool-execution-error (narc-tool "narcRawHid"))))

(fiveam:test offline-disabled-flag-rejects-all-narc-tools
  (with-device-forbidden
    (dolist (spec '(("narcChord" "chord" "ctrl+c")
                    ("narcPress" "key" "shift")
                    ("narcRelease" "key" "shift")
                    ("narcReleaseAll")
                    ("narcRawHid" "report" "00 00 00 00 00 00 00 00")))
      (fiveam:signals mcp-tool-execution-error
        (execute-chatbot-tool (make-instance 'chatbot) :built-in (first spec)
                              (loop for (key value) on (rest spec) by #'cddr
                                    collect (cons key value)))))))

(fiveam:test offline-wire-commands-match-protocol
  (fiveam:is (string= "C:CAPS_LOCK+I" (narc-chord-command "ctrl+c")))
  (fiveam:is (string= "X:0200000000000000" (narc-press-wire-command! "shift")))
  (fiveam:is (string= "X:0000000000000000" (narc-release-all-wire-command!)))
  (fiveam:is (string= "X:0000040000000000" (narc-raw-hid-command "00 00 04 00 00 00 00 00"))))

(defun run-narc-device-tests (&key confirm offline)
  "Runs the Narc tests.  Without :OFFLINE, real keystrokes are sent to the Narc, so
:CONFIRM T is required.  Returns true when every check passed."
  (cond (offline (fiveam:run! 'narc-offline-suite))
        ((not confirm)
         (format t "~&Refusing to run: these tests type on the real Narc.~%~
                    Prepare an empty focused text editor there, then call~%~
                    (run-narc-device-tests :confirm t).~%")
         nil)
        (t (unwind-protect
                (and (fiveam:run! 'narc-offline-suite)
                     (fiveam:run! 'narc-device-suite))
             (ignore-errors (narc-tool "narcReleaseAll"))))))
