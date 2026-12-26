;;; -*- Lisp -*-
;;; narc.lisp - Narc prompt and related utilities

(in-package "CHATBOT")

(defparameter *narc-grab-script*
  #p"C:/Users/bitdi/.Personas/V/narc_grab_frame.ps1"
  "Path to the background PotPlayer frame capture script.")

(defparameter *narc-script-path*
  #p"C:/Users/bitdi/.Personas/V/narc_capture.ps1"
  "Path to the background PotPlayer trigger and OCR extractor.")

(defun narc-capture-text ()
  "Silently triggers PotPlayer to snap a frame from the Narc, 
runs Windows OCR, and returns the transcribed text as a string."
  (with-output-to-string (s)
    (uiop:run-program
     (list "powershell" "-NoProfile" "-ExecutionPolicy" "Bypass"
           "-File" (uiop:native-namestring *narc-script-path*))
     :output s
     :error-output nil)))

(defparameter *narc-usb-id* "0fd9:009b"
  "USB vendor and product of the Elgato 4K X capture card that shows the Narc's screen, by which
DJOS asks the PC it runs on for it.")

(defparameter *narc-djos-image-path* #p"/tmp/narc_snap.jpg"
  "JPEG written by a capture on DJOS, whose /tmp/ is in memory.")

(defparameter *narc-capture-width* 1920
  "Width of the image returned by narcPeek.")

(defparameter *narc-capture-height* 1080
  "Height of the image returned by narcPeek.")

(defgeneric capture-narc-frame! (platform)
  (:documentation "Captures the Narc's current screen into a JPEG file, by the means of PLATFORM, and returns its pathname.")
  (:method ((platform (eql :windows)))
    "Triggers PotPlayer, which must be showing the capture card, to snap the current frame into a new file."
    (let ((output
            (string-trim
             '(#\Space #\Tab #\Newline #\Return)
             (with-output-to-string (s)
               (uiop:run-program
                (list "powershell" "-NoProfile" "-ExecutionPolicy" "Bypass"
                      "-File" (uiop:native-namestring *narc-grab-script*))
                :output s
                :error-output nil)))))
      (pathname output)))
  (:method ((platform (eql :djos)))
    "Reads the capture card itself with DJOS's driver, which no program on the PC may be using meanwhile."
    (handler-case
        (progn (write-djos-camera-frame! *narc-djos-image-path* *narc-usb-id*
                                         *narc-capture-width* *narc-capture-height*)
               *narc-djos-image-path*)
      (error (condition)
        (error "~A ~A" condition
               "The PC that runs DJOS must have the capture card plugged in, shared (share-usb.ps1) and not open in PotPlayer or another program.")))))

(defun narc-capture-image-path ()
  "Captures the current Narc frame by the means of CAPTURE-PLATFORM and returns
the absolute pathname to the newly captured JPEG file."
  (capture-narc-frame! (capture-platform)))

(defun narc-peek-ocr (&optional prompt)
  "Peeks at the Narc screen.
If PROMPT is nil, prints the transcribed screen text.
If PROMPT is provided, sends the transcribed text along with your question 
directly to V for analysis."
  (let ((screen-text (narc-capture-text)))
    (if (or (null prompt) (string= prompt ""))
        (progn
          (format t "~%=== NARC SCREEN TEXT ===~%~A~%========================~%" screen-text)
          screen-text)
        ;; Call your conversational REPL function here:
        (chat prompt :extra screen-text))))

(defgeneric narc-capture-available? (platform)
  (:documentation "Returns true when PLATFORM has the means to capture the Narc's screen.")
  (:method ((platform (eql :windows)))
    "The PotPlayer frame capture script exists on this machine."
    (and (probe-file *narc-grab-script*) t))
  (:method ((platform (eql :djos)))
    "DJOS is recent enough to have a camera driver."
    (let ((snapshot (and (find-package "DJOS-SYSTEM") (find-symbol "CAMERA-SNAPSHOT" "DJOS-SYSTEM"))))
      (and snapshot (fboundp snapshot) t))))

(defun narc-available-p ()
  "True when this machine has the means to capture the Narc's screen."
  (narc-capture-available? (capture-platform)))

(defun narc-peek-frame ()
  "Captures a raw JPEG of the Narc and returns it as a tool media result
carrying the image's MIME type and base64 data."
  (let* ((image-path (narc-capture-image-path))
         (attachment (make-chat-file-attachment image-path)))
    (format t "~&[NARC] Captured frame: ~A~%" image-path)
    (make-tool-media-result :mime-type (cdr (assoc :mime-type attachment))
                            :base64-data (cdr (assoc :base64-data attachment))
                            :description (format nil "Narc screen capture (~A)"
                                                 (cdr (assoc :display-name attachment))))))

(defun narc-peek (&key (prompt "What is on the screen right now?"))
  "Captures a raw JPEG of the Narc and sends it directly to V's vision model.
If PROMPT is not specified, defaults to asking for a general screen breakdown."
  (let ((image-path (narc-capture-image-path)))
    (format t "~&[NARC] Captured frame: ~A~%" image-path)
    ;; Dispatches the raw image and prompt to V's multimodal interface:
    (chat prompt :file image-path)))

(defparameter *narc-python* "python"
  "Python executable used to run the V-Bridge BLE sender.")

(defparameter *narc-ble-script* nil
  "Path to the V-Bridge BLE sender script; NIL means the copy shipped next to this file.")

(defparameter *narc-enter-command* "C:ENTER"
  "V-Bridge command line that presses the Enter key.")

(defparameter *narc-type-chunk-size* 1
  "Maximum characters per acknowledged K: typing command.
The default applies the sender's delay after every character to avoid dropped keys.")

(defun narc-ble-script-path ()
  (or *narc-ble-script*
      (asdf:system-relative-pathname "chatbot" "src/tools/narc_ble_send.py")))

(defun narc-type-available? ()
  "True when the V-Bridge BLE sender script exists on this machine."
  (and (probe-file (narc-ble-script-path)) t))

(defun narc-split-lines (text)
  (loop with start = 0
        for end = (position #\Newline text :start start)
        collect (subseq text start end)
        while end
        do (setf start (1+ end))))

(defparameter *narc-keyboard-layout* :dvorak
  "Layout the Narc operating system uses: :DVORAK or :QWERTY.  The V-Bridge sends physical
(QWERTY-position) keys, so for :DVORAK every character is translated to the QWERTY key
that sits where the wanted character is on a Dvorak keyboard.")

(defparameter *narc-dvorak-unshifted*
  "`1234567890/=',.pyfgcrl()\\aoeuidhtns-;qjkxbmwvz"
  "Dvorak characters, key by key, in the order of *NARC-QWERTY-UNSHIFTED*.")

(defparameter *narc-qwerty-unshifted*
  "`1234567890-=qwertyuiop[]\\asdfghjkl;'zxcvbnm,./"
  "QWERTY characters on the physical keys of the US ANSI layout, unshifted.")

(defparameter *narc-dvorak-shifted*
  "~!@#$%^&*{}?+\"<>PYFGCRL[]|AOEUIDHTNS_:QJKXBMWVZ"
  "Dvorak characters, key by key, in the order of *NARC-QWERTY-SHIFTED*.")

(defparameter *narc-qwerty-shifted*
  "~!@#$%^&*()_+QWERTYUIOP{}|ASDFGHJKL:\"ZXCVBNM<>?"
  "QWERTY characters on the physical keys of the US ANSI layout, shifted.")

(defun narc-layout-char (char)
  "Returns the QWERTY character to send so that CHAR appears on the Narc."
  (if (eq *narc-keyboard-layout* :dvorak)
      (let ((unshifted (position char *narc-dvorak-unshifted*)))
        (if unshifted
            (char *narc-qwerty-unshifted* unshifted)
            (let ((shifted (position char *narc-dvorak-shifted*)))
              (if shifted (char *narc-qwerty-shifted* shifted) char))))
      char))

(defun narc-layout-text (text)
  (map 'string #'narc-layout-char text))

(defun narc-type-commands (text &key (press-enter t))
  "Returns the V-Bridge command lines that type TEXT: K: commands of at most
*NARC-TYPE-CHUNK-SIZE* characters, with a separate Enter command for every newline
(firmware commands are newline-terminated, so newlines cannot be sent in-band).
When PRESS-ENTER is true and TEXT does not end in a newline, a final Enter is added.
Signals an error for text the US keyboard layout cannot type."
  (let ((text (remove #\Return text)))
    (loop for char across text
          unless (or (char= char #\Newline) (char= char #\Tab) (<= 32 (char-code char) 126))
            do (error "narcType can only type printable ASCII, newlines and tabs; got character code ~D."
                      (char-code char)))
    (let* ((lines (narc-split-lines text))
           (last-index (1- (length lines))))
      (loop for line in lines
            for index from 0
            append (loop for start from 0 below (length line) by *narc-type-chunk-size*
                         collect (concatenate 'string "K:"
                                              (narc-layout-text
                                               (subseq line start (min (length line)
                                                                       (+ start *narc-type-chunk-size*))))))
            when (if (= index last-index)
                     (and press-enter (plusp (length line)))
                     t)
              collect *narc-enter-command*))))

(defun narc-pressed-enter? (commands)
  "True when COMMANDS include an Enter key press."
  (and (member *narc-enter-command* commands :test #'string=) t))

(defun narc-type! (commands &key (delay-ms 50))
  "Sends the V-Bridge COMMANDS over BLE by running the sender script, pausing DELAY-MS
after each acknowledged command.  Signals an error when the script fails."
  (multiple-value-bind (output error-output exit-code)
      (uiop:run-program (list *narc-python* (uiop:native-namestring (narc-ble-script-path))
                              "--delay-ms" (princ-to-string delay-ms))
                        :input (make-string-input-stream
                                (format nil "~{~A~%~}" commands))
                        :output :string
                        :error-output :string
                        :ignore-error-status t)
    (unless (zerop exit-code)
      (error "V-Bridge send failed (exit ~D): ~A" exit-code
             (string-trim '(#\Space #\Newline #\Return) (concatenate 'string error-output output))))
    (length commands)))

(defparameter *narc-modifier-bits*
  '(("ctrl" . 1) ("control" . 1) ("shift" . 2) ("alt" . 4) ("option" . 4) ("gui" . 8) ("win" . 8)
    ("windows" . 8) ("super" . 8) ("cmd" . 8) ("meta" . 8)
    ("rctrl" . 16) ("rcontrol" . 16) ("rshift" . 32) ("ralt" . 64) ("altgr" . 64) ("rgui" . 128)
    ("rwin" . 128))
  "Standard USB HID modifier bitmask values by key name.")

(defparameter *narc-key-codes*
  (append
   (loop for char across "abcdefghijklmnopqrstuvwxyz" for code from 4
         collect (cons (string char) code))
   (loop for char across "1234567890" for code from 30
         collect (cons (string char) code))
   (loop for n from 1 to 12 collect (cons (format nil "f~D" n) (+ 57 n)))
   '(("return" . 40) ("enter" . 40) ("escape" . 41) ("esc" . 41) ("backspace" . 42) ("tab" . 43)
     ("space" . 44) ("minus" . 45) ("-" . 45) ("equals" . 46) ("=" . 46)
     ("leftbracket" . 47) ("[" . 47) ("rightbracket" . 48) ("]" . 48)
     ("backslash" . 49) ("\\" . 49) ("semicolon" . 51) (";" . 51) ("quote" . 52) ("'" . 52)
     ("grave" . 53) ("`" . 53) ("comma" . 54) ("," . 54) ("period" . 55) ("." . 55)
     ("slash" . 56) ("/" . 56) ("capslock" . 57)
     ("printscreen" . 70) ("scrolllock" . 71) ("pause" . 72) ("insert" . 73) ("home" . 74)
     ("pageup" . 75) ("delete" . 76) ("del" . 76) ("end" . 77) ("pagedown" . 78)
     ("right" . 79) ("left" . 80) ("down" . 81) ("up" . 82) ("menu" . 101)))
  "USB HID keyboard usage codes by key name.")

(defparameter *narc-chord-max-keys* 6)

(defparameter *narc-swap-caps-lock-and-control* t
  "True when the Narc OS swaps Caps Lock and Left Control, so the Control key must be sent
as the Caps Lock HID code and vice versa.")

(defparameter *narc-caps-lock-code* 57)
(defparameter *narc-left-control-code* 224)

(defun narc-swapped-control-name? (name)
  (and *narc-swap-caps-lock-and-control*
       (member name '("ctrl" "control") :test #'string=)))

(defun narc-swapped-caps-lock-name? (name)
  (and *narc-swap-caps-lock-and-control* (string= name "capslock")))

(defun narc-chord-part-name (part)
  (string-downcase (string-trim " " (if (symbolp part) (symbol-name part) part))))

(defun narc-chord-parts (chord)
  "Returns the list of key-name strings in CHORD (a \"ctrl+c\" string, or a list/vector of names)."
  (cond ((stringp chord)
         (let ((trimmed (string-trim " " chord)))
           (if (and (> (length trimmed) 1) (char= #\+ (char trimmed (1- (length trimmed)))))
               (error "Chord ~S ends with '+'; spell the plus key as \"equals\" with shift." chord)
               (loop with start = 0
                     for end = (position #\+ trimmed :start start)
                     collect (narc-chord-part-name (subseq trimmed start end))
                     while end do (setf start (1+ end))))))
        ((and (vectorp chord) (not (stringp chord))) (narc-chord-parts (coerce chord 'list)))
        ((and (listp chord) chord (every (lambda (part) (or (stringp part) (symbolp part))) chord))
         (mapcar #'narc-chord-part-name chord))
        (t (error "A chord must be a string like \"ctrl+c\" or a list of key names."))))

(defparameter *narc-punctuation-names*
  '(("minus" . #\-) ("equals" . #\=) ("leftbracket" . #\[) ("rightbracket" . #\])
    ("backslash" . #\\) ("semicolon" . #\;) ("quote" . #\') ("grave" . #\`)
    ("comma" . #\,) ("period" . #\.) ("slash" . #\/))
  "Key names that stand for a character, and so follow the keyboard layout.")

(defun narc-physical-key-code (name)
  "Returns the HID code to send for the key called NAME as labelled on the Narc's layout,
or NIL when NAME is unknown.  Character keys are translated for the configured layout;
named keys such as enter, arrows and F-keys are not."
  (let ((code (cdr (assoc name *narc-key-codes* :test #'string=))))
    (when code
      (let ((char (if (= (length name) 1)
                      (char name 0)
                      (cdr (assoc name *narc-punctuation-names* :test #'string=)))))
        (or (and char
                 (eq *narc-keyboard-layout* :dvorak)
                 (cdr (assoc (string (narc-layout-char char)) *narc-key-codes*
                             :test #'string=)))
            code)))))
(defun parse-narc-chord (chord)
  "Parses CHORD into (values MODIFIER-MASK KEYCODES) using USB HID values.
Signals an error for unknown names, an empty chord, or more than *NARC-CHORD-MAX-KEYS* keys."
  (let ((mask 0) (codes '()))
    (dolist (name (narc-chord-parts chord))
      (let ((modifier (cdr (assoc name *narc-modifier-bits* :test #'string=)))
            (code (narc-physical-key-code name)))
        (cond ((narc-swapped-control-name? name) (pushnew *narc-caps-lock-code* codes))
              ((narc-swapped-caps-lock-name? name) (setf mask (logior mask 1)))
              (modifier (setf mask (logior mask modifier)))
              (code (pushnew code codes))
              (t (error "Unknown key name ~S in chord." name)))))
    (when (and (zerop mask) (null codes))
      (error "The chord is empty."))
    (when (> (length codes) *narc-chord-max-keys*)
      (error "A chord can have at most ~D non-modifier keys." *narc-chord-max-keys*))
    (values mask (nreverse codes))))

(defparameter *narc-modifier-keycode-names*
  '("LEFT_CONTROL" "LEFT_SHIFT" "LEFT_ALT" "LEFT_GUI"
    "RIGHT_CONTROL" "RIGHT_SHIFT" "RIGHT_ALT" "RIGHT_GUI")
  "Firmware (adafruit_hid Keycode) names for the modifier mask bits, lowest bit first.")

(defparameter *narc-keycode-names*
  (append
   (loop for char across "ABCDEFGHIJKLMNOPQRSTUVWXYZ" for code from 4
         collect (cons code (string char)))
   (loop for name in '("ONE" "TWO" "THREE" "FOUR" "FIVE" "SIX" "SEVEN" "EIGHT" "NINE" "ZERO")
         for code from 30 collect (cons code name))
   (loop for n from 1 to 12 collect (cons (+ 57 n) (format nil "F~D" n)))
   '((40 . "ENTER") (41 . "ESCAPE") (42 . "BACKSPACE") (43 . "TAB") (44 . "SPACEBAR")
     (45 . "MINUS") (46 . "EQUALS") (47 . "LEFT_BRACKET") (48 . "RIGHT_BRACKET")
     (49 . "BACKSLASH") (51 . "SEMICOLON") (52 . "QUOTE") (53 . "GRAVE_ACCENT")
     (54 . "COMMA") (55 . "PERIOD") (56 . "FORWARD_SLASH") (57 . "CAPS_LOCK")
     (70 . "PRINT_SCREEN") (71 . "SCROLL_LOCK") (72 . "PAUSE") (73 . "INSERT") (74 . "HOME")
     (75 . "PAGE_UP") (76 . "DELETE") (77 . "END") (78 . "PAGE_DOWN")
     (79 . "RIGHT_ARROW") (80 . "LEFT_ARROW") (81 . "DOWN_ARROW") (82 . "UP_ARROW")
     (101 . "APPLICATION")))
  "Firmware (adafruit_hid Keycode) names by USB HID usage code.")

(defun narc-chord-command (chord)
  "Returns the V-Bridge C: command line for CHORD, e.g. \"C:LEFT_CONTROL+C\".  The firmware
looks each name up in adafruit_hid's Keycode and silently ignores unknown ones."
  (multiple-value-bind (mask codes) (parse-narc-chord chord)
    (let ((names (append
                  (loop for name in *narc-modifier-keycode-names* for bit from 0
                        when (logbitp bit mask) collect name)
                  (mapcar (lambda (code)
                            (or (cdr (assoc code *narc-keycode-names*))
                                (error "Key code ~D has no firmware name." code)))
                          codes))))
      (format nil "C:~{~A~^+~}" names))))

(defun narc-chord-wire-commands (chord)
  "Returns the V-Bridge command lines that perform CHORD."
  (list (narc-chord-command chord)))

(defparameter *narc-modifier-key-codes*
  '(("ctrl" . 224) ("control" . 224) ("shift" . 225) ("alt" . 226) ("option" . 226)
    ("gui" . 227) ("win" . 227) ("windows" . 227) ("super" . 227) ("cmd" . 227) ("meta" . 227)
    ("rctrl" . 228) ("rcontrol" . 228) ("rshift" . 229) ("ralt" . 230) ("altgr" . 230)
    ("rgui" . 231) ("rwin" . 231))
  "USB HID usage codes of the modifier keys, for pressing them individually.")

(defparameter *narc-key-aliases*
  '(("pgup" . "pageup") ("pgdn" . "pagedown") ("downarrow" . "down") ("uparrow" . "up")
    ("leftarrow" . "left") ("rightarrow" . "right") ("bksp" . "backspace") ("del" . "delete"))
  "Alternative spellings of key names, after underscores and hyphens are removed.")

(defun narc-key-name (key)
  (let* ((name (narc-chord-part-name key))
         (stripped (remove-if (lambda (char) (member char '(#\_ #\-))) name))
         (stripped (if (zerop (length stripped)) name stripped)))
    (or (cdr (assoc stripped *narc-key-aliases* :test #'string=)) stripped)))

(defun parse-narc-key (key)
  "Returns the USB HID usage code for KEY, a key name or an integer code from 0 to 255."
  (cond ((integerp key)
         (if (<= 0 key 255) key (error "Keycode ~D is outside 0-255." key)))
        ((or (stringp key) (symbolp key))
         (let* ((raw (narc-chord-part-name key))
                (name (narc-key-name key)))
           (cond ((and (plusp (length raw)) (every #'digit-char-p raw)
                       (not (assoc raw *narc-key-codes* :test #'string=)))
                  (parse-narc-key (parse-integer raw)))
                 ((narc-swapped-control-name? name) *narc-caps-lock-code*)
                 ((narc-swapped-caps-lock-name? name) *narc-left-control-code*)
                 ((or (cdr (assoc name *narc-modifier-key-codes* :test #'string=))
                      (narc-physical-key-code raw)
                      (narc-physical-key-code name)))
                 (t (error "Unknown key name ~S." key)))))
        (t (error "A key must be a name string or an integer keycode."))))

(defvar *narc-held-keycodes* '()
  "HID usage codes (including modifiers 224-231) that narcPress is holding on the Narc.")

(defun narc-held-report (codes)
  "Returns the 8-byte raw HID report for holding CODES."
  (let ((mask 0) (keys '()))
    (dolist (code codes)
      (if (<= 224 code 231)
          (setf mask (logior mask (ash 1 (- code 224))))
          (push code keys)))
    (let ((keys (subseq (append (nreverse keys) (make-list 6 :initial-element 0)) 0 6)))
      (cons mask (cons 0 keys)))))

(defun narc-held-keys-command! (new-codes)
  "Records NEW-CODES as the held keys and returns the raw report command that applies them.
Held state lives here because the firmware's P:/R: commands do not hold keys on the Narc."
  (setf *narc-held-keycodes* new-codes)
  (narc-raw-hid-command (narc-held-report new-codes)))

(defun narc-press-wire-command! (key)
  (let ((code (parse-narc-key key)))
    (narc-held-keys-command! (adjoin code *narc-held-keycodes*))))

(defun narc-release-wire-command! (key)
  (let ((code (parse-narc-key key)))
    (narc-held-keys-command! (remove code *narc-held-keycodes*))))

(defun narc-release-all-wire-command! ()
  (narc-held-keys-command! '()))

(defun narc-hex-report-bytes (text)
  (narc-hex-tokens-bytes
   text (remove-if (lambda (char) (member char '(#\Space #\Tab #\,))) text)))
(defun narc-strip-hex-prefix (token)
  (if (and (> (length token) 2) (char= #\0 (char token 0)) (char-equal #\x (char token 1)))
      (subseq token 2)
      token))

(defun narc-hex-tokens-bytes (text cleaned)
  "Reads TEXT as whitespace/comma separated hex bytes, or as CLEANED contiguous hex digits."
  (let ((tokens (loop with start = 0
                      with separators = '(#\Space #\Tab #\,)
                      for end = (position-if (lambda (c) (member c separators)) text :start start)
                      for token = (subseq text start end)
                      when (plusp (length token)) collect (narc-strip-hex-prefix token)
                      while end do (setf start (1+ end)))))
    (flet ((parse (digits)
             (unless (and (plusp (length digits)) (every (lambda (c) (digit-char-p c 16)) digits))
               (error "~S is not valid hex." digits))
             (parse-integer digits :radix 16)))
      (if (> (length tokens) 1)
          (mapcar (lambda (token)
                    (unless (<= (length token) 2)
                      (error "Hex byte ~S has more than two digits." token))
                    (parse token))
                  tokens)
          (let ((digits (narc-strip-hex-prefix (remove-if (lambda (c) (member c '(#\_ #\-))) cleaned))))
            (unless (evenp (length digits))
              (error "Hex report has an odd number of digits."))
            (loop for i from 0 below (length digits) by 2
                  collect (parse (subseq digits i (+ i 2)))))))))

(defun parse-narc-hid-report (report)
  "Returns the 8 report bytes of REPORT, a hex string or a sequence of 8 integers."
  (let ((bytes (cond ((stringp report) (narc-hex-report-bytes report))
                     ((and (vectorp report) (not (stringp report))) (coerce report 'list))
                     ((listp report) report)
                     (t (error "A report must be a hex string or an array of 8 integers.")))))
    (unless (= (length bytes) 8)
      (error "A HID report must be exactly 8 bytes, got ~D." (length bytes)))
    (dolist (byte bytes)
      (unless (and (integerp byte) (<= 0 byte 255))
        (error "Report byte ~S is not an integer from 0 to 255." byte)))
    bytes))

(defun narc-raw-hid-command (report)
  "Returns the V-Bridge X: command for REPORT, e.g. \"X:0000040000000000\"."
  (format nil "X:~{~2,'0X~}" (parse-narc-hid-report report)))

(defparameter *narc-screen-width* 1920
  "Narc screen width in pixels; the firmware's A: command scales X against this width.")

(defparameter *narc-screen-height* 1080
  "Narc screen height in pixels; the firmware's A: command scales Y against this height.")

(defparameter *narc-capture-content-x-offset* 96
  "Left edge of the Narc screen content in the narcPeek capture.")

(defparameter *narc-capture-content-width* 1728
  "Width of the Narc screen content in the narcPeek capture.")

(defparameter *narc-mouse-buttons*
  '(("left" . 1) ("right" . 2) ("middle" . 4) ("none" . 0))
  "Absolute-mouse report button bits by name; \"none\" only moves the pointer.")

(defparameter *narc-click-max-count* 3)

(defun narc-absolute-mouse-command (x y buttons)
  "Returns the V-Bridge A: command that puts the pointer at pixel X,Y with BUTTONS held."
  (format nil "A:~D,~D,~D" x y buttons))

(defun narc-capture-x-to-screen-x (x)
  "Maps capture coordinate X to the physical screen, clamping the capture's side bars."
  (let* ((content-x (max 0 (min (1- *narc-capture-content-width*)
                               (- x *narc-capture-content-x-offset*))))
         (screen-x (round (* content-x *narc-screen-width*)
                          *narc-capture-content-width*)))
    (min (1- *narc-screen-width*) screen-x)))

(defun narc-calibrate-command (screen-width screen-height screen-x-offset screen-y-offset)
  "Returns the V-Bridge S: command that sets the firmware's absolute-mouse calibration.
Width and height are pixel counts (>= 2); offsets are raw HID units (full range 0-32767)
added after scaling, so they may be negative."
  (unless (and (integerp screen-width) (<= 2 screen-width 65535))
    (error "screenWidth must be an integer from 2 to 65535."))
  (unless (and (integerp screen-height) (<= 2 screen-height 65535))
    (error "screenHeight must be an integer from 2 to 65535."))
  (unless (and (integerp screen-x-offset) (<= -32767 screen-x-offset 32767))
    (error "screenXOffset must be an integer from -32767 to 32767."))
  (unless (and (integerp screen-y-offset) (<= -32767 screen-y-offset 32767))
    (error "screenYOffset must be an integer from -32767 to 32767."))
  (format nil "S:~D,~D,~D,~D" screen-width screen-height screen-x-offset screen-y-offset))

(defun narc-click-commands (x y &key (button "left") (clicks 1))
  "Returns the V-Bridge command lines that move the pointer to pixel X,Y and click BUTTON
CLICKS times.  Each click is a press report followed by a release report, because the
firmware's A: report keeps buttons held until the next report."
  (unless (and (integerp x) (< -1 x *narc-capture-width*))
    (error "x must be an integer from 0 to ~D."
           (1- *narc-capture-width*)))
  (unless (and (integerp y) (< -1 y *narc-screen-height*))
    (error "y must be an integer from 0 to ~D." (1- *narc-screen-height*)))
  (unless (and (integerp clicks) (<= 1 clicks *narc-click-max-count*))
    (error "clicks must be an integer from 1 to ~D." *narc-click-max-count*))
  (let ((bits (cdr (assoc (narc-chord-part-name button) *narc-mouse-buttons* :test #'string=))))
    (unless bits
      (error "Unknown mouse button ~S; use left, right, middle or none." button))
    (let ((screen-x (narc-capture-x-to-screen-x x)))
      (cons (narc-absolute-mouse-command screen-x y 0)
            (when (plusp bits)
              (loop repeat clicks
                    append (list (narc-absolute-mouse-command screen-x y bits)
                                 (narc-absolute-mouse-command screen-x y 0))))))))
