;;; -*- Lisp -*-
;;; facecam.lisp - single-frame DirectShow camera capture

(in-package "CHATBOT")

(defparameter *facecam-device-name* "Elgato Facecam MK.2"
  "DirectShow video device used by bossPeek.")

(defparameter *facecam-temp-path*
  (merge-pathnames #p"AppData\\Local\\Temp\\facecam_snap.jpg"
                   (user-homedir-pathname))
  "Temporary JPEG written by the Facecam capture command.")

(defun capture-facecam-frame (&key (width 1280) (height 720) (quality 3))
  "Synchronously captures one DirectShow frame using ffmpeg, without console input.
Returns the JPEG pathname on success, or NIL and a diagnostic string on failure.
WIDTH and HEIGHT specify the capture resolution; QUALITY is ffmpeg's JPEG q:v."
  (check-type width (integer 1 *))
  (check-type height (integer 1 *))
  (check-type quality (integer 1 31))
  (handler-case
      (progn
        (ensure-directories-exist *facecam-temp-path*)
        (uiop:delete-file-if-exists *facecam-temp-path*)
        (multiple-value-bind (output error-output exit-code)
            (uiop:run-program
             (list "ffmpeg" "-hide_banner" "-loglevel" "error" "-nostdin"
                   "-y" "-f" "dshow" "-video_size" (format nil "~Dx~D" width height)
                   "-i" (format nil "video=~A" *facecam-device-name*)
                   "-vframes" "1" "-q:v" (format nil "~D" quality)
                   "-update" "1" (uiop:native-namestring *facecam-temp-path*))
             :input nil :output :string :error-output :string :ignore-error-status t)
          (declare (ignore output))
          (if (and (eql exit-code 0)
                   (probe-file *facecam-temp-path*)
                   (plusp (with-open-file (stream *facecam-temp-path*
                                                 :element-type '(unsigned-byte 8))
                            (file-length stream))))
              *facecam-temp-path*
              (values nil (format nil "Facecam capture failed (exit code ~A): ~A"
                                  exit-code (or error-output "No JPEG was produced."))))))
    (error (condition)
      (values nil (princ-to-string condition)))))
