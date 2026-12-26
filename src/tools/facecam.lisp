;;; -*- Lisp -*-
;;; facecam.lisp - single-frame camera capture: DirectShow on Windows, DJOS's USB camera driver on DJOS

(in-package "CHATBOT")

(defparameter *facecam-device-name* "Elgato Facecam MK.2"
  "DirectShow video device used by bossPeek.")

(defparameter *facecam-usb-id* "0fd9:0094"
  "USB vendor and product of the same camera, by which DJOS asks the PC it runs on for it.")

(defparameter *facecam-temp-path*
  (if (member :djos *features*)
      #p"/tmp/facecam_snap.jpg"
      (merge-pathnames #p"AppData\\Local\\Temp\\facecam_snap.jpg"
                       (user-homedir-pathname)))
  "Temporary JPEG written by the Facecam capture. DJOS's /tmp/ is in memory.")

(defun capture-platform ()
  "Returns how this Lisp reaches the PC's cameras and capture card: :DJOS for DJOS's own driver, else :WINDOWS."
  (if (member :djos *features*) :djos :windows))

(defun write-djos-camera-frame! (path usb-id width height)
  "Writes to PATH a JPEG of WIDTH by HEIGHT from the video device USB-ID, a vendor and product. DJOS only.
DJOS's driver borrows the device over USB/IP from the PC under QEMU or Hyper-V, and gives it back."
  (let ((octets (uiop:symbol-call "DJOS-SYSTEM" "CAMERA-SNAPSHOT" :name usb-id :width width :height height)))
    (with-open-file (stream path :direction :output :if-exists :supersede
                                 :element-type '(unsigned-byte 8))
      (write-sequence octets stream))))

(defgeneric write-facecam-frame! (platform path &key width height quality)
  (:documentation "Writes one camera frame of WIDTH by HEIGHT to PATH as a JPEG, by the means of PLATFORM.
QUALITY is ffmpeg's JPEG q:v. Returns NIL, or a diagnostic string if there is no frame.")
  (:method ((platform (eql :windows)) path &key width height quality)
    "Runs ffmpeg synchronously, without console input."
    (multiple-value-bind (output error-output exit-code)
        (uiop:run-program
         (list "ffmpeg" "-hide_banner" "-loglevel" "error" "-nostdin"
               "-y" "-f" "dshow" "-video_size" (format nil "~Dx~D" width height)
               "-i" (format nil "video=~A" *facecam-device-name*)
               "-vframes" "1" "-q:v" (format nil "~D" quality)
               "-update" "1" (uiop:native-namestring path))
         :input nil :output :string :error-output :string :ignore-error-status t)
      (declare (ignore output))
      (unless (eql exit-code 0)
        (format nil "Facecam capture failed (exit code ~A): ~A" exit-code error-output))))
  (:method ((platform (eql :djos)) path &key width height quality)
    "Uses DJOS's driver. The camera compresses its frames itself, so QUALITY does not apply."
    (declare (ignore quality))
    (handler-case
        (progn (write-djos-camera-frame! path *facecam-usb-id* width height)
               nil)
      (error (condition)
        (format nil "Facecam capture failed: ~A ~A" condition
                "The PC that runs DJOS must have the camera plugged in and shared (share-usb.ps1).")))))

(defun capture-facecam-frame (&key (width 1280) (height 720) (quality 3))
  "Synchronously captures one camera frame as a JPEG, by the means of CAPTURE-PLATFORM.
Returns the JPEG pathname on success, or NIL and a diagnostic string on failure.
WIDTH and HEIGHT specify the capture resolution; QUALITY is ffmpeg's JPEG q:v."
  (check-type width (integer 1 *))
  (check-type height (integer 1 *))
  (check-type quality (integer 1 31))
  (handler-case
      (progn
        (ensure-directories-exist *facecam-temp-path*)
        (uiop:delete-file-if-exists *facecam-temp-path*)
        (let ((diagnostic (write-facecam-frame! (capture-platform) *facecam-temp-path*
                                                :width width :height height :quality quality)))
          (if (and (null diagnostic)
                   (probe-file *facecam-temp-path*)
                   (plusp (with-open-file (stream *facecam-temp-path*
                                                 :element-type '(unsigned-byte 8))
                            (file-length stream))))
              *facecam-temp-path*
              (values nil (or diagnostic "Facecam capture failed: No JPEG was produced.")))))
    (error (condition)
      (values nil (princ-to-string condition)))))
