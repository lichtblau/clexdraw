(in-package #:clexdraw)

(defun start (&key pathname port)
  (let ((frame (make-instance 'clexdraw-frame
                              :title "Clexdraw"
                              :width 1000
                              :height 760)))
    (let ((layout (frame-layout frame)))
      (setf (frame-layout frame) nil)
      (setf (frame-layout frame) layout))
    (when pathname
      (open-frame-pathname frame pathname))
    (if port
        (start-frame frame :port port)
        (start-frame frame))
    frame))
