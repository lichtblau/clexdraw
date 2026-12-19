(load (merge-pathnames "../scripts/bootstrap.lisp" *load-truename*))
(clexdraw.bootstrap:load-clexdraw)

(let ((output-directory
        (uiop:ensure-directory-pathname
         (or (uiop:getenv "CLEXDRAW_EXPORT_DIR")
             (merge-pathnames "clexdraw-export-acceptance/" (uiop:temporary-directory))))))
  (ensure-directories-exist output-directory)
  (let* ((port (make-instance 'cluim.barium:barium-port))
         (medium (cluim:make-pixmap-medium port nil :width 1 :height 1))
         (pixmap (cluim:pixmap-medium-pixmap medium)))
    (unwind-protect
         (dolist (pathname (directory (merge-pathnames "tests/fixtures/*.excalidraw"
                                                       (asdf:system-source-directory "clexdraw"))))
           (let ((document (clexdraw.core:read-document pathname))
                 (base (pathname-name pathname)))
             (clexdraw::write-svg-export
              document (merge-pathnames (format nil "~A.svg" base) output-directory))
             (clexdraw::write-png-export
              document medium (merge-pathnames (format nil "~A.png" base) output-directory))
             (clexdraw::write-png-export
              document medium
              (merge-pathnames (format nil "~A-transparent@2x.png" base) output-directory)
              :scale 2 :background :transparent)
             (format t "Exported ~A~%" base)))
      (cluim:destroy-medium medium)
      (cluim:destroy-pixmap pixmap)))
  (format t "Acceptance exports written to ~A~%" (namestring output-directory)))
