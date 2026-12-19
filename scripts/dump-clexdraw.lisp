(load (merge-pathnames "bootstrap.lisp" *load-truename*))

(when (rest (uiop:command-line-arguments))
  (format *error-output* "Usage: sbcl --script scripts/dump-clexdraw.lisp [output-directory]~%")
  (sb-ext:exit :code 2))

(clexdraw.bootstrap:load-clexdraw)

(defparameter *barium-library-name* "libbarium-ext.so")

(defun clexdraw-executable-main ()
  (sb-ext:disable-debugger)
  (restart-case
      (progn
        (cffi:load-foreign-library
         (merge-pathnames *barium-library-name* sb-ext:*core-pathname*))
        (clexdraw:start :pathname (first (uiop:command-line-arguments))))
    (abort () (sb-ext:exit :code 1))))

(let* ((output-directory
         (uiop:ensure-directory-pathname
          (or (first (uiop:command-line-arguments))
              (merge-pathnames "build/" (clexdraw.bootstrap:project-root)))))
       (executable (merge-pathnames "clexdraw" output-directory))
       (barium-library (merge-pathnames *barium-library-name* output-directory)))
  (ensure-directories-exist executable)
  (uiop:copy-file
   (merge-pathnames (concatenate 'string "ext/" *barium-library-name*)
                    (asdf:system-source-directory "barium-base"))
   barium-library)
  ;; Reopen the bundled copy at startup so the core can move with it.
  (cffi:close-foreign-library 'barium-base.ext::barium-ext)
  (format t "Saving ~A~%" executable)
  (sb-ext:save-lisp-and-die executable
                           :executable t
                           :save-runtime-options t
                           :toplevel #'clexdraw-executable-main))
