(require :asdf)

(defpackage #:clexdraw.bootstrap
  (:use #:cl)
  (:export #:load-clexdraw #:project-root #:cluim-root))

(in-package #:clexdraw.bootstrap)

(defvar *project-root*
  (uiop:pathname-parent-directory-pathname
   (uiop:pathname-directory-pathname *load-truename*)))

(defun project-root ()
  *project-root*)

(defun cluim-root ()
  (let ((directory (or (uiop:getenv "CLUIM_DIR")
                       (merge-pathnames "../w/cluim/" *project-root*))))
    (truename (uiop:ensure-directory-pathname directory))))

(defun load-quicklisp ()
  (unless (find-package :ql)
    (let ((setup (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname))))
      (unless (probe-file setup)
        (error "Quicklisp is required; expected setup at ~A." setup))
      (load setup)))
  (unless (find-package :ql)
    (error "Quicklisp did not define the QL package.")))

(defun verify-barium-discovery ()
  (let ((barium-directory (uiop:getenv "BARIUM_DIR")))
    (when barium-directory
      (pushnew (truename (uiop:ensure-directory-pathname barium-directory))
               asdf:*central-registry* :test #'equal)))
  (unless (asdf:find-system "barium" nil)
    (error "Barium is not registered with Quicklisp. Link its checkout into ~~/quicklisp/local-projects and run (ql:register-local-projects), or set BARIUM_DIR.")))

(defun load-clexdraw (&optional (system "clexdraw"))
  (load-quicklisp)
  (verify-barium-discovery)
  (load (merge-pathnames "src/barium/bootstrap.lisp" (cluim-root)))
  (asdf:load-asd (merge-pathnames "clexdraw.asd" *project-root*))
  (uiop:symbol-call :ql :quickload system)
  (values (asdf:system-source-directory "barium") (cluim-root)))
