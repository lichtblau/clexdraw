(in-package #:clexdraw.core)

(defstruct (history-state (:constructor make-history-state (document)))
  document)

(defclass document-history ()
  ((current :initarg :current :accessor history-current-state)
   (undo :initform nil :accessor history-undo-states)
   (redo :initform nil :accessor history-redo-states)
   (saved :initarg :saved :accessor history-saved-state)
   (pathname :initarg :pathname :accessor history-pathname)))

(defun make-document-history (document &key (saved-p t))
  (let ((state (make-history-state document)))
    (make-instance 'document-history
                   :current state :saved (and saved-p state)
                   :pathname (document-pathname document))))

(defun history-document (history)
  (history-state-document (history-current-state history)))

(defun history-dirty-p (history)
  (not (eq (history-current-state history) (history-saved-state history))))

(defun history-can-undo-p (history)
  (not (null (history-undo-states history))))

(defun history-can-redo-p (history)
  (not (null (history-redo-states history))))

(defun history-commit (history document)
  (unless (eq document (history-document history))
    (push (history-current-state history) (history-undo-states history))
    (setf (history-redo-states history) nil
          (history-current-state history) (make-history-state document)))
  (history-document history))

(defun history-enter-state (history state)
  (setf (history-current-state history) state)
  (let ((document (history-state-document state))
        (pathname (history-pathname history)))
    (unless (equal (document-pathname document) pathname)
      (setf (history-state-document state) (document-with-pathname document pathname))))
  (history-document history))

(defun history-undo (history)
  (if (history-undo-states history)
      (progn
        (push (history-current-state history) (history-redo-states history))
        (history-enter-state history (pop (history-undo-states history))))
      (history-document history)))

(defun history-redo (history)
  (if (history-redo-states history)
      (progn
        (push (history-current-state history) (history-undo-states history))
        (history-enter-state history (pop (history-redo-states history))))
      (history-document history)))

(defun history-mark-saved (history document)
  (setf (history-state-document (history-current-state history)) document
        (history-saved-state history) (history-current-state history)
        (history-pathname history) (document-pathname document))
  document)
