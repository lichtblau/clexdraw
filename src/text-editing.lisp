(in-package #:clexdraw)

(defclass inline-text-editor (cluim.editor:deuce-gadget)
  ((canvas :initarg :canvas :reader inline-text-editor-canvas)
   (target-id :initarg :target-id :reader inline-text-editor-target-id)
   (label-id :initarg :label-id :initform nil :accessor inline-text-editor-label-id)
   (original-document :initarg :original-document :reader inline-text-editor-original-document)
   (original-text :initarg :original-text :reader inline-text-editor-original-text)
   (new-p :initarg :new-p :initform nil :reader inline-text-editor-new-p)
   (pointer-anchor :initform 0 :accessor inline-text-editor-pointer-anchor)
   (dragging :initform nil :accessor inline-text-editor-dragging)
   (layout :initform nil :accessor inline-text-editor-layout)
   (layout-text :initform nil :accessor inline-text-editor-layout-text)))

(defmethod sheet-frame ((editor inline-text-editor))
  (canvas-frame (inline-text-editor-canvas editor)))

(defmethod port ((editor inline-text-editor))
  (let ((frame (sheet-frame editor)))
    (and frame (frame-port frame))))

(defun canvas-text-editing-p (pane)
  (not (null (canvas-text-editor pane))))

(defun current-inline-text-editor (pane editor)
  (and (eq editor (canvas-text-editor pane)) editor))

(defun inline-text-editor-label (editor)
  (let* ((pane (inline-text-editor-canvas editor))
         (document (canvas-document pane))
         (label-id (inline-text-editor-label-id editor))
         (target (and document
                      (clexdraw.core:document-element
                       document (inline-text-editor-target-id editor)))))
    (or (and document label-id (clexdraw.core:document-element document label-id))
        (and target (clexdraw.core:bound-label document target)))))

(defun update-inline-text-preview (editor)
  (when (current-inline-text-editor (inline-text-editor-canvas editor) editor)
    (let* ((pane (inline-text-editor-canvas editor))
           (frame (canvas-frame pane)))
      (handler-case
          (multiple-value-bind (next label-id)
              (clexdraw.core:set-element-label
               (canvas-document pane) (inline-text-editor-target-id editor)
               (gadget-text editor))
            (setf (inline-text-editor-label-id editor) label-id
                  (inline-text-editor-layout editor) nil
                  (inline-text-editor-layout-text editor) nil)
            (preview-canvas-document pane next))
        (error (condition)
          (when frame
            (setf (frame-status-message frame)
                  (format nil "Edit failed: ~A" condition)))
          nil)))))

(defmethod note-gadget-text-changed ((editor inline-text-editor))
  (update-inline-text-preview editor))

(defmethod note-editor-state :after (frame (editor inline-text-editor))
  (declare (ignore frame))
  (let ((pane (inline-text-editor-canvas editor)))
    (when (current-inline-text-editor pane editor)
      (repaint pane))))

(defmethod cluim.editor::editor-feedback ((editor inline-text-editor) message)
  (let* ((pane (inline-text-editor-canvas editor))
         (frame (and (current-inline-text-editor pane editor) (canvas-frame pane))))
    (when frame
      (setf (frame-status-message frame) message))))

(defun activate-inline-text-editor (pane target-id label-id original-document original-text new-p)
  (cancel-canvas-gesture pane)
  (cancel-canvas-pan pane)
  (set-canvas-selection pane (list target-id))
  (let ((editor (make-instance 'inline-text-editor
                               :canvas pane :target-id target-id :label-id label-id
                               :original-document original-document
                               :original-text original-text :new-p new-p)))
    (setf (canvas-text-editor pane) editor)
    (setf (gadget-text editor) original-text)
    (setf (text-caret-position editor) (length original-text))
    (let ((frame (canvas-frame pane)))
      (when frame
        (setf (frame-input-focus frame) pane
              (frame-status-message frame)
              "Editing text: Enter inserts a newline, Ctrl+Enter commits, Esc cancels.")))
    (repaint pane)
    editor))

(defun start-canvas-text-edit (pane id)
  (when (canvas-text-editing-p pane)
    (finish-canvas-text-edit pane))
  (let* ((frame (canvas-frame pane))
         (document (and frame (frame-document frame)))
         (element (and document (clexdraw.core:document-element document id))))
    (cond
      ((null element)
       (when frame
         (setf (frame-status-message frame) "Select an element to edit its label"))
       nil)
      ((not (canvas-editable-element-p element))
       (when frame
         (setf (frame-status-message frame)
               (format nil "~A ~A is locked or opaque and cannot be edited."
                       (clexdraw.core:element-type element) id)))
       nil)
      (t
       (let* ((label (clexdraw.core:bound-label document element))
              (text (if label (clexdraw.core:element-property label "text" "") "")))
         (activate-inline-text-editor
          pane id (and label (clexdraw.core:element-id label)) document text nil))))))

(defun start-new-canvas-text-edit (pane x y)
  (when (canvas-text-editing-p pane)
    (finish-canvas-text-edit pane))
  (cancel-canvas-gesture pane)
  (cancel-canvas-pan pane)
  (let* ((frame (canvas-frame pane))
         (original (ensure-frame-document frame)))
    (multiple-value-bind (preview id)
        (clexdraw.core:create-text original x y "" :style (canvas-current-style pane))
      (preview-canvas-document pane preview)
      (activate-inline-text-editor pane id id original "" t))))

(defun restore-inline-text-document (pane editor selection message)
  (preview-canvas-document pane (inline-text-editor-original-document editor))
  (set-canvas-selection pane selection)
  (let ((frame (canvas-frame pane)))
    (when frame
      (setf (frame-status-message frame) message)))
  (repaint pane))

(defun finish-canvas-text-edit (pane &key (commit t))
  (let ((editor (canvas-text-editor pane)))
    (when editor
      (setf (canvas-text-editor pane) nil)
      (when (inline-text-editor-dragging editor)
        (setf (inline-text-editor-dragging editor) nil)
        (release-pointer pane))
      (cancel-canvas-gesture pane)
      (let* ((frame (canvas-frame pane))
             (target-id (inline-text-editor-target-id editor))
             (new-p (inline-text-editor-new-p editor))
             (text (gadget-text editor)))
        (cond
          ((or (not commit) (and new-p (zerop (length text))))
           (restore-inline-text-document
            pane editor (unless new-p (list target-id)) "Text edit cancelled"))
          ((and (not new-p)
                (string= text (inline-text-editor-original-text editor)))
           (restore-inline-text-document pane editor (list target-id) "Text edit unchanged"))
          (t
           (commit-frame-document
            frame (canvas-document pane) (list target-id)
            (if new-p "Created text" "Edited label"))))
      (repaint pane)
      (and frame (frame-document frame))))))

(defun inline-text-layout-line (layout index)
  (let ((lines (text-element-layout-lines layout)))
    (or (loop for line across lines
              when (<= (text-line-layout-start line) index (text-line-layout-end line))
                return line)
        (aref lines (1- (length lines))))))

(defun inline-text-layout-position (layout index)
  (let* ((line (inline-text-layout-line layout index))
         (offset (max 0 (min (- index (text-line-layout-start line))
                             (length (text-line-layout-text line))))))
    (values (aref (text-line-layout-edges line) offset)
            (text-line-layout-top line)
            (text-line-layout-height line)
            line)))

(defun inline-text-caret-position (editor)
  (text-caret-position editor))

(defun inline-text-editor-index-at (editor x y)
  (let* ((pane (inline-text-editor-canvas editor))
         (label (inline-text-editor-label editor))
         (layout (inline-text-editor-layout editor)))
    (if (or (null label) (null layout)
            (not (equal (gadget-text editor) (inline-text-editor-layout-text editor))))
        (inline-text-caret-position editor)
        (multiple-value-bind (scene-x scene-y) (pane-to-scene pane x y)
          (let ((angle (clexdraw.core:element-angle label)))
            (unless (zerop angle)
              (multiple-value-bind (rotated-x rotated-y)
                  (clexdraw.core:rotate-point
                   scene-x scene-y
                   (+ (clexdraw.core:element-x label) (/ (clexdraw.core:element-width label) 2))
                   (+ (clexdraw.core:element-y label) (/ (clexdraw.core:element-height label) 2))
                   (- angle))
                (setf scene-x rotated-x scene-y rotated-y))))
          (let* ((lines (text-element-layout-lines layout))
                 (last (1- (length lines)))
                 (first-top (text-line-layout-top (aref lines 0)))
                 (row (max 0 (min last (floor (- scene-y first-top)
                                              (text-element-layout-advance layout)))))
                 (line (aref lines row))
                 (edges (text-line-layout-edges line))
                 (start (text-line-layout-start line)))
            (loop for offset from 0 below (1- (length edges))
                  when (< scene-x (/ (+ (aref edges offset) (aref edges (1+ offset))) 2))
                    return (+ start offset)
                  finally (return (text-line-layout-end line))))))))

(defun canvas-text-editor-hit-p (pane x y)
  (let* ((editor (canvas-text-editor pane))
         (label (and editor (inline-text-editor-label editor))))
    (when label
      (multiple-value-bind (scene-x scene-y) (pane-to-scene pane x y)
        (clexdraw.core:element-hit-test-p
         label scene-x scene-y :tolerance (/ 6 (canvas-zoom pane)))))))

(defun inline-text-pointer-press (pane event)
  (let* ((editor (canvas-text-editor pane))
         (index (inline-text-editor-index-at editor (event-x event) (event-y event)))
         (extend (logtest +shift-key+ (event-modifier-state event)))
         (anchor (if extend (inline-text-caret-position editor) index)))
    (setf (inline-text-editor-pointer-anchor editor) anchor
          (text-caret-position editor) index)
    (when extend
      (setf (text-selection editor)
            (make-instance 'text-range :start (min anchor index) :end (max anchor index))))
    (setf (inline-text-editor-dragging editor) t)
    (capture-pointer pane)
    (repaint pane)
    t))

(defun inline-text-pointer-motion (pane x y)
  (let ((editor (canvas-text-editor pane)))
    (when (and editor (inline-text-editor-dragging editor))
      (let* ((index (inline-text-editor-index-at editor x y))
             (anchor (inline-text-editor-pointer-anchor editor)))
        (setf (text-caret-position editor) index)
        (if (= anchor index)
            (setf (text-selection editor) nil)
            (setf (text-selection editor)
                  (make-instance 'text-range
                                 :start (min anchor index) :end (max anchor index))))
        (repaint pane))
      t)))

(defun inline-text-pointer-release (pane)
  (let ((editor (canvas-text-editor pane)))
    (when (and editor (inline-text-editor-dragging editor))
      (setf (inline-text-editor-dragging editor) nil)
      (release-pointer pane)
      t)))

(defun handle-inline-text-key (pane event)
  (let ((editor (canvas-text-editor pane)))
    (when editor
      (let ((key (event-key-name event))
            (state (event-modifier-state event)))
        (cond
          ((and (eq key :escape) (cluim.editor:editor-incremental-search editor))
           (handle-event editor event)
           (repaint pane))
          ((eq key :escape)
           (finish-canvas-text-edit pane :commit nil))
          ((and (logtest +control-key+ state) (member key '(:return :kp-enter)))
           (finish-canvas-text-edit pane))
          (t
           (handle-event editor event)
           (repaint pane)))
        t))))

(defun draw-inline-text-selection (medium editor layout)
  (let ((selection (text-selection editor)))
    (when selection
      (let ((start (text-range-start selection))
            (end (text-range-end selection))
            (color (scene-color "#5145cd" 30)))
        (when (< start end)
          (loop for line across (text-element-layout-lines layout) do
            (let* ((line-start (text-line-layout-start line))
                   (line-end (text-line-layout-end line)))
              (when (and (< start (1+ line-end)) (> end line-start))
                (let* ((from (max start line-start))
                       (to (min end line-end))
                       (left (aref (text-line-layout-edges line) (- from line-start)))
                       (right (aref (text-line-layout-edges line) (- to line-start)))
                       (top (text-line-layout-top line))
                       (height (text-line-layout-height line)))
                  (when (> end line-end)
                    (incf right (max 2 (/ (text-element-layout-font-size layout) 4))))
                  (draw-rectangle medium left top (max right (+ left 1)) (+ top height)
                                  :filled t :color color))))))))))

(defun draw-canvas-text-editor (pane medium)
  (let* ((editor (canvas-text-editor pane))
         (label (and editor (inline-text-editor-label editor))))
    (when label
      (let ((layout (measure-text-element-layout
                     medium (text-element-layout label (canvas-document pane)))))
        (setf (inline-text-editor-layout editor) layout
              (inline-text-editor-layout-text editor) (copy-seq (gadget-text editor)))
        (call-with-element-rotation
         medium label
         (lambda ()
           (draw-inline-text-selection medium editor layout)
           (multiple-value-bind (x top height line)
               (inline-text-layout-position layout (inline-text-caret-position editor))
             (declare (ignore line))
             (draw-line medium x top x (+ top height)
                        :color (canvas-selection-color)
                        :line-width (/ 3/2 (canvas-zoom pane))))))))))
