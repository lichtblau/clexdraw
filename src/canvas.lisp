(in-package #:clexdraw)

(defstruct (canvas-element (:constructor make-canvas-element (element zoom pan-x pan-y)))
  element zoom pan-x pan-y)

(defstruct (canvas-gesture (:constructor %make-canvas-gesture))
  kind start-x start-y current-x current-y element-id handle original-document document
  selected-ids points moved target-id start-target shift button snap)

(defstruct (canvas-flowchart-session (:constructor %make-canvas-flowchart-session))
  original-document node-id direction count document first-node-id)

(defparameter +default-canvas-style+
  '(("strokeColor" . "#1e1e1e")
    ("backgroundColor" . "transparent")
    ("fillStyle" . "solid") ("strokeWidth" . 2)
    ("strokeStyle" . "solid") ("roughness" . 1)
    ("opacity" . 100)))

(defun make-default-canvas-style ()
  (copy-alist +default-canvas-style+))

(defclass excalidraw-canvas (presentation-pane)
  ((document :initform nil :reader canvas-document)
   (style-preview :initform nil :reader canvas-style-preview)
   (zoom :initform 1 :reader canvas-zoom)
   (pan-x :initform 0 :reader canvas-pan-x)
   (pan-y :initform 0 :reader canvas-pan-y)
   (fit-requested :initform t :accessor canvas-fit-requested)
   (image-cache :initform (make-hash-table :test #'equal) :reader canvas-image-cache)
   (reversed-arrow-ids :initform nil :accessor canvas-reversed-arrow-ids)
   (drag-x :initform nil :accessor canvas-drag-x)
   (drag-y :initform nil :accessor canvas-drag-y)
   (pan-button :initform nil :accessor canvas-pan-button)
   (gesture :initform nil :accessor canvas-gesture)
   (text-editor :initform nil :accessor canvas-text-editor)
   (flowchart :initform nil :accessor canvas-flowchart)
   (selected-ids :initform nil :accessor canvas-selected-ids)
   (active-tool :initform :selection :accessor canvas-active-tool)
   (current-style :initform (make-default-canvas-style)
                  :accessor canvas-current-style)
   (hover-id :initform nil :accessor canvas-hover-id)
   (repaint-count :initform 0 :reader canvas-repaint-count)
   (last-repaint-milliseconds :initform 0 :reader canvas-last-repaint-milliseconds)))

(defun canvas-panning-p (pane)
  (not (null (canvas-drag-x pane))))

(defun canvas-frame (pane)
  (sheet-frame pane))

(defun canvas-selection-color ()
  (scene-color "#5145cd"))

(defmethod do-describe (object (type (eql 'canvas-element)) sheet &key view)
  (declare (ignore object view sheet))
  "an Excalidraw element")

(defmethod do-position-test ((type (eql 'canvas-element)) record x y
                             &key medium transform clip)
  (declare (ignore type medium transform clip))
  (let* ((presentation (presentation-object record))
         (zoom (canvas-element-zoom presentation)))
    (and (plusp zoom)
         (clexdraw.core:element-hit-test-p
          (canvas-element-element presentation)
          (/ (- x (canvas-element-pan-x presentation)) zoom)
          (/ (- y (canvas-element-pan-y presentation)) zoom)
          :tolerance (/ 6 zoom)))))

(defmethod do-highlight ((type (eql 'canvas-element)) record sheet state)
  (declare (ignore type))
  (when (typep sheet 'excalidraw-canvas)
    (setf (canvas-hover-id sheet)
          (and (eq state :highlight)
               (clexdraw.core:element-id
                (canvas-element-element (presentation-object record))))))
  record)

(defun canvas-view-transform (pane)
  (compose-transforms (make-translation-transform (canvas-pan-x pane) (canvas-pan-y pane))
                      (make-scaling-transform (canvas-zoom pane) (canvas-zoom pane))))

(defun pane-to-scene (pane x y)
  (values (/ (- x (canvas-pan-x pane)) (canvas-zoom pane))
          (/ (- y (canvas-pan-y pane)) (canvas-zoom pane))))

(defun scene-to-pane (pane x y)
  (values (+ (canvas-pan-x pane) (* (canvas-zoom pane) x))
          (+ (canvas-pan-y pane) (* (canvas-zoom pane) y))))

(defun canvas-hit-element (pane x y)
  (let ((document (canvas-document pane)))
    (when document
      (multiple-value-bind (scene-x scene-y) (pane-to-scene pane x y)
        (loop for index downfrom (1- (length (clexdraw.core:document-elements document))) to 0
              for element = (aref (clexdraw.core:document-elements document) index)
              when (clexdraw.core:element-hit-test-p
                    element scene-x scene-y :tolerance (/ 6 (canvas-zoom pane)))
                return element)))))

(defun canvas-binding-target (pane x y)
  (let ((document (canvas-document pane)))
    (when document
      (multiple-value-bind (scene-x scene-y) (pane-to-scene pane x y)
        (loop for index downfrom (1- (length (clexdraw.core:document-elements document))) to 0
              for element = (aref (clexdraw.core:document-elements document) index)
              when (and (member (clexdraw.core:element-type element)
                                '("rectangle" "diamond" "ellipse" "image") :test #'string=)
                        (clexdraw.core:element-hit-test-p
                         element scene-x scene-y :tolerance (/ 8 (canvas-zoom pane))))
                return element)))))

(defun canvas-selected-elements (pane &optional (document (canvas-document pane)))
  (when document
    (loop for id in (canvas-selected-ids pane)
          for element = (clexdraw.core:document-element document id)
          when (and element (not (clexdraw.core:element-deleted-p element)))
            collect element)))

(defun canvas-single-selection (pane)
  (and (= 1 (length (canvas-selected-ids pane)))
       (first (canvas-selected-elements pane))))

(defun canvas-editable-element-p (element)
  (and (clexdraw.core:element-supported-p element)
       (not (clexdraw.core:json-true-p
             (clexdraw.core:element-property element "locked" 'yason:false)))))

(defun canvas-flowchart-active-p (pane)
  (not (null (canvas-flowchart pane))))

(defun start-canvas-flowchart (pane direction)
  (let* ((selected (canvas-single-selection pane))
         (session (canvas-flowchart pane)))
    (if (or (and (null session) (null selected))
            (and selected (not (clexdraw.core:flowchart-node-element-p selected))))
        (progn
          (let ((frame (canvas-frame pane)))
            (when frame
              (setf (frame-status-message frame)
                    "Select one rectangle, diamond, or ellipse to create a flowchart.")))
          nil)
        (let* ((same-direction (and session (eq direction (canvas-flowchart-session-direction session))))
               (original (if session
                             (canvas-flowchart-session-original-document session)
                             (canvas-document pane)))
               (node-id (if session
                            (canvas-flowchart-session-node-id session)
                            (clexdraw.core:element-id selected)))
               (count (if same-direction
                          (1+ (canvas-flowchart-session-count session))
                          1)))
          (handler-case
              (multiple-value-bind (preview first-node-id last-node-id)
                  (clexdraw.core:build-flowchart original node-id direction count)
                (declare (ignore last-node-id))
                (setf (canvas-flowchart pane)
                      (%make-canvas-flowchart-session
                       :original-document original :node-id node-id :direction direction
                       :count count :document preview :first-node-id first-node-id))
                (preview-canvas-document pane preview)
                (let ((frame (canvas-frame pane)))
                  (when frame
                    (setf (frame-status-message frame)
                          "Ctrl+Arrow adds siblings. Release Ctrl to commit; Esc cancels.")))
                t)
            (clexdraw.core:scene-error (condition)
              (let ((frame (canvas-frame pane)))
                (when frame
                  (setf (frame-status-message frame) (princ-to-string condition))))
              nil))))))

(defun commit-canvas-flowchart (pane)
  (let ((session (canvas-flowchart pane)))
    (when session
      (setf (canvas-flowchart pane) nil)
      (commit-frame-document
       (canvas-frame pane) (canvas-flowchart-session-document session)
       (list (canvas-flowchart-session-first-node-id session)) "Created flowchart"))))

(defun cancel-canvas-flowchart (pane)
  (let ((session (canvas-flowchart pane)))
    (when session
      (setf (canvas-flowchart pane) nil)
      (preview-canvas-document pane (canvas-flowchart-session-original-document session))
      (let ((frame (canvas-frame pane)))
        (when frame
          (setf (frame-status-message frame) "Flowchart cancelled")))
      t)))

(defun set-canvas-selection (pane ids)
  (commit-canvas-flowchart pane)
  (when (canvas-text-editing-p pane)
    (finish-canvas-text-edit pane))
  (let ((document (canvas-document pane)))
    (setf (canvas-selected-ids pane)
          (if document
              (ignore-errors (clexdraw.core:expand-selection document ids))
              nil))
    (repaint pane)
    (when (canvas-frame pane)
      (update-frame-command-state (canvas-frame pane))
      (refresh-frame-controls (canvas-frame pane))
      (setf (frame-status-message (canvas-frame pane)) (canvas-interaction-hint pane)))
    (canvas-selected-ids pane)))

(defun canvas-select-all (pane)
  (let ((document (canvas-document pane)))
    (when document
      (set-canvas-selection
       pane (loop for element across (clexdraw.core:document-elements document)
                  collect (clexdraw.core:element-id element))))))

(defun canvas-dimensions (pane)
  (multiple-value-bind (width height) (sheet-size pane)
    (multiple-value-bind (preferred-width preferred-height) (compose-space pane)
      (values (if (plusp width) width (max 640 preferred-width))
              (if (plusp height) height (max 480 preferred-height))))))

(defun notify-canvas-view-changed (pane)
  (when (canvas-frame pane)
    (update-frame-zoom (canvas-frame pane)))
  pane)

(defun canvas-zoom-percentage (pane)
  (let ((percent (* 100 (canvas-zoom pane))))
    (if (< percent 1)
        "<1%"
        (format nil "~D%" (round percent)))))

(defun canvas-fit-inset (width height)
  (max 0 (min 24 (floor width 8) (floor height 8))))

(defun fit-canvas (pane)
  (let ((document (canvas-document pane)))
    (when document
      (multiple-value-bind (left top right bottom)
          (clexdraw.core:document-bounds document :padding 0)
        (multiple-value-bind (width height) (canvas-dimensions pane)
          (let* ((inset (canvas-fit-inset width height))
                 (available-width (max 1 (- width (* 2 inset))))
                 (available-height (max 1 (- height (* 2 inset))))
                 (drawing-width (max 1 (- right left)))
                 (drawing-height (max 1 (- bottom top)))
                 (zoom (min 32 (/ available-width drawing-width)
                            (/ available-height drawing-height))))
            (setf (slot-value pane 'zoom) zoom
                  (slot-value pane 'pan-x) (- (/ width 2) (* zoom (/ (+ left right) 2)))
                  (slot-value pane 'pan-y) (- (/ height 2) (* zoom (/ (+ top bottom) 2)))
                  (canvas-fit-requested pane) nil))))))
  (repaint pane)
  (notify-canvas-view-changed pane)
  pane)

(defun request-canvas-fit (pane)
  (setf (canvas-fit-requested pane) t)
  (repaint pane))

(defun zoom-canvas (pane factor &optional x y)
  (multiple-value-bind (width height) (canvas-dimensions pane)
    (let* ((x (or x (/ width 2))) (y (or y (/ height 2)))
           (old-zoom (canvas-zoom pane))
           ;; A fit of a large drawing can start below the manual zoom limit.
           (new-zoom (max (min 1/20 old-zoom) (min 32 (* old-zoom factor)))))
      (multiple-value-bind (scene-x scene-y) (pane-to-scene pane x y)
        (setf (slot-value pane 'zoom) new-zoom
              (slot-value pane 'pan-x) (- x (* new-zoom scene-x))
              (slot-value pane 'pan-y) (- y (* new-zoom scene-y))
              (canvas-fit-requested pane) nil))))
  (repaint pane)
  (notify-canvas-view-changed pane)
  (canvas-zoom pane))

(defun preview-canvas-document (pane document)
  (setf (slot-value pane 'document) document
        (canvas-reversed-arrow-ids pane) nil)
  (clear-output-history pane)
  (repaint pane)
  document)

(defun set-canvas-style-preview (pane document)
  (unless (eq (canvas-style-preview pane) document)
    (setf (slot-value pane 'style-preview) document)
    (clear-output-history pane)
    (repaint pane)))

(defun update-canvas-document (pane document &key (selection nil selection-supplied-p))
  (cancel-canvas-gesture pane nil)
  (setf (slot-value pane 'document) document
        (canvas-reversed-arrow-ids pane) nil
        (canvas-hover-id pane) nil)
  (let ((selection (if selection-supplied-p selection (canvas-selected-ids pane))))
    (setf (canvas-selected-ids pane)
          (remove-if-not (lambda (id)
                           (let ((element (clexdraw.core:document-element document id)))
                             (and element (not (clexdraw.core:element-deleted-p element)))))
                         selection)))
  (clear-output-history pane)
  (repaint pane)
  document)

(defun set-canvas-document (pane document)
  (cancel-canvas-gesture pane nil)
  (cancel-canvas-pan pane)
  (setf (slot-value pane 'document) document
        (canvas-fit-requested pane) t
        (canvas-reversed-arrow-ids pane) nil
        (canvas-hover-id pane) nil
        (canvas-selected-ids pane) nil
        (canvas-drag-x pane) nil
        (canvas-drag-y pane) nil)
  (clrhash (canvas-image-cache pane))
  (clear-output-history pane)
  (repaint pane)
  document)

(defun draw-handle (medium x y radius)
  (draw-rectangle medium (- x radius) (- y radius) (+ x radius) (+ y radius)
                  :filled t :color +white+)
  (draw-polygon medium (vector (- x radius) (- y radius) (+ x radius) (- y radius)
                               (+ x radius) (+ y radius) (- x radius) (+ y radius))
                :closed t :filled nil :color (canvas-selection-color)))

(defun linear-points-coordinates (points)
  (let ((coordinates (make-array (* 2 (length points)))))
    (loop for point across points for index from 0 do
      (setf (aref coordinates (* 2 index)) (aref point 0)
            (aref coordinates (1+ (* 2 index))) (aref point 1)))
    coordinates))

(defun bezier-segment-point (coordinates segment-index parameter)
  (let* ((base (* 6 segment-index))
         (x0 (aref coordinates base)) (y0 (aref coordinates (1+ base)))
         (x1 (aref coordinates (+ base 2))) (y1 (aref coordinates (+ base 3)))
         (x2 (aref coordinates (+ base 4))) (y2 (aref coordinates (+ base 5)))
         (x3 (aref coordinates (+ base 6))) (y3 (aref coordinates (+ base 7)))
         (remaining (- 1 parameter)))
    (vector (+ (* (expt remaining 3) x0) (* 3 (expt remaining 2) parameter x1)
               (* 3 remaining (expt parameter 2) x2) (* (expt parameter 3) x3))
            (+ (* (expt remaining 3) y0) (* 3 (expt remaining 2) parameter y1)
               (* 3 remaining (expt parameter 2) y2) (* (expt parameter 3) y3)))))

(defun linear-midpoint-position (points index curve)
  (if curve
      (bezier-segment-point curve (1- index) 1/2)
      (let ((previous (aref points (1- index)))
            (next (aref points index)))
        (vector (/ (+ (aref previous 0) (aref next 0)) 2)
                (/ (+ (aref previous 1) (aref next 1)) 2)))))

(defun element-handle-positions (element zoom)
  (let ((type (clexdraw.core:element-type element)))
    (if (member type '("line" "arrow") :test #'string=)
        (let* ((points (clexdraw.core:element-absolute-points element))
               (count (length points))
               (curve (and (> count 2)
                           (not (clexdraw.core:json-null-p
                                 (clexdraw.core:element-property element "roundness")))
                           (not (and (string= type "line")
                                     (clexdraw.core:json-true-p
                                      (clexdraw.core:element-property element "polygon"))))
                           (smooth-linear-coordinates (linear-points-coordinates points))))
               (handles nil))
          (loop for index from 0 below count for point across points do
            (push (cons (cond ((zerop index) :start)
                              ((= index (1- count)) :end)
                              (t (list :point index)))
                        point)
                  handles))
          (unless (clexdraw.core:elbow-element-p element)
            (loop for index from 1 below count do
              (push (cons (list :midpoint index) (linear-midpoint-position points index curve))
                    handles)))
          (nreverse handles))
        (unless (member type '("freedraw" "text") :test #'string=)
          (let* ((x (clexdraw.core:element-x element))
                 (y (clexdraw.core:element-y element))
                 (width (clexdraw.core:element-width element))
                 (height (clexdraw.core:element-height element))
                 (right (+ x width)) (bottom (+ y height))
                 (cx (+ x (/ width 2))) (cy (+ y (/ height 2)))
                 (angle (clexdraw.core:element-angle element)))
            (let ((positions nil))
              (dolist (entry `((:nw ,x ,y) (:n ,cx ,y) (:ne ,right ,y)
                               (:w ,x ,cy) (:e ,right ,cy)
                               (:sw ,x ,bottom) (:s ,cx ,bottom) (:se ,right ,bottom)
                               (:rotate ,cx ,(- y (/ 24 zoom)))))
                (destructuring-bind (handle px py) entry
                  (multiple-value-bind (rx ry)
                      (clexdraw.core:rotate-point px py cx cy angle)
                    (push (cons handle (vector rx ry)) positions))))
              (nreverse positions)))))))

(defun canvas-hit-handle (pane x y)
  (let ((element (canvas-single-selection pane)))
    (when (and element (canvas-editable-element-p element))
      (multiple-value-bind (scene-x scene-y) (pane-to-scene pane x y)
        (let ((tolerance (/ 8 (canvas-zoom pane))))
          (loop for (handle . point) in (element-handle-positions element (canvas-zoom pane))
                when (and (<= (abs (- scene-x (aref point 0))) tolerance)
                          (<= (abs (- scene-y (aref point 1))) tolerance))
                  return (values handle element)))))))

(defun draw-selection-overlay (pane medium)
  (let ((radius (/ 4 (canvas-zoom pane)))
        (color (canvas-selection-color)))
    (dolist (element (canvas-selected-elements pane))
      (multiple-value-bind (left top right bottom) (clexdraw.core:element-bounds element)
        (draw-polygon medium (vector left top right top right bottom left bottom)
                      :closed t :filled nil :color color
                      :line-width (/ 1 (canvas-zoom pane)))))
    (let ((element (canvas-single-selection pane)))
      (when element
        (loop for (handle . point) in (element-handle-positions element (canvas-zoom pane)) do
          (when (eq handle :rotate)
            (let ((top (nth-value 1 (clexdraw.core:element-bounds element))))
              (draw-line medium (aref point 0) top (aref point 0) (aref point 1)
                         :color color :line-width (/ 1 (canvas-zoom pane)))))
          (draw-handle medium (aref point 0) (aref point 1) radius))))))

(defun gesture-rectangle (gesture)
  (let ((x1 (canvas-gesture-start-x gesture)) (y1 (canvas-gesture-start-y gesture))
        (x2 (canvas-gesture-current-x gesture)) (y2 (canvas-gesture-current-y gesture)))
    (values (min x1 x2) (min y1 y2) (max x1 x2) (max y1 y2))))

(defun draw-binding-snap-overlay (pane medium snap)
  (when snap
    (let* ((element (clexdraw.core:binding-snap-element snap))
           (ellipse-p (string= (clexdraw.core:element-type element) "ellipse"))
           (color (canvas-selection-color))
           (radius (/ 4 (canvas-zoom pane))))
      (with-drawing-options (medium :pen (make-pen :width (/ 2 (canvas-zoom pane))))
        (draw-shape-outline medium element (unless ellipse-p (shape-outline element)) color))
      (dolist (midpoint (clexdraw.core:binding-snap-midpoints snap))
        (draw-circle medium (aref midpoint 0) (aref midpoint 1) radius
                     :color (scene-color "#5145cd" 35) :filled t))
      (when (eq (clexdraw.core:binding-snap-kind snap) :midpoint)
        (draw-circle medium (clexdraw.core:binding-snap-x snap)
                     (clexdraw.core:binding-snap-y snap) radius :color color :filled t)))))

(defun draw-gesture-overlay (pane medium)
  (let ((gesture (canvas-gesture pane)))
    (when gesture
      (let ((kind (canvas-gesture-kind gesture))
            (color (canvas-selection-color)))
        (draw-binding-snap-overlay pane medium (canvas-gesture-snap gesture))
        (case kind
          ((:marquee :rectangle :frame :magicframe)
           (multiple-value-bind (left top right bottom) (gesture-rectangle gesture)
             (draw-polygon medium (vector left top right top right bottom left bottom)
                           :closed t :filled nil :color color
                           :line-width (/ 1 (canvas-zoom pane)) :dashes '(5 3))))
          (:diamond
           (multiple-value-bind (left top right bottom) (gesture-rectangle gesture)
             (draw-polygon medium (vector (/ (+ left right) 2) top right (/ (+ top bottom) 2)
                                          (/ (+ left right) 2) bottom left (/ (+ top bottom) 2))
                           :closed t :filled nil :color color
                           :line-width (/ 1 (canvas-zoom pane)))))
          (:ellipse
           (multiple-value-bind (left top right bottom) (gesture-rectangle gesture)
             (let ((points (make-array 64)))
               (dotimes (index 32)
                 (let ((angle (* 2 pi (/ index 32))))
                   (setf (aref points (* index 2))
                         (+ (/ (+ left right) 2) (* (/ (- right left) 2) (cos angle)))
                         (aref points (1+ (* index 2)))
                         (+ (/ (+ top bottom) 2) (* (/ (- bottom top) 2) (sin angle))))))
               (draw-polygon medium points :closed t :filled nil :color color
                             :line-width (/ 1 (canvas-zoom pane))))))
          ((:line :arrow)
           (draw-line medium (canvas-gesture-start-x gesture) (canvas-gesture-start-y gesture)
                      (canvas-gesture-current-x gesture) (canvas-gesture-current-y gesture)
                      :color color :line-width (/ 2 (canvas-zoom pane))))
          (:freedraw
           (let ((points (canvas-gesture-points gesture)))
             (when (>= (length points) 2)
               (let ((coordinates (make-array (* 2 (length points)))))
                 (loop for point in points for index from 0 do
                   (setf (aref coordinates (* index 2)) (aref point 0)
                         (aref coordinates (1+ (* index 2))) (aref point 1)))
                 (draw-polygon medium coordinates :closed nil :filled nil :color color
                               :line-width (/ 2 (canvas-zoom pane)))))))
          (otherwise nil))))))

(defun draw-canvas-overlay (pane medium)
  (unless (canvas-text-editing-p pane)
    (draw-selection-overlay pane medium))
  (draw-gesture-overlay pane medium)
  (draw-canvas-text-editor pane medium))

(defun draw-clexdraw (pane medium region)
  (declare (ignore region))
  (let ((started (get-internal-real-time)))
    (when (and (canvas-fit-requested pane) (canvas-document pane))
      (fit-canvas pane))
    (clear-output-history pane)
    (incf (slot-value pane 'repaint-count))
    (multiple-value-bind (width height) (canvas-dimensions pane)
      (let* ((document (or (canvas-style-preview pane) (canvas-document pane)))
             (background (or (and document (scene-color (clexdraw.core:document-background document)))
                             +white+)))
        (draw-rectangle medium 0 0 width height :color background :filled t)
        (if document
            (with-transform (medium (canvas-view-transform pane))
              (render-scene-elements
               medium document (canvas-image-cache pane)
               :reversed-arrow-ids (canvas-reversed-arrow-ids pane)
               :presentation-wrapper
               (lambda (element draw)
                 (with-output-as-presentation
                     (pane (make-canvas-element element (canvas-zoom pane)
                                                (canvas-pan-x pane) (canvas-pan-y pane))
                       'canvas-element)
                   (funcall draw))))
              (draw-canvas-overlay pane medium))
            (with-drawing-options (medium :text-style (make-text-style :name "Liberation Sans" :size 24))
              (draw-text medium "Hello, Clexdraw" 40 60 :color +black+)
              (with-drawing-options (medium :text-style (make-text-style :name "Liberation Sans" :size 14))
                (draw-text medium "Create a drawing with File > New or Ctrl+N." 40 92
                           :color +black+)))))
    (setf (slot-value pane 'last-repaint-milliseconds)
          (/ (* 1000 (- (get-internal-real-time) started))
             internal-time-units-per-second)))
  pane))

(defclass canvas-element-command (basic-command)
  ((element :initarg :element :reader canvas-command-element)
   (action :initarg :action :reader canvas-command-action)))

(defun labeled-canvas-element-p (presentation)
  (let ((element (canvas-element-element presentation)))
    (or (clexdraw.core:element-container-id element)
        (member (clexdraw.core:element-type element)
                '("rectangle" "diamond" "ellipse" "line" "arrow" "text") :test #'string=)
        (loop for binding across (clexdraw.core:element-bound-elements element)
              thereis (and (hash-table-p binding)
                           (equal (clexdraw.core:json-get binding "type") "text"))))))

(defun arrow-canvas-element-p (presentation)
  (string= (clexdraw.core:element-type (canvas-element-element presentation)) "arrow"))

(defmethod do-execute-command (frame (command canvas-element-command))
  (let* ((element (canvas-command-element command))
         (id (clexdraw.core:element-id element))
         (pane (drawing-surface frame)))
    (ecase (canvas-command-action command)
      (:inspect
       (set-canvas-selection pane (list id))
       (setf (frame-status-message frame)
             (format nil "~A ~A: x ~,2F, y ~,2F, ~,2F × ~,2F"
                     (clexdraw.core:element-type element) id
                     (clexdraw.core:element-x element) (clexdraw.core:element-y element)
                     (clexdraw.core:element-width element) (clexdraw.core:element-height element))))
      (:edit-label (edit-frame-label frame id))
      (:reverse-arrow (reverse-frame-arrow frame id)))
    (values element frame)))

(defparameter *canvas-presentation-command-table*
  (make-command-table :name (gensym "CLEXDRAW-CANVAS-COMMANDS-")
                      :inherit-from (list *user-command-table*)))

(defparameter *canvas-translators*
  (list
   (make-command-translator
    'canvas-element
    (lambda (presentation)
      (list 'canvas-element-command :element (canvas-element-element presentation) :action :inspect))
    :name 'inspect-canvas-element :command-table *canvas-presentation-command-table*
    :priority 20 :documentation "Inspect Element")
   (make-command-translator
    'canvas-element
    (lambda (presentation)
      (list 'canvas-element-command :element (canvas-element-element presentation) :action :edit-label))
    :name 'edit-canvas-label :command-table *canvas-presentation-command-table*
    :tester #'labeled-canvas-element-p :priority 10 :documentation "Edit Label")
   (make-command-translator
    'canvas-element
    (lambda (presentation)
      (list 'canvas-element-command :element (canvas-element-element presentation) :action :reverse-arrow))
    :name 'reverse-canvas-arrow :command-table *canvas-presentation-command-table*
    :tester #'arrow-canvas-element-p :priority 10 :documentation "Reverse Arrow")))

(defun start-canvas-pan (pane x y &optional (button 2))
  (cancel-canvas-gesture pane)
  (setf (canvas-drag-x pane) x (canvas-drag-y pane) y
        (canvas-pan-button pane) button)
  (when (sheet-frame pane) (capture-pointer pane))
  t)

(defun cancel-canvas-pan (pane)
  (when (canvas-panning-p pane)
    (setf (canvas-drag-x pane) nil (canvas-drag-y pane) nil
          (canvas-pan-button pane) nil)
    (release-pointer pane))
  t)

(defun make-canvas-gesture (pane kind x y &key element-id handle)
  (multiple-value-bind (scene-x scene-y) (pane-to-scene pane x y)
    (let ((target (and (member kind '(:line :arrow)) (canvas-binding-target pane x y))))
      (%make-canvas-gesture
       :kind kind :start-x scene-x :start-y scene-y :current-x scene-x :current-y scene-y
       :element-id element-id :handle handle :original-document (canvas-document pane)
       :document (canvas-document pane) :selected-ids (copy-list (canvas-selected-ids pane))
       :points (and (eq kind :freedraw) (list (vector scene-x scene-y)))
       :start-target (and target (clexdraw.core:element-id target))
       :button 1))))

(defun begin-canvas-gesture (pane gesture)
  (cancel-canvas-pan pane)
  (setf (canvas-gesture pane) gesture)
  (when (sheet-frame pane) (capture-pointer pane))
  gesture)

(defun gesture-target-id (pane gesture)
  (multiple-value-bind (x y) (scene-to-pane pane (canvas-gesture-current-x gesture)
                                            (canvas-gesture-current-y gesture))
    (let ((target (canvas-binding-target pane x y)))
      (and target (not (equal (clexdraw.core:element-id target)
                              (canvas-gesture-element-id gesture)))
           (clexdraw.core:element-id target)))))

(defun snap-canvas-gesture-point (pane gesture x y)
  (let ((snap (clexdraw.core:snap-binding-point
               (canvas-document pane) x y :zoom (canvas-zoom pane)
               :exclude-id (canvas-gesture-element-id gesture))))
    (setf (canvas-gesture-snap gesture) snap
          (canvas-gesture-target-id gesture)
          (and snap (clexdraw.core:element-id (clexdraw.core:binding-snap-element snap))))
    (values snap
            (if snap (clexdraw.core:binding-snap-x snap) x)
            (if snap (clexdraw.core:binding-snap-y snap) y))))

(defun canvas-gesture-snap-mode (snap)
  (if (and snap (eq (clexdraw.core:binding-snap-kind snap) :inside)) "inside" "orbit"))

(defun update-canvas-gesture (pane x y &key shift)
  (let ((gesture (canvas-gesture pane)))
    (when gesture
      (multiple-value-bind (scene-x scene-y) (pane-to-scene pane x y)
        (setf (canvas-gesture-current-x gesture) scene-x
              (canvas-gesture-current-y gesture) scene-y
              (canvas-gesture-shift gesture) shift)
        (when (or (> (abs (- scene-x (canvas-gesture-start-x gesture))) (/ 1 (canvas-zoom pane)))
                  (> (abs (- scene-y (canvas-gesture-start-y gesture))) (/ 1 (canvas-zoom pane))))
          (setf (canvas-gesture-moved gesture) t))
        (case (canvas-gesture-kind gesture)
          (:move
           (when (canvas-gesture-moved gesture)
             (setf (canvas-gesture-document gesture)
                   (clexdraw.core:move-elements
                    (canvas-gesture-original-document gesture)
                    (canvas-gesture-selected-ids gesture)
                    (- scene-x (canvas-gesture-start-x gesture))
                    (- scene-y (canvas-gesture-start-y gesture))))
             (preview-canvas-document pane (canvas-gesture-document gesture))))
          (:resize
           (setf (canvas-gesture-document gesture)
                 (clexdraw.core:resize-element
                  (canvas-gesture-original-document gesture)
                  (canvas-gesture-element-id gesture) (canvas-gesture-handle gesture)
                  scene-x scene-y :shift shift))
           (preview-canvas-document pane (canvas-gesture-document gesture)))
          (:rotate
           (let* ((element (clexdraw.core:document-element
                            (canvas-gesture-original-document gesture)
                            (canvas-gesture-element-id gesture)))
                  (cx (+ (clexdraw.core:element-x element)
                         (/ (clexdraw.core:element-width element) 2)))
                  (cy (+ (clexdraw.core:element-y element)
                         (/ (clexdraw.core:element-height element) 2)))
                  (reference-angle
                    (atan (- (canvas-gesture-start-y gesture) cy)
                          (- (canvas-gesture-start-x gesture) cx))))
             (setf (canvas-gesture-document gesture)
                   (clexdraw.core:rotate-element
                    (canvas-gesture-original-document gesture)
                    (canvas-gesture-element-id gesture) scene-x scene-y
                    :snap shift :reference-angle reference-angle)))
           (preview-canvas-document pane (canvas-gesture-document gesture)))
          (:endpoint
           (multiple-value-bind (snap snapped-x snapped-y)
               (snap-canvas-gesture-point pane gesture scene-x scene-y)
             (setf (canvas-gesture-document gesture)
                   (clexdraw.core:adjust-linear-endpoint
                    (canvas-gesture-original-document gesture)
                    (canvas-gesture-element-id gesture) (canvas-gesture-handle gesture)
                    snapped-x snapped-y :target-id (canvas-gesture-target-id gesture)
                    :mode (canvas-gesture-snap-mode snap))))
           (preview-canvas-document pane (canvas-gesture-document gesture)))
          (:point
           (setf (canvas-gesture-document gesture)
                 (clexdraw.core:adjust-linear-point
                  (canvas-gesture-original-document gesture)
                  (canvas-gesture-element-id gesture) (second (canvas-gesture-handle gesture))
                  scene-x scene-y))
           (preview-canvas-document pane (canvas-gesture-document gesture)))
          (:midpoint
           (let* ((index (second (canvas-gesture-handle gesture)))
                  (inserted (clexdraw.core:insert-linear-point
                             (canvas-gesture-original-document gesture)
                             (canvas-gesture-element-id gesture) index
                             (canvas-gesture-start-x gesture) (canvas-gesture-start-y gesture))))
             (setf (canvas-gesture-document gesture)
                   (clexdraw.core:adjust-linear-point
                    inserted (canvas-gesture-element-id gesture) index scene-x scene-y)))
           (preview-canvas-document pane (canvas-gesture-document gesture)))
          (:arrow
           (multiple-value-bind (snap snapped-x snapped-y)
               (snap-canvas-gesture-point pane gesture scene-x scene-y)
             (when snap
               (setf (canvas-gesture-current-x gesture) snapped-x
                     (canvas-gesture-current-y gesture) snapped-y)))
           (repaint pane))
          (:freedraw
           (let ((point (vector scene-x scene-y)))
             (unless (and (canvas-gesture-points gesture)
                          (equalp point (first (canvas-gesture-points gesture))))
               (push point (canvas-gesture-points gesture))))
           (repaint pane))
          (otherwise (repaint pane))))
      gesture)))

(defun update-canvas-gesture-safely (pane x y &key shift)
  (handler-case
      (update-canvas-gesture pane x y :shift shift)
    (error (condition)
      (cancel-canvas-gesture pane nil)
      (repaint pane)
      (when (canvas-frame pane)
        (setf (frame-status-message (canvas-frame pane))
              (format nil "Edit cancelled: ~A" condition)))
      nil)))

(defun cancel-canvas-gesture (pane &optional (repaint-p t))
  (let ((gesture (canvas-gesture pane)))
    (when gesture
      (setf (canvas-gesture pane) nil)
      (preview-canvas-document pane (canvas-gesture-original-document gesture))
      (release-pointer pane)
      (when (and repaint-p (canvas-frame pane))
        (setf (frame-status-message (canvas-frame pane)) "Gesture cancelled"))
      t)))

(defun creation-click-p (gesture)
  (and (= (canvas-gesture-start-x gesture) (canvas-gesture-current-x gesture))
       (= (canvas-gesture-start-y gesture) (canvas-gesture-current-y gesture))))

(defun finish-canvas-gesture (pane x y &key shift)
  (let ((gesture (canvas-gesture pane)))
    (unless gesture (return-from finish-canvas-gesture nil))
    (update-canvas-gesture-safely pane x y :shift shift)
    (setf gesture (canvas-gesture pane))
    (unless gesture (return-from finish-canvas-gesture nil))
    (let* ((kind (canvas-gesture-kind gesture))
           (document (canvas-gesture-document gesture))
           (frame (canvas-frame pane))
           (moved (canvas-gesture-moved gesture)))
      (setf (canvas-gesture pane) nil)
      (release-pointer pane)
      (case kind
        (:move
         (when moved
           (commit-frame-document frame document (canvas-gesture-selected-ids gesture) "Moved selection")))
        (:resize
         (commit-frame-document frame document (canvas-gesture-selected-ids gesture) "Resized element"))
        (:rotate
         (commit-frame-document frame document (canvas-gesture-selected-ids gesture) "Rotated element"))
        (:endpoint
         (commit-frame-document frame document (canvas-gesture-selected-ids gesture) "Adjusted endpoint"))
        (:point
         (commit-frame-document frame document (canvas-gesture-selected-ids gesture) "Moved waypoint"))
        (:midpoint
         (if moved
             (commit-frame-document frame document (canvas-gesture-selected-ids gesture) "Inserted waypoint")
             (preview-canvas-document pane (canvas-gesture-original-document gesture))))
        (:marquee
         (multiple-value-bind (left top right bottom) (gesture-rectangle gesture)
           (set-canvas-selection
            pane (clexdraw.core:marquee-selection
                  (canvas-gesture-original-document gesture) left top right bottom))))
        ((:rectangle :diamond :ellipse :frame :magicframe)
         (multiple-value-bind (left top right bottom) (gesture-rectangle gesture)
           (when (creation-click-p gesture)
             (setf right (+ left 120) bottom (+ top 80)))
           (create-frame-shape frame (string-downcase (symbol-name kind)) left top
                               (- right left) (- bottom top))))
        ((:line :arrow)
         (when (creation-click-p gesture)
           (incf (canvas-gesture-current-x gesture) 120))
         (create-frame-linear
          frame (string-downcase (symbol-name kind))
          (canvas-gesture-start-x gesture) (canvas-gesture-start-y gesture)
          (canvas-gesture-current-x gesture) (canvas-gesture-current-y gesture)
          :start-target (canvas-gesture-start-target gesture)
          :end-target (if (eq kind :arrow)
                          (canvas-gesture-target-id gesture)
                          (gesture-target-id pane gesture))))
        (:freedraw
         (create-frame-freedraw frame (reverse (canvas-gesture-points gesture)))))
      t)))

(defun start-selection-pointer (pane event)
  (unless (canvas-document pane)
    (return-from start-selection-pointer nil))
  (let ((x (event-x event)) (y (event-y event))
        (state (event-modifier-state event)))
    (multiple-value-bind (handle handle-element) (canvas-hit-handle pane x y)
      (when handle
        (return-from start-selection-pointer
          (begin-canvas-gesture
           pane (make-canvas-gesture
                 pane (cond ((member handle '(:start :end)) :endpoint)
                            ((eq handle :rotate) :rotate)
                            ((and (consp handle) (member (car handle) '(:point :midpoint)))
                             (car handle))
                            (t :resize))
                 x y
                 :element-id (clexdraw.core:element-id handle-element) :handle handle)))))
    (let ((hit (canvas-hit-element pane x y)))
      (if hit
          (let* ((id (clexdraw.core:element-id hit))
                 (selected (member id (canvas-selected-ids pane) :test #'string=))
                 (expanded (clexdraw.core:expand-selection (canvas-document pane) (list id))))
            (cond
              ((logtest +shift-key+ state)
               (set-canvas-selection
                pane (if selected
                         (remove-if (lambda (selected-id)
                                      (member selected-id expanded :test #'string=))
                                    (canvas-selected-ids pane))
                         (append expanded (canvas-selected-ids pane)))))
              ((not selected) (set-canvas-selection pane (list id))))
            (when (and (member id (canvas-selected-ids pane) :test #'string=)
                       (canvas-editable-element-p hit))
              (begin-canvas-gesture pane (make-canvas-gesture pane :move x y)))
            (when (canvas-frame pane)
              (setf (frame-status-message (canvas-frame pane)) (canvas-interaction-hint pane)))
            t)
          (progn
            (unless (logtest +shift-key+ state) (set-canvas-selection pane nil))
            (when (canvas-frame pane)
              (setf (frame-status-message (canvas-frame pane)) (canvas-interaction-hint pane)))
            (begin-canvas-gesture pane (make-canvas-gesture pane :marquee x y)))))))

(defmethod handle-event ((pane excalidraw-canvas) (event double-click-event))
  (let ((hit (canvas-hit-element pane (event-x event) (event-y event))))
    (cond
      ((canvas-text-editing-p pane)
       (if (canvas-text-editor-hit-p pane (event-x event) (event-y event))
           (inline-text-pointer-press pane event)
           (finish-canvas-text-edit pane))
       t)
      ((and hit (canvas-frame pane))
       (edit-frame-label (canvas-frame pane) (clexdraw.core:element-id hit))
       t)
      (t (call-next-method)))))

(defmethod handle-event ((pane excalidraw-canvas) (event button-press-event))
  (commit-canvas-flowchart pane)
  (when (canvas-text-editing-p pane)
    (cond
      ((member (event-button event) '(2 3))
       (finish-canvas-text-edit pane))
      ((and (= (event-button event) 1)
            (not (canvas-text-editor-hit-p pane (event-x event) (event-y event))))
       (finish-canvas-text-edit pane))))
  (when (presentation-menu-state pane)
    (return-from handle-event (call-next-method)))
  (case (event-button event)
    ((4 5)
     (cancel-canvas-gesture pane)
     (cancel-canvas-pan pane)
     (zoom-canvas pane (if (= (event-button event) 4) 6/5 5/6)
                  (event-x event) (event-y event))
     t)
    (2 (start-canvas-pan pane (event-x event) (event-y event) 2))
    (3
     (cancel-canvas-gesture pane)
     (cancel-canvas-pan pane)
     (call-next-method))
    (1
     (cond
       ((canvas-text-editing-p pane)
        (inline-text-pointer-press pane event))
       ((logtest +alt-key+ (event-modifier-state event))
        (start-canvas-pan pane (event-x event) (event-y event) 1))
       ((eq (canvas-active-tool pane) :selection)
        (start-selection-pointer pane event))
       ((eq (canvas-active-tool pane) :text)
        (multiple-value-bind (x y) (pane-to-scene pane (event-x event) (event-y event))
          (create-frame-text (canvas-frame pane) x y))
        t)
       (t
        (begin-canvas-gesture
         pane (make-canvas-gesture pane (canvas-active-tool pane)
                                   (event-x event) (event-y event))))))
    (otherwise (call-next-method))))

(defun captured-event-position (pane event)
  (declare (ignore pane))
  (values (event-x event) (event-y event)))

(defmethod handle-event ((pane excalidraw-canvas) (event pointer-motion-event))
  (cond
    ((inline-text-pointer-motion pane (event-x event) (event-y event)) t)
    ((or (canvas-gesture pane) (canvas-panning-p pane))
     (multiple-value-bind (x y) (captured-event-position pane event)
       (if (canvas-gesture pane)
           (update-canvas-gesture-safely pane x y
                                         :shift (logtest +shift-key+ (event-modifier-state event)))
           (let ((dx (- x (canvas-drag-x pane)))
                 (dy (- y (canvas-drag-y pane))))
             (incf (slot-value pane 'pan-x) dx)
             (incf (slot-value pane 'pan-y) dy)
             (setf (canvas-drag-x pane) x (canvas-drag-y pane) y
                   (canvas-fit-requested pane) nil)
             (repaint pane)))
       t))
    (t (call-next-method))))

(defmethod handle-event ((pane excalidraw-canvas) (event button-release-event))
  (cond
    ((inline-text-pointer-release pane) t)
    ((and (canvas-gesture pane)
          (eql (event-button event) (canvas-gesture-button (canvas-gesture pane))))
     (finish-canvas-gesture pane (event-x event) (event-y event)
                            :shift (logtest +shift-key+ (event-modifier-state event))))
    ((canvas-gesture pane) t)
    ((and (canvas-panning-p pane)
          (eql (event-button event) (canvas-pan-button pane)))
     (cancel-canvas-pan pane))
    ((canvas-panning-p pane) t)
    (t (call-next-method))))

(defmethod handle-event ((pane excalidraw-canvas) (event input-focus-out-event))
  (commit-canvas-flowchart pane)
  (finish-canvas-text-edit pane)
  (cancel-canvas-gesture pane)
  (cancel-canvas-pan pane)
  (call-next-method))

(defun event-key-character (event)
  (when (or (event-text event) (slot-boundp event 'cluim::character))
    (event-character event)))

(defmethod handle-event ((pane excalidraw-canvas) (event key-press-event))
  (let* ((key (or (event-key-name event) (event-key-character event)))
         (character (event-key-character event))
         (state (event-modifier-state event))
         (control (logtest +control-key+ state))
         (shift (logtest +shift-key+ state))
         (frame (canvas-frame pane)))
    (cond
      ((canvas-text-editing-p pane)
       (handle-inline-text-key pane event))
      ((and (canvas-flowchart-active-p pane) (eq key :escape))
       (cancel-canvas-flowchart pane))
      ((and control (not shift) (member key '(:left :right :up :down)))
       (start-canvas-flowchart
        pane (case key (:left :left) (:right :right) (:up :up) (otherwise :down))))
      ((canvas-flowchart-active-p pane)
       (commit-canvas-flowchart pane))
      ((eq key :escape)
       (if (or (canvas-gesture pane) (canvas-panning-p pane))
           (progn (cancel-canvas-gesture pane) (cancel-canvas-pan pane))
           (set-canvas-selection pane nil))
       t)
      ((and control (eq key :a)) (canvas-select-all pane) t)
      ((and control (eq key :z)) (if shift (redo-frame-edit frame) (undo-frame-edit frame)) t)
      ((and control (eq key :y)) (redo-frame-edit frame) t)
      ((and control (eq key :c)) (copy-frame-selection frame) t)
      ((and control (eq key :x)) (cut-frame-selection frame) t)
      ((and control (eq key :v)) (paste-frame-selection frame) t)
      ((and control (eq key :s)) (if shift (save-clexdraw-file-as frame) (save-clexdraw-file frame)) t)
      ((and control (eq key :o)) (open-clexdraw-file frame) t)
      ((and control (eq key :n)) (new-clexdraw-file frame) t)
      ((and control (eq key :g)) (if shift (ungroup-frame-selection frame) (group-frame-selection frame)) t)
      ((and control (eq key :d)) (duplicate-frame-selection frame) t)
      ((member key '(:delete :backspace)) (delete-frame-selection frame) t)
      ((member key '(:f2 :return :kp-enter))
       (let ((element (canvas-single-selection pane)))
         (when element (edit-frame-label frame (clexdraw.core:element-id element))))
       t)
      ((and frame (member key '(:left :right :up :down)))
       (let ((amount (if shift 10 1)))
         (multiple-value-bind (dx dy)
             (case key (:left (values (- amount) 0)) (:right (values amount 0))
                   (:up (values 0 (- amount))) (otherwise (values 0 amount)))
           (nudge-frame-selection frame dx dy)))
       t)
      ((member character '(#\+ #\=)) (zoom-canvas pane 6/5) t)
      ((eql character #\-) (zoom-canvas pane 5/6) t)
      ((eql character #\0) (request-canvas-fit pane) t)
      (t (call-next-method)))))

(defmethod handle-event ((pane excalidraw-canvas) (event key-release-event))
  (if (and (canvas-flowchart-active-p pane)
           (member (event-key-name event) '(:control-l :control-r :control)))
      (commit-canvas-flowchart pane)
      (call-next-method)))
