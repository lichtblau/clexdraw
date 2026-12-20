(in-package #:clexdraw)

(defparameter +frame-interaction-hint+
  "Click to select. Middle-drag to pan. Scroll to zoom.")

(defun canvas-interaction-hint (pane)
  (case (canvas-active-tool pane)
    (:selection
     (if (canvas-selected-ids pane)
         "Shift-click to change the selection. Middle-drag to pan. Scroll to zoom."
         +frame-interaction-hint+))
    (:text "Click to place text. Middle-drag to pan. Scroll to zoom.")
    (otherwise "Drag to draw. Middle-drag to pan. Scroll to zoom.")))

(defparameter +editor-theme+
  (make-gadget-theme
   :metrics '(:min-width 28 :min-height 28 :corner-radius 5)
   :colors '(:surface #xfafafd :foreground #x202035 :border #xd8d9e3
             :hover-surface #xeeeefa :pressed-surface #xe0defa
             :selected-surface #xe2dfff :selected-indicator #x5145cd
             :focus #x5145cd :separator #xd8d9e3
             :disabled-surface #xf0f0f5 :disabled-foreground #x78798b)))

(defparameter +inspector-shapes+ '("rectangle" "diamond" "ellipse"))
(defparameter +inspector-line-types+
  (append +inspector-shapes+ '("line" "arrow" "freedraw")))

(defparameter +inspector-property-specs+
  `(("Stroke" "strokeColor" ("text" ,@+inspector-line-types+) :color
     ("#1e1e1e" "#e03131" "#2f9e44" "#1971c2" "#f08c00"))
    ("Font size" "fontSize" ("text") :segments
     (("S" . 16) ("M" . 20) ("L" . 28)))
    ("Background" "backgroundColor" ,+inspector-shapes+ :color
     ("transparent" "#ffdeeb" "#e6fcf5" "#a5d8ff" "#ffec99"))
    ("Fill pattern" "fillStyle" ,+inspector-shapes+ :segments
     (("Solid" . "solid") ("Hatch" . "hachure") ("Cross" . "cross-hatch") ("Dots" . "dots")))
    ("Stroke width" "strokeWidth" ,+inspector-line-types+ :segments
     (("Thin" . 1) ("Medium" . 2) ("Thick" . 4)))
    ("Stroke style" "strokeStyle" ,+inspector-line-types+ :segments
     (("Solid" . "solid") ("Dashed" . "dashed") ("Dotted" . "dotted")))
    ("Roughness" "roughness" ("line" "arrow" ,@+inspector-shapes+) :segments
     (("Clean" . 0) ("Sketch" . 1) ("Rough" . 2)))
    ("Opacity" "opacity" ("text" "image" "frame" "magicframe" ,@+inspector-line-types+) :slider
     nil)))

(defconstant +mixed-inspector-value+ +gadget-mixed-value+)

(defstruct inspector-row
  key types kind presets heading label layout gadget)

(defparameter +inspector-width+ 280)
(defparameter +inspector-scroll-gutter+ 18)
(defparameter +inspector-content-width+ (- +inspector-width+ +inspector-scroll-gutter+))
(defparameter +inspector-control-width+ (- +inspector-content-width+ 16))

(defclass clexdraw-sidebar-content (column-layout) ())
(defclass clexdraw-scroller (scroller-pane) ())
(defclass clexdraw-toolbar-scroller (clexdraw-scroller) ())
(defclass clexdraw-scroll-bar (scroll-bar) ())
(defclass editor-label (label-pane) ())

;; Use CLUIM typography and ink for editor labels on Barium as well.
(defmethod cluim.barium::realize-sheet
    ((port cluim.barium:barium-port) (label editor-label) window)
  (cluim.barium::realize-gadget-canvas port label window))

(defmethod paint-sheet ((label editor-label) (medium medium) region)
  (declare (ignore region))
  (multiple-value-bind (width height) (sheet-size label)
    (draw-rectangle medium 0 0 width height :filled t
                    :color (or (default-background label) #xf5f5f9))
    (draw-gadget-label label medium 1 (/ height 2) :align-y :center)))

(defmethod make-scrolling-layout (manager (view viewport)
                                  &key scroller horizontal-p vertical-p border-type
                                    foreground background)
  (declare (ignore manager vertical-p border-type foreground background))
  (if (typep scroller 'clexdraw-scroller)
      (let ((bar (if horizontal-p
                     (make-instance 'clexdraw-scroll-bar :client scroller :tab-stop-p nil
                                    :orientation :horizontal :height 10 :id :horizontal
                                    :min-height 10 :max-height 10 :max-width +fill+)
                     (make-instance 'clexdraw-scroll-bar :client scroller :tab-stop-p nil
                                    :orientation :vertical :width +inspector-scroll-gutter+ :id :vertical
                                    :min-width +inspector-scroll-gutter+ :max-width +inspector-scroll-gutter+
                                    :max-height +fill+))))
        (setf (sheet-horizontal-scroll-bar view) (and horizontal-p bar)
              (sheet-vertical-scroll-bar view) (unless horizontal-p bar))
        (make-instance (if horizontal-p 'column-layout 'row-layout) :children (list view bar)))
      (call-next-method)))

(defmethod paint-sheet ((bar clexdraw-scroll-bar) (medium medium) region)
  (declare (ignore region))
  (multiple-value-bind (width height) (sheet-size bar)
    (draw-rectangle medium 0 0 width height :filled t :color #xf5f5f9)
    (multiple-value-bind (start size travel) (cluim::range-geometry bar)
      (when (plusp travel)
        (let ((from (+ 2 start)) (to (+ 2 start size)))
          (if (eq (gadget-orientation bar) :horizontal)
              (draw-rounded-rectangle medium from 2 to (- height 2)
                                      :filled t :radius 3 :color #xa6a0d9)
              (draw-rounded-rectangle medium 5 from (- width 5) to
                                      :filled t :radius 4 :color #xa6a0d9)))))))

(defmethod handle-event ((scroller clexdraw-toolbar-scroller) (event button-press-event))
  (if (member (event-button event) '(4 5))
      (let* ((view (scroller-sheet scroller))
             (x (scroll-position view)))
        (set-scroll-position view (+ x (if (= (event-button event) 4) -48 48)) 0)
        (/= x (scroll-position view)))
      (call-next-method)))

(defclass inspector-opacity-slider (slider) ())

;; Wheel input over the opacity control scrolls the inspector.
(defmethod handle-event ((slider inspector-opacity-slider) (event button-press-event))
  (unless (member (event-button event) '(4 5))
    (call-next-method)))

(defun document-open-status (document)
  (let ((warnings (clexdraw.core:document-warnings document)))
    (if warnings
        (format nil "Opened ~A - ~D warning~:P: ~A"
                (or (clexdraw.core:document-pathname document) "Untitled")
                (length warnings) (first warnings))
        (format nil "Opened ~A" (or (clexdraw.core:document-pathname document) "Untitled")))))

(defun frame-dirty-p (frame)
  (and (frame-history frame) (clexdraw.core:history-dirty-p (frame-history frame))))

(defun update-frame-title (frame)
  (let* ((document (frame-document frame))
         (pathname (and document (clexdraw.core:document-pathname document)))
         (name (if pathname (file-namestring pathname) "Untitled")))
    (setf (frame-title frame)
          (if document
              (format nil "Clexdraw - ~A~:[~; *~]" name (frame-dirty-p frame))
              "Clexdraw"))))

(defun update-frame-command-state (frame)
  (let* ((document (frame-document frame))
         (history (frame-history frame))
         (selection (and document (canvas-selected-ids (drawing-surface frame))))
         (editable (and selection (every #'canvas-editable-element-p
                                         (canvas-selected-elements (drawing-surface frame) document))))
         (undo (and history (clexdraw.core:history-can-undo-p history)))
         (redo (and history (clexdraw.core:history-can-redo-p history))))
    (dolist (command (list #'save-clexdraw-file #'save-clexdraw-file-as #'select-all-frame-elements
                           #'fit-drawing
                           #'export-clexdraw-svg #'export-clexdraw-png))
      (setf (command-enabled-p command frame) (not (null document))))
    (dolist (command (list #'delete-frame-selection #'cut-frame-selection #'copy-frame-selection
                           #'duplicate-frame-selection #'group-frame-selection
                           #'ungroup-frame-selection))
      (setf (command-enabled-p command frame) (not (null selection))))
    (dolist (command (list #'bring-frame-selection-forward #'send-frame-selection-backward
                           #'bring-frame-selection-to-front #'send-frame-selection-to-back))
      (setf (command-enabled-p command frame) (and editable t)))
    (setf (command-enabled-p #'undo-frame-edit frame) (and undo t)
          (command-enabled-p #'redo-frame-edit frame) (and redo t))
    (refresh-frame-command-buttons frame)
    frame))

(defun install-frame-document (frame document &key (saved-p t))
  (setf (frame-document frame) document
        (frame-history frame) (clexdraw.core:make-document-history document :saved-p saved-p))
  (set-canvas-document (drawing-surface frame) document)
  (update-frame-title frame)
  (update-frame-command-state frame)
  (refresh-frame-controls frame)
  (setf (frame-status-message frame) (document-open-status document))
  document)

(defun ensure-frame-document (frame)
  (or (frame-document frame)
      (install-frame-document frame (clexdraw.core:make-blank-document))))

(defun commit-frame-document (frame document selection message)
  (let ((history (or (frame-history frame)
                     (setf (frame-history frame)
                           (clexdraw.core:make-document-history (frame-document frame))))))
    (clexdraw.core:history-commit history document)
    (setf (frame-document frame) (clexdraw.core:history-document history))
    (update-canvas-document (drawing-surface frame) (frame-document frame) :selection selection)
    (update-frame-title frame)
    (update-frame-command-state frame)
    (refresh-frame-controls frame)
    (setf (frame-status-message frame) message)
    (frame-document frame)))

(defun refresh-frame-history-document (frame message)
  (let ((document (clexdraw.core:history-document (frame-history frame))))
    (setf (frame-document frame) document)
    (update-canvas-document (drawing-surface frame) document
                            :selection (canvas-selected-ids (drawing-surface frame)))
    (update-frame-title frame)
    (update-frame-command-state frame)
    (refresh-frame-controls frame)
    (setf (frame-status-message frame) message)
    document))

(defun prompt-text (frame title initial)
  (let ((override (frame-text-prompt frame)))
    (if override
        (funcall override frame title initial)
        (choose-text-dialog frame title initial))))

(defun prompt-unsaved-action (frame)
  (let ((override (frame-unsaved-prompt frame)))
    (if override
        (funcall override frame)
        (choose-unsaved-action frame))))

(defun confirm-replacing-document (frame)
  (if (not (frame-dirty-p frame))
      t
      (case (prompt-unsaved-action frame)
        (:discard t)
        (:save (and (save-clexdraw-file frame) (not (frame-dirty-p frame))))
        (otherwise nil))))

(defun new-clexdraw-file (frame)
  (when (confirm-replacing-document frame)
    (install-frame-document frame (clexdraw.core:make-blank-document))
    (setf (frame-status-message frame) "New drawing")
    (frame-document frame)))

(defun open-frame-pathname (frame pathname)
  (handler-case
      (install-frame-document frame (clexdraw.core:read-document pathname))
    (error (condition)
      (setf (frame-status-message frame)
            (format nil "Could not open ~A: ~A" pathname condition))
      nil)))

(defun open-clexdraw-file (frame)
  (let* ((current (frame-document frame))
         (default (if current
                      (clexdraw.core:document-pathname current)
                      *default-pathname-defaults*))
         (pathname (choose-file :owner frame
                                :title "Open Excalidraw"
                                :direction :input
                                :default default
                                :filters #(#("Excalidraw drawings" "*.excalidraw"))
                                :default-filter 0)))
    (cond
      ((null pathname)
       (setf (frame-status-message frame) "Open cancelled")
       nil)
      ((confirm-replacing-document frame)
       (open-frame-pathname frame pathname))
      (t
       (setf (frame-status-message frame) "Open cancelled; the drawing is unchanged")
       nil))))

(defun save-frame-pathname (frame pathname)
  (let ((document (frame-document frame)))
    (unless document
      (setf (frame-status-message frame) "Create a drawing before saving")
      (return-from save-frame-pathname nil))
    (handler-case
        (let ((saved (clexdraw.core:write-document document pathname)))
          (clexdraw.core:history-mark-saved (frame-history frame) saved)
          (setf (frame-document frame) saved)
          (update-canvas-document (drawing-surface frame) saved
                                  :selection (canvas-selected-ids (drawing-surface frame)))
          (update-frame-title frame)
          (update-frame-command-state frame)
          (setf (frame-status-message frame) (format nil "Saved ~A" pathname))
          saved)
      (error (condition)
        (setf (frame-status-message frame)
              (format nil "Could not save ~A: ~A" pathname condition))
        nil))))

(defun save-clexdraw-file (frame)
  (let ((document (frame-document frame)))
    (cond
      ((null document)
       (setf (frame-status-message frame) "Create a drawing before saving")
       nil)
      ((clexdraw.core:document-pathname document)
       (save-frame-pathname frame (clexdraw.core:document-pathname document)))
      (t (save-clexdraw-file-as frame)))))

(defun save-clexdraw-file-as (frame)
  (let* ((document (frame-document frame))
         (default (or (and document (clexdraw.core:document-pathname document))
                      (merge-pathnames "Untitled.excalidraw" *default-pathname-defaults*)))
         (pathname (and document
                        (choose-file :owner frame :title "Save Excalidraw As"
                                     :direction :output :default default :default-type "excalidraw"
                                     :filters #(#("Excalidraw drawings" "*.excalidraw"))
                                     :default-filter 0 :if-exists :ask))))
    (cond
      ((null document)
       (setf (frame-status-message frame) "Create a drawing before saving")
       nil)
      ((null pathname)
       (setf (frame-status-message frame) "Save As cancelled; the drawing remains unsaved")
       nil)
      (t (save-frame-pathname frame pathname)))))

(defun call-with-frame-png-medium (frame continuation)
  (let ((pane (drawing-surface frame)))
    (if (sheet-medium pane)
        (with-sheet-medium (medium pane)
          (funcall continuation medium))
        (let ((port (frame-port frame)))
          (unless port
            (error "PNG export requires an open drawing window."))
          (let* ((medium (make-pixmap-medium port pane :width 1 :height 1))
                 (pixmap (pixmap-medium-pixmap medium)))
            (unwind-protect
                 (funcall continuation medium)
              (destroy-medium medium)
              (destroy-pixmap pixmap)))))))

(defun export-frame-pathname (frame format pathname &key (scale 1) (background :drawing))
  (let ((document (frame-document frame)))
    (unless document
      (setf (frame-status-message frame) "Create a drawing before exporting")
      (return-from export-frame-pathname nil))
    (handler-case
        (let ((result
                (ecase format
                  (:svg
                   (write-svg-export document pathname :background background
                                     :metrics (sheet-medium (drawing-surface frame))))
                  (:png
                   (call-with-frame-png-medium
                    frame
                    (lambda (medium)
                      (write-png-export document medium pathname
                                        :scale scale :background background)))))))
          (setf (frame-status-message frame) (format nil "Exported ~A" result))
          result)
      (error (condition)
        (setf (frame-status-message frame)
              (format nil "Could not export ~A: ~A" pathname condition))
        nil))))

(defun prompt-export-options (frame format)
  (let ((override (frame-export-options-prompt frame)))
    (if override
        (funcall override frame format)
        (choose-export-options frame format))))

(defun export-clexdraw-document (frame format)
  (let ((document (frame-document frame)))
    (cond
      ((null document)
       (setf (frame-status-message frame) "Create a drawing before exporting")
       nil)
      (t
       (let ((options (prompt-export-options frame format)))
         (if (null options)
             (progn
               (setf (frame-status-message frame) "Export cancelled; the drawing is unchanged")
               nil)
             (let* ((extension (string-downcase (symbol-name format)))
                    (source (or (clexdraw.core:document-pathname document)
                                (merge-pathnames "Untitled.excalidraw" *default-pathname-defaults*)))
                    (default (make-pathname :type extension :defaults source))
                    (pathname
                      (choose-file
                       :owner frame :title (format nil "Export ~A" (string-upcase extension))
                       :direction :output :default default :default-type extension
                       :filters (if (eq format :svg)
                                    #(#("SVG images" "*.svg"))
                                    #(#("PNG images" "*.png")))
                       :default-filter 0 :if-exists :ask)))
               (if (null pathname)
                   (progn
                     (setf (frame-status-message frame) "Export cancelled; the drawing is unchanged")
                     nil)
                   (apply #'export-frame-pathname frame format pathname options)))))))))

(defun export-clexdraw-svg (frame)
  (export-clexdraw-document frame :svg))

(defun export-clexdraw-png (frame)
  (export-clexdraw-document frame :png))

(defun fit-drawing (frame)
  (if (frame-document frame)
      (progn
        (fit-canvas (drawing-surface frame))
        (setf (frame-status-message frame) "Fit Drawing"))
      (setf (frame-status-message frame) "Open a drawing before using Fit Drawing"))
  frame)

(defun zoom-drawing-in (frame)
  (zoom-canvas (drawing-surface frame) 6/5)
  (setf (frame-status-message frame)
        (format nil "Zoom ~A" (canvas-zoom-percentage (drawing-surface frame))))
  frame)

(defun zoom-drawing-out (frame)
  (zoom-canvas (drawing-surface frame) 5/6)
  (setf (frame-status-message frame)
        (format nil "Zoom ~A" (canvas-zoom-percentage (drawing-surface frame))))
  frame)

(defun call-frame-edit-safely (frame thunk)
  (handler-case
      (funcall thunk)
    (error (condition)
      (setf (frame-status-message frame)
            (format nil "Edit failed: ~A" condition))
      nil)))

(defun set-frame-tool (frame tool)
  (let ((pane (drawing-surface frame)))
    (cancel-canvas-gesture pane)
    (setf (canvas-active-tool pane) tool
          (frame-status-message frame) (canvas-interaction-hint pane)))
  (refresh-frame-controls frame)
  frame)

(defun select-all-frame-elements (frame)
  (canvas-select-all (drawing-surface frame))
  (update-frame-command-state frame)
  frame)

(defun edit-frame-label (frame id)
  (let* ((document (frame-document frame))
         (element (and document (clexdraw.core:document-element document id))))
    (cond
      ((null element)
       (setf (frame-status-message frame) "Select an element to edit its label")
       nil)
      ((not (canvas-editable-element-p element))
       (setf (frame-status-message frame)
             (format nil "~A ~A is locked or opaque and cannot be edited."
                     (clexdraw.core:element-type element) id))
       nil)
      (t
       (call-frame-edit-safely
        frame
        (lambda ()
          (let* ((label (clexdraw.core:bound-label document element))
                 (initial (if label (clexdraw.core:element-property label "text" "") ""))
                 (text (prompt-text frame "Element Text" initial)))
            (if (null text)
                (progn (setf (frame-status-message frame) "Text edit cancelled") nil)
                (multiple-value-bind (next label-id)
                    (clexdraw.core:set-element-label document id text)
                  (declare (ignore label-id))
                  (commit-frame-document frame next (list id) "Edited label"))))))))))

(defun reverse-frame-arrow (frame id)
  (handler-case
      (let ((next (clexdraw.core:reverse-arrow (frame-document frame) id)))
        (commit-frame-document frame next (list id) "Reversed arrow"))
    (error (condition)
      (setf (frame-status-message frame) (princ-to-string condition))
      nil)))

(defun delete-frame-selection (frame)
  (let* ((pane (drawing-surface frame))
         (ids (canvas-selected-ids pane)))
    (if (and (frame-document frame) ids)
        (let ((next (clexdraw.core:delete-elements (frame-document frame) ids)))
          (commit-frame-document frame next nil "Deleted selection"))
        (setf (frame-status-message frame) "Select an element to delete"))
    frame))

(defun put-system-clipboard (frame text)
  (when (frame-port frame)
    (handler-case
        (with-clipboard (clipboard (drawing-surface frame))
          (when clipboard (add-clipboard-data-as 'string clipboard text)))
      (error () nil)))
  text)

(defun system-clipboard-text (frame)
  (when (frame-port frame)
    (handler-case
        (with-clipboard (clipboard (drawing-surface frame))
          (when clipboard (get-clipboard-data-as 'string clipboard)))
      (error () nil))))

(defun copy-frame-selection (frame)
  (let* ((document (frame-document frame))
         (ids (canvas-selected-ids (drawing-surface frame))))
    (if (and document ids)
        (let ((text (clexdraw.core:copy-elements document ids)))
          (setf (frame-clipboard-data frame) text)
          (put-system-clipboard frame text)
          (setf (frame-status-message frame)
                (format nil "Copied ~D element~:P" (length ids)))
          text)
        (progn (setf (frame-status-message frame) "Select an element to copy") nil))))

(defun cut-frame-selection (frame)
  (when (copy-frame-selection frame)
    (delete-frame-selection frame)
    (setf (frame-status-message frame) "Cut selection")
    frame))

(defun paste-frame-data (frame text)
  (if (or (null text) (zerop (length text)))
      (progn (setf (frame-status-message frame) "The drawing clipboard is empty") nil)
      (handler-case
          (multiple-value-bind (next ids)
              (clexdraw.core:paste-elements (ensure-frame-document frame) text)
            (commit-frame-document frame next ids "Pasted selection"))
        (error (condition)
          (setf (frame-status-message frame) (princ-to-string condition))
          nil))))

(defun paste-frame-selection (frame)
  (paste-frame-data frame (or (system-clipboard-text frame) (frame-clipboard-data frame))))

(defun duplicate-frame-selection (frame)
  (let ((text (copy-frame-selection frame)))
    (when text (paste-frame-data frame text))))

(defun group-frame-selection (frame)
  (let ((ids (canvas-selected-ids (drawing-surface frame))))
    (if (< (length ids) 2)
        (progn (setf (frame-status-message frame) "Select at least two elements to group") nil)
        (call-frame-edit-safely
         frame
         (lambda ()
           (commit-frame-document frame (clexdraw.core:group-elements (frame-document frame) ids)
                                  ids "Grouped selection"))))))

(defun ungroup-frame-selection (frame)
  (let ((ids (canvas-selected-ids (drawing-surface frame))))
    (if ids
        (call-frame-edit-safely
         frame
         (lambda ()
           (commit-frame-document frame (clexdraw.core:ungroup-elements (frame-document frame) ids)
                                  ids "Ungrouped selection")))
        (setf (frame-status-message frame) "Select a group to ungroup"))
    frame))

(defun reorder-frame-selection (frame operation label)
  (let ((ids (canvas-selected-ids (drawing-surface frame))))
    (if ids
        (call-frame-edit-safely
         frame
         (lambda ()
           (commit-frame-document frame
                                  (clexdraw.core:reorder-elements (frame-document frame) ids operation)
                                  ids label)))
        (setf (frame-status-message frame) "Select an element to change its stacking order"))
    frame))

(defun bring-frame-selection-forward (frame) (reorder-frame-selection frame :raise "Moved forward"))
(defun send-frame-selection-backward (frame) (reorder-frame-selection frame :lower "Moved backward"))
(defun bring-frame-selection-to-front (frame) (reorder-frame-selection frame :front "Brought to front"))
(defun send-frame-selection-to-back (frame) (reorder-frame-selection frame :back "Sent to back"))

(defun undo-frame-edit (frame)
  (cancel-canvas-gesture (drawing-surface frame))
  (if (and (frame-history frame) (clexdraw.core:history-can-undo-p (frame-history frame)))
      (progn (clexdraw.core:history-undo (frame-history frame))
             (refresh-frame-history-document frame "Undo"))
      (setf (frame-status-message frame) "Nothing to undo"))
  frame)

(defun redo-frame-edit (frame)
  (cancel-canvas-gesture (drawing-surface frame))
  (if (and (frame-history frame) (clexdraw.core:history-can-redo-p (frame-history frame)))
      (progn (clexdraw.core:history-redo (frame-history frame))
             (refresh-frame-history-document frame "Redo"))
      (setf (frame-status-message frame) "Nothing to redo"))
  frame)

(defun nudge-frame-selection (frame dx dy)
  (let ((ids (canvas-selected-ids (drawing-surface frame))))
    (if (and ids (frame-document frame))
        (call-frame-edit-safely
         frame
         (lambda ()
           (commit-frame-document frame
                                  (clexdraw.core:move-elements (frame-document frame) ids dx dy)
                                  ids "Nudged selection")))
        frame)))

(defun apply-frame-style (frame properties &optional (label "Updated style") &key (target :auto))
  (let* ((pane (drawing-surface frame))
         (ids (canvas-selected-ids pane))
         (target (if (eq target :auto)
                     (if (and (eq (canvas-active-tool pane) :selection)
                              ids (frame-document frame))
                         :selection
                         :defaults)
                     target)))
    (labels ((update-current-style ()
               (dolist (pair properties)
                 (let ((existing (assoc (car pair) (canvas-current-style pane) :test #'string=)))
                   (if existing
                       (setf (cdr existing) (cdr pair))
                       (push (cons (car pair) (cdr pair)) (canvas-current-style pane)))))))
      (ecase target
        (:selection
         (if (and ids (frame-document frame))
             (call-frame-edit-safely
              frame
              (lambda ()
                (let ((next (clexdraw.core:restyle-elements (frame-document frame) ids properties)))
                  (commit-frame-document frame next ids label))))
             (progn
               (setf (frame-status-message frame) "Select an element to change its style")
               nil)))
        (:defaults
         (update-current-style)
         (setf (frame-status-message frame) (format nil "~A; applies to new elements" label))
         (refresh-frame-controls frame)
         frame)))))

(defun create-frame-shape (frame type x y width height)
  (multiple-value-bind (next id)
      (clexdraw.core:create-shape (ensure-frame-document frame) type x y width height
                                  :style (canvas-current-style (drawing-surface frame)))
    (commit-frame-document frame next (list id) (format nil "Created ~A" type))))

(defun create-frame-linear (frame type x1 y1 x2 y2 &key start-target end-target)
  (multiple-value-bind (next id)
      (clexdraw.core:create-linear (ensure-frame-document frame) type x1 y1 x2 y2
                                   :style (canvas-current-style (drawing-surface frame))
                                   :start-target-id start-target :end-target-id end-target)
    (commit-frame-document frame next (list id) (format nil "Created ~A" type))))

(defun create-frame-text (frame x y)
  (let ((text (prompt-text frame "New Text" "")))
    (when (and text (plusp (length text)))
      (multiple-value-bind (next id)
          (clexdraw.core:create-text (ensure-frame-document frame) x y text
                                     :style (canvas-current-style (drawing-surface frame)))
        (commit-frame-document frame next (list id) "Created text")))))

(defun create-frame-freedraw (frame points)
  (multiple-value-bind (next id)
      (clexdraw.core:create-freedraw (ensure-frame-document frame) points
                                     :style (canvas-current-style (drawing-surface frame)))
    (if id
        (commit-frame-document frame next (list id) "Created freehand stroke")
        (setf (frame-status-message frame) "Freehand stroke cancelled"))))

(defun make-frame-command-button (frame label command width &key (documentation label) icon)
  (make-instance
   'push-button :appearance :compact :label label :command command :width width
   :documentation documentation :icon icon
   :activate-callback
   (lambda (button)
     (when (command-enabled-p command frame)
       (execute-command-type command :server frame :invoker button)))))

(defun frame-command-buttons (frame)
  (labels ((buttons (sheet)
             (if (and (typep sheet 'push-button) (gadget-command sheet))
                 (list sheet)
                 (mapcan #'buttons (coerce (sheet-children sheet) 'list)))))
    (mapcan #'buttons (list (frame-tool-bar frame) (inspector-layers frame)))))

(defun refresh-frame-command-buttons (frame)
  (dolist (button (frame-command-buttons frame))
    (setf (gadget-enabled-p button)
          (command-enabled-p (gadget-command button) frame)))
  frame)

(defun make-frame-toolbar (frame)
  (let ((contents
          (make-instance
           'row-layout :x-spacing 10 :y-alignment :center :padding 5
           :children
           (list
            (make-instance
             'row-layout :x-spacing 4 :y-alignment :center
             :children
             (list (make-frame-command-button frame "New" #'new-clexdraw-file 44)
                   (make-frame-command-button frame "Open" #'open-clexdraw-file 50)
                   (make-frame-command-button frame "Save" #'save-clexdraw-file 47)
                   (make-frame-command-button frame "Undo" #'undo-frame-edit 49)
                   (make-frame-command-button frame "Redo" #'redo-frame-edit 48)))
            (make-instance 'label-pane :label "" :width 1 :min-width 0 :max-width +fill+)
            (tool-palette frame)
            (make-instance 'label-pane :label "" :width 1 :min-width 0 :max-width +fill+)
            (make-instance
             'row-layout :x-spacing 4 :y-alignment :center
             :children
             (list (make-frame-command-button frame "Fit Drawing" #'fit-drawing 96)
                   (make-frame-command-button frame "−" #'zoom-drawing-out 28
                                              :documentation "Zoom out")
                   (zoom-label frame)
                   (make-frame-command-button frame "+" #'zoom-drawing-in 28
                                              :documentation "Zoom in")))))))
    (make-instance 'tool-bar-pane
                   :child (make-instance 'clexdraw-toolbar-scroller :contents contents
                                         :scroll-bars :horizontal :border-type nil
                                         :min-width 120 :background #xfafafd))))

(defun tool-icon (paths)
  (let* ((size 15)
         (pixels (make-array (list size size) :initial-element 0)))
    (dolist (path paths)
      (loop for ((x1 y1) (x2 y2)) on path while x2
            for steps = (max 1 (abs (- x2 x1)) (abs (- y2 y1))) do
              (loop for step from 0 to steps for ratio = (/ step steps) do
                (setf (aref pixels (round (+ y1 (* ratio (- y2 y1))))
                                   (round (+ x1 (* ratio (- x2 x1))))) 1))))
    (make-pattern pixels (vector (make-rgb-color 0 0 0 :opacity 0) #x26253e))))

(defparameter +drawing-tools+
  '(("Select" :selection (((3 2) (4 12) (7 9) (11 13)) ((3 2) (13 8) (7 9))))
    ("Rectangle" :rectangle (((2 3) (12 3) (12 11) (2 11) (2 3))))
    ("Diamond" :diamond (((7 1) (13 7) (7 13) (1 7) (7 1))))
    ("Ellipse" :ellipse (((1 7) (2 4) (5 2) (9 2) (12 4) (13 7) (12 10) (9 12)
                          (5 12) (2 10) (1 7))))
    ("Line" :line (((2 12) (12 2))))
    ("Arrow" :arrow (((1 7) (13 7)) ((9 3) (13 7) (9 11))))
    ("Freehand" :freedraw (((1 11) (5 4) (7 4) (8 9) (10 9) (13 4))))
    ("Text" :text (((2 2) (12 2)) ((7 2) (7 12)) ((4 12) (10 12))))
    ("Frame" :frame (((2 5) (2 2) (5 2)) ((9 2) (12 2) (12 5))
                     ((12 9) (12 12) (9 12)) ((5 12) (2 12) (2 9))))))

(defparameter +fill-pattern-icons+
  '(("solid" ((3 3) (11 3) (11 11) (3 11) (3 3))
             ((4 4) (10 4)) ((4 5) (10 5)) ((4 6) (10 6)) ((4 7) (10 7))
             ((4 8) (10 8)) ((4 9) (10 9)) ((4 10) (10 10)))
    ("hachure" ((2 7) (7 2)) ((2 12) (12 2)) ((7 12) (12 7)))
    ("cross-hatch" ((2 7) (7 2)) ((2 12) (12 2)) ((7 12) (12 7))
                   ((2 2) (12 12)) ((2 7) (7 12)) ((7 2) (12 7)))
    ("dots" ((3 3) (3 3)) ((7 3) (7 3)) ((11 3) (11 3))
            ((3 7) (3 7)) ((7 7) (7 7)) ((11 7) (11 7))
            ((3 11) (3 11)) ((7 11) (7 11)) ((11 11) (11 11)))))

(defun make-frame-tool-palette (frame)
  (make-instance
   'segmented-choice :items +drawing-tools+ :label-key (constantly "")
   :value-key #'second :icon-key (lambda (item) (tool-icon (third item)))
   :documentation-key #'first :test #'eq :value :selection
   :value-changed-callback
   (lambda (gadget) (set-frame-tool frame (gadget-value gadget)))))

(defun inspector-tool-type (tool)
  (string-downcase (symbol-name tool)))

(defun inspector-fill-property-p (row)
  (member (inspector-row-key row) '("backgroundColor" "fillStyle") :test #'string=))

(defun inspector-row-tool-applicable-p (row tool)
  (member (inspector-tool-type tool) (inspector-row-types row) :test #'string=))

(defun inspector-row-selection-applicable-p (row elements)
  (and elements
       (every (lambda (element)
                (let ((type (clexdraw.core:element-type element)))
                  (or (member type (inspector-row-types row) :test #'string=)
                      (and (inspector-fill-property-p row)
                           (string= "line" type)
                           (clexdraw.core:json-true-p
                            (clexdraw.core:element-property element "polygon"))))))
              elements)))

(defun inspector-values-equal-p (left right)
  (cond ((and (numberp left) (numberp right)) (= left right))
        ((and (typep left 'color) (typep right 'color)) (color-equal left right))
        (t (equal left right))))

(defun inspector-style-value (row value)
  (if (eq (inspector-row-kind row) :color)
      (or (scene-color value)
          (if (or (string= "backgroundColor" (inspector-row-key row))
                  (and (stringp value) (string-equal value "transparent")))
              :transparent
              (scene-color "#1e1e1e")))
      value))

(defun inspector-property-default (row)
  (let ((key (inspector-row-key row)))
    (or (cdr (assoc key +default-canvas-style+ :test #'string=))
        (when (string= key "fontSize") 20))))

(defun inspector-element-value (row element)
  (let* ((key (inspector-row-key row))
         (default (inspector-property-default row))
         (value (clexdraw.core:element-property element key default)))
    (inspector-style-value
     row
     (cond ((string= key "opacity") (if (realp value) (max 0 (min 100 value)) default))
           ((string= key "strokeWidth") (if (realp value) (abs value) default))
           (t value)))))

(defun inspector-selection-value (row elements)
  (let ((first (inspector-element-value row (first elements))))
    (if (every (lambda (element)
                 (inspector-values-equal-p first (inspector-element-value row element)))
               (rest elements))
        first
        +mixed-inspector-value+)))

(defun inspector-default-value (pane row)
  (inspector-style-value
   row (or (cdr (assoc (inspector-row-key row) (canvas-current-style pane) :test #'string=))
           (inspector-property-default row))))

(defun inspector-color-string (value)
  (if (eq value :transparent)
      "transparent"
      (multiple-value-bind (red green blue alpha) (color-rgb value)
        (let ((bytes (mapcar (lambda (component) (round (* component 255)))
                             (list red green blue alpha))))
          (string-downcase
           (format nil "#~{~2,'0X~}" (if (= (fourth bytes) 255) (subseq bytes 0 3) bytes)))))))

(defun set-inspector-heading (row &optional detail)
  (let* ((heading (inspector-row-heading row))
         (label (inspector-row-label row))
         (text (if detail (format nil "~A · ~A" label detail) label)))
    (unless (equal text (gadget-label heading))
      (setf (gadget-label heading) text))))

(defun opacity-slider-value (value)
  ;; A mixed selection has no numeric value. Start the thumb between the
  ;; endpoints so either extreme can be applied in a single interaction.
  (if (eq value +mixed-inspector-value+) 50 (round value)))

(defun set-inspector-row-value (row value)
  (let ((gadget (inspector-row-gadget row)))
    (ecase (inspector-row-kind row)
      (:color (gadget-value-setter value gadget :do-callback-p nil))
      (:segments
       (let ((choice (or (eq value +mixed-inspector-value+)
                         (find value (inspector-row-presets row) :key #'cdr
                               :test #'inspector-values-equal-p))))
         (set-inspector-heading row (unless choice (princ-to-string value)))
         (gadget-value-setter (if choice value +gadget-no-selection+) gadget :do-callback-p nil)))
      (:slider
       (let ((mixed (eq value +mixed-inspector-value+)))
         (set-inspector-heading row (if mixed "Mixed" (format nil "~D%" (round value))))
         (gadget-value-setter (opacity-slider-value value) gadget :do-callback-p nil))))))

(defun set-sheet-withdrawn (sheet withdrawn)
  (let ((withdrawn (and withdrawn t)))
    (unless (eq (sheet-withdrawn-p sheet) withdrawn)
      (setf (sheet-withdrawn-p sheet) withdrawn)
      (when (and (not withdrawn) (sheet-parent sheet) (sheet-mapped-p (sheet-parent sheet)))
        (setf (sheet-mapped-p sheet :do-repaint nil) t))
      t)))

(defun inspector-edit-target (frame)
  (if (eq (canvas-active-tool (drawing-surface frame)) :selection)
      :selection
      :defaults))

(defun apply-inspector-value (frame row gadget)
  (let* ((value (gadget-value gadget))
         (property (ecase (inspector-row-kind row)
                     (:color (when (or (typep value 'color) (eq value :transparent))
                               (inspector-color-string value)))
                     (:segments (and (find value (inspector-row-presets row) :key #'cdr
                                           :test #'inspector-values-equal-p)
                                     value))
                     (:slider value))))
    (when (and property (gadget-enabled-p gadget)
               (not (sheet-withdrawn-p (inspector-row-layout row))))
      (set-canvas-style-preview (drawing-surface frame) nil)
      (apply-frame-style frame (list (cons (inspector-row-key row) property))
                         (format nil "Updated ~A" (inspector-row-label row))
                         :target (inspector-edit-target frame)))))

(defun preview-inspector-opacity (frame row slider)
  (let* ((pane (drawing-surface frame))
         (document (frame-document frame))
         (elements (and (eq (inspector-edit-target frame) :selection)
                        (canvas-selected-elements pane document)))
         (value (gadget-value slider))
         (committed (and elements (inspector-selection-value row elements)))
         (restoring (and elements (= value (opacity-slider-value committed))))
         (mixed (and restoring (eq committed +mixed-inspector-value+))))
    (set-inspector-heading row (if mixed "Mixed" (format nil "~D%" (round value))))
    (when (and elements (gadget-enabled-p slider))
      (set-canvas-style-preview
       pane
       (unless restoring
         (call-frame-edit-safely
          frame (lambda ()
                  (clexdraw.core:restyle-elements
                   document (canvas-selected-ids pane) (list (cons "opacity" value))))))))))

(defun make-frame-inspector-row (frame specification)
  (destructuring-bind (label key types kind presets) specification
    (let* ((heading (make-instance 'editor-label :label label :height 19
                                   :width +inspector-control-width+ :accepts-focus-p nil))
           (row (make-inspector-row :key key :types types :kind kind :presets presets
                                    :label label :heading heading))
           (gadget
             (ecase kind
               (:color (make-instance 'color-choice :colors (mapcar (lambda (value)
                                                                      (inspector-style-value row value))
                                                                    presets)
                                      :width +inspector-control-width+ :documentation label))
               (:segments (let ((fill-p (string= key "fillStyle")))
                            (make-instance 'segmented-choice :items presets
                                          :label-key (if fill-p (constantly "") #'car)
                                          :icon-key (if fill-p
                                                        (lambda (item)
                                                          (tool-icon (cdr (assoc (cdr item) +fill-pattern-icons+
                                                                                  :test #'equal))))
                                                        (constantly nil))
                                          :value-key #'cdr :test #'inspector-values-equal-p
                                          :documentation-key
                                          (lambda (item) (format nil "~A · ~A" label (car item))))))
               (:slider (make-instance 'inspector-opacity-slider :appearance :compact
                                       :documentation label :width +inspector-control-width+ :height 28
                                       :value-range '(0 100) :increment 1 :value 100
                                       :show-value-p nil
                                       :value-changing-callback
                                       (lambda (slider) (preview-inspector-opacity frame row slider)))))))
      (setf (gadget-value-changed-callback gadget)
            (lambda (gadget) (apply-inspector-value frame row gadget))
            (inspector-row-gadget row) gadget
            (inspector-row-layout row)
            (make-instance 'column-layout :y-spacing 2 :x-alignment :left
                           :children (list heading gadget)))
      row)))

(defun make-frame-inspector-layers (frame)
  (make-instance
   'column-layout :y-spacing 2 :x-alignment :left
   :children
   (list (make-instance 'editor-label :label "Layers" :height 19
                         :width +inspector-control-width+ :accepts-focus-p nil)
         (make-instance
          'row-layout :x-spacing 4
          :children
          (list (make-frame-command-button frame "" #'send-frame-selection-to-back 38
                                           :documentation "Send to back"
                                           :icon (tool-icon '(((7 1) (7 10)) ((3 6) (7 10) (11 6))
                                                              ((2 13) (12 13)))))
                (make-frame-command-button frame "" #'send-frame-selection-backward 38
                                           :documentation "Send backward"
                                           :icon (tool-icon '(((7 2) (7 12)) ((3 8) (7 12) (11 8)))))
                (make-frame-command-button frame "" #'bring-frame-selection-forward 38
                                           :documentation "Bring forward"
                                           :icon (tool-icon '(((7 12) (7 2)) ((3 6) (7 2) (11 6)))))
                (make-frame-command-button frame "" #'bring-frame-selection-to-front 38
                                           :documentation "Bring to front"
                                           :icon (tool-icon '(((7 13) (7 4)) ((3 8) (7 4) (11 8))
                                                              ((2 1) (12 1))))))))))

(defun make-frame-properties (frame)
  (setf (frame-inspector-rows frame)
        (mapcar (lambda (specification) (make-frame-inspector-row frame specification))
                +inspector-property-specs+))
  (make-instance 'column-layout :y-spacing 8
                 :children (append (list (properties-title frame) (properties-selection frame))
                                   (mapcar #'inspector-row-layout (frame-inspector-rows frame))
                                   (list (inspector-layers frame)))))

(defun make-frame-sidebar-content (frame)
  (make-instance 'clexdraw-sidebar-content :padding 8
                 :children (list (properties-pane frame))))

(defmethod do-compose-space :around ((contents clexdraw-sidebar-content) &key width height)
  (declare (ignore width height))
  ;; Keep each row at its preferred height inside the scrolling viewport.
  (multiple-value-bind (width min-width max-width height)
      (space-requirement-components contents (call-next-method))
    (declare (ignore width min-width max-width))
    (make-space-requirement :width +inspector-content-width+ :min-width +inspector-content-width+
                            :max-width +inspector-content-width+ :height height)))

(defun make-frame-sidebar (frame)
  (make-instance 'clexdraw-scroller :contents (sidebar-content frame) :scroll-bars :vertical
                 :border-type nil :width +inspector-width+ :min-width +inspector-width+
                 :max-width +inspector-width+
                 :height 700 :min-height 0 :max-height +fill+ :background #xf5f5f9))

(defun update-frame-zoom (frame)
  (setf (gadget-label (zoom-label frame)) (canvas-zoom-percentage (drawing-surface frame)))
  frame)

(defun refresh-frame-inspector (frame)
  (frame-sidebar frame)
  (let* ((pane (drawing-surface frame))
         (tool (canvas-active-tool pane))
         (selection-mode (eq tool :selection))
         (elements (and selection-mode (canvas-selected-elements pane (frame-document frame))))
         (visible (or (not selection-mode) elements))
         (editable (and elements (every #'canvas-editable-element-p elements)))
         (focus (frame-input-focus frame))
         (layout-changed nil))
    (set-canvas-style-preview pane nil)
    (setf (gadget-label (properties-title frame))
          (if selection-mode "Properties" "Tool defaults")
          (gadget-label (properties-selection frame))
          (cond ((null elements) "")
                ((rest elements) (format nil "~D selected~:[ · Read only~;~]" (length elements) editable))
                (t (format nil "~A~:[ · Read only~;~]"
                           (string-capitalize (clexdraw.core:element-type (first elements)))
                           editable))))
    (dolist (change (list (cons (properties-pane frame) (not visible))
                          (cons (inspector-layers frame) (not elements))
                          (cons (properties-selection frame) (not elements))))
      (when (set-sheet-withdrawn (car change) (cdr change))
        (setf layout-changed t)))
    (dolist (row (frame-inspector-rows frame))
      (let* ((gadget (inspector-row-gadget row))
             (applicable (and visible
                              (if selection-mode
                                  (inspector-row-selection-applicable-p row elements)
                                  (inspector-row-tool-applicable-p row tool)))))
        (when (set-sheet-withdrawn (inspector-row-layout row) (not applicable))
          (setf layout-changed t))
        (if applicable
            (progn
              (set-inspector-row-value row (if selection-mode
                                               (inspector-selection-value row elements)
                                               (inspector-default-value pane row)))
              (setf (gadget-enabled-p gadget) (if selection-mode editable t)))
            (progn
              (cancel-gadget-interaction gadget)
              (setf (gadget-enabled-p gadget) nil)))))
    (when (and focus (sheet-contained-p focus (frame-sidebar frame))
               (not (cluim::displayed-focus-sheet-p focus)))
      (setf (frame-input-focus frame) pane))
    (when layout-changed
      (let ((contents (sidebar-content frame)))
        (invalidate-space-requirements contents)
        (unless (top-level-sheet frame) (relayout-clexdraw-frame frame))
        (multiple-value-call #'set-scroll-position contents (scroll-position contents)))))
  frame)

(defun refresh-frame-controls (frame)
  (gadget-value-setter (canvas-active-tool (drawing-surface frame))
                       (tool-palette frame) :do-callback-p nil)
  (refresh-frame-inspector frame)
  (update-frame-zoom frame))

(defun sheet-contained-p (sheet ancestor)
  (loop for current = sheet then (sheet-parent current)
        while current thereis (eq current ancestor)))

(defun relayout-clexdraw-frame (frame)
  (if (top-level-sheet frame)
      (relayout-frame frame)
      (multiple-value-bind (width height) (frame-size frame)
        (allocate-space (frame-layout frame) 0 0 width height)))
  frame)

(defun toggle-frame-sidebar (frame)
  (let* ((pane (drawing-surface frame))
         (sidebar (frame-sidebar frame))
         (withdraw (not (sheet-withdrawn-p sidebar))))
    (multiple-value-bind (old-width old-height) (canvas-dimensions pane)
      (multiple-value-bind (center-x center-y)
          (pane-to-scene pane (/ old-width 2) (/ old-height 2))
        (when (and withdraw (sheet-contained-p (frame-input-focus frame) sidebar))
          (setf (frame-input-focus frame) pane))
        (set-sheet-withdrawn sidebar withdraw)
        ;; CLUIM restores descendants when it restores the sidebar.
        (unless withdraw (refresh-frame-inspector frame))
        (relayout-clexdraw-frame frame)
        (multiple-value-bind (new-width new-height) (canvas-dimensions pane)
          (setf (slot-value pane 'pan-x) (- (/ new-width 2) (* (canvas-zoom pane) center-x))
                (slot-value pane 'pan-y) (- (/ new-height 2) (* (canvas-zoom pane) center-y))
                (canvas-fit-requested pane) nil))
        (repaint pane)
        (setf (frame-status-message frame)
              (if withdraw "Sidebar hidden" "Sidebar shown")))))
  frame)

(defun choose-text-dialog (owner title initial)
  (let ((framem (frame-manager owner))
        (accepted nil))
    (with-frame-manager (framem)
      (let* ((field (make-instance 'text-field :text initial :width 420
                                   :activate-callback
                                   (lambda (sheet)
                                     (setf accepted t)
                                     (exit-dialog sheet))))
             (dialog
               (make-instance
                'dialog-frame :title title :owner owner :frame-manager framem
                              :input-focus field
                              :exit-callback nil :cancel-callback nil
                              :layout
                              (vertically (:x-spacing 6 :y-spacing 6)
                                field
                                (horizontally (:x-spacing 6)
                                  (make-instance 'push-button :label "OK"
                                                 :activate-callback
                                                 (lambda (button)
                                                   (setf accepted t)
                                                   (exit-dialog button)))
                                  (make-instance 'push-button :label "Cancel"
                                                 :activate-callback #'cancel-dialog))))))
        (start-frame dialog :port (frame-port owner))
        (and accepted (gadget-text field))))))

(defun choose-unsaved-action (owner)
  (let ((choice :cancel)
        (dialog nil)
        (framem (frame-manager owner)))
    (with-frame-manager (framem)
      (setf dialog
            (make-instance
             'dialog-frame
             :title "Unsaved Changes" :owner owner :frame-manager framem
             :exit-callback nil :cancel-callback nil
             :layout
             (vertically (:x-spacing 8 :y-spacing 8)
               (make-instance 'label-pane :label "Save changes to this drawing before continuing?")
               (horizontally (:x-spacing 6)
                 (make-instance 'push-button :label "Save"
                                :activate-callback
                                (lambda (button) (setf choice :save) (exit-dialog button)))
                 (make-instance 'push-button :label "Discard"
                                :activate-callback
                                (lambda (button) (setf choice :discard) (exit-dialog button)))
                 (make-instance 'push-button :label "Cancel"
                                :activate-callback #'cancel-dialog)))))
      (start-frame dialog :port (frame-port owner)))
    choice))

(defun choose-export-options (owner format)
  (let ((accepted nil)
        (background (make-instance 'check-button
                                   :label "Use drawing background (uncheck for transparency)"
                                   :value t))
        (scale (make-instance 'option-box
                              :items (list (cons "0.5x" 1/2) (cons "1x" 1)
                                           (cons "2x" 2) (cons "3x" 3) (cons "4x" 4))
                              :label-key #'car :value-key #'cdr :value 1))
        (framem (frame-manager owner)))
    (with-frame-manager (framem)
      (let ((dialog
              (make-instance
               'dialog-frame
               :title (if (eq format :svg) "SVG Export Options" "PNG Export Options")
               :owner owner :frame-manager framem
               :exit-callback nil :cancel-callback nil
               :layout
               (vertically (:x-spacing 6 :y-spacing 8)
                 background
                 (if (eq format :png)
                     (horizontally (:x-spacing 6 :y-alignment :center)
                       (make-instance 'label-pane :label "PNG scale:") scale)
                     (make-instance 'label-pane :label "Vector output uses the full drawing bounds."))
                 (horizontally (:x-spacing 6)
                   (make-instance 'push-button :label "Continue"
                                  :activate-callback
                                  (lambda (button)
                                    (setf accepted t)
                                    (exit-dialog button)))
                   (make-instance 'push-button :label "Cancel"
                                  :activate-callback #'cancel-dialog))))))
        (start-frame dialog :port (frame-port owner))))
    (and accepted
         (list :background (if (gadget-value background) :drawing :transparent)
               :scale (if (eq format :png) (gadget-value scale) 1)))))

(define-command-table *clexdraw-file-command-table* (*global-command-table*)
  (:menu-item "New" #'new-clexdraw-file :accelerator '(:control #\n))
  (:menu-item "Open..." #'open-clexdraw-file :accelerator '(:control #\o))
  (:separator)
  (:menu-item "Save" #'save-clexdraw-file :accelerator '(:control #\s))
  (:menu-item "Save As..." #'save-clexdraw-file-as :accelerator '(:control :shift #\s))
  (:separator)
  (:menu-item "Export SVG..." #'export-clexdraw-svg)
  (:menu-item "Export PNG..." #'export-clexdraw-png)
  (:separator)
  (:menu-item "Quit" #'exit-frame :accelerator '(:control #\q)))

(define-command-table *clexdraw-edit-command-table* (*global-command-table*)
  (:menu-item "Undo" #'undo-frame-edit :accelerator '(:control #\z))
  (:menu-item "Redo" #'redo-frame-edit :accelerator '(:control :shift #\z))
  (:separator)
  (:menu-item "Cut" #'cut-frame-selection :accelerator '(:control #\x))
  (:menu-item "Copy" #'copy-frame-selection :accelerator '(:control #\c))
  (:menu-item "Paste" #'paste-frame-selection :accelerator '(:control :v))
  (:menu-item "Duplicate" #'duplicate-frame-selection :accelerator '(:control #\d))
  (:menu-item "Delete" #'delete-frame-selection :accelerator '(:delete))
  (:separator)
  (:menu-item "Select All" #'select-all-frame-elements :accelerator '(:control #\a))
  (:menu-item "Group" #'group-frame-selection :accelerator '(:control #\g))
  (:menu-item "Ungroup" #'ungroup-frame-selection :accelerator '(:control :shift #\g)))

(define-command-table *clexdraw-tools-command-table* (*global-command-table*)
  (:menu-item "Selection" (lambda (frame) (set-frame-tool frame :selection)))
  (:menu-item "Rectangle" (lambda (frame) (set-frame-tool frame :rectangle)))
  (:menu-item "Diamond" (lambda (frame) (set-frame-tool frame :diamond)))
  (:menu-item "Ellipse" (lambda (frame) (set-frame-tool frame :ellipse)))
  (:menu-item "Line" (lambda (frame) (set-frame-tool frame :line)))
  (:menu-item "Arrow" (lambda (frame) (set-frame-tool frame :arrow)))
  (:menu-item "Freehand" (lambda (frame) (set-frame-tool frame :freedraw)))
  (:menu-item "Text" (lambda (frame) (set-frame-tool frame :text)))
  (:menu-item "Frame" (lambda (frame) (set-frame-tool frame :frame))))

(define-command-table *clexdraw-stroke-color-command-table* (*global-command-table*)
  (:menu-item "Black" (lambda (frame) (apply-frame-style frame '(("strokeColor" . "#1e1e1e")) "Black stroke")))
  (:menu-item "Red" (lambda (frame) (apply-frame-style frame '(("strokeColor" . "#e03131")) "Red stroke")))
  (:menu-item "Blue" (lambda (frame) (apply-frame-style frame '(("strokeColor" . "#1971c2")) "Blue stroke")))
  (:menu-item "Green" (lambda (frame) (apply-frame-style frame '(("strokeColor" . "#2f9e44")) "Green stroke")))
  (:menu-item "Orange" (lambda (frame) (apply-frame-style frame '(("strokeColor" . "#f08c00")) "Orange stroke"))))

(define-command-table *clexdraw-fill-color-command-table* (*global-command-table*)
  (:menu-item "Transparent" (lambda (frame) (apply-frame-style frame '(("backgroundColor" . "transparent")) "Transparent fill")))
  (:menu-item "White" (lambda (frame) (apply-frame-style frame '(("backgroundColor" . "#ffffff")) "White fill")))
  (:menu-item "Light Blue" (lambda (frame) (apply-frame-style frame '(("backgroundColor" . "#e7f5ff")) "Blue fill")))
  (:menu-item "Light Green" (lambda (frame) (apply-frame-style frame '(("backgroundColor" . "#e6fcf5")) "Green fill")))
  (:menu-item "Yellow" (lambda (frame) (apply-frame-style frame '(("backgroundColor" . "#fff3bf")) "Yellow fill")))
  (:menu-item "Pink" (lambda (frame) (apply-frame-style frame '(("backgroundColor" . "#ffdeeb")) "Pink fill"))))

(define-command-table *clexdraw-line-style-command-table* (*global-command-table*)
  (:menu-item "Solid Stroke" (lambda (frame) (apply-frame-style frame '(("strokeStyle" . "solid")) "Solid stroke")))
  (:menu-item "Dashed Stroke" (lambda (frame) (apply-frame-style frame '(("strokeStyle" . "dashed")) "Dashed stroke")))
  (:menu-item "Dotted Stroke" (lambda (frame) (apply-frame-style frame '(("strokeStyle" . "dotted")) "Dotted stroke")))
  (:separator)
  (:menu-item "Thin" (lambda (frame) (apply-frame-style frame '(("strokeWidth" . 1)) "Thin stroke")))
  (:menu-item "Medium" (lambda (frame) (apply-frame-style frame '(("strokeWidth" . 2)) "Medium stroke")))
  (:menu-item "Thick" (lambda (frame) (apply-frame-style frame '(("strokeWidth" . 4)) "Thick stroke")))
  (:separator)
  (:menu-item "Solid Fill" (lambda (frame) (apply-frame-style frame '(("fillStyle" . "solid")) "Solid fill")))
  (:menu-item "Hachure Fill" (lambda (frame) (apply-frame-style frame '(("fillStyle" . "hachure")) "Hachure fill")))
  (:menu-item "Cross-hatch Fill" (lambda (frame) (apply-frame-style frame '(("fillStyle" . "cross-hatch")) "Cross-hatch fill")))
  (:separator)
  (:menu-item "Architect" (lambda (frame) (apply-frame-style frame '(("roughness" . 0)) "Architect style")))
  (:menu-item "Artist" (lambda (frame) (apply-frame-style frame '(("roughness" . 1)) "Artist style")))
  (:menu-item "Cartoonist" (lambda (frame) (apply-frame-style frame '(("roughness" . 2)) "Cartoonist style"))))

(define-command-table *clexdraw-style-command-table* (*global-command-table*)
  (:menu-item "Stroke Color" *clexdraw-stroke-color-command-table*)
  (:menu-item "Fill Color" *clexdraw-fill-color-command-table*)
  (:menu-item "Line and Fill Style" *clexdraw-line-style-command-table*)
  (:separator)
  (:menu-item "50% Opacity" (lambda (frame) (apply-frame-style frame '(("opacity" . 50)) "50% opacity")))
  (:menu-item "100% Opacity" (lambda (frame) (apply-frame-style frame '(("opacity" . 100)) "100% opacity")))
  (:separator)
  (:menu-item "Small Text" (lambda (frame) (apply-frame-style frame '(("fontSize" . 16)) "Small text")))
  (:menu-item "Medium Text" (lambda (frame) (apply-frame-style frame '(("fontSize" . 20)) "Medium text")))
  (:menu-item "Large Text" (lambda (frame) (apply-frame-style frame '(("fontSize" . 28)) "Large text"))))

(define-command-table *clexdraw-arrange-command-table* (*global-command-table*)
  (:menu-item "Bring Forward" #'bring-frame-selection-forward :accelerator '(:control #\]))
  (:menu-item "Send Backward" #'send-frame-selection-backward :accelerator '(:control #\[))
  (:menu-item "Bring to Front" #'bring-frame-selection-to-front :accelerator '(:control :shift #\]))
  (:menu-item "Send to Back" #'send-frame-selection-to-back :accelerator '(:control :shift #\[)))

(define-command-table *clexdraw-view-command-table* (*global-command-table*)
  (:menu-item "Fit Drawing" #'fit-drawing :accelerator '(:control #\0))
  (:menu-item "Zoom In" #'zoom-drawing-in :accelerator '(:control #\=))
  (:menu-item "Zoom Out" #'zoom-drawing-out :accelerator '(:control #\-))
  (:separator)
  (:menu-item "Toggle Sidebar" #'toggle-frame-sidebar))

(define-command-table *clexdraw-command-table*
    (*global-command-table* *canvas-presentation-command-table*
                            *clexdraw-file-command-table* *clexdraw-edit-command-table*
                            *clexdraw-tools-command-table* *clexdraw-style-command-table*
                            *clexdraw-arrange-command-table* *clexdraw-view-command-table*)
  (:menu-item "File" *clexdraw-file-command-table*)
  (:menu-item "Edit" *clexdraw-edit-command-table*)
  (:menu-item "Tools" *clexdraw-tools-command-table*)
  (:menu-item "Style" *clexdraw-style-command-table*)
  (:menu-item "Arrange" *clexdraw-arrange-command-table*)
  (:menu-item "View" *clexdraw-view-command-table*))

(define-frame clexdraw-frame (simple-frame)
  (:default-initargs :background #xf5f5f9 :foreground #x202035
                     :text-style (make-text-style :name "Liberation Sans" :size 14))
  (history :initform nil :accessor frame-history)
  (clipboard-data :initform nil :accessor frame-clipboard-data)
  (text-prompt :initarg :text-prompt :initform nil :accessor frame-text-prompt)
  (unsaved-prompt :initarg :unsaved-prompt :initform nil :accessor frame-unsaved-prompt)
  (export-options-prompt :initarg :export-options-prompt :initform nil
                         :accessor frame-export-options-prompt)
  (exit-approved :initform nil :accessor frame-exit-approved)
  (inspector-rows :initform nil :accessor frame-inspector-rows)
  (:pane (drawing-surface frame)
    (make-instance 'excalidraw-canvas :display-function #'draw-clexdraw
                                      :translators *canvas-translators*
                                      :width 1000 :min-width 1 :height 700 :min-height 1))
  (:pane (tool-palette frame)
    (make-frame-tool-palette frame))
  (:pane (properties-title frame)
    (make-instance 'editor-label :label "Properties" :height 24 :width +inspector-control-width+
                   :text-style (make-text-style :name "Liberation Sans" :size 16 :weight :bold)
                   :accepts-focus-p nil))
  (:pane (properties-selection frame)
    (make-instance 'editor-label :label "" :height 24 :width +inspector-control-width+
                   :background #xedeef7 :accepts-focus-p nil))
  (:pane (inspector-layers frame)
    (make-frame-inspector-layers frame))
  (:pane (control-documentation frame)
    (make-instance 'editor-label :label "" :width 150 :min-width 0 :max-width 160
                   :height 20 :background #xf1f1f8 :accepts-focus-p nil))
  (:pane (properties-pane frame)
    (make-frame-properties frame))
  (:pane (sidebar-content frame)
    (make-frame-sidebar-content frame))
  (:pane (frame-sidebar frame)
    (make-frame-sidebar frame))
  (:pane (zoom-label frame)
    (make-instance 'editor-label :label "100%" :width 42 :min-width 42 :max-width 42
                   :height 28 :background #xfafafd :accepts-focus-p nil))
  (:tool-bar (frame)
    (make-frame-toolbar frame))
  (:layout (frame)
    (make-instance 'row-layout
                   :children (vector (frame-sidebar frame) (drawing-surface frame))))
  (:input-focus (frame)
    (drawing-surface frame))
  (:command-table (frame)
    (declare (ignore frame))
    *clexdraw-command-table*)
  (:status-bar (frame)
    (let* ((message (make-instance 'editor-label :label "Ready" :height 20
                                   :width 370 :min-width 0 :max-width +fill+
                                   :background #xf1f1f8 :accepts-focus-p nil)))
      (make-instance 'status-bar-pane :label "Ready" :padding 4 :background #xf1f1f8
                     :label-pane message :children (list message (control-documentation frame))))))

(defmethod initialize-instance :around ((frame clexdraw-frame) &key)
  (let ((frame (call-next-method)))
    (let ((layout (frame-layout frame)))
      (setf (frame-layout frame) nil)
      (setf (frame-layout frame) layout))
    (setf (gadget-theme frame) +editor-theme+
          (frame-pointer-documentation frame) (control-documentation frame))
    (update-frame-title frame)
    (update-frame-command-state frame)
    (refresh-frame-controls frame)
    (frame-input-focus frame)
    (setf (frame-input-focus frame) (drawing-surface frame)
          (frame-status-message frame) +frame-interaction-hint+)
    frame))

(defmethod note-frame-title-changed ((framem cluim.barium::barium-frame-manager)
                                     (frame clexdraw-frame))
  (let ((window (cluim.barium::native-window (port framem) frame)))
    (when (and window (barium:widget-xwin window))
      (barium:set-title window (or (frame-title frame) ""))))
  (values))

(defmethod frame-can-exit-p ((frame clexdraw-frame))
  (cond
    ((not (frame-dirty-p frame)) t)
    ((frame-exit-approved frame)
     (setf (frame-exit-approved frame) nil)
     t)
    ((confirm-replacing-document frame)
     (setf (frame-exit-approved frame) t)
     t)
    (t nil)))
