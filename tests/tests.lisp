(defpackage #:clexdraw.tests
  (:use #:cl)
  (:export #:run-tests))

(in-package #:clexdraw.tests)

(defclass stub-metrics-medium (cluim:medium) ())

(defmethod cluim:text-size ((medium stub-metrics-medium) text
                            &key text-style start end do-newlines do-tabs)
  (declare (ignore medium text-style do-newlines do-tabs))
  (let* ((text (string text))
         (start (or start 0))
         (end (or end (length text)))
         (width (* 7 (max 0 (- end start)))))
    (values width 20 width 0 15)))

(defun fixture-pathname (&optional (name "hello.excalidraw"))
  (merge-pathnames (format nil "tests/fixtures/~A" name)
                   (asdf:system-source-directory "clexdraw")))

(defun scene-source (elements &key (files "{}") (app-state "{\"viewBackgroundColor\":\"#ffffff\"}"))
  (format nil "{\"type\":\"excalidraw\",\"version\":2,\"source\":\"clexdraw-tests\",\"elements\":~A,\"appState\":~A,\"files\":~A}"
          elements app-state files))

(defun test-document ()
  (let ((document (clexdraw.core:read-document (fixture-pathname))))
    (assert (equal (truename (fixture-pathname))
                   (clexdraw.core:document-pathname document)))
    (assert (search "\"type\": \"excalidraw\""
                    (clexdraw.core:document-source document)))
    (assert (zerop (length (clexdraw.core:document-elements document))))
    (assert (string= "#ffffff" (clexdraw.core:document-background document))))
  t)

(defun test-codec-preservation-and-defaults ()
  (let* ((source (scene-source
                  "[{\"id\":\"box\",\"type\":\"rectangle\",\"x\":10,\"y\":20,\"width\":-100,\"height\":50,\"future\":{\"kept\":true},\"nilField\":null,\"falseField\":false,\"emptyArray\":[],\"emptyObject\":{}},{\"id\":\"line\",\"type\":\"line\",\"x\":5,\"y\":7,\"width\":100,\"height\":80,\"points\":[[10,20],[110,60],[30,100]],\"groupIds\":[\"group\"]}]"
                  :files "{\"unused\":{\"id\":\"unused\",\"mimeType\":\"image/png\",\"dataURL\":\"data:image/png;base64,AA==\",\"unknown\":null}}"))
         (document (clexdraw.core:parse-document source))
         (box (clexdraw.core:document-element document "box"))
         (line (clexdraw.core:document-element document "line")))
    (assert (string= source (clexdraw.core:document-source document)))
    (assert (= 2 (length (clexdraw.core:document-elements document))))
    (assert (= -90 (clexdraw.core:element-x box)))
    (assert (= 20 (clexdraw.core:element-y box)))
    (assert (= 100 (clexdraw.core:element-width box)))
    (assert (= 2 (clexdraw.core:element-property box "strokeWidth")))
    (assert (= 100 (clexdraw.core:element-property box "opacity")))
    (assert (eq 'yason:false (clexdraw.core:element-property box "isDeleted")))
    (assert (clexdraw.core:json-null-p (clexdraw.core:element-property box "nilField")))
    (assert (clexdraw.core:json-false-p (clexdraw.core:element-property box "falseField")))
    (assert (clexdraw.core:json-true-p
             (clexdraw.core:json-get (clexdraw.core:element-property box "future") "kept")))
    (assert (hash-table-p (clexdraw.core:element-property box "emptyObject")))
    (assert (zerop (hash-table-count (clexdraw.core:element-property box "emptyObject"))))
    (assert (null (clexdraw.core:element-frame-id line)))
    (assert (equal "group" (aref (clexdraw.core:element-group-ids line) 0)))
    (assert (= 15 (clexdraw.core:element-x line)))
    (assert (= 27 (clexdraw.core:element-y line)))
    (assert (= 100 (clexdraw.core:element-width line)))
    (assert (= 80 (clexdraw.core:element-height line)))
    (assert (equalp #(0 0) (aref (clexdraw.core:element-points line) 0)))
    (assert (gethash "unused" (clexdraw.core:document-files document)))
    (assert (null (clexdraw.core:decode-scene-asset document "unused"))))
  t)

(defun scene-error-p (source)
  (handler-case
      (progn (clexdraw.core:parse-document source) nil)
    (clexdraw.core:scene-error () t)))

(defun test-invalid-scenes ()
  (assert (scene-error-p "not JSON"))
  (assert (scene-error-p "[]"))
  (assert (scene-error-p "{\"type\":\"other\",\"version\":2,\"elements\":[]}"))
  (assert (scene-error-p "{\"type\":\"excalidraw\",\"version\":3,\"elements\":[]}"))
  (assert (scene-error-p (scene-source "[{\"id\":\"same\",\"type\":\"rectangle\"},{\"id\":\"same\",\"type\":\"ellipse\"}]")))
  t)

(defun test-missing-assets-and-relationships ()
  (let* ((document
           (clexdraw.core:parse-document
            (scene-source
             "[{\"id\":\"image\",\"type\":\"image\",\"x\":0,\"y\":0,\"width\":40,\"height\":30,\"fileId\":\"absent\"},{\"id\":\"label\",\"type\":\"text\",\"containerId\":\"missing\",\"text\":\"kept\"},{\"id\":\"future\",\"type\":\"hologram\",\"x\":10,\"y\":10,\"width\":50,\"height\":50}]")))
         (warnings (clexdraw.core:document-warnings document)))
    (assert (= 3 (length (clexdraw.core:document-elements document))))
    (assert (find-if (lambda (warning) (search "absent" warning)) warnings))
    (assert (find-if (lambda (warning) (search "missing" warning)) warnings))
    (assert (find-if (lambda (warning) (search "Unsupported" warning)) warnings))
    (assert (null (clexdraw.core:decode-scene-asset document "absent")))
    (assert (clexdraw.core:document-element document "future")))
  (let ((document
          (clexdraw.core:parse-document
           (scene-source "[{\"id\":\"broken\",\"type\":\"image\",\"fileId\":\"broken\"}]"
                         :files "{\"broken\":{\"mimeType\":\"image/png\",\"dataURL\":\"data:image/png;base64,not-base64!\"}}"))))
    (assert (find-if (lambda (warning) (search "Could not decode asset broken" warning))
                     (clexdraw.core:document-warnings document))))
  t)

(defun test-geometry-and-hit-testing ()
  (let* ((document
           (clexdraw.core:parse-document
            (scene-source
             "[{\"id\":\"box\",\"type\":\"rectangle\",\"x\":0,\"y\":0,\"width\":100,\"height\":50,\"angle\":1.5707963267948966,\"backgroundColor\":\"#ff0000\"},{\"id\":\"arrow\",\"type\":\"arrow\",\"x\":200,\"y\":0,\"width\":100,\"height\":0,\"points\":[[0,0],[100,0]],\"endArrowhead\":\"arrow\"}]")))
         (box (clexdraw.core:document-element document "box"))
         (arrow (clexdraw.core:document-element document "arrow")))
    (multiple-value-bind (left top right bottom) (clexdraw.core:element-bounds box)
      (assert (< (abs (- left 25)) 0.0001))
      (assert (< (abs (- top -25)) 0.0001))
      (assert (< (abs (- right 75)) 0.0001))
      (assert (< (abs (- bottom 75)) 0.0001)))
    (multiple-value-bind (left top right bottom) (clexdraw.core:document-bounds document :padding 0)
      (assert (< left 25))
      (assert (< top -25))
      (assert (> right 300))
      (assert (> bottom 75)))
    (assert (clexdraw.core:element-hit-test-p box 50 25))
    (assert (not (clexdraw.core:element-hit-test-p box 0 50)))
    (assert (clexdraw.core:element-hit-test-p arrow 250 3 :tolerance 4))
    (assert (not (clexdraw.core:element-hit-test-p arrow 250 20 :tolerance 4)))
    (assert (< (abs (- 5 (clexdraw.core:point-segment-distance 5 5 0 0 10 0))) 0.0001)))
  t)

(defun test-render-clipping-geometry ()
  (let ((segments (clexdraw::clipped-outline-segments
                   -10 0 10 0 #(0 0 5 0 5 5 0 5))))
    (assert (= 1 (length segments)))
    (assert (equal '(0 0 5 0) (first segments))))
  (multiple-value-bind (enter exit intersects)
      (clexdraw::segment-rectangle-interval 0 0 10 0 4 -1 6 1)
    (assert intersects)
    (assert (= 2/5 enter))
    (assert (= 3/5 exit)))
  (multiple-value-bind (enter exit intersects)
      (clexdraw::segment-rectangle-interval 0 5 10 5 4 0 6 1)
    (declare (ignore enter exit))
    (assert (not intersects)))
  (assert (equal '("first" "second") (clexdraw::split-text-lines (format nil "first~%second"))))
  t)

(defun assert-coordinates-close (expected actual)
  (assert (= (length expected) (length actual)))
  (loop for expected-value in expected for actual-value in actual do
    (assert (< (abs (- expected-value actual-value)) 0.0001))))

(defun test-roughness-generators ()
  (dolist (case
           (list
            (list 1 t
                  (list (list 10 20 31.4494892 29.6642592 50.7316605 42.2096787 110 80)
                        (list 10 20 35.4094825 35.3832604 60.7256720 50.5358336 110 80)))
            (list 2 nil
                  (list (list 12.8868081 17.1156458 31.2974339 28.3198250
                              48.2217450 40.5922883 106.7757145 80.5145336)
                        (list 10.4282715 21.0912578 32.6386588 35.5449514
                              56.4141155 48.9824501 111.2279255 81.1927048)))))
    (destructuring-bind (roughness preserve expected) case
      (let ((actual (clexdraw::rough-line-strokes
                     10 20 110 80 (clexdraw::make-rough-random-state 123)
                     roughness :preserve-vertices preserve)))
        (assert (= 2 (length actual)))
        (loop for expected-stroke in expected for stroke in actual do
          (assert-coordinates-close expected-stroke (coerce stroke 'list))))))
  (assert (= 1 (length (clexdraw::rough-line-strokes
                        10 20 110 80 (clexdraw::make-rough-random-state 123) 1
                        :multi-stroke nil))))
  (let* ((document (clexdraw.core:parse-document
                    (scene-source
                     "[{\"id\":\"ellipse\",\"type\":\"ellipse\",\"x\":0,\"y\":0,\"width\":180,\"height\":120,\"seed\":1649711455,\"roughness\":1}]")))
         (element (clexdraw.core:document-element document "ellipse"))
         (strokes (clexdraw::rough-ellipse-strokes element)))
    (assert (= 2 (length strokes)))
    (assert (not (equalp (first strokes) (second strokes))))
    (dolist (stroke strokes)
      (assert (>= (length stroke) 8))
      (assert (= 2 (mod (length stroke) 6))))
    (assert-coordinates-close
     '(80.5790873 -0.2736981 92.9286936 -1.9499116 107.9806195 0.5961723
       120.3139417 3.7252115 132.6472639 6.8542507 145.3552039 12.4013408
       154.5790207 18.5005373)
     (coerce (subseq (first strokes) 0 14) 'list))
    (assert (equalp strokes (clexdraw::rough-ellipse-strokes element))))
  (let* ((document (clexdraw.core:parse-document
                    (scene-source
                     "[{\"id\":\"line\",\"type\":\"line\",\"x\":0,\"y\":0,\"width\":100,\"height\":60,\"points\":[[0,0],[60,60],[100,10]],\"seed\":123,\"roughness\":1}]")))
         (element (clexdraw.core:document-element document "line"))
         (coordinates (clexdraw::local-linear-coordinates element))
         (strokes (clexdraw::rough-path-strokes coordinates element :closed nil)))
    (assert (= 4 (length strokes)))
    (assert (equalp strokes
                    (clexdraw::rough-path-strokes coordinates element :closed nil))))
  t)

(defun make-test-frame (&optional document-source)
  (let ((frame (make-instance 'clexdraw::clexdraw-frame :width 1000 :height 760)))
    (setf (cluim:frame-layout frame) nil)
    (setf (cluim:frame-layout frame) (clexdraw::drawing-surface frame))
    (when document-source
      (clexdraw::install-frame-document
       frame (clexdraw.core:parse-document document-source)))
    frame))

(defun test-failed-open-preserves-document ()
  (let* ((frame (make-test-frame (scene-source "[]")))
         (document (cluim:frame-document frame))
         (pane (clexdraw::drawing-surface frame)))
    (uiop:with-temporary-file (:pathname path :stream stream :type "excalidraw")
      (write-string "not JSON" stream)
      (close stream)
      (assert (null (clexdraw::open-frame-pathname frame path)))
      (assert (eq document (cluim:frame-document frame)))
      (assert (eq document (clexdraw::canvas-document pane)))
      (assert (search "Invalid JSON" (cluim:frame-status-message frame)))))
  t)

(defun test-viewport-navigation ()
  (let* ((frame (make-test-frame
                 (scene-source
                  "[{\"id\":\"box\",\"type\":\"rectangle\",\"x\":100,\"y\":100,\"width\":200,\"height\":100,\"roughness\":0}]")))
         (pane (clexdraw::drawing-surface frame)))
    (clexdraw::fit-canvas pane)
    (assert (> (clexdraw::canvas-zoom pane) 1))
    (let ((zoom (clexdraw::canvas-zoom pane)))
      (clexdraw::zoom-canvas pane 2 50 60)
      (assert (= (* 2 zoom) (clexdraw::canvas-zoom pane))))
    (multiple-value-bind (scene-x scene-y) (clexdraw::pane-to-scene pane 50 60)
      (multiple-value-bind (screen-x screen-y) (clexdraw::scene-to-pane pane scene-x scene-y)
        (assert (< (abs (- screen-x 50)) 0.0001))
        (assert (< (abs (- screen-y 60)) 0.0001))))
    (clexdraw::handle-event pane (make-instance 'cluim:button-press-event
                                                :sheet pane :x 50 :y 60 :button 2))
    (assert (clexdraw::canvas-panning-p pane))
    (clexdraw::handle-event pane (make-instance 'cluim:pointer-drag-event
                                                :sheet pane :x 80 :y 90 :button 2))
    (assert (clexdraw::canvas-panning-p pane))
    (clexdraw::handle-event pane (make-instance 'cluim:button-release-event
                                                :sheet pane :x 80 :y 90 :button 2))
    (assert (not (clexdraw::canvas-panning-p pane)))
    (clexdraw::request-canvas-fit pane)
    (assert (clexdraw::canvas-fit-requested pane)))
  t)

(defun test-presentations-and-context-actions ()
  (let* ((frame (make-test-frame
                 (scene-source
                  "[{\"id\":\"back\",\"type\":\"rectangle\",\"x\":0,\"y\":0,\"width\":100,\"height\":100,\"backgroundColor\":\"#ff0000\",\"roughness\":0},{\"id\":\"front\",\"type\":\"rectangle\",\"x\":50,\"y\":50,\"width\":100,\"height\":100,\"backgroundColor\":\"#00ff00\",\"roughness\":0},{\"id\":\"connector\",\"type\":\"arrow\",\"x\":200,\"y\":0,\"width\":100,\"height\":0,\"points\":[[0,0],[100,0]],\"endArrowhead\":\"arrow\",\"boundElements\":[{\"id\":\"label\",\"type\":\"text\"}],\"roughness\":0},{\"id\":\"label\",\"type\":\"text\",\"x\":230,\"y\":-30,\"width\":50,\"height\":25,\"text\":\"Flow\",\"containerId\":\"connector\",\"fontSize\":20,\"lineHeight\":1.25}]")))
         (pane (clexdraw::drawing-surface frame))
         (document (cluim:frame-document frame))
         (arrow (clexdraw.core:document-element document "connector")))
    (setf (slot-value pane 'clexdraw::zoom) 1
          (slot-value pane 'clexdraw::pan-x) 0
          (slot-value pane 'clexdraw::pan-y) 0
          (clexdraw::canvas-fit-requested pane) nil)
    (clexdraw::draw-clexdraw pane
                             (cluim:make-recording-medium
                              :metrics (make-instance 'stub-metrics-medium))
                             cluim:+everywhere+)
    (assert (string= "front" (clexdraw.core:element-id
                              (clexdraw::canvas-hit-element pane 75 75))))
    (cluim:handle-event pane (make-instance 'cluim:button-press-event
                                            :sheet pane :x 75 :y 75 :button 1))
    (assert (equal '("front") (clexdraw::canvas-selected-ids pane)))
    (cluim:handle-event pane (make-instance 'cluim:button-release-event
                                            :sheet pane :x 75 :y 75 :button 1))
    (cluim:handle-event pane (make-instance 'cluim:button-press-event
                                            :sheet pane :x 295 :y 0 :button 3))
    (assert (cluim:presentation-menu-state pane))
    (cluim:handle-event pane (make-instance 'cluim:button-press-event
                                            :sheet pane :x 300 :y 45 :button 1))
    (assert (null (cluim:presentation-menu-state pane)))
    (assert (equal "arrow"
                   (clexdraw.core:element-property
                    (clexdraw.core:document-element (cluim:frame-document frame) "connector")
                    "startArrowhead")))
    (assert (clexdraw.core:history-can-undo-p (clexdraw::frame-history frame)))
    (assert (clexdraw::arrow-canvas-element-p
             (clexdraw::make-canvas-element arrow 1 0 0)))
    (cluim:do-execute-command
     frame (make-instance 'clexdraw::canvas-element-command
                          :element arrow :action :reverse-arrow :server frame))
    (assert (equal "arrow"
                   (clexdraw.core:element-property
                    (clexdraw.core:document-element (cluim:frame-document frame) "connector")
                    "endArrowhead")))
    (cluim:do-execute-command
     frame (make-instance 'clexdraw::canvas-element-command
                          :element arrow :action :reverse-arrow :server frame))
    (assert (equal "arrow"
                   (clexdraw.core:element-property
                    (clexdraw.core:document-element (cluim:frame-document frame) "connector")
                    "startArrowhead")))
    (assert (> (clexdraw::canvas-repaint-count pane) 0)))
  t)

(defun test-frame-scaffolding ()
  (let ((frame (make-instance 'clexdraw::clexdraw-frame))
        (commands nil))
    (assert (null (cluim:frame-port frame)))
    (assert (null (cluim:frame-document frame)))
    (assert (typep (clexdraw::drawing-surface frame) 'cluim:presentation-pane))
    (assert (eq clexdraw::*clexdraw-command-table*
                (cluim:frame-command-table frame)))
    (assert (string= clexdraw::+frame-interaction-hint+
                     (cluim:frame-status-message frame)))
    (cluim:do-command-table-menu-commands
     (lambda (command owner)
       (declare (ignore owner))
       (push command commands))
     clexdraw::*clexdraw-command-table*)
    (assert (member #'clexdraw::open-clexdraw-file commands :test #'eq))
    (assert (member #'clexdraw::fit-drawing commands :test #'eq))
    (assert (member #'clexdraw::new-clexdraw-file commands :test #'eq))
    (assert (member #'clexdraw::save-clexdraw-file commands :test #'eq))
    (assert (member #'clexdraw::export-clexdraw-svg commands :test #'eq))
    (assert (member #'clexdraw::export-clexdraw-png commands :test #'eq))
    (assert (member #'clexdraw::undo-frame-edit commands :test #'eq))
    (assert (member #'cluim:exit-frame commands :test #'eq)))
  (let* ((bar (cluim:make-menu-bar clexdraw::*clexdraw-command-table*))
         (menus (coerce (cluim:sheet-children bar) 'list))
         (file-menu (first menus)))
    (assert (equal '("File" "Edit" "Tools" "Style" "Arrange" "View")
                   (mapcar #'cluim:gadget-label menus)))
    (let ((children (coerce (cluim:sheet-children file-menu) 'list)))
      (assert (= 3 (count-if (lambda (sheet) (typep sheet 'cluim:menu-separator))
                             children)))
      (assert (equal '("New" "Open..." "Save" "Save As..." "Export SVG..." "Export PNG..." "Quit")
                     (mapcar #'cluim:gadget-label
                             (remove-if-not (lambda (sheet) (typep sheet 'cluim:menu-button))
                                            children))))))
  t)

(defun test-fixture-set ()
  (let ((fixtures (directory (merge-pathnames "tests/fixtures/*.excalidraw"
                                              (asdf:system-source-directory "clexdraw")))))
    (assert fixtures)
    (dolist (pathname fixtures)
      (let ((document (clexdraw.core:read-document pathname)))
        (assert (clexdraw.core:document-root document))
        (assert (string= (uiop:read-file-string pathname :external-format :utf-8)
                         (clexdraw.core:document-source document))))))
  t)

(defun call-with-headless-png-medium (continuation)
  (let* ((port (make-instance 'cluim.barium:barium-port))
         (medium (cluim:make-pixmap-medium port nil :width 1 :height 1))
         (pixmap (cluim:pixmap-medium-pixmap medium)))
    (unwind-protect
         (funcall continuation medium)
      (cluim:destroy-medium medium)
      (cluim:destroy-pixmap pixmap))))

(defun rgba-255-at (image x y)
  (multiple-value-bind (array colors transform) (cluim:decode-pattern image)
    (declare (ignore transform))
    (loop for component in (multiple-value-list
                            (cluim:color-rgb (aref colors (aref array y x))))
          collect (round (* 255 component)))))

(defun test-rounded-fill-exports ()
  (call-with-headless-png-medium
   (lambda (medium)
     (dolist (pattern '("solid" "hachure" "cross-hatch"))
       (let* ((angle 0.45d0)
              (document
                (clexdraw.core:parse-document
                 (scene-source
                  (format nil "[{\"id\":\"rounded\",\"type\":\"rectangle\",\"width\":80,\"height\":60,\"angle\":~A,\"roundness\":{\"type\":3},\"roughness\":0,\"strokeColor\":\"#00000000\",\"backgroundColor\":\"#ff0000\",\"opacity\":50,\"fillStyle\":\"~A\"}]"
                          (clexdraw::svg-number angle) pattern))))
              (outline (clexdraw::shape-outline (clexdraw.core:document-element document "rounded")))
              (rotation (cluim:make-rotation-transform angle :origin-x 40 :origin-y 30))
              (svg (clexdraw::document-to-svg document :background :transparent)))
         (assert (not (clexdraw::point-in-outline-p 2 2 outline)))
         (assert (clexdraw::point-in-outline-p 40 30 outline))
         (if (string= pattern "solid")
             (let* ((tag "<polygon points=\"")
                    (fill (+ (search tag svg) (length tag)))
                    (stroke (+ (search tag svg :start2 fill) (length tag))))
               (assert (string= (subseq svg fill (position #\" svg :start fill))
                                (subseq svg stroke (position #\" svg :start stroke))))
               (assert (search "fill-opacity=\"0.5\"" svg)))
             (assert (search "<clipPath" svg)))
         (uiop:with-temporary-file (:pathname pathname :stream stream :type "png")
           (close stream)
           (clexdraw::write-png-export document medium pathname :scale 2 :background :transparent)
           (multiple-value-bind (width height left top) (clexdraw::export-layout document :scale 2)
             (declare (ignore width height))
             (let ((image (cluim:read-image pathname)))
               (flet ((alpha (x y)
                        (multiple-value-bind (rx ry) (cluim:transform-position rotation x y)
                          (fourth (rgba-255-at image (round (* 2 (- rx left)))
                                               (round (* 2 (- ry top))))))))
                 (assert (zerop (alpha 2 2)))
                 (assert (zerop (alpha 78 58)))
                 (if (string= pattern "solid")
                     (assert (<= 127 (alpha 40 30) 129))
                     (assert (some (lambda (x) (<= 120 (alpha x 30) 193))
                                   '(28 29 30 31 32 33 34 35 36 37 38 39 40 41 42 43 44))))))))))))
  t)

(defun test-png-export-pixels-crop-and-state ()
  (call-with-headless-png-medium
   (lambda (source-medium)
     (let* ((document
              (clexdraw.core:parse-document
               (scene-source
                "[{\"id\":\"box\",\"type\":\"rectangle\",\"x\":0,\"y\":0,\"width\":20,\"height\":10,\"roughness\":0,\"backgroundColor\":\"#ff0000\"}]"
                :app-state "{\"viewBackgroundColor\":\"#123456\"}")))
            (frame (make-test-frame))
            (pane (clexdraw::drawing-surface frame)))
       (clexdraw::install-frame-document frame document :saved-p nil)
       (clexdraw::set-canvas-selection pane '("box"))
       (setf (slot-value pane 'clexdraw::zoom) 2
             (slot-value pane 'clexdraw::pan-x) 31
             (slot-value pane 'clexdraw::pan-y) -17
             (cluim:sheet-medium pane) source-medium)
       (unwind-protect
            (uiop:with-temporary-file (:pathname opaque-path :stream opaque-stream :type "png")
              (close opaque-stream)
              (uiop:with-temporary-file (:pathname transparent-path :stream transparent-stream :type "png")
                (close transparent-stream)
                (let ((history (clexdraw::frame-history frame))
                      (title (cluim:frame-title frame)))
                  (assert (clexdraw::export-frame-pathname frame :png opaque-path :scale 2))
                  (assert (eq document (cluim:frame-document frame)))
                  (assert (eq history (clexdraw::frame-history frame)))
                  (assert (clexdraw::frame-dirty-p frame))
                  (assert (string= title (cluim:frame-title frame)))
                  (assert (equal '("box") (clexdraw::canvas-selected-ids pane)))
                  (assert (= 2 (clexdraw::canvas-zoom pane)))
                  (assert (= 31 (clexdraw::canvas-pan-x pane)))
                  (assert (= -17 (clexdraw::canvas-pan-y pane)))
                  (multiple-value-bind (width height left top right bottom)
                      (clexdraw::export-layout document :scale 2)
                    (declare (ignore left top right bottom))
                    (let ((image (cluim:read-image opaque-path)))
                      (assert (= width (cluim:image-width image)))
                      (assert (= height (cluim:image-height image)))
                      (assert (equal '(18 52 86 255) (rgba-255-at image 0 0)))))
                  (assert (clexdraw::export-frame-pathname frame :png transparent-path
                                                          :scale 2 :background :transparent))
                  (assert (equal '(0 0 0 0)
                                 (rgba-255-at (cluim:read-image transparent-path) 0 0)))
                  (assert (eq document (cluim:frame-document frame)))
                  (assert (clexdraw::frame-dirty-p frame)))))
         (setf (cluim:sheet-medium pane) nil)))
     (let* ((fixture (clexdraw.core:read-document (fixture-pathname "06-images.excalidraw")))
            (files (with-output-to-string (output)
                     (yason:encode (clexdraw.core:document-files fixture) output)))
            (document
              (clexdraw.core:parse-document
               (scene-source
                "[{\"id\":\"crop\",\"type\":\"image\",\"x\":0,\"y\":0,\"width\":40,\"height\":20,\"fileId\":\"asset-png-2x2\",\"crop\":{\"x\":0,\"y\":0,\"width\":2,\"height\":1,\"naturalWidth\":2,\"naturalHeight\":2},\"scale\":[-1,1],\"opacity\":50}]"
                :files files)))
            (svg (clexdraw::document-to-svg document :background :transparent)))
       (assert (search "data:image/png;base64," svg))
       (assert (search "width=\"2\" height=\"1\"" svg))
       (assert (search "transform=\"matrix(-20" svg))
       (uiop:with-temporary-file (:pathname pathname :stream stream :type "png")
         (close stream)
         (assert (clexdraw::write-png-export document source-medium pathname
                                             :background :transparent))
         (let* ((output (cluim:read-image pathname))
                (asset (clexdraw.core:decode-scene-asset fixture "asset-png-2x2"))
                (source (clexdraw::decode-scene-image asset))
                (left (rgba-255-at output 21 21))
                (right (rgba-255-at output 41 21))
                (source-left (rgba-255-at source 0 0))
                (source-right (rgba-255-at source 1 0)))
           (assert (every (lambda (expected actual) (<= (abs (- expected actual)) 1))
                          (subseq source-right 0 3) (subseq left 0 3)))
           (assert (every (lambda (expected actual) (<= (abs (- expected actual)) 1))
                          (subseq source-left 0 3) (subseq right 0 3)))
           (assert (<= 127 (fourth left) 129))
           (assert (<= 127 (fourth right) 129)))))))
  t)

(defun test-svg-nested-image-clips ()
  (let* ((fixture (clexdraw.core:read-document (fixture-pathname "06-images.excalidraw")))
         (files (with-output-to-string (output)
                  (yason:encode (clexdraw.core:document-files fixture) output)))
         (document
           (clexdraw.core:parse-document
            (scene-source
             "[{\"id\":\"frame\",\"type\":\"frame\",\"x\":0,\"y\":0,\"width\":40,\"height\":20},{\"id\":\"image\",\"type\":\"image\",\"x\":0,\"y\":0,\"width\":40,\"height\":20,\"frameId\":\"frame\",\"fileId\":\"asset-png-2x2\"}]"
             :files files)))
         (svg (clexdraw::document-to-svg document))
         (start 0)
         (closing-groups 0))
    (loop for position = (search "</g>" svg :start2 start)
          while position do
            (incf closing-groups)
            (setf start (+ position 4)))
    (assert (= 2 closing-groups))
    (assert (search "clexdraw-clip-2" svg))
    (assert (search "</svg>" svg)))
  t)

(defun test-export-layout-and-limits ()
  (let ((document
          (clexdraw.core:parse-document
           (scene-source
            "[{\"id\":\"box\",\"type\":\"rectangle\",\"x\":-20,\"y\":-30,\"width\":100,\"height\":50,\"roughness\":0,\"strokeWidth\":2}]"))))
    (multiple-value-bind (width height left top right bottom)
        (clexdraw::export-layout document :scale 2 :padding 5)
      (assert (= 224 width))
      (assert (= 124 height))
      (assert (= -26 left))
      (assert (= -36 top))
      (assert (= 86 right))
      (assert (= 26 bottom))))
  (multiple-value-bind (width height left top right bottom)
      (clexdraw::export-layout (clexdraw.core:make-blank-document) :scale 2)
    (declare (ignore left top right bottom))
    (assert (= 40 width))
    (assert (= 40 height)))
  (let ((clipped
          (clexdraw.core:parse-document
           (scene-source
            "[{\"id\":\"frame\",\"type\":\"frame\",\"x\":0,\"y\":0,\"width\":100,\"height\":100},{\"id\":\"hidden\",\"type\":\"rectangle\",\"x\":500,\"y\":500,\"width\":50,\"height\":50,\"frameId\":\"frame\"}]"))))
    (multiple-value-bind (left top right bottom) (clexdraw.core:document-bounds clipped :padding 0)
      (assert (= -25 left))
      (assert (= -25 top))
      (assert (= 125 right))
      (assert (= 125 bottom))))
  (assert (handler-case
              (progn (clexdraw::export-layout (clexdraw.core:make-blank-document) :scale 0) nil)
            (error () t)))
  (assert (handler-case
              (progn (clexdraw::validate-png-dimensions 32767 32767) nil)
            (error () t)))
  (assert (equal '(128 64) (multiple-value-list (clexdraw::validate-png-dimensions 128 64))))
  t)

(defun test-svg-export-content-and-fixtures ()
  (let* ((document
           (clexdraw.core:parse-document
            (scene-source
             "[{\"id\":\"rotated\",\"type\":\"rectangle\",\"x\":0,\"y\":0,\"width\":100,\"height\":60,\"angle\":0.7853981633974483,\"roughness\":0,\"opacity\":80,\"backgroundColor\":\"#ff0000\"},{\"id\":\"ellipse\",\"type\":\"ellipse\",\"x\":140,\"y\":0,\"width\":80,\"height\":50,\"roughness\":0},{\"id\":\"arc\",\"type\":\"ellipse\",\"x\":240,\"y\":0,\"width\":80,\"height\":50,\"roughness\":0,\"arc\":{\"start\":0,\"sweep\":1.5707963267948966}},{\"id\":\"label\",\"type\":\"text\",\"x\":0,\"y\":100,\"width\":200,\"height\":50,\"text\":\"A & <B>\\nSecond line\",\"fontSize\":20,\"lineHeight\":1.25},{\"id\":\"arrow\",\"type\":\"arrow\",\"x\":-100,\"y\":200,\"width\":100,\"height\":0,\"points\":[[0,0],[100,0]],\"endArrowhead\":\"diamond\",\"roughness\":0}]")))
         (svg (clexdraw::document-to-svg document))
         (transparent (clexdraw::document-to-svg (clexdraw.core:make-blank-document)
                                                 :background :transparent)))
    (assert (search "<svg xmlns=" svg))
    (assert (search "<polygon" svg))
    (assert (search "<polyline" svg))
    (assert (search "<ellipse" svg))
    (assert (search "<path d=\"M" svg))
    (assert (search "A &amp; &lt;B&gt;" svg))
    (assert (search "Second line" svg))
    (assert (search "stroke-opacity=\"0.8\"" svg))
    (assert (search "transform=\"matrix(" svg))
    (assert (search "<rect x=\"0\" y=\"0\"" svg))
    (assert (not (search "<rect" transparent))))
  (let* ((arrow-document
           (clexdraw.core:parse-document
            (scene-source
             "[{\"id\":\"arrow\",\"type\":\"arrow\",\"x\":0,\"y\":0,\"width\":100,\"height\":0,\"points\":[[0,0],[100,0]],\"endArrowhead\":\"triangle_outline\"}]"
             :app-state "{\"viewBackgroundColor\":\"#123456\"}")))
         (svg (clexdraw::document-to-svg arrow-document :background :transparent)))
    (assert (not (search "<rect x=\"0\" y=\"0\"" svg)))
    (assert (search "fill=\"#123456\"" svg)))
  (dolist (pathname (directory (merge-pathnames "tests/fixtures/*.excalidraw"
                                                 (asdf:system-source-directory "clexdraw"))))
    (let* ((document (clexdraw.core:read-document pathname))
           (svg (clexdraw::document-to-svg document)))
      (assert (search "<svg" svg))
      (assert (search "</svg>" svg))
      (when (search "06-images" (pathname-name pathname))
        (assert (search "data:image/png;base64," svg)))
      (when (search "05-frame-clipping" (pathname-name pathname))
        (assert (search "<clipPath" svg)))))
  t)

(defun test-export-writes-and-failures-preserve-state ()
  (let ((document
          (clexdraw.core:parse-document
           (scene-source
            "[{\"id\":\"box\",\"type\":\"rectangle\",\"x\":0,\"y\":0,\"width\":100,\"height\":80,\"roughness\":0}]"))))
    (uiop:with-temporary-file (:pathname pathname :stream stream :type "svg")
      (close stream)
      (assert (clexdraw::write-svg-export document pathname))
      (let ((svg (uiop:read-file-string pathname :external-format :utf-8)))
        (assert (search "<svg" svg))
        (assert (search "</svg>" svg))))
    (uiop:with-temporary-file (:pathname pathname :stream stream :type "svg")
      (write-string "original" stream)
      (close stream)
      (let ((target (clexdraw::normalized-export-target pathname)))
        (assert (handler-case
                    (progn
                      (clexdraw::call-with-export-target
                       target nil
                       (lambda (temporary output)
                         (declare (ignore temporary))
                         (write-string "partial" output)
                         (finish-output output)
                         (error "Forced export failure")))
                      nil)
                  (error () t)))
        (assert (string= "original" (uiop:read-file-string pathname)))
        (let ((invalid-document
                (clexdraw.core:parse-document
                 (scene-source
                  "[{\"id\":\"label\",\"type\":\"text\",\"x\":0,\"y\":0,\"width\":50,\"height\":25,\"text\":\"bad\\u0001text\"}]"))))
          (assert (handler-case
                      (progn (clexdraw::write-svg-export invalid-document pathname) nil)
                    (error () t)))
          (assert (string= "original" (uiop:read-file-string pathname))))))
    (uiop:with-temporary-file (:pathname pathname :stream stream :type "svg")
      (close stream)
      (let* ((base (make-pathname :name (format nil "~A-missing" (pathname-name pathname))
                                  :type nil :defaults (uiop:pathname-directory-pathname pathname)))
             (frame (make-test-frame))
             (missing-svg (merge-pathnames "output.svg" (uiop:ensure-directory-pathname base)))
             (missing-png (merge-pathnames "output.png" (uiop:ensure-directory-pathname base))))
        (clexdraw::install-frame-document frame document :saved-p nil)
        (assert (clexdraw::frame-dirty-p frame))
        (assert (null (clexdraw::export-frame-pathname frame :svg missing-svg)))
        (assert (eq document (cluim:frame-document frame)))
        (assert (clexdraw::frame-dirty-p frame))
        (assert (search "Could not export" (cluim:frame-status-message frame)))
        (assert (null (clexdraw::export-frame-pathname frame :png missing-png)))
        (assert (eq document (cluim:frame-document frame)))
        (assert (clexdraw::frame-dirty-p frame))
        (assert (search "Could not export" (cluim:frame-status-message frame))))))
  t)

(defun run-tests ()
  (test-document)
  (test-codec-preservation-and-defaults)
  (test-invalid-scenes)
  (test-missing-assets-and-relationships)
  (test-geometry-and-hit-testing)
  (test-render-clipping-geometry)
  (test-roughness-generators)
  (test-failed-open-preserves-document)
  (test-viewport-navigation)
  (test-presentations-and-context-actions)
  (test-frame-scaffolding)
  (test-fixture-set)
  (test-export-layout-and-limits)
  (test-svg-export-content-and-fixtures)
  (test-rounded-fill-exports)
  (test-png-export-pixels-crop-and-state)
  (test-svg-nested-image-clips)
  (test-export-writes-and-failures-preserve-state)
  (run-editing-tests)
  (run-editor-ui-tests)
  (format t "~&Clexdraw display-independent tests passed.~%")
  t)
