(in-package #:clexdraw.tests)

(defun assert-close (expected actual)
  (assert (< (abs (- expected actual)) 0.0001)))

(defun test-create-and-round-trip ()
  (let ((document (clexdraw.core:make-blank-document))
        (shape-id nil) (text-id nil) (arrow-id nil) (freedraw-id nil))
    (multiple-value-bind (next id)
        (clexdraw.core:create-shape document "rectangle" 10 20 120 80)
      (setf document next shape-id id))
    (multiple-value-bind (next id)
        (clexdraw.core:create-text document 30 30 (format nil "Hello~%world"))
      (setf document next text-id id))
    (multiple-value-bind (next id)
        (clexdraw.core:create-linear document "arrow" 130 60 260 140)
      (setf document next arrow-id id))
    (multiple-value-bind (next id)
        (clexdraw.core:create-freedraw document #(#(10 140) #(20 150) #(30 145)))
      (setf document next freedraw-id id))
    (assert (= 4 (length (clexdraw.core:document-elements document))))
    (assert (equal "rectangle" (clexdraw.core:element-type
                                (clexdraw.core:document-element document shape-id))))
    (assert (equal (format nil "Hello~%world")
                   (clexdraw.core:element-property
                    (clexdraw.core:document-element document text-id) "text")))
    (assert (= 2 (length (clexdraw.core:element-points
                          (clexdraw.core:document-element document arrow-id)))))
    (assert (= 3 (length (clexdraw.core:element-property
                          (clexdraw.core:document-element document freedraw-id) "pressures"))))
    (uiop:with-temporary-file (:pathname path :stream stream :type "excalidraw")
      (close stream)
      (let* ((saved (clexdraw.core:write-document document path))
             (reopened (clexdraw.core:read-document path)))
        (assert (equal (truename path) (clexdraw.core:document-pathname saved)))
        (assert (= 4 (length (clexdraw.core:document-elements reopened))))
        (assert (equal (clexdraw.core:serialize-document saved)
                       (clexdraw.core:serialize-document reopened)))))
    t))

(defun test-preserving-save-and-failed-save ()
  (let* ((source (scene-source
                  "[{\"id\":\"box\",\"type\":\"rectangle\",\"x\":0,\"y\":0,\"width\":100,\"height\":80,\"future\":{\"kept\":true}},{\"id\":\"opaque\",\"type\":\"hologram\",\"x\":200,\"y\":0,\"width\":30,\"height\":40,\"futureField\":null}]"
                  :files "{\"unused\":{\"id\":\"unused\",\"mimeType\":\"image/png\",\"dataURL\":\"data:image/png;base64,AA==\",\"unknown\":null}}"))
         (document (clexdraw.core:parse-document source))
         (moved (clexdraw.core:move-elements document '("box") 15 25)))
    (assert (clexdraw.core:json-true-p
             (clexdraw.core:json-get
              (clexdraw.core:element-property
               (clexdraw.core:document-element moved "box") "future") "kept")))
    (assert (clexdraw.core:json-null-p
             (clexdraw.core:element-property
              (clexdraw.core:document-element moved "opaque") "futureField")))
    (uiop:with-temporary-file (:pathname path :stream stream :type "excalidraw")
      (write-string "original" stream)
      (close stream)
      (let ((missing (make-pathname :directory (append (pathname-directory path) '("missing"))
                                    :name "scene" :type "excalidraw")))
        (assert (handler-case
                    (progn (clexdraw.core:write-document moved missing) nil)
                  (clexdraw.core:scene-error () t)))
        (assert (string= "original" (uiop:read-file-string path))))
      (let ((saved (clexdraw.core:write-document moved path)))
        (assert (search "\"hologram\"" (uiop:read-file-string path)))
        (let ((reopened (clexdraw.core:read-document path)))
          (assert (gethash "unused" (clexdraw.core:document-files reopened)))
          (assert (clexdraw.core:document-element reopened "opaque"))
          (assert (= 15 (clexdraw.core:element-x
                         (clexdraw.core:document-element reopened "box"))))
          (assert (clexdraw.core:json-true-p
                   (clexdraw.core:json-get
                    (clexdraw.core:element-property
                     (clexdraw.core:document-element saved "box") "future") "kept"))))))
    t))

(defun test-relationship-edits-and-history ()
  (let* ((document (clexdraw.core:read-document (fixture-pathname "03-text-connectors.excalidraw")))
         (history (clexdraw.core:make-document-history document))
         (moved (clexdraw.core:move-elements document '("connector-source") 20 30)))
    (clexdraw.core:history-commit history moved)
    (assert (clexdraw.core:history-dirty-p history))
    (assert (= 60 (clexdraw.core:element-x
                   (clexdraw.core:document-element moved "connector-source"))))
    (let* ((arrow (clexdraw.core:document-element moved "connector-arrow"))
           (points (clexdraw.core:element-absolute-points arrow))
           (label (clexdraw.core:document-element moved "connector-source-label"))
           (shape (clexdraw.core:document-element moved "connector-source")))
      (assert-close 260 (aref (aref points 0) 0))
      (assert-close 220 (aref (aref points 0) 1))
      (assert-close 410 (aref (aref points 1) 0))
      (assert-close 190 (aref (aref points 1) 1))
      (assert-close (+ (clexdraw.core:element-x shape)
                       (/ (clexdraw.core:element-width shape) 2))
                    (+ (clexdraw.core:element-x label)
                       (/ (clexdraw.core:element-width label) 2))))
    (let ((undone (clexdraw.core:history-undo history)))
      (assert (= 40 (clexdraw.core:element-x
                     (clexdraw.core:document-element undone "connector-source"))))
      (assert (not (clexdraw.core:history-dirty-p history)))
      (assert (clexdraw.core:history-can-redo-p history)))
    (let ((redone (clexdraw.core:history-redo history)))
      (assert (= 60 (clexdraw.core:element-x
                     (clexdraw.core:document-element redone "connector-source"))))
      (assert (clexdraw.core:history-dirty-p history)))
    (clexdraw.core:history-undo history)
    (clexdraw.core:history-mark-saved history document)
    (clexdraw.core:history-redo history)
    (clexdraw.core:history-undo history)
    (assert (not (clexdraw.core:history-dirty-p history)))
    t))

(defun test-resize-restyle-endpoint-and-delete ()
  (let* ((document (clexdraw.core:read-document (fixture-pathname "03-text-connectors.excalidraw")))
         (resized (clexdraw.core:resize-element document "connector-source" :se 270 280))
         (arrow (clexdraw.core:document-element resized "connector-arrow"))
         (points (clexdraw.core:element-absolute-points arrow)))
    (assert-close 230 (clexdraw.core:element-width
                       (clexdraw.core:document-element resized "connector-source")))
    (assert-close 270 (aref (aref points 0) 0))
    (assert-close 205 (aref (aref points 0) 1))
    (let ((styled (clexdraw.core:restyle-elements
                   resized '("connector-source")
                   '(("strokeColor" . "#ff0000") ("strokeWidth" . 4)
                     ("fillStyle" . "cross-hatch")))))
      (assert (string= "#ff0000"
                       (clexdraw.core:element-property
                        (clexdraw.core:document-element styled "connector-source-label")
                        "strokeColor")))
      (assert (= 4 (clexdraw.core:element-property
                    (clexdraw.core:document-element styled "connector-source") "strokeWidth"))))
    (let ((adjusted (clexdraw.core:adjust-linear-point
                     document "connector-arrow" 1 500 190
                     :target-id "connector-target")))
      (assert (equal "connector-target"
                     (clexdraw.core:json-get
                      (clexdraw.core:element-end-binding
                       (clexdraw.core:document-element adjusted "connector-arrow")) "elementId")))
      (assert (find "connector-arrow"
                    (clexdraw.core:element-bound-elements
                     (clexdraw.core:document-element adjusted "connector-target"))
                    :test #'equal :key (lambda (binding)
                                         (and (hash-table-p binding)
                                              (clexdraw.core:json-get binding "id"))))))
    (let ((reversed (clexdraw.core:reverse-arrow document "connector-arrow")))
      (assert (equal "connector-target"
                     (clexdraw.core:json-get
                      (clexdraw.core:element-start-binding
                       (clexdraw.core:document-element reversed "connector-arrow")) "elementId")))
      (assert (equal "connector-source"
                     (clexdraw.core:json-get
                      (clexdraw.core:element-end-binding
                       (clexdraw.core:document-element reversed "connector-arrow")) "elementId"))))
    (let ((deleted (clexdraw.core:delete-elements document '("connector-source"))))
      (assert (clexdraw.core:element-deleted-p
               (clexdraw.core:document-element deleted "connector-source")))
      (assert (not (clexdraw.core:element-deleted-p
                    (clexdraw.core:document-element deleted "connector-arrow"))))
      (assert (clexdraw.core:element-deleted-p
               (clexdraw.core:document-element deleted "connector-source-label")))
      (assert (not (clexdraw.core:element-deleted-p
                    (clexdraw.core:document-element deleted "connector-arrow-label"))))
      (assert (null (clexdraw.core:element-start-binding
                     (clexdraw.core:document-element deleted "connector-arrow"))))
      (assert (not (clexdraw.core:element-deleted-p
                    (clexdraw.core:document-element deleted "connector-target"))))
      (assert (find "connector-arrow"
                    (clexdraw.core:element-bound-elements
                     (clexdraw.core:document-element deleted "connector-target"))
                    :test #'equal :key (lambda (binding)
                                         (and (hash-table-p binding)
                                              (clexdraw.core:json-get binding "id"))))))
    t))

(defun test-label-clipboard-group-and-stacking ()
  (let ((document (clexdraw.core:make-blank-document))
        (first-id nil) (second-id nil) (label-id nil))
    (multiple-value-bind (next id) (clexdraw.core:create-shape document "rectangle" 0 0 100 80)
      (setf document next first-id id))
    (multiple-value-bind (next id) (clexdraw.core:create-shape document "ellipse" 200 0 100 80)
      (setf document next second-id id))
    (multiple-value-bind (next id) (clexdraw.core:set-element-label document first-id "Bound")
      (setf document next label-id id))
    (assert (typep document 'clexdraw.core:document))
    (assert label-id)
    (assert (equal first-id (clexdraw.core:element-container-id
                             (clexdraw.core:document-element document label-id))))
    (let ((copied (clexdraw.core:copy-elements document (list first-id second-id))))
      (assert (search "excalidraw/clipboard" copied))
      (multiple-value-bind (pasted new-ids) (clexdraw.core:paste-elements document copied)
        (assert (= 3 (length new-ids)))
        (assert (= 6 (length (clexdraw.core:document-elements pasted))))
        (dolist (id new-ids)
          (assert (not (clexdraw.core:document-element document id))))
        (setf document pasted)))
    (let ((grouped (clexdraw.core:group-elements document (list first-id second-id))))
      (assert (equalp (clexdraw.core:element-group-ids
                       (clexdraw.core:document-element grouped first-id))
                      (clexdraw.core:element-group-ids
                       (clexdraw.core:document-element grouped second-id))))
      (let* ((expanded (clexdraw.core:expand-selection grouped (list first-id)))
             (moved (clexdraw.core:move-elements grouped (list first-id) 10 10)))
        (assert (member second-id expanded :test #'string=))
        (assert (= 210 (clexdraw.core:element-x
                        (clexdraw.core:document-element moved second-id))))
        (let ((ungrouped (clexdraw.core:ungroup-elements moved (list first-id second-id))))
          (assert (zerop (length (clexdraw.core:element-group-ids
                                  (clexdraw.core:document-element ungrouped first-id))))))))
    (let ((front (clexdraw.core:reorder-elements document (list first-id) :front)))
      (assert (equal label-id
                     (clexdraw.core:element-id
                      (aref (clexdraw.core:document-elements front)
                            (1- (length (clexdraw.core:document-elements front))))))))
    (assert (clexdraw.core:marquee-selection document 0 0 1000 1000))
    (assert (handler-case
                (progn (clexdraw.core:paste-elements document "not JSON") nil)
              (clexdraw.core:scene-error () t)))
    t))

(defun test-embedded-assets-and-deletion-closure ()
  (let* ((document (clexdraw.core:read-document (fixture-pathname "06-images.excalidraw")))
         (order (map 'list #'clexdraw.core:element-id (clexdraw.core:document-elements document)))
         (png-url (clexdraw.core:json-get
                   (gethash "asset-png-2x2" (clexdraw.core:document-files document)) "dataURL"))
         (jpeg-url (clexdraw.core:json-get
                    (gethash "asset-jpeg-2x2" (clexdraw.core:document-files document)) "dataURL"))
         (moved (clexdraw.core:move-elements document '("image-png") 5 7)))
    (uiop:with-temporary-file (:pathname path :stream stream :type "excalidraw")
      (close stream)
      (clexdraw.core:write-document moved path)
      (let ((reopened (clexdraw.core:read-document path)))
        (assert (equal order
                       (map 'list #'clexdraw.core:element-id
                            (clexdraw.core:document-elements reopened))))
        (assert (string= png-url
                         (clexdraw.core:json-get
                          (gethash "asset-png-2x2" (clexdraw.core:document-files reopened))
                          "dataURL")))
        (assert (string= jpeg-url
                         (clexdraw.core:json-get
                          (gethash "asset-jpeg-2x2" (clexdraw.core:document-files reopened))
                          "dataURL"))))))
  (let* ((document
           (clexdraw.core:parse-document
            (scene-source
             "[{\"id\":\"arrow-label\",\"type\":\"text\",\"containerId\":\"arrow\",\"text\":\"Edge\"},{\"id\":\"shape\",\"type\":\"rectangle\",\"x\":0,\"y\":0,\"width\":100,\"height\":100,\"boundElements\":[{\"id\":\"arrow\",\"type\":\"arrow\"}]},{\"id\":\"arrow\",\"type\":\"arrow\",\"x\":100,\"y\":50,\"width\":100,\"height\":0,\"points\":[[0,0],[100,0]],\"startBinding\":{\"elementId\":\"shape\"},\"boundElements\":[{\"id\":\"arrow-label\",\"type\":\"text\"}]}]")))
         (deleted (clexdraw.core:delete-elements document '("shape"))))
    (assert (clexdraw.core:element-deleted-p
             (clexdraw.core:document-element deleted "shape")))
    (assert (not (clexdraw.core:element-deleted-p
                  (clexdraw.core:document-element deleted "arrow"))))
    (assert (not (clexdraw.core:element-deleted-p
                  (clexdraw.core:document-element deleted "arrow-label"))))
    (assert (null (clexdraw.core:element-start-binding
                   (clexdraw.core:document-element deleted "arrow")))))
  t)

(defun test-noop-edits-and-binding-metadata ()
  (let* ((document (clexdraw.core:read-document (fixture-pathname "03-text-connectors.excalidraw")))
         (history (clexdraw.core:make-document-history document)))
    (assert (eq document (clexdraw.core:resize-element
                          document "connector-source" :se 230 250)))
    (assert (eq document (clexdraw.core:rotate-element
                          document "connector-source" 235 190)))
    (assert (eq document (clexdraw.core:ungroup-elements document '("connector-source"))))
    (assert (eq document (clexdraw.core:adjust-linear-endpoint
                          document "connector-arrow" :end 410 190
                          :target-id "connector-target")))
    (clexdraw.core:history-commit history document)
    (assert (not (clexdraw.core:history-can-undo-p history)))
    (assert (not (clexdraw.core:history-dirty-p history))))
  (let* ((document
           (clexdraw.core:parse-document
            (scene-source
             "[{\"id\":\"target\",\"type\":\"rectangle\",\"x\":200,\"y\":0,\"width\":100,\"height\":100,\"boundElements\":[{\"id\":\"arrow\",\"type\":\"arrow\"}]},{\"id\":\"arrow\",\"type\":\"arrow\",\"x\":0,\"y\":50,\"width\":200,\"height\":0,\"points\":[[0,0],[200,0]],\"endBinding\":{\"elementId\":\"target\",\"fixedPoint\":[0,0.5],\"futureBinding\":{\"kept\":true}}}]")))
         (adjusted (clexdraw.core:adjust-linear-endpoint
                    document "arrow" :end 220 50 :target-id "target")))
    (assert (clexdraw.core:json-true-p
             (clexdraw.core:json-get
              (clexdraw.core:json-get
               (clexdraw.core:element-end-binding
                (clexdraw.core:document-element adjusted "arrow")) "futureBinding") "kept"))))
  t)

(defun test-flowchart-builder ()
  (let ((document (clexdraw.core:parse-document
                   (scene-source
                    "[{\"id\":\"parent\",\"type\":\"rectangle\",\"x\":0,\"y\":0,\"width\":200,\"height\":100,\"backgroundColor\":\"#ff0000\",\"strokeWidth\":4,\"roughness\":2}]"))))
    (multiple-value-bind (built first-id last-id)
        (clexdraw.core:build-flowchart document "parent" :right 3)
      (assert last-id)
      (assert (= 7 (length (clexdraw.core:document-elements built))))
      (let ((children (loop for element across (clexdraw.core:document-elements built)
                            when (and (string= "rectangle" (clexdraw.core:element-type element))
                                      (not (equal "parent" (clexdraw.core:element-id element))))
                              collect element)))
        (assert (= 3 (length children)))
        (assert (equal first-id (clexdraw.core:element-id (first children))))
        (assert (equal '(-200 0 200)
                       (mapcar (lambda (element) (clexdraw.core:element-y element)) children)))
        (dolist (child children)
          (assert (= 300 (clexdraw.core:element-x child)))
          (assert (= 200 (clexdraw.core:element-width child)))
          (assert (= 100 (clexdraw.core:element-height child)))
          (assert (string= "#ff0000" (clexdraw.core:element-property child "backgroundColor")))
          (assert (= 4 (clexdraw.core:element-property child "strokeWidth")))
          (assert (= 2 (clexdraw.core:element-property child "roughness"))))
        (let ((arrows (loop for element across (clexdraw.core:document-elements built)
                            when (string= "arrow" (clexdraw.core:element-type element))
                              collect element)))
          (assert (= 3 (length arrows)))
          (dolist (arrow arrows)
            (assert (equal "parent"
                           (clexdraw.core:json-get
                            (clexdraw.core:element-start-binding arrow) "elementId")))
            (assert (member (clexdraw.core:json-get
                             (clexdraw.core:element-end-binding arrow) "elementId")
                            (mapcar (lambda (child) (clexdraw.core:element-id child)) children)
                            :test #'string=))))))
    (dolist (case '((:left -300 0) (:down 0 200) (:up 0 -200)))
      (destructuring-bind (direction expected-x expected-y) case
        (multiple-value-bind (built first-id last-id)
            (clexdraw.core:build-flowchart document "parent" direction 1)
          (declare (ignore last-id))
          (let ((child (clexdraw.core:document-element built first-id)))
            (assert (= expected-x (clexdraw.core:element-x child)))
            (assert (= expected-y (clexdraw.core:element-y child)))))))
    (assert (handler-case
                (progn (clexdraw.core:build-flowchart document "missing" :right 1) nil)
              (clexdraw.core:scene-error () t))))
  t)

(defun test-binding-snapping ()
  (let ((document
          (clexdraw.core:parse-document
           (scene-source
            "[{\"id\":\"target\",\"type\":\"rectangle\",\"x\":200,\"y\":0,\"width\":100,\"height\":100,\"strokeWidth\":2},{\"id\":\"arrow\",\"type\":\"arrow\",\"x\":0,\"y\":50,\"width\":180,\"height\":0,\"points\":[[0,0],[180,0]]}]"))))
    (let ((snap (clexdraw.core:snap-binding-point document 185 20)))
      (assert snap)
      (assert (eq :border (clexdraw.core:binding-snap-kind snap)))
      (assert (= 200 (clexdraw.core:binding-snap-x snap)))
      (assert (= 20 (clexdraw.core:binding-snap-y snap)))
      (assert (= 4 (length (clexdraw.core:binding-snap-midpoints snap)))))
    (let ((snap (clexdraw.core:snap-binding-point document 186 50)))
      (assert (eq :midpoint (clexdraw.core:binding-snap-kind snap)))
      (assert (= 200 (clexdraw.core:binding-snap-x snap)))
      (assert (= 50 (clexdraw.core:binding-snap-y snap))))
    (let ((snap (clexdraw.core:snap-binding-point document 250 80)))
      (assert (eq :inside (clexdraw.core:binding-snap-kind snap)))
      (assert (= 250 (clexdraw.core:binding-snap-x snap)))
      (assert (= 80 (clexdraw.core:binding-snap-y snap))))
    (assert (null (clexdraw.core:snap-binding-point document 150 50)))
    (assert (null (clexdraw.core:snap-binding-point document 180 20)))
    (assert (eq :border
                (clexdraw.core:binding-snap-kind
                 (clexdraw.core:snap-binding-point document 180 20 :zoom 1/2))))
    (let* ((snap (clexdraw.core:snap-binding-point document 186 50))
           (adjusted (clexdraw.core:adjust-linear-endpoint
                      document "arrow" :end
                      (clexdraw.core:binding-snap-x snap) (clexdraw.core:binding-snap-y snap)
                      :target-id "target" :mode "orbit"))
           (binding (clexdraw.core:element-end-binding
                     (clexdraw.core:document-element adjusted "arrow"))))
      (assert (equal "target" (clexdraw.core:json-get binding "elementId")))
      (assert (equal "orbit" (clexdraw.core:json-get binding "mode")))
      (assert-close 0 (aref (clexdraw.core:json-get binding "fixedPoint") 0))
      (assert-close 1/2 (aref (clexdraw.core:json-get binding "fixedPoint") 1))))
  (let* ((document
           (clexdraw.core:parse-document
            (scene-source
             "[{\"id\":\"target\",\"type\":\"rectangle\",\"x\":200,\"y\":0,\"width\":100,\"height\":100,\"angle\":1.5707963267948966},{\"id\":\"arrow\",\"type\":\"arrow\",\"x\":0,\"y\":0,\"width\":100,\"height\":0,\"points\":[[0,0],[100,0]]}]")))
         (snap (clexdraw.core:snap-binding-point document 250 -10)))
    (assert snap)
    (assert (eq :midpoint (clexdraw.core:binding-snap-kind snap)))
    (assert-close 250 (clexdraw.core:binding-snap-x snap))
    (assert-close 0 (clexdraw.core:binding-snap-y snap))
    (let* ((adjusted (clexdraw.core:adjust-linear-endpoint
                      document "arrow" :end
                      (clexdraw.core:binding-snap-x snap) (clexdraw.core:binding-snap-y snap)
                      :target-id "target"))
           (fixed (clexdraw.core:json-get
                   (clexdraw.core:element-end-binding
                    (clexdraw.core:document-element adjusted "arrow")) "fixedPoint")))
      (assert-close 0 (aref fixed 0))
      (assert-close 1/2 (aref fixed 1))))
  (dolist (case (list (list "diamond" 285 15 275 25)
                      (list "ellipse" 315 50 300 50)))
    (destructuring-bind (type pointer-x pointer-y expected-x expected-y) case
      (let* ((document
               (clexdraw.core:parse-document
                (scene-source
                 (format nil "[{\"id\":\"target\",\"type\":\"~A\",\"x\":200,\"y\":0,\"width\":100,\"height\":100}]"
                         type))))
             (snap (clexdraw.core:snap-binding-point document pointer-x pointer-y)))
        (assert snap)
        (assert (eq :midpoint (clexdraw.core:binding-snap-kind snap)))
        (assert-close expected-x (clexdraw.core:binding-snap-x snap))
        (assert-close expected-y (clexdraw.core:binding-snap-y snap)))))
  (let ((document (clexdraw.core:parse-document
                   (scene-source
                    "[{\"id\":\"locked\",\"type\":\"rectangle\",\"x\":200,\"y\":0,\"width\":100,\"height\":100,\"locked\":true}]"))))
    (assert (null (clexdraw.core:snap-binding-point document 200 50))))
  t)

(defun test-frame-elbow-and-bound-text-edits ()
  (let* ((document (clexdraw.core:read-document (fixture-pathname "05-frame-clipping.excalidraw")))
         (moved (clexdraw.core:move-elements document '("frame-main") 25 35)))
    (assert (= 85 (clexdraw.core:element-x
                   (clexdraw.core:document-element moved "frame-main"))))
    (assert (= 115 (clexdraw.core:element-x
                    (clexdraw.core:document-element moved "frame-contained-ellipse"))))
    (assert (= 285 (clexdraw.core:element-x
                    (clexdraw.core:document-element moved "frame-clipped-child"))))
    (assert (equal "frame-main"
                   (clexdraw.core:element-frame-id
                    (clexdraw.core:document-element moved "frame-clipped-child"))))
    (let ((copied (clexdraw.core:copy-elements document '("frame-main"))))
      (multiple-value-bind (pasted ids) (clexdraw.core:paste-elements document copied)
        (assert (= 3 (length ids)))
        (let ((frame-id (find-if (lambda (id)
                                   (equal "frame"
                                          (clexdraw.core:element-type
                                           (clexdraw.core:document-element pasted id))))
                                 ids)))
          (assert frame-id)
          (dolist (id ids)
            (let ((element (clexdraw.core:document-element pasted id)))
              (unless (equal id frame-id)
                (assert (equal frame-id (clexdraw.core:element-frame-id element))))))))))
  (let ((moved (clexdraw.core:move-elements
                (clexdraw.core:read-document (fixture-pathname "03-text-connectors.excalidraw"))
                '("connector-source-label") 10 15)))
    (assert (= 50 (clexdraw.core:element-x
                   (clexdraw.core:document-element moved "connector-source")))))
  (let ((document
          (clexdraw.core:parse-document
           (scene-source
            "[{\"id\":\"shape\",\"type\":\"rectangle\",\"x\":0,\"y\":0,\"width\":100,\"height\":100,\"boundElements\":[{\"id\":\"elbow\",\"type\":\"arrow\"}]},{\"id\":\"elbow\",\"type\":\"arrow\",\"x\":100,\"y\":50,\"width\":100,\"height\":0,\"points\":[[0,0],[100,0]],\"elbowed\":true,\"fixedSegments\":[],\"startBinding\":{\"elementId\":\"shape\"}}]"))))
    (assert (handler-case
                (progn (clexdraw.core:move-elements document '("shape") 10 10) nil)
              (clexdraw.core:scene-error () t)))
    (assert (handler-case
                (progn (clexdraw.core:adjust-linear-endpoint document "elbow" :end 250 50) nil)
              (clexdraw.core:scene-error () t)))
    (assert (handler-case
                (progn (clexdraw.core:insert-linear-point document "elbow" 1 200 50) nil)
              (clexdraw.core:scene-error () t)))
    (assert (handler-case
                (progn (clexdraw.core:reverse-arrow document "elbow") nil)
              (clexdraw.core:scene-error () t))))
  t)

(defun test-asset-collision-and-fractional-indices ()
  (let* ((source
           (clexdraw.core:parse-document
            (scene-source
             "[{\"id\":\"image\",\"type\":\"image\",\"x\":0,\"y\":0,\"width\":2,\"height\":2,\"fileId\":\"shared\"}]"
             :files "{\"shared\":{\"id\":\"shared\",\"mimeType\":\"image/png\",\"dataURL\":\"data:image/png;base64,AA==\"}}")))
         (destination
           (clexdraw.core:parse-document
            (scene-source
             "[{\"id\":\"other\",\"type\":\"image\",\"x\":50,\"y\":50,\"width\":2,\"height\":2,\"fileId\":\"shared\"}]"
             :files "{\"shared\":{\"id\":\"shared\",\"mimeType\":\"image/png\",\"dataURL\":\"data:image/png;base64,AQ==\"}}")))
         (copied (clexdraw.core:copy-elements source '("image"))))
    (multiple-value-bind (pasted ids) (clexdraw.core:paste-elements destination copied)
      (let* ((image (clexdraw.core:document-element pasted (first ids)))
             (file-id (clexdraw.core:element-file-id image)))
        (assert file-id)
        (assert (not (string= "shared" file-id)))
        (assert (string= "data:image/png;base64,AQ=="
                         (clexdraw.core:json-get
                          (gethash "shared" (clexdraw.core:document-files pasted)) "dataURL")))
        (assert (string= "data:image/png;base64,AA=="
                         (clexdraw.core:json-get
                          (gethash file-id (clexdraw.core:document-files pasted)) "dataURL"))))))
  (let* ((document (clexdraw.core:read-document (fixture-pathname "03-text-connectors.excalidraw")))
         (target-index (clexdraw.core:element-property
                        (clexdraw.core:document-element document "connector-target") "index")))
    (multiple-value-bind (created id) (clexdraw.core:create-shape document "rectangle" 700 20 50 50)
      (assert (stringp (clexdraw.core:element-property
                        (clexdraw.core:document-element created id) "index")))
      (assert (equal target-index
                     (clexdraw.core:element-property
                      (clexdraw.core:document-element created "connector-target") "index")))))
  t)

(defun test-stacking-boundaries-and-label-units ()
  (let ((document (clexdraw.core:make-blank-document))
        (first-id nil) (second-id nil))
    (multiple-value-bind (next id) (clexdraw.core:create-shape document "rectangle" 0 0 20 20)
      (setf document next first-id id))
    (multiple-value-bind (next id) (clexdraw.core:create-shape document "ellipse" 40 0 20 20)
      (setf document next second-id id))
    (let ((history (clexdraw.core:make-document-history document)))
      (clexdraw.core:history-commit history (clexdraw.core:move-elements document (list second-id) 5 5))
      (clexdraw.core:history-undo history)
      (assert (clexdraw.core:history-can-redo-p history))
      (let ((unchanged (clexdraw.core:reorder-elements document (list second-id) :front)))
        (assert (eq document unchanged))
        (clexdraw.core:history-commit history unchanged)
        (assert (clexdraw.core:history-can-redo-p history))
        (assert (not (clexdraw.core:history-dirty-p history))))
      (assert first-id)))
  (let* ((document (clexdraw.core:read-document (fixture-pathname "03-text-connectors.excalidraw")))
         (raised (clexdraw.core:reorder-elements document '("connector-source") :raise))
         (ids (map 'list #'clexdraw.core:element-id
                   (clexdraw.core:document-elements raised))))
    (assert (< (position "connector-source" ids :test #'string=)
               (position "connector-source-label" ids :test #'string=)))
    (let* ((front (clexdraw.core:reorder-elements raised '("connector-source") :front))
           (front-ids (map 'list #'clexdraw.core:element-id
                           (clexdraw.core:document-elements front))))
      (assert (< (position "connector-source" front-ids :test #'string=)
                 (position "connector-source-label" front-ids :test #'string=)))))
  t)

(defun test-index-boundaries-group-frame-and-canonical-save ()
  (assert (handler-case
              (progn (clexdraw.core::index-between "a" "a0") nil)
            (clexdraw.core:scene-error () t)))
  (let* ((document
           (clexdraw.core:parse-document
            (scene-source
             "[{\"id\":\"a\",\"type\":\"rectangle\",\"index\":\"a0\"},{\"id\":\"b\",\"type\":\"rectangle\",\"index\":\"a1\"},{\"id\":\"c\",\"type\":\"rectangle\",\"index\":\"a2\"}]")))
         (moved (clexdraw.core:reorder-elements document '("b" "c") :back)))
    (assert (equal '("b" "c" "a")
                   (map 'list #'clexdraw.core:element-id
                        (clexdraw.core:document-elements moved))))
    (dolist (id '("b" "c"))
      (assert (stringp (clexdraw.core:element-property
                        (clexdraw.core:document-element moved id) "index"))))
    (let ((indices (loop for element across (clexdraw.core:document-elements moved)
                         collect (clexdraw.core:element-property element "index"))))
      (loop for (first second) on indices while second do
        (assert (string< first second))))
    (let ((lowered (clexdraw.core:reorder-elements moved '("c") :lower)))
      (assert (equal '("c" "b" "a")
                     (map 'list #'clexdraw.core:element-id
                          (clexdraw.core:document-elements lowered))))
      (let ((indices (loop for element across (clexdraw.core:document-elements lowered)
                           collect (clexdraw.core:element-property element "index"))))
        (loop for (first second) on indices while second do
          (assert (string< first second))))))
  (let* ((document
           (clexdraw.core:parse-document
            (scene-source
             "[{\"id\":\"frame\",\"type\":\"frame\",\"x\":0,\"y\":0,\"width\":300,\"height\":200},{\"id\":\"child\",\"type\":\"rectangle\",\"x\":10,\"y\":10,\"width\":50,\"height\":50,\"frameId\":\"frame\",\"groupIds\":[\"shared\"]},{\"id\":\"outside\",\"type\":\"ellipse\",\"x\":400,\"y\":10,\"width\":50,\"height\":50,\"groupIds\":[\"shared\"]}]")))
         (moved (clexdraw.core:move-elements document '("frame") 20 30)))
    (assert (= 420 (clexdraw.core:element-x
                    (clexdraw.core:document-element moved "outside")))))
  (let* ((document (clexdraw.core:read-document (fixture-pathname "03-text-connectors.excalidraw")))
         (reordered (clexdraw.core:reorder-elements document '("connector-source-label") :back))
         (ids (map 'list #'clexdraw.core:element-id
                   (clexdraw.core:document-elements reordered))))
    (assert (< (position "connector-source" ids :test #'string=)
               (position "connector-source-label" ids :test #'string=))))
  (uiop:with-temporary-file (:pathname path :stream stream :type "excalidraw")
    (close stream)
    (let* ((directory (uiop:pathname-directory-pathname path))
           (subdirectory (merge-pathnames "sub/" directory)))
      (ensure-directories-exist subdirectory)
      (let* ((alias (merge-pathnames "sub/../canonical.excalidraw" directory))
             (saved (clexdraw.core:write-document
                     (clexdraw.core:move-elements
                      (clexdraw.core:read-document (fixture-pathname "03-text-connectors.excalidraw"))
                      '("connector-source") 1 1)
                     alias)))
        (assert (equal (truename alias) (clexdraw.core:document-pathname saved))))))
  t)

(defun run-editing-tests ()
  (test-create-and-round-trip)
  (test-preserving-save-and-failed-save)
  (test-relationship-edits-and-history)
  (test-resize-restyle-endpoint-and-delete)
  (test-label-clipboard-group-and-stacking)
  (test-embedded-assets-and-deletion-closure)
  (test-noop-edits-and-binding-metadata)
  (test-flowchart-builder)
  (test-binding-snapping)
  (test-frame-elbow-and-bound-text-edits)
  (test-asset-collision-and-fractional-indices)
  (test-stacking-boundaries-and-label-units)
  (test-index-boundaries-group-frame-and-canonical-save)
  t)
