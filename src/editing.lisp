(in-package #:clexdraw.core)

(defvar *id-counter* 0)

(defun current-milliseconds ()
  (floor (* 1000 (get-universal-time))))

(defun fresh-element-id (&optional (prefix "element"))
  (format nil "~A-~36R-~36R-~36R" prefix (current-milliseconds)
          (incf *id-counter*) (random #x7fffffff)))

(defun fresh-version-nonce ()
  (1+ (random #x7ffffffe)))

(defun json-object (&rest pairs)
  (let ((object (make-hash-table :test #'equal)))
    (loop for (key value) on pairs by #'cddr do
      (setf (gethash key object) value))
    object))

(defun copy-json (value)
  (cond
    ((hash-table-p value)
     (let ((copy (make-hash-table :test (hash-table-test value))))
       (maphash (lambda (key item)
                  (setf (gethash (copy-json key) copy) (copy-json item)))
                value)
       copy))
    ((stringp value) (copy-seq value))
    ((vectorp value)
     (let ((copy (make-array (length value))))
       (loop for item across value for index from 0 do
         (setf (aref copy index) (copy-json item)))
       copy))
    ((consp value) (cons (copy-json (car value)) (copy-json (cdr value))))
    (t value)))

(defun serialize-root (root)
  (with-output-to-string (stream)
    (yason:encode root stream)))

(defun serialize-document (document)
  (serialize-root (document-root document)))

(defun document-with-pathname (document pathname)
  (parse-document (serialize-document document) :pathname pathname))

(defun root-elements (root)
  (let ((elements (json-get root "elements" #())))
    (if (vectorp elements) elements #())))

(defun root-record (root id)
  (loop for record across (root-elements root)
        when (and (hash-table-p record) (equal (json-get record "id") id))
          return record))

(defun root-record-map (root)
  (let ((records (make-hash-table :test #'equal)))
    (loop for record across (root-elements root) do
      (when (and (hash-table-p record) (stringp (json-get record "id")))
        (setf (gethash (json-get record "id") records) record)))
    records))

(defun record-active-p (record)
  (not (json-true-p (json-get record "isDeleted" 'yason:false))))

(defun record-scene-element (record &optional (ordinal 0))
  (make-scene-element record ordinal))

(defun record-x (record)
  (finite-number (json-get record "x" 0) 0))

(defun record-y (record)
  (finite-number (json-get record "y" 0) 0))

(defun set-record-position (record x y)
  (let ((changed nil))
    (unless (eql (json-get record "x" +json-missing+) +json-missing+)
      (unless (= (record-x record) x) (setf changed t)))
    (when (eq (json-get record "x" +json-missing+) +json-missing+)
      (setf changed t))
    (unless (eql (json-get record "y" +json-missing+) +json-missing+)
      (unless (= (record-y record) y) (setf changed t)))
    (when (eq (json-get record "y" +json-missing+) +json-missing+)
      (setf changed t))
    (setf (gethash "x" record) x (gethash "y" record) y)
    changed))

(defun set-json-property (record key value)
  (multiple-value-bind (old present) (gethash key record)
    (unless (and present (equalp old value))
      (setf (gethash key record) value)
      t)))

(defun touch-record (record)
  (setf (gethash "version" record)
        (1+ (max 0 (floor (finite-number (json-get record "version" 1) 1))))
        (gethash "versionNonce" record) (fresh-version-nonce)
        (gethash "updated" record) (current-milliseconds))
  record)

(defun edit-document-root (document function)
  (let ((root (copy-json (document-root document))))
    (funcall function root)
    (if (equalp (document-root document) root)
        document
        (parse-document (serialize-root root) :pathname (document-pathname document)))))

(defun require-element (document id &key editable)
  (let ((element (document-element document id)))
    (unless (and element (not (element-deleted-p element)))
      (scene-error (document-pathname document) "Element ~A is not available." id))
    (when (and editable (not (element-supported-p element)))
      (scene-error (document-pathname document)
                   "~A ~A is opaque and cannot be edited safely."
                   (element-type element) id))
    (when (and editable (json-true-p (element-property element "locked" 'yason:false)))
      (scene-error (document-pathname document) "Element ~A is locked." id))
    element))

(defun require-ids (document ids &key editable)
  (let ((unique nil))
    (dolist (id ids)
      (when (and (stringp id) (not (member id unique :test #'string=)))
        (require-element document id :editable editable)
        (push id unique)))
    (nreverse unique)))

(defun expand-selection (document ids)
  (let* ((ids (require-ids document ids))
         (selected (make-hash-table :test #'equal))
         (groups (make-hash-table :test #'equal)))
    (dolist (id ids) (setf (gethash id selected) t))
    (loop for changed = nil do
      (loop for element across (document-elements document) do
        (when (gethash (element-id element) selected)
          (loop for group across (element-group-ids element) do
            (when (and (stringp group) (not (gethash group groups)))
              (setf (gethash group groups) t changed t)))))
      (loop for element across (document-elements document) do
        (unless (gethash (element-id element) selected)
          (loop for group across (element-group-ids element)
                when (and (stringp group) (gethash group groups))
                  do (setf (gethash (element-id element) selected) t changed t)
                     (return))))
      while changed)
    (loop for element across (document-elements document)
          when (gethash (element-id element) selected)
            collect (element-id element))))

(defun id-set (ids)
  (let ((set (make-hash-table :test #'equal)))
    (dolist (id ids set) (setf (gethash id set) t))))

(defun bound-label-id (element)
  (if (string= (element-type element) "text")
      (element-id element)
      (loop for binding across (element-bound-elements element)
            when (and (hash-table-p binding)
                      (equal (json-get binding "type") "text")
                      (stringp (json-get binding "id")))
              return (json-get binding "id"))))

(defun bound-label (document element)
  (let* ((id (bound-label-id element))
         (label (and id (document-element document id))))
    (and label (not (element-deleted-p label)) label)))

(defun add-bound-reference (record id type)
  (let* ((old (json-get record "boundElements" #()))
         (bindings (cond ((vectorp old) old)
                         ((listp old) (coerce old 'vector))
                         (t #()))))
    (unless (loop for binding across bindings
                  thereis (and (hash-table-p binding)
                               (equal (json-get binding "id") id)
                               (equal (json-get binding "type") type)))
      (setf (gethash "boundElements" record)
            (concatenate 'vector bindings
                         (vector (json-object "id" id "type" type))))
      t)))

(defun remove-bound-reference (record id &optional type)
  (let ((bindings (json-get record "boundElements" #())))
    (when (or (vectorp bindings) (listp bindings))
      (let ((kept (remove-if (lambda (binding)
                               (and (hash-table-p binding)
                                    (equal (json-get binding "id") id)
                                    (or (null type)
                                        (equal (json-get binding "type") type))))
                             bindings)))
        (unless (= (length kept) (length bindings))
          (setf (gethash "boundElements" record) (coerce kept 'vector))
          t)))))

(defun binding-key (which)
  (if (eq which :start) "startBinding" "endBinding"))

(defun binding-target-id (record which)
  (let ((binding (json-get record (binding-key which))))
    (and (hash-table-p binding) (json-get binding "elementId"))))

(defun detach-arrow-binding (root arrow which)
  (let* ((key (binding-key which))
         (binding (json-get arrow key))
         (target-id (and (hash-table-p binding) (json-get binding "elementId"))))
    (when target-id
      (let ((target (root-record root target-id))
            (other-target (binding-target-id arrow (if (eq which :start) :end :start))))
        (unless (equal target-id other-target)
          (when (and target (remove-bound-reference target (json-get arrow "id")
                                                    (json-get arrow "type" "arrow")))
            (touch-record target)))))
    (when binding
      (setf (gethash key arrow) :null)
      t)))

(defun linear-absolute-points (element)
  (let* ((points (element-points element))
         (result (make-array (length points)))
         (x (element-x element))
         (y (element-y element)))
    (loop for point across points for index from 0 do
      (setf (aref result index) (vector (+ x (aref point 0))
                                        (+ y (aref point 1)))))
    result))

(defun write-linear-points (record points)
  (let* ((count (length points))
         (first (and (plusp count) (aref points 0)))
         (left (if first (aref first 0) 0))
         (top (if first (aref first 1) 0))
         (right left) (bottom top))
    (loop for point across points do
      (setf left (min left (aref point 0)) top (min top (aref point 1))
            right (max right (aref point 0)) bottom (max bottom (aref point 1))))
    (let ((local (make-array count)))
      (loop for point across points for index from 0 do
        (setf (aref local index)
              (vector (- (aref point 0) left) (- (aref point 1) top))))
      (setf (gethash "x" record) left (gethash "y" record) top
            (gethash "width" record) (- right left)
            (gethash "height" record) (- bottom top)
            (gethash "points" record) local)))
  record)

(defun container-center (record)
  (let* ((element (record-scene-element record))
         (type (element-type element)))
    (if (member type '("line" "arrow") :test #'string=)
        (let ((points (linear-absolute-points element)))
          (if (plusp (length points))
              (let ((first (aref points 0)) (last (aref points (1- (length points)))))
                (values (/ (+ (aref first 0) (aref last 0)) 2)
                        (/ (+ (aref first 1) (aref last 1)) 2)))
              (values (element-x element) (element-y element))))
        (values (+ (element-x element) (/ (element-width element) 2))
                (+ (element-y element) (/ (element-height element) 2))))))

(defun update-bound-labels (root container-ids)
  (let ((records (root-record-map root))
        (containers (id-set container-ids)))
    (loop for label across (root-elements root) do
      (when (and (hash-table-p label)
                 (equal (json-get label "type") "text")
                 (record-active-p label)
                 (gethash (json-get label "containerId") containers))
        (let ((container (gethash (json-get label "containerId") records)))
          (when (and container (record-active-p container))
            (multiple-value-bind (cx cy) (container-center container)
              (let* ((element (record-scene-element label))
                     (x (- cx (/ (element-width element) 2)))
                     (y (- cy (/ (element-height element) 2))))
                (when (set-record-position label x y)
                  (touch-record label))))))))))

(defun expand-frame-selection (document ids)
  (let ((selected (id-set ids)))
    (loop
      (let ((before (hash-table-count selected)))
        (loop for element across (document-elements document) do
          (when (and (element-frame-id element)
                     (gethash (element-frame-id element) selected))
            (setf (gethash (element-id element) selected) t)))
        (when (= before (hash-table-count selected))
          (return))))
    (loop for element across (document-elements document)
          when (gethash (element-id element) selected)
            collect (element-id element))))

(defun expand-group-frame-selection (document ids)
  (let ((expanded (expand-selection document ids)))
    (loop
      (let ((before (length expanded)))
        (setf expanded (expand-frame-selection document (expand-selection document expanded)))
        (when (= before (length expanded))
          (return expanded))))))

(defun redirect-bound-text-move (document ids)
  (let ((redirected nil))
    (dolist (id (require-ids document ids :editable t))
      (let* ((element (document-element document id))
             (target (if (and (string= (element-type element) "text")
                              (element-container-id element))
                         (element-container-id element)
                         id)))
        (require-element document target :editable t)
        (pushnew target redirected :test #'string=)))
    (nreverse redirected)))

(defun elbow-element-p (element)
  (or (json-true-p (element-property element "elbowed" 'yason:false))
       (let ((segments (element-property element "fixedSegments")))
         (and segments (not (json-null-p segments))))))

(defun ensure-no-elbow-edits (document ids)
  (let ((selected (id-set ids)))
    (loop for element across (document-elements document) do
      (when (and (member (element-type element) '("line" "arrow") :test #'string=)
                 (elbow-element-p element)
                 (or (gethash (element-id element) selected)
                     (and (element-start-binding element)
                          (gethash (json-get (element-start-binding element) "elementId") selected))
                     (and (element-end-binding element)
                          (gethash (json-get (element-end-binding element) "elementId") selected))))
        (scene-error (document-pathname document)
                     "Elbow connector ~A cannot be changed safely; convert it to a simple connector first."
                     (element-id element))))))

(defun move-elements (document ids dx dy)
  (unless (and (realp dx) (realp dy))
    (scene-error (document-pathname document) "A move requires finite numeric offsets."))
  (let ((ids (expand-group-frame-selection
              document (redirect-bound-text-move document ids))))
    (if (or (null ids) (and (zerop dx) (zerop dy)))
        document
        (let ((selected (id-set ids)))
          (ensure-no-elbow-edits document ids)
          (edit-document-root
           document
           (lambda (root)
             (let ((changed-containers (copy-list ids)))
               (loop for id in ids do
                 (let ((record (root-record root id)))
                   (when record
                     (set-record-position record (+ (record-x record) dx)
                                          (+ (record-y record) dy))
                     (touch-record record)
                     (when (member (json-get record "type") '("line" "arrow") :test #'equal)
                       (dolist (which '(:start :end))
                         (let ((target (binding-target-id record which)))
                           (when (and target (not (gethash target selected)))
                             (detach-arrow-binding root record which))))))))
               (loop for record across (root-elements root) do
                 (when (and (hash-table-p record)
                            (member (json-get record "type") '("line" "arrow") :test #'equal)
                            (record-active-p record)
                            (not (gethash (json-get record "id") selected)))
                   (let* ((id (json-get record "id"))
                          (start-target (binding-target-id record :start))
                          (end-target (binding-target-id record :end))
                          (move-start (and start-target (gethash start-target selected)))
                          (move-end (and end-target (gethash end-target selected))))
                     (when (or move-start move-end)
                       (let ((points (linear-absolute-points (record-scene-element record))))
                         (when move-start
                           (incf (aref (aref points 0) 0) dx)
                           (incf (aref (aref points 0) 1) dy))
                         (when move-end
                           (let ((last (aref points (1- (length points)))))
                             (incf (aref last 0) dx) (incf (aref last 1) dy)))
                         (write-linear-points record points)
                         (touch-record record)
                         (pushnew id changed-containers :test #'string=))))))
               (update-bound-labels root changed-containers))))))))

(defun binding-ratios (binding element point)
  (let ((fixed (and (hash-table-p binding) (json-get binding "fixedPoint"))))
    (if (and (or (vectorp fixed) (listp fixed))
             (= (length fixed) 2)
             (realp (elt fixed 0)) (realp (elt fixed 1)))
        (values (max 0 (min 1 (elt fixed 0))) (max 0 (min 1 (elt fixed 1))))
        (values (max 0 (min 1 (/ (- (aref point 0) (element-x element))
                                 (max 1 (element-width element)))))
                (max 0 (min 1 (/ (- (aref point 1) (element-y element))
                                 (max 1 (element-height element)))))))))

(defun rotate-around (x y cx cy angle)
  (if (zerop angle) (values x y) (rotate-point x y cx cy angle)))

(defun resize-bound-arrows (root original-element new-x new-y new-width new-height changed)
  (let ((target-id (element-id original-element))
        (old-points nil))
    (loop for record across (root-elements root) do
      (when (and (hash-table-p record)
                 (member (json-get record "type") '("line" "arrow") :test #'equal)
                 (record-active-p record))
        (let ((points nil))
          (dolist (which '(:start :end))
            (let ((binding (json-get record (binding-key which))))
              (when (and (hash-table-p binding)
                         (equal (json-get binding "elementId") target-id))
                (unless points
                  (setf points (linear-absolute-points (record-scene-element record))
                        old-points (copy-json points)))
                (let* ((index (if (eq which :start) 0 (1- (length points))))
                       (old-point (aref old-points index)))
                  (multiple-value-bind (fx fy)
                      (binding-ratios binding original-element old-point)
                    (let ((x (+ new-x (* fx new-width)))
                          (y (+ new-y (* fy new-height))))
                      (multiple-value-bind (rx ry)
                          (rotate-around x y (+ new-x (/ new-width 2))
                                         (+ new-y (/ new-height 2))
                                         (element-angle original-element))
                        (setf (aref points index) (vector rx ry)))))))))
          (when points
            (write-linear-points record points)
            (touch-record record)
            (pushnew (json-get record "id") changed :test #'string=))))))
  changed)

(defun resize-element (document id handle x y &key shift)
  (declare (ignore shift))
  (unless (member handle '(:nw :ne :sw :se :n :s :e :w))
    (scene-error (document-pathname document) "Unknown resize handle ~S." handle))
  (let ((element (require-element document id :editable t)))
    (ensure-no-elbow-edits document (list id))
    (when (member (element-type element) '("line" "arrow" "freedraw" "text") :test #'string=)
      (scene-error (document-pathname document)
                   "Use endpoint handles for linear elements; text is resized through its content."))
    (multiple-value-bind (cx cy) (values (+ (element-x element) (/ (element-width element) 2))
                                         (+ (element-y element) (/ (element-height element) 2)))
      (multiple-value-bind (local-x local-y)
          (rotate-around x y cx cy (- (element-angle element)))
        (let ((left (element-x element)) (top (element-y element))
              (right (+ (element-x element) (element-width element)))
              (bottom (+ (element-y element) (element-height element))))
          (when (member handle '(:nw :sw :w)) (setf left (min local-x (- right 1))))
          (when (member handle '(:ne :se :e)) (setf right (max local-x (+ left 1))))
          (when (member handle '(:nw :ne :n)) (setf top (min local-y (- bottom 1))))
          (when (member handle '(:sw :se :s)) (setf bottom (max local-y (+ top 1))))
          (let* ((width (- right left)) (height (- bottom top))
                 (local-cx (/ (+ left right) 2)) (local-cy (/ (+ top bottom) 2)))
            (multiple-value-bind (new-cx new-cy)
                (rotate-around local-cx local-cy cx cy (element-angle element))
              (let ((new-x (- new-cx (/ width 2))) (new-y (- new-cy (/ height 2))))
                (when (and (= new-x (element-x element)) (= new-y (element-y element))
                           (= width (element-width element)) (= height (element-height element)))
                  (return-from resize-element document))
                (edit-document-root
                 document
                 (lambda (root)
                   (let ((record (root-record root id)))
                     (setf (gethash "x" record) new-x (gethash "y" record) new-y
                           (gethash "width" record) width (gethash "height" record) height)
                     (touch-record record)
                     (let ((changed (resize-bound-arrows root element new-x new-y width height (list id))))
                       (update-bound-labels root changed)))))))))))))

(defun rotate-element (document id x y &key snap reference-angle)
  (let ((element (require-element document id :editable t)))
    (ensure-no-elbow-edits document (list id))
    (when (member (element-type element) '("line" "arrow" "freedraw") :test #'string=)
      (scene-error (document-pathname document) "This element does not have a rotation handle."))
    (let* ((cx (+ (element-x element) (/ (element-width element) 2)))
           (cy (+ (element-y element) (/ (element-height element) 2)))
           (pointer-angle (atan (- y cy) (- x cx)))
           (unsnapped-angle (if reference-angle
                                (+ (element-angle element) (- pointer-angle reference-angle))
                                pointer-angle))
           (unsnapped-delta (- unsnapped-angle (element-angle element)))
           (angle (if snap (* (/ pi 12) (round unsnapped-angle (/ pi 12))) unsnapped-angle))
           (delta (- angle (element-angle element))))
      (when (zerop unsnapped-delta)
        (return-from rotate-element document))
      (edit-document-root
       document
       (lambda (root)
         (let ((record (root-record root id)))
           (setf (gethash "angle" record) angle)
           (touch-record record))
         (let ((changed (list id)))
           (loop for record across (root-elements root) do
             (when (and (hash-table-p record)
                        (member (json-get record "type") '("line" "arrow") :test #'equal)
                        (record-active-p record))
               (let ((points (linear-absolute-points (record-scene-element record)))
                     (changed-point nil))
                 (dolist (which '(:start :end))
                   (when (equal (binding-target-id record which) id)
                     (let* ((index (if (eq which :start) 0 (1- (length points))))
                            (point (aref points index)))
                       (multiple-value-bind (rx ry)
                           (rotate-around (aref point 0) (aref point 1) cx cy delta)
                         (setf (aref point 0) rx (aref point 1) ry changed-point t)))))
                 (when changed-point
                   (write-linear-points record points)
                   (touch-record record)
                   (pushnew (json-get record "id") changed :test #'string=)))))
           (update-bound-labels root changed)))))))

(defun bindable-record-p (record)
  (and record (record-active-p record)
       (member (json-get record "type")
               '("rectangle" "diamond" "ellipse" "image") :test #'equal)))

(defun set-arrow-binding (root arrow which target-id x y &key (mode "orbit"))
  (let* ((key (binding-key which))
         (old-binding (json-get arrow key))
         (old-target (binding-target-id arrow which)))
    (when old-target (detach-arrow-binding root arrow which))
    (if (and target-id (bindable-record-p (root-record root target-id)))
        (let* ((target (root-record root target-id))
               (element (record-scene-element target))
               (binding (if (and (equal old-target target-id) (hash-table-p old-binding))
                            old-binding
                            (json-object))))
          (multiple-value-bind (local-x local-y)
              (rotate-around x y
                             (+ (element-x element) (/ (element-width element) 2))
                             (+ (element-y element) (/ (element-height element) 2))
                             (- (element-angle element)))
            (let ((fx (max 0 (min 1 (/ (- local-x (element-x element))
                                       (max 1 (element-width element))))))
                  (fy (max 0 (min 1 (/ (- local-y (element-y element))
                                       (max 1 (element-height element)))))))
              (setf (gethash "elementId" binding) target-id
                    (gethash "fixedPoint" binding) (vector fx fy)
                    (gethash "mode" binding) mode
                    (gethash key arrow) binding)))
          (add-bound-reference target (json-get arrow "id") (json-get arrow "type" "arrow"))
          (touch-record target)
          t)
        (progn
          (setf (gethash key arrow) :null)
          (and old-target t)))))

(defun adjust-linear-endpoint (document id which x y &key target-id (mode "orbit"))
  (unless (member which '(:start :end))
    (scene-error (document-pathname document) "Choose the start or end endpoint."))
  (let ((element (require-element document id :editable t)))
    (unless (member (element-type element) '("line" "arrow") :test #'string=)
      (scene-error (document-pathname document) "Element ~A has no adjustable endpoints." id))
    (ensure-no-elbow-edits document (list id))
    (when (and target-id (not (bindable-record-p (element-source (require-element document target-id)))))
      (scene-error (document-pathname document) "Element ~A cannot bind an endpoint." target-id))
    (let* ((points (element-absolute-points element))
           (point (aref points (if (eq which :start) 0 (1- (length points)))))
           (old-target (binding-target-id (element-source element) which)))
      (when (and (= x (aref point 0)) (= y (aref point 1))
                 (equal target-id old-target))
        (return-from adjust-linear-endpoint document)))
    (edit-document-root
     document
     (lambda (root)
       (let* ((record (root-record root id))
              (points (linear-absolute-points element))
              (cx (+ (element-x element) (/ (element-width element) 2)))
              (cy (+ (element-y element) (/ (element-height element) 2))))
         (multiple-value-bind (local-x local-y)
             (rotate-around x y cx cy (- (element-angle element)))
           (setf (aref points (if (eq which :start) 0 (1- (length points))))
                 (vector local-x local-y)))
         (write-linear-points record points)
         (set-arrow-binding root record which target-id x y :mode mode)
         (touch-record record)
         (update-bound-labels root (list id)))))))

(defun adjust-linear-point (document id index x y &key target-id (mode "orbit"))
  (let ((element (require-element document id :editable t)))
    (unless (member (element-type element) '("line" "arrow") :test #'string=)
      (scene-error (document-pathname document) "Element ~A has no editable points." id))
    (ensure-no-elbow-edits document (list id))
    (let ((points (element-absolute-points element)))
      (unless (and (integerp index) (<= 0 index) (< index (length points)))
        (scene-error (document-pathname document) "Invalid point index ~S for element ~A." index id))
      (cond
        ((= index 0)
         (adjust-linear-endpoint document id :start x y :target-id target-id :mode mode))
        ((= index (1- (length points)))
         (adjust-linear-endpoint document id :end x y :target-id target-id :mode mode))
        (target-id
         (scene-error (document-pathname document) "Only endpoints can bind to elements."))
        ((and (= x (aref (aref points index) 0)) (= y (aref (aref points index) 1)))
         document)
        (t
         (edit-document-root
          document
          (lambda (root)
            (let* ((record (root-record root id))
                   (local-points (linear-absolute-points element))
                   (cx (+ (element-x element) (/ (element-width element) 2)))
                   (cy (+ (element-y element) (/ (element-height element) 2))))
              (multiple-value-bind (local-x local-y)
                  (rotate-around x y cx cy (- (element-angle element)))
                (setf (aref local-points index) (vector local-x local-y)))
              (write-linear-points record local-points)
              (touch-record record)
              (update-bound-labels root (list id))))))))))

(defun insert-linear-point (document id index x y)
  (let ((element (require-element document id :editable t)))
    (unless (member (element-type element) '("line" "arrow") :test #'string=)
      (scene-error (document-pathname document) "Element ~A has no editable points." id))
    (ensure-no-elbow-edits document (list id))
    (let ((count (length (element-points element))))
      (unless (and (integerp index) (<= 1 index) (< index count))
        (scene-error (document-pathname document) "Invalid insertion index ~S for element ~A." index id))
      (edit-document-root
       document
       (lambda (root)
         (let* ((record (root-record root id))
                (points (linear-absolute-points element))
                (inserted (make-array (1+ count)))
                (cx (+ (element-x element) (/ (element-width element) 2)))
                (cy (+ (element-y element) (/ (element-height element) 2))))
           (multiple-value-bind (local-x local-y)
               (rotate-around x y cx cy (- (element-angle element)))
             (replace inserted points :end1 index)
             (setf (aref inserted index) (vector local-x local-y))
             (replace inserted points :start1 (1+ index) :start2 index)
             (write-linear-points record inserted))
           (touch-record record)
           (update-bound-labels root (list id))))))))

(defun reverse-arrow (document id)
  (let ((element (require-element document id :editable t)))
    (unless (string= (element-type element) "arrow")
      (scene-error (document-pathname document) "Element ~A is not an arrow." id))
    (ensure-no-elbow-edits document (list id))
    (edit-document-root
     document
     (lambda (root)
       (let ((record (root-record root id)))
         (setf (gethash "points" record) (reverse (copy-json (json-get record "points" #()))))
         (rotatef (gethash "startBinding" record) (gethash "endBinding" record))
         (rotatef (gethash "startArrowhead" record) (gethash "endArrowhead" record))
         (touch-record record)
         (update-bound-labels root (list id)))))))

(defun text-lines (text)
  (let ((lines nil) (start 0))
    (loop for position = (position #\Newline text :start start) do
      (push (subseq text start position) lines)
      (if position (setf start (1+ position)) (return)))
    (nreverse lines)))

(defun text-dimensions (text font-size)
  (let ((lines (text-lines text)))
    (values (max 1 (ceiling (* font-size 3/5
                               (loop for line in lines maximize (length line) into width
                                     finally (return (max 1 width))))))
            (max 1 (ceiling (* font-size 5/4 (max 1 (length lines))))))))

(defun update-text-record (record text)
  (let* ((font-size (finite-number (json-get record "fontSize" 20) 20))
         (font-size (if (plusp font-size) font-size 20)))
    (multiple-value-bind (width height) (text-dimensions text font-size)
      (let ((changed nil))
        (dolist (pair (list (cons "text" text) (cons "originalText" text)
                            (cons "width" width) (cons "height" height)
                            (cons "autoResize" 'yason:true)))
          (when (set-json-property record (car pair) (cdr pair))
            (setf changed t)))
        (when changed (touch-record record))
        changed))))

(defun set-element-label (document id text)
  (check-type text string)
  (let* ((element (require-element document id :editable t))
         (label (bound-label document element)))
    (cond
      (label
       (let ((next
               (edit-document-root
                document
                (lambda (root)
                  (let ((record (root-record root (element-id label))))
                    (update-text-record record text)
                    (update-bound-labels root (list (element-id element))))))))
         (values next (element-id label))))
      ((string= (element-type element) "text")
       document)
      (t
       (let* ((label-id (fresh-element-id "text"))
              (font-size 20))
         (multiple-value-bind (width height) (text-dimensions text font-size)
           (let* ((cx (+ (element-x element) (/ (element-width element) 2)))
                  (cy (+ (element-y element) (/ (element-height element) 2)))
                  (record (new-element-record "text" label-id
                                              (- cx (/ width 2)) (- cy (/ height 2))
                                              width height :text text)))
             (setf (gethash "containerId" record) id
                   (gethash "textAlign" record) "center"
                   (gethash "verticalAlign" record) "middle"
                   (gethash "strokeColor" record)
                   (element-property element "strokeColor" "#1e1e1e"))
             (let ((next
                     (edit-document-root
                      document
                      (lambda (root)
                        (append-root-record root record)
                        (let ((container (root-record root id)))
                          (add-bound-reference container label-id "text")
                          (touch-record container))
                        (update-bound-labels root (list id))))))
               (values next label-id)))))))))

(defun new-element-record (type id x y width height &key text style)
  (let* ((now (current-milliseconds))
         (shape-p (member type '("rectangle" "diamond" "ellipse") :test #'equal))
         (text-p (string= type "text"))
         (linear-p (member type '("line" "arrow") :test #'equal))
         (record (json-object
                  "id" id "type" type "x" x "y" y "width" width "height" height
                  "angle" 0 "strokeColor" "#1e1e1e" "backgroundColor" "transparent"
                  "fillStyle" "solid" "strokeWidth" 2 "strokeStyle" "solid"
                  "roughness" 1 "opacity" 100 "groupIds" #() "frameId" :null
                  "index" :null "roundness" (if shape-p (json-object "type" 3) :null)
                  "seed" (fresh-version-nonce) "version" 1
                  "versionNonce" (fresh-version-nonce) "isDeleted" 'yason:false
                  "boundElements" #() "updated" now "created" now "link" :null
                  "locked" 'yason:false)))
    (when text-p
      (setf (gethash "fontSize" record) 20 (gethash "fontFamily" record) 5
            (gethash "text" record) (or text "")
            (gethash "originalText" record) (or text "")
            (gethash "textAlign" record) "left" (gethash "verticalAlign" record) "top"
            (gethash "containerId" record) :null (gethash "autoResize" record) 'yason:true
            (gethash "lineHeight" record) 5/4 (gethash "labelPosition" record) :null))
    (when linear-p
      (setf (gethash "points" record) #(#(0 0) #(100 0))
            (gethash "startBinding" record) :null (gethash "endBinding" record) :null
            (gethash "startArrowhead" record) :null
            (gethash "endArrowhead" record) (if (string= type "arrow") "arrow" :null)
            (gethash "elbowed" record) 'yason:false))
    (when (string= type "freedraw")
      (setf (gethash "points" record) #() (gethash "pressures" record) #()
            (gethash "simulatePressure" record) 'yason:false))
    (when (member type '("frame" "magicframe") :test #'equal)
      (setf (gethash "name" record) "Frame"))
    (dolist (pair style record)
      (setf (gethash (car pair) record) (cdr pair)))))

(defparameter +fractional-digits+ "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz")

(defun fractional-error (control &rest arguments)
  (apply #'scene-error nil control arguments))

(defun fractional-integer-length (head)
  (cond
    ((char<= #\a head #\z) (+ 2 (- (char-code head) (char-code #\a))))
    ((char<= #\A head #\Z) (+ 2 (- (char-code #\Z) (char-code head))))
    (t (fractional-error "Invalid order key head ~S." head))))

(defun fractional-integer-part (key)
  (let ((length (fractional-integer-length (char key 0))))
    (when (> length (length key))
      (fractional-error "Invalid order key ~S." key))
    (subseq key 0 length)))

(defun validate-fractional-key (key)
  (when (or (not (stringp key)) (zerop (length key))
            (string= key "A00000000000000000000000000")
            (notevery (lambda (character) (position character +fractional-digits+)) key))
    (fractional-error "Invalid order key ~S." key))
  (let* ((integer (fractional-integer-part key))
         (fraction (subseq key (length integer))))
    (when (and (plusp (length fraction))
               (char= (char fraction (1- (length fraction))) #\0))
      (fractional-error "Order key ~S has a trailing zero." key)))
  key)

(defun fractional-digit (character)
  (or (position character +fractional-digits+)
      (fractional-error "Invalid fractional digit ~S." character)))

(defun fractional-midpoint (a b)
  (when (or (and (plusp (length a)) (char= (char a (1- (length a))) #\0))
            (and b (plusp (length b)) (char= (char b (1- (length b))) #\0)))
    (fractional-error "Midpoint endpoint has a trailing zero."))
  (when b
    (let ((prefix-length 0))
      (loop while (and (< prefix-length (length b))
                       (eql (if (< prefix-length (length a)) (char a prefix-length) #\0)
                            (char b prefix-length)))
            do (incf prefix-length))
      (when (plusp prefix-length)
        (return-from fractional-midpoint
          (concatenate 'string (subseq b 0 prefix-length)
                       (fractional-midpoint (subseq a (min prefix-length (length a)))
                                            (subseq b prefix-length)))))))
  (let ((digit-a (if (plusp (length a)) (fractional-digit (char a 0)) 0))
        (digit-b (if b (fractional-digit (char b 0)) (length +fractional-digits+))))
    (cond
      ((> (- digit-b digit-a) 1)
       (string (char +fractional-digits+ (floor (+ digit-a digit-b 1) 2))))
      ((and b (> (length b) 1)) (subseq b 0 1))
      (t
       (concatenate 'string (string (char +fractional-digits+ digit-a))
                    (fractional-midpoint (subseq a 1) nil))))))

(defun increment-fractional-integer (integer)
  (let ((expected (fractional-integer-length (char integer 0))))
    (unless (= expected (length integer))
      (fractional-error "Invalid integer part ~S." integer)))
  (let ((head (char integer 0))
        (digits (coerce (subseq integer 1) 'list))
        (carry t))
    (loop for index downfrom (1- (length digits)) to 0 while carry do
      (let ((next (1+ (fractional-digit (nth index digits)))))
        (if (= next (length +fractional-digits+))
            (setf (nth index digits) #\0)
            (setf (nth index digits) (char +fractional-digits+ next) carry nil))))
    (cond
      ((and carry (char= head #\Z)) "a0")
      ((and carry (char= head #\z)) nil)
      (carry
       (let ((next-head (code-char (1+ (char-code head)))))
         (if (char> next-head #\a)
             (setf digits (append digits (list #\0)))
             (setf digits (butlast digits)))
         (coerce (cons next-head digits) 'string)))
      (t (coerce (cons head digits) 'string)))))

(defun decrement-fractional-integer (integer)
  (let ((expected (fractional-integer-length (char integer 0))))
    (unless (= expected (length integer))
      (fractional-error "Invalid integer part ~S." integer)))
  (let ((head (char integer 0))
        (digits (coerce (subseq integer 1) 'list))
        (borrow t))
    (loop for index downfrom (1- (length digits)) to 0 while borrow do
      (let ((next (1- (fractional-digit (nth index digits)))))
        (if (minusp next)
            (setf (nth index digits) #\z)
            (setf (nth index digits) (char +fractional-digits+ next) borrow nil))))
    (cond
      ((and borrow (char= head #\a)) "Zz")
      ((and borrow (char= head #\A)) nil)
      (borrow
       (let ((next-head (code-char (1- (char-code head)))))
         (if (char< next-head #\Z)
             (setf digits (append digits (list #\z)))
             (setf digits (butlast digits)))
         (coerce (cons next-head digits) 'string)))
      (t (coerce (cons head digits) 'string)))))

(defun generate-key-between (lower upper)
  (setf lower (and (stringp lower) lower)
        upper (and (stringp upper) upper))
  (when lower (validate-fractional-key lower))
  (when upper (validate-fractional-key upper))
  (when (and lower upper (string>= lower upper))
    (fractional-error "Order key ~S is not below ~S." lower upper))
  (cond
    ((and (null lower) (null upper)) "a0")
    ((null lower)
     (let* ((integer (fractional-integer-part upper))
            (fraction (subseq upper (length integer))))
       (cond
         ((string= integer "A00000000000000000000000000")
          (concatenate 'string integer (fractional-midpoint "" fraction)))
         ((string< integer upper) integer)
         (t (or (decrement-fractional-integer integer)
                (fractional-error "Cannot decrement order key ~S." upper))))))
    ((null upper)
     (let* ((integer (fractional-integer-part lower))
            (fraction (subseq lower (length integer)))
            (next (increment-fractional-integer integer)))
       (or next (concatenate 'string integer (fractional-midpoint fraction nil)))))
    (t
     (let* ((integer-a (fractional-integer-part lower))
            (fraction-a (subseq lower (length integer-a)))
            (integer-b (fractional-integer-part upper))
            (fraction-b (subseq upper (length integer-b))))
       (if (string= integer-a integer-b)
           (concatenate 'string integer-a (fractional-midpoint fraction-a fraction-b))
           (let ((next (increment-fractional-integer integer-a)))
             (cond
               ((null next) (fractional-error "Cannot increment order key ~S." lower))
               ((string< next upper) next)
               (t (concatenate 'string integer-a (fractional-midpoint fraction-a nil))))))))))

(defun generate-n-keys-between (lower upper count)
  (setf lower (and (stringp lower) lower)
        upper (and (stringp upper) upper))
  (cond
    ((zerop count) nil)
    ((= count 1) (list (index-between lower upper)))
    ((null upper)
     (let ((current (index-between lower nil)))
       (cons current
             (loop repeat (1- count)
                   collect (setf current (index-between current nil))))))
    ((null lower)
     (let ((current (index-between nil upper)))
       (nreverse
        (cons current
              (loop repeat (1- count)
                    collect (setf current (index-between nil current)))))))
    (t
     (let* ((middle (floor count 2))
            (current (index-between lower upper)))
       (append (generate-n-keys-between lower current middle)
               (list current)
               (generate-n-keys-between current upper (- count middle 1)))))))

(defun index-between (lower upper)
  (setf lower (and (stringp lower) lower)
        upper (and (stringp upper) upper))
  (let ((result (generate-key-between lower upper)))
    (validate-fractional-key result)
    (when (and lower (string<= result lower))
      (fractional-error "Generated key ~S is not above ~S." result lower))
    (when (and upper (string>= result upper))
      (fractional-error "Generated key ~S is not below ~S." result upper))
    result))

(defun append-root-record (root record)
  (let* ((elements (root-elements root))
         (previous (and (plusp (length elements)) (aref elements (1- (length elements)))))
         (lower (and (hash-table-p previous) (json-get previous "index"))))
    (when (and (json-null-p (json-get record "index")) (stringp lower))
      (setf (gethash "index" record) (index-between lower nil)))
  (setf (gethash "elements" root)
        (concatenate 'vector elements (vector record)))
  record))

(defun assign-reordered-indices (root picked)
  (let* ((picked-ids (id-set (mapcar (lambda (record) (json-get record "id")) picked)))
         (records (root-elements root))
         (position 0)
         (previous-record nil))
    (labels ((picked-p (record)
               (and (hash-table-p record)
                    (gethash (json-get record "id") picked-ids))))
      (loop while (< position (length records)) do
        (let ((record (aref records position)))
          (if (picked-p record)
              (let ((start position))
                (loop while (and (< position (length records))
                                 (picked-p (aref records position)))
                      do (incf position))
                (let* ((upper (loop for next from position below (length records)
                                    for candidate = (aref records next)
                                    when (and (hash-table-p candidate)
                                              (not (picked-p candidate)))
                                      return (json-get candidate "index")))
                       (keys (generate-n-keys-between
                              (and previous-record (json-get previous-record "index"))
                              upper (- position start))))
                  (loop for key in keys for index from start below position do
                    (setf (gethash "index" (aref records index)) key))
                  (setf previous-record (aref records (1- position)))))
              (progn
                (when (hash-table-p record)
                  (setf previous-record record))
                (incf position))))))
    (let ((previous-index nil))
      (loop for record across records do
        (when (hash-table-p record)
          (let ((index (json-get record "index")))
            (when (and (gethash (json-get record "id") picked-ids)
                       (not (stringp index)))
              (fractional-error "Could not assign an order key to ~A."
                                (json-get record "id")))
            (when (stringp index)
              (when (and previous-index (string<= index previous-index))
                (fractional-error "Order keys are not strictly increasing: ~S then ~S."
                                  previous-index index))
              (setf previous-index index)))))))
  root)

(defun create-shape (document type x y width height &key style)
  (unless (member type '("rectangle" "diamond" "ellipse" "frame" "magicframe") :test #'equal)
    (scene-error (document-pathname document) "Unsupported creation type ~S." type))
  (let* ((width (max 1 (abs width))) (height (max 1 (abs height)))
         (id (fresh-element-id type))
         (record (new-element-record type id x y width height :style style)))
    (values
     (edit-document-root document
                         (lambda (root)
                           (append-root-record root record)
                           ))
     id)))

(defun create-text (document x y text &key style)
  (check-type text string)
  (let ((id (fresh-element-id "text")))
    (multiple-value-bind (width height) (text-dimensions text 20)
      (let ((record (new-element-record "text" id x y width height :text text :style style)))
        (values
         (edit-document-root document
                             (lambda (root)
                               (append-root-record root record)
                               ))
         id)))))

(defun create-linear (document type x1 y1 x2 y2 &key style start-target-id end-target-id)
  (unless (member type '("line" "arrow") :test #'equal)
    (scene-error (document-pathname document) "Linear elements must be lines or arrows."))
  (let* ((id (fresh-element-id type))
         (record (new-element-record type id x1 y1 (abs (- x2 x1)) (abs (- y2 y1)) :style style)))
    (setf (gethash "points" record) (vector (vector 0 0) (vector (- x2 x1) (- y2 y1))))
    (values
     (edit-document-root
      document
      (lambda (root)
        (append-root-record root record)
        (when (string= type "arrow")
          (when start-target-id (set-arrow-binding root record :start start-target-id x1 y1))
          (when end-target-id (set-arrow-binding root record :end end-target-id x2 y2)))
        ))
     id)))

(defun create-freedraw (document points &key style)
  (let* ((points (coerce points 'vector))
         (count (length points)))
    (when (zerop count) (return-from create-freedraw (values document nil)))
    (let* ((id (fresh-element-id "freedraw"))
           (first (elt points 0))
           (left (elt first 0)) (top (elt first 1))
           (right left) (bottom top))
      (loop for point across points do
        (setf left (min left (elt point 0)) top (min top (elt point 1))
              right (max right (elt point 0)) bottom (max bottom (elt point 1))))
      (let ((record (new-element-record "freedraw" id left top (- right left) (- bottom top)
                                        :style style))
            (local (make-array count)) (pressures (make-array count :initial-element 1/2)))
        (loop for point across points for index from 0 do
          (setf (aref local index) (vector (- (elt point 0) left) (- (elt point 1) top))))
        (setf (gethash "points" record) local (gethash "pressures" record) pressures)
        (values
         (edit-document-root document
                             (lambda (root)
                               (append-root-record root record)
                               ))
         id)))))

(defun restyle-elements (document ids properties)
  (let ((ids (expand-selection document (require-ids document ids :editable t))))
    (dolist (pair properties)
      (let ((key (car pair)) (value (cdr pair)))
        (unless (member key '("strokeColor" "backgroundColor" "fillStyle" "strokeWidth"
                              "strokeStyle" "roughness" "opacity" "fontSize" "fontFamily"
                              "textAlign" "verticalAlign") :test #'equal)
          (scene-error (document-pathname document) "Unsupported style property ~A." key))
        (case (intern key :keyword)
          ((:|strokeWidth| :|fontSize|)
           (unless (and (realp value) (plusp value))
             (scene-error (document-pathname document) "~A must be positive." key)))
          (:|roughness|
           (unless (and (realp value) (not (minusp value)))
             (scene-error (document-pathname document) "Roughness must be nonnegative.")))
          (:|opacity|
           (unless (and (realp value) (<= 0 value 100))
             (scene-error (document-pathname document) "Opacity must be between 0 and 100."))))))
    (if (null ids)
        document
        (edit-document-root
         document
         (lambda (root)
           (let ((all-ids (copy-list ids)))
             (dolist (id ids)
               (let* ((element (document-element document id))
                      (label (and element (bound-label document element))))
                 (when label (pushnew (element-id label) all-ids :test #'string=))))
             (dolist (id all-ids)
               (let ((record (root-record root id)))
                 (when record
                   (let ((changed nil))
                     (dolist (pair properties)
                       (when (set-json-property record (car pair) (cdr pair))
                         (setf changed t)))
                     (when changed (touch-record record))))))))))))

(defun delete-elements (document ids)
  (let* ((ids (expand-selection document (require-ids document ids)))
         (deleted (id-set ids)))
    (if (null ids)
        document
        (progn
          (loop
            (let ((before (hash-table-count deleted)))
              (loop for element across (document-elements document) do
                (when (and (not (gethash (element-id element) deleted))
                           (element-container-id element)
                           (gethash (element-container-id element) deleted))
                  (setf (gethash (element-id element) deleted) t)))
              (when (= before (hash-table-count deleted))
                (return))))
          (edit-document-root
           document
           (lambda (root)
             (loop for record across (root-elements root) do
               (when (hash-table-p record)
                 (let ((id (json-get record "id")))
                   (cond
                     ((gethash id deleted)
                      (setf (gethash "isDeleted" record) 'yason:true)
                      (touch-record record))
                     ((record-active-p record)
                      (let ((changed nil))
                        (maphash (lambda (deleted-id present)
                                   (declare (ignore present))
                                   (when (remove-bound-reference record deleted-id)
                                     (setf changed t)))
                                 deleted)
                        (dolist (which '(:start :end))
                          (when (gethash (binding-target-id record which) deleted)
                            (setf (gethash (binding-key which) record) :null changed t)))
                        (when (gethash (json-get record "containerId") deleted)
                          (setf (gethash "containerId" record) :null changed t))
                        (when (gethash (json-get record "frameId") deleted)
                          (setf (gethash "frameId" record) :null changed t))
                        (when changed (touch-record record))))))))))))))

(defun clipboard-dependencies (document ids)
    (let ((included (id-set (expand-group-frame-selection document ids))))
    (loop for element across (document-elements document) do
      (when (and (element-container-id element)
                 (gethash (element-container-id element) included))
        (setf (gethash (element-id element) included) t)))
    (loop for element across (document-elements document) do
      (when (member (element-type element) '("line" "arrow") :test #'string=)
        (let* ((start (and (element-start-binding element)
                           (json-get (element-start-binding element) "elementId")))
               (end (and (element-end-binding element)
                         (json-get (element-end-binding element) "elementId")))
               (bound (or start end)))
          (when (and bound
                     (or (gethash (element-id element) included)
                         (and (or (null start) (gethash start included))
                              (or (null end) (gethash end included)))))
            (setf (gethash (element-id element) included) t)))))
    (loop for element across (document-elements document) do
      (when (and (element-container-id element)
                 (gethash (element-container-id element) included))
        (setf (gethash (element-id element) included) t)))
    included))

(defun copy-elements (document ids)
  (let* ((ids (require-ids document ids))
         (included (clipboard-dependencies document ids))
         (records (make-array 0 :adjustable t :fill-pointer 0))
         (files (make-hash-table :test #'equal)))
    (loop for record across (root-elements (document-root document)) do
      (when (and (hash-table-p record)
                 (gethash (json-get record "id") included)
                 (record-active-p record))
        (vector-push-extend (copy-json record) records)
        (let ((file-id (json-get record "fileId")))
          (when (and (stringp file-id) (gethash file-id (document-files document)))
            (setf (gethash file-id files)
                  (copy-json (gethash file-id (document-files document))))))))
    (serialize-root (json-object "type" "excalidraw/clipboard" "version" 1
                                 "elements" (coerce records 'simple-vector)
                                 "files" files))))

(defun prepare-clipboard-assets (document clipboard)
  (let ((files (json-get clipboard "files" (make-hash-table :test #'equal)))
        (used (make-hash-table :test #'equal))
        (assignments nil))
    (maphash (lambda (id entry)
               (declare (ignore entry))
               (setf (gethash id used) t))
             (document-files document))
    (when (hash-table-p files)
      (maphash
       (lambda (old-id entry)
         (when (and (stringp old-id) (hash-table-p entry))
           (let* ((existing (gethash old-id (document-files document)))
                  (equivalent (and existing (equalp existing entry)))
                  (new-id (if (and existing (not equivalent))
                              (loop for candidate = (fresh-element-id "file")
                                    while (gethash candidate used)
                                    finally (return candidate))
                              old-id)))
             (setf (gethash new-id used) t)
             (let ((copy (and (not equivalent) (copy-json entry))))
               (when copy (setf (gethash "id" copy) new-id))
               (push (list old-id new-id copy) assignments)))))
       files))
    (nreverse assignments)))

(defun paste-elements (document serialized &key (offset-x 20) (offset-y 20))
  (let ((clipboard (handler-case
                       (yason:parse serialized :json-arrays-as-vectors t
                                               :json-booleans-as-symbols t
                                               :json-nulls-as-keyword t)
                     (error (condition)
                       (scene-error (document-pathname document)
                                    "The clipboard does not contain drawing elements: ~A" condition)))))
    (unless (and (hash-table-p clipboard)
                 (member (json-get clipboard "type")
                         '("excalidraw/clipboard" "clexdraw-clipboard" "excalidraw") :test #'equal)
                 (vectorp (json-get clipboard "elements")))
      (scene-error (document-pathname document) "The clipboard does not contain drawing elements."))
    (let* ((input (json-get clipboard "elements"))
           (records (copy-json input))
           (id-map (make-hash-table :test #'equal))
           (group-map (make-hash-table :test #'equal))
           (asset-assignments (prepare-clipboard-assets document clipboard))
           (new-ids nil))
      (loop for record across records do
        (when (hash-table-p record)
          (let* ((old-id (json-get record "id"))
                 (new-id (loop for candidate = (fresh-element-id (json-get record "type" "element"))
                               while (document-element document candidate)
                               finally (return candidate))))
            (when (stringp old-id) (setf (gethash old-id id-map) new-id))
            (setf (gethash "id" record) new-id
                  (gethash "x" record) (+ (record-x record) offset-x)
                  (gethash "y" record) (+ (record-y record) offset-y)
                  (gethash "version" record) 1
                  (gethash "versionNonce" record) (fresh-version-nonce)
                  (gethash "seed" record) (fresh-version-nonce)
                  (gethash "updated" record) (current-milliseconds)
                  (gethash "isDeleted" record) 'yason:false)
            (push new-id new-ids))))
      (labels ((mapped-id (old)
                 (and (stringp old) (gethash old id-map))))
        (loop for record across records do
          (when (hash-table-p record)
            (let ((file-id (json-get record "fileId")))
              (when (stringp file-id)
                (let ((assignment (assoc file-id asset-assignments :test #'string=)))
                  (when assignment
                    (setf (gethash "fileId" record) (second assignment))))))
            (let ((container (json-get record "containerId"))
                  (frame (json-get record "frameId")))
              (when container (setf (gethash "containerId" record) (or (mapped-id container) :null)))
              (when frame (setf (gethash "frameId" record) (or (mapped-id frame) :null))))
            (let ((groups (json-get record "groupIds" #()))
                  (new-groups (make-array 0 :adjustable t :fill-pointer 0)))
              (when (or (vectorp groups) (listp groups))
                (loop for group across (coerce groups 'vector) do
                  (when (stringp group)
                    (let ((new-group (or (gethash group group-map)
                                         (setf (gethash group group-map)
                                               (fresh-element-id "group")))))
                      (vector-push-extend new-group new-groups)))))
              (setf (gethash "groupIds" record) (coerce new-groups 'simple-vector)))
            (dolist (which '(:start :end))
              (let* ((key (binding-key which)) (binding (json-get record key)))
                (when (hash-table-p binding)
                  (let ((target (mapped-id (json-get binding "elementId"))))
                    (if target
                        (setf (gethash "elementId" binding) target)
                        (setf (gethash key record) :null))))))
            (let ((bindings (json-get record "boundElements" #()))
                  (new-bindings (make-array 0 :adjustable t :fill-pointer 0)))
              (when (or (vectorp bindings) (listp bindings))
                (loop for binding across (coerce bindings 'vector) do
                  (when (hash-table-p binding)
                    (let ((target (mapped-id (json-get binding "id"))))
                      (when target
                        (setf (gethash "id" binding) target)
                        (vector-push-extend binding new-bindings))))))
              (setf (gethash "boundElements" record) (coerce new-bindings 'simple-vector))))))
      (values
       (edit-document-root
        document
        (lambda (root)
          (dolist (assignment asset-assignments)
            (destructuring-bind (old-id new-id entry) assignment
              (declare (ignore old-id))
              (when entry
                (setf (gethash new-id (json-get root "files")) entry))))
          (loop for record across records do
            (when (hash-table-p record) (append-root-record root record)))
          ))
       (nreverse new-ids)))))

(defun group-elements (document ids)
  (let ((ids (expand-selection document (require-ids document ids :editable t))))
    (if (< (length ids) 2)
        document
        (let ((group-id (fresh-element-id "group")))
          (edit-document-root
           document
           (lambda (root)
             (dolist (id ids)
               (let* ((record (root-record root id))
                      (groups (json-get record "groupIds" #()))
                      (groups (if (or (vectorp groups) (listp groups)) groups #())))
                 (setf (gethash "groupIds" record)
                       (concatenate 'vector (coerce groups 'vector) (vector group-id)))
                 (touch-record record)))))))))

(defun ungroup-elements (document ids)
  (let ((ids (require-ids document ids :editable t)))
    (edit-document-root
     document
     (lambda (root)
       (dolist (id ids)
         (let* ((record (root-record root id))
                (groups (json-get record "groupIds" #())))
           (when (and (or (vectorp groups) (listp groups)) (plusp (length groups)))
             (setf (gethash "groupIds" record) (subseq groups 0 (1- (length groups))))
             (touch-record record))))))))

(defun expand-stacking-selection (document ids)
  (let ((selected (id-set (expand-group-frame-selection document ids))))
    (loop
      (let ((before (hash-table-count selected)))
        (loop for element across (document-elements document) do
          (when (gethash (element-id element) selected)
            (let ((label (bound-label document element)))
              (when label (setf (gethash (element-id label) selected) t))))
          (when (and (string= (element-type element) "text")
                     (element-container-id element)
                     (gethash (element-id element) selected))
            (setf (gethash (element-container-id element) selected) t)))
        (when (= before (hash-table-count selected))
          (return))))
    (loop for element across (document-elements document)
          when (gethash (element-id element) selected)
            collect (element-id element))))

(defun insert-records-after (records target picked)
  (let ((position (position target records :test #'eq)))
    (append (subseq records 0 (1+ position)) picked (subseq records (1+ position)))))

(defun insert-records-before (records target picked)
  (let ((position (position target records :test #'eq)))
    (append (subseq records 0 position) picked (subseq records position))))

(defun reorder-elements (document ids operation)
  (unless (member operation '(:raise :lower :front :back))
    (scene-error (document-pathname document) "Unknown stacking operation ~S." operation))
  (let* ((ids (expand-stacking-selection document (require-ids document ids :editable t)))
         (selected (id-set ids)))
    (if (null ids)
        document
        (edit-document-root
         document
         (lambda (root)
           (let* ((old (root-elements root))
                  (records (coerce old 'list))
                  (picked (remove-if-not (lambda (record)
                                           (and (hash-table-p record)
                                                (gethash (json-get record "id") selected)))
                                         records))
                  (other (remove-if (lambda (record)
                                      (and (hash-table-p record)
                                           (gethash (json-get record "id") selected)))
                                    records)))
             (case operation
               (:front (setf records (append other picked)))
               (:back (setf records (append picked other)))
               (:raise
                (let* ((last-picked (position-if
                                     (lambda (record)
                                       (and (hash-table-p record)
                                            (gethash (json-get record "id") selected)))
                                     records :from-end t))
                       (target-index (and last-picked
                                          (position-if-not
                                           (lambda (record)
                                             (and (hash-table-p record)
                                                  (gethash (json-get record "id") selected)))
                                           records :start (1+ last-picked)))))
                  (when target-index
                    (setf records (insert-records-after other (nth target-index records) picked)))))
               (:lower
                (let* ((first-picked (position-if
                                      (lambda (record)
                                        (and (hash-table-p record)
                                             (gethash (json-get record "id") selected)))
                                      records))
                       (target-index (and first-picked
                                          (position-if-not
                                           (lambda (record)
                                             (and (hash-table-p record)
                                                  (gethash (json-get record "id") selected)))
                                           records :from-end t :end first-picked))))
                  (when target-index
                    (setf records (insert-records-before other (nth target-index records) picked))))))
             (let ((new-order (coerce records 'vector)))
               (unless (and (= (length old) (length new-order))
                            (loop for old-record across old
                                  for new-record across new-order
                                  always (eq old-record new-record)))
                 (setf (gethash "elements" root) new-order)
                 (assign-reordered-indices root picked)
                 (dolist (record picked) (touch-record record))))))))))

(defun marquee-selection (document left top right bottom)
  (let ((selected nil))
    (loop for element across (document-elements document) do
      (multiple-value-bind (x1 y1 x2 y2) (element-bounds element)
        (when (and (<= left x1) (<= top y1) (>= right x2) (>= bottom y2))
          (push (element-id element) selected))))
    (expand-selection document (nreverse selected))))

(defun make-blank-document (&key pathname)
  (let ((root (json-object "type" "excalidraw" "version" 2
                           "source" "clexdraw" "elements" #()
                           "appState" (json-object "viewBackgroundColor" "#ffffff")
                           "files" (make-hash-table :test #'equal))))
    (parse-document (serialize-root root) :pathname pathname)))

(defun write-document (document pathname)
  (let* ((raw-target (merge-pathnames pathname *default-pathname-defaults*))
         (raw-directory (uiop:pathname-directory-pathname raw-target))
         (directory (or (uiop:directory-exists-p raw-directory)
                        (scene-error pathname "The destination directory does not exist: ~A"
                                     raw-directory)))
         (target (make-pathname :name (pathname-name raw-target)
                                :type (pathname-type raw-target) :defaults directory))
         (serialized (serialize-document document))
         (validated (parse-document serialized :pathname target)))
    (let ((temporary nil))
      (unwind-protect
           (progn
             (loop for attempt from 0 below 100 do
               (let ((candidate (make-pathname
                                 :name (format nil ".~A-~36R-~36R"
                                               (or (pathname-name target) "drawing")
                                               (current-milliseconds) attempt)
                                 :type "tmp" :defaults target)))
                 (handler-case
                     (progn
                       (with-open-file (stream candidate :direction :output
                                                          :if-exists :error
                                                          :if-does-not-exist :create
                                                          :external-format :utf-8)
                         (setf temporary candidate)
                         (write-string serialized stream)
                         (terpri stream)
                         (finish-output stream))
                       (return))
                   (file-error (condition)
                     (when (or temporary (= attempt 99))
                       (scene-error pathname "Could not create a temporary scene file: ~A" condition))))))
             (unless temporary
               (scene-error pathname "Could not create a temporary scene file."))
             (handler-case
                 (uiop:rename-file-overwriting-target temporary target)
               (error (condition)
                 (scene-error pathname "Could not replace the saved scene: ~A" condition)))
             (setf temporary nil)
             validated)
        (when (and temporary (probe-file temporary))
          (ignore-errors (delete-file temporary)))))))
