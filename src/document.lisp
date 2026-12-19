(in-package #:clexdraw.core)

(defconstant +json-missing+ '+json-missing+)

(define-condition scene-error (error)
  ((pathname :initarg :pathname :initform nil :reader scene-error-pathname)
   (message :initarg :message :reader scene-error-message))
  (:report (lambda (condition stream)
             (format stream "~@[~A: ~]~A"
                     (scene-error-pathname condition)
                     (scene-error-message condition)))))

(defun scene-error (pathname control &rest arguments)
  (error 'scene-error :pathname pathname
                      :message (apply #'format nil control arguments)))

(defclass scene-element ()
  ((source :initarg :source :reader element-source)
   (id :initarg :id :reader element-id)
   (type :initarg :type :reader element-type)
   (ordinal :initarg :ordinal :reader element-ordinal)))

(defclass scene-asset ()
  ((id :initarg :id :reader scene-asset-id)
   (mime-type :initarg :mime-type :reader scene-asset-mime-type)
   (data :initarg :data :reader scene-asset-data)))

(defclass document ()
  ((pathname :initarg :pathname :reader document-pathname)
   (source :initarg :source :reader document-source)
   (root :initarg :root :reader document-root)
   (records :initarg :records :reader document-records)
   (elements :initarg :elements :reader document-elements)
   (element-map :initarg :element-map :reader document-element-map)
   (app-state :initarg :app-state :reader document-app-state)
   (files :initarg :files :reader document-files)
   (assets :initarg :assets :reader document-assets)
   (warnings :initarg :warnings :reader document-warnings)))

(defun json-get (object key &optional (default nil))
  (if (hash-table-p object)
      (multiple-value-bind (value present) (gethash key object)
        (if present value default))
      default))

(defun json-null-p (value)
  (or (null value) (eq value :null)))

(defun json-true-p (value)
  (or (eq value t) (eq value 'yason:true)))

(defun json-false-p (value)
  (or (null value) (eq value 'yason:false)))

(defun element-default (element key)
  (let ((type (element-type element)))
    (cond
      ((equal key "strokeColor") "#1e1e1e")
      ((equal key "backgroundColor") "transparent")
      ((equal key "fillStyle") "solid")
      ((equal key "strokeWidth") 2)
      ((equal key "strokeStyle") "solid")
      ((equal key "roughness") 1)
      ((equal key "opacity") 100)
      ((member key '("x" "y" "width" "height" "angle" "versionNonce") :test #'equal) 0)
      ((equal key "seed") 1)
      ((equal key "version") 1)
      ((member key '("groupIds" "boundElements" "pressures") :test #'equal) #())
      ((member key '("frameId" "containerId" "roundness" "index" "startBinding" "endBinding"
                     "startArrowhead" "crop" "name" "labelPosition" "baseFontSize") :test #'equal)
       :null)
      ((equal key "isDeleted") 'yason:false)
      ((equal key "locked") 'yason:false)
      ((equal key "fontSize") 20)
      ((equal key "fontFamily") 5)
      ((equal key "text") "")
      ((equal key "originalText") (element-property element "text" ""))
      ((equal key "textAlign") "left")
      ((equal key "verticalAlign") "top")
      ((equal key "autoResize") 'yason:true)
      ((equal key "lineHeight") 5/4)
      ((and (equal key "endArrowhead") (equal type "arrow")) "arrow")
      ((equal key "status") "pending")
      ((equal key "scale") #(1 1))
      (t nil))))

(defun element-property (element key &optional (default nil default-supplied-p))
  (multiple-value-bind (value present) (gethash key (element-source element))
    (if present
        value
        (if default-supplied-p default (element-default element key)))))

(defun element-deleted-p (element)
  (json-true-p (element-property element "isDeleted" 'yason:false)))

(defun element-supported-p (element)
  (not (null (member (element-type element)
                     '("rectangle" "diamond" "ellipse" "line" "arrow"
                       "freedraw" "text" "image" "frame" "magicframe")
                     :test #'string=))))

(defun linear-element-p (element)
  (member (element-type element) '("line" "arrow") :test #'string=))

(defun finite-number (value default)
  (if (and (realp value)
           (= value value)
           (or (not (floatp value))
               (<= (abs value) most-positive-long-float)))
      value
      default))

(defun normalized-number (element key &optional (default 0))
  (let ((value (element-property element key +json-missing+)))
    (if (or (eq value +json-missing+) (json-null-p value))
        default
        (finite-number value default))))

(defun raw-linear-points (element)
  (let ((points (element-property element "points" #())))
    (when (listp points) (setf points (coerce points 'vector)))
    (if (and (vectorp points) (plusp (length points)))
        (let ((valid (make-array 0 :adjustable t :fill-pointer 0)))
          (loop for point across points do
            (when (and (or (vectorp point) (listp point))
                       (= (length point) 2)
                       (realp (elt point 0))
                       (realp (elt point 1)))
              (vector-push-extend (vector (elt point 0) (elt point 1)) valid)))
          (if (and (linear-element-p element) (< (length valid) 2))
              (vector (vector 0 0)
                      (vector (normalized-number element "width")
                              (normalized-number element "height")))
              valid))
        (if (linear-element-p element)
            (vector (vector 0 0)
                    (vector (normalized-number element "width")
                            (normalized-number element "height")))
            #()))))

(defun linear-geometry (element)
  (let* ((input (raw-linear-points element))
         (count (length input))
         (min-x 0) (min-y 0) (max-x 0) (max-y 0))
    (loop for point across input for index from 0 do
      (let ((x (aref point 0)) (y (aref point 1)))
        (when (zerop index)
          (setf min-x x max-x x min-y y max-y y))
        (setf min-x (min min-x x) min-y (min min-y y)
              max-x (max max-x x) max-y (max max-y y))))
    (let ((points (make-array count)))
      (loop for point across input for index from 0 do
        (setf (aref points index)
              (vector (- (aref point 0) min-x)
                      (- (aref point 1) min-y))))
      (values points
              (+ (normalized-number element "x") min-x)
              (+ (normalized-number element "y") min-y)
              (- max-x min-x) (- max-y min-y)))))

(defun normalized-box (element)
  (if (linear-element-p element)
      (multiple-value-bind (points x y width height) (linear-geometry element)
        (declare (ignore points))
        (values x y width height))
      (let* ((raw-x (normalized-number element "x"))
             (raw-y (normalized-number element "y"))
             (raw-width (normalized-number element "width"))
             (raw-height (normalized-number element "height"))
             (width (abs raw-width))
             (height (abs raw-height)))
        (values (if (minusp raw-width) (- raw-x width) raw-x)
                (if (minusp raw-height) (- raw-y height) raw-y)
                width height))))

(defun element-x (element)
  (nth-value 0 (normalized-box element)))

(defun element-y (element)
  (nth-value 1 (normalized-box element)))

(defun element-width (element)
  (nth-value 2 (normalized-box element)))

(defun element-height (element)
  (nth-value 3 (normalized-box element)))

(defun element-angle (element)
  (normalized-number element "angle" 0))

(defun element-points (element)
  (if (linear-element-p element)
      (nth-value 0 (linear-geometry element))
      (raw-linear-points element)))

(defun element-group-ids (element)
  (let ((groups (element-property element "groupIds" #())))
    (cond ((vectorp groups) groups)
          ((listp groups) (coerce groups 'vector))
          (t #()))))

(defun nullable-string (value)
  (and (stringp value) (not (zerop (length value))) value))

(defun element-frame-id (element)
  (nullable-string (element-property element "frameId")))

(defun element-container-id (element)
  (nullable-string (element-property element "containerId")))

(defun element-bound-elements (element)
  (let ((bindings (element-property element "boundElements" #())))
    (cond ((vectorp bindings) bindings)
          ((listp bindings) (coerce bindings 'vector))
          ((json-null-p bindings) #())
          (t #()))))

(defun element-start-binding (element)
  (let ((binding (element-property element "startBinding")))
    (and (hash-table-p binding) binding)))

(defun element-end-binding (element)
  (let ((binding (element-property element "endBinding")))
    (and (hash-table-p binding) binding)))

(defun element-file-id (element)
  (nullable-string (element-property element "fileId")))

(defun document-element (document id)
  (and (stringp id) (gethash id (document-element-map document))))

(defun document-background (document)
  (let ((value (json-get (document-app-state document)
                         "viewBackgroundColor" "#ffffff")))
    (if (stringp value) value "#ffffff")))

(defun decode-scene-asset (document id)
  (gethash id (document-assets document)))

(defun parse-data-url (data-url declared-mime)
  (unless (stringp data-url)
    (error "The asset has no data URL."))
  (let ((comma (position #\, data-url))
        (header-end (or (position #\; data-url) (position #\, data-url))))
    (unless (and comma header-end
                 (<= 5 header-end)
                 (string-equal "data:" data-url :end2 5)
                 (search ";base64" data-url :end2 comma))
      (error "Expected a base64 data URL."))
    (let* ((mime (if (> header-end 5) (subseq data-url 5 header-end) declared-mime))
           (mime (if (and mime (string-equal mime "image/jpg")) "image/jpeg" mime)))
      (unless (member mime '("image/png" "image/jpeg") :test #'string-equal)
        (error "Unsupported image type ~S; expected PNG or JPEG." mime))
      (let ((data (cl-base64:base64-string-to-usb8-array (subseq data-url (1+ comma)))))
        (when (zerop (length data)) (error "The decoded asset is empty."))
        (unless
            (if (string-equal mime "image/png")
                (and (>= (length data) 8)
                     (equalp (subseq data 0 8) #(137 80 78 71 13 10 26 10)))
                (and (>= (length data) 2) (= (aref data 0) 255) (= (aref data 1) 216)))
          (error "The decoded bytes do not have a valid ~A signature."
                 (if (string-equal mime "image/png") "PNG" "JPEG")))
        (values data mime)))))

(defun decode-document-assets (elements files warnings)
  (let ((assets (make-hash-table :test #'equal))
        (needed (make-hash-table :test #'equal)))
    (loop for element across elements do
      (when (string= (element-type element) "image")
        (let ((file-id (element-file-id element)))
          (cond
            ((null file-id)
             (push (format nil "Image ~A has no file ID; a placeholder will be drawn."
                           (element-id element)) warnings))
            ((gethash file-id needed))
            (t
             (setf (gethash file-id needed) t)
             (let ((entry (json-get files file-id +json-missing+)))
               (cond
                 ((eq entry +json-missing+)
                  (push (format nil "Image ~A references missing asset ~A; restore the asset or remove the image."
                                (element-id element) file-id) warnings))
                 ((not (hash-table-p entry))
                  (push (format nil "Asset ~A is not a JSON object; a placeholder will be drawn." file-id)
                        warnings))
                 (t
                  (handler-case
                      (multiple-value-bind (data mime)
                          (parse-data-url (json-get entry "dataURL")
                                          (json-get entry "mimeType"))
                        (when (zerop (length data)) (error "The decoded asset is empty."))
                        (setf (gethash file-id assets)
                              (make-instance 'scene-asset :id file-id :mime-type mime :data data)))
                    (error (condition)
                      (push (format nil "Could not decode asset ~A for image ~A: ~A"
                                    file-id (element-id element) condition)
                            warnings)))))))))))
    (values assets warnings)))

(defun relationship-warnings (element element-map)
  (let ((warnings nil)
        (id (element-id element)))
    (labels ((missing (target description)
               (when (and target (not (gethash target element-map)))
                 (push (format nil "~A ~A references missing ~A ~A; the original relationship is preserved."
                               (element-type element) id description target)
                       warnings))))
      (missing (element-frame-id element) "frame")
      (missing (element-container-id element) "text container")
      (dolist (binding (list (element-start-binding element) (element-end-binding element)))
        (when binding (missing (json-get binding "elementId") "connector target")))
      (loop for binding across (element-bound-elements element) do
        (when (hash-table-p binding) (missing (json-get binding "id") "bound element"))))
    (nreverse warnings)))

(defun make-scene-element (record ordinal)
  (let* ((raw-type (json-get record "type" "unknown"))
         (type (if (equal raw-type "draw") "line" raw-type))
         (id (or (nullable-string (json-get record "id"))
                 (format nil "restored-element-~D" ordinal))))
    (make-instance 'scene-element :source record :id id :type type :ordinal ordinal)))

(defun parse-document (source &key pathname)
  (let ((root (handler-case
                  (yason:parse source :json-arrays-as-vectors t
                                      :json-booleans-as-symbols t
                                      :json-nulls-as-keyword t)
                (error (condition)
                  (scene-error pathname "Invalid JSON: ~A" condition)))))
    (unless (hash-table-p root)
      (scene-error pathname "The scene envelope must be a JSON object."))
    (unless (equal (json-get root "type") "excalidraw")
      (scene-error pathname "Expected an Excalidraw scene, not type ~S."
                   (json-get root "type")))
    (unless (eql (json-get root "version") 2)
      (scene-error pathname "Unsupported Excalidraw scene version ~S; this viewer supports version 2."
                   (json-get root "version")))
    (let* ((input (json-get root "elements" #()))
           (input (if (json-null-p input) #() input))
           (app-state (json-get root "appState" (make-hash-table :test #'equal)))
           (files (json-get root "files" (make-hash-table :test #'equal)))
           (records (make-array 0 :adjustable t :fill-pointer 0))
           (elements (make-array 0 :adjustable t :fill-pointer 0))
           (element-map (make-hash-table :test #'equal))
           (warnings nil))
      (unless (vectorp input)
        (scene-error pathname "The scene elements member must be an array."))
      (unless (hash-table-p app-state)
        (scene-error pathname "The scene appState member must be an object."))
      (unless (hash-table-p files)
        (scene-error pathname "The scene files member must be an object."))
      (loop for record across input for ordinal from 0 do
        (cond
          ((not (hash-table-p record))
           (push (format nil "Element ~D is not a JSON object and was skipped." ordinal) warnings))
          ((equal (json-get record "type") "selection"))
          (t
           (let ((element (make-scene-element record ordinal)))
             (when (gethash (element-id element) element-map)
               (scene-error pathname "Duplicate element ID ~A; relationships would be ambiguous."
                            (element-id element)))
             (unless (nullable-string (json-get record "id"))
               (push (format nil "Element ~D has no stable ID; using ~A for this view."
                             ordinal (element-id element)) warnings))
             (unless (stringp (element-type element))
               (scene-error pathname "Element ~D has a non-string type." ordinal))
             (unless (element-supported-p element)
               (push (format nil "Unsupported ~A element ~A; an inert placeholder will be drawn."
                             (element-type element) (element-id element)) warnings))
             (setf (gethash (element-id element) element-map) element)
             (vector-push-extend element records)
             (unless (element-deleted-p element)
               (vector-push-extend element elements))))))
      (loop for element across records do
        (setf warnings (append warnings (relationship-warnings element element-map))))
      (multiple-value-bind (assets warnings)
          (decode-document-assets elements files warnings)
        (make-instance 'document
                       :pathname pathname :source source :root root
                       :records (coerce records 'simple-vector)
                       :elements (coerce elements 'simple-vector)
                       :element-map element-map :app-state app-state :files files
                       :assets assets :warnings (nreverse warnings))))))

(defun read-document (pathname)
  (let ((path (handler-case (truename pathname)
                (error (condition)
                  (scene-error pathname "Cannot access the selected file: ~A" condition)))))
    (let ((source (handler-case (uiop:read-file-string path :external-format :utf-8)
                    (error (condition)
                      (scene-error path "Cannot read UTF-8 scene data: ~A" condition)))))
      (parse-document source :pathname path))))
