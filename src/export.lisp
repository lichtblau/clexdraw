(in-package #:clexdraw)

(defparameter +export-padding+ 10)
(defparameter +maximum-png-dimension+ 32767)
(defparameter +maximum-png-pixels+ 67108864)

(defun valid-export-number (value name &key allow-zero)
  (unless (and (realp value)
               (= value value)
               (or (not (floatp value))
                   (<= (abs value) most-positive-long-float))
               (if allow-zero (not (minusp value)) (plusp value)))
    (error "~A must be a ~:[positive~;non-negative~] finite number, not ~S."
           name allow-zero value))
  value)

(defun export-layout (document &key (scale 1) (padding +export-padding+))
  (valid-export-number scale "PNG scale")
  (valid-export-number padding "Export padding" :allow-zero t)
  (if (zerop (length (clexdraw.core:document-elements document)))
      (let ((width (max 1 (ceiling (* scale 2 padding))))
            (height (max 1 (ceiling (* scale 2 padding)))))
        (values width height (- padding) (- padding) padding padding))
      (multiple-value-bind (left top right bottom)
          (clexdraw.core:document-bounds document :padding padding)
        (let* ((logical-width (max 1 (- right left)))
               (logical-height (max 1 (- bottom top)))
               (width (max 1 (ceiling (* scale logical-width))))
               (height (max 1 (ceiling (* scale logical-height)))))
          (values width height left top right bottom)))))

(defun validate-png-dimensions (width height)
  (unless (and (<= width +maximum-png-dimension+)
               (<= height +maximum-png-dimension+)
               (<= (* width height) +maximum-png-pixels+))
    (error "PNG dimensions ~Dx~D exceed the export allocation limit; reduce the scale or drawing bounds."
           width height))
  (values width height))

(defun export-background-color (document background)
  (cond ((or (null background) (eq background :transparent)) nil)
        ((eq background :drawing)
         (scene-color (clexdraw.core:document-background document)))
        ((stringp background) (scene-color background))
        (t background)))

(defun normalized-export-target (pathname)
  (let* ((raw-target (merge-pathnames pathname *default-pathname-defaults*))
         (raw-directory (uiop:pathname-directory-pathname raw-target))
         (directory (or (uiop:directory-exists-p raw-directory)
                        (error "The export destination directory does not exist: ~A" raw-directory))))
    (make-pathname :name (pathname-name raw-target)
                   :type (pathname-type raw-target)
                   :defaults directory)))

(defun call-with-export-target (target binary continuation)
  (let ((temporary nil))
    (unwind-protect
         (progn
           (loop for attempt from 0 below 100 do
             (let ((candidate
                     (make-pathname
                      :name (format nil ".~A-~36R-~36R-~D"
                                    (or (pathname-name target) "export")
                                    (get-universal-time)
                                    (get-internal-real-time) attempt)
                      :type "tmp" :defaults target)))
               (handler-case
                   (progn
                     (if binary
                         (with-open-file (stream candidate :direction :output
                                                           :if-exists :error
                                                           :if-does-not-exist :create
                                                           :element-type '(unsigned-byte 8))
                           (setf temporary candidate)
                           (funcall continuation candidate stream))
                         (with-open-file (stream candidate :direction :output
                                                           :if-exists :error
                                                           :if-does-not-exist :create
                                                           :external-format :utf-8)
                           (setf temporary candidate)
                           (funcall continuation candidate stream)))
                     (return))
                 (file-error (condition)
                   (when (or temporary (= attempt 99) (not (probe-file candidate)))
                     (error "Could not create or write the temporary export file: ~A" condition))))))
           (unless temporary
             (error "Could not create a temporary export file."))
           (handler-case
               (uiop:rename-file-overwriting-target temporary target)
             (error (condition)
               (error "Could not replace the export destination: ~A" condition)))
           (setf temporary nil)
           (truename target))
      (when (and temporary (probe-file temporary))
        (ignore-errors (delete-file temporary))))))

(defun xml-escaped (value)
  (with-output-to-string (output)
    (loop for character across (princ-to-string value) do
      (let ((code (char-code character)))
        (unless (or (member code '(9 10 13))
                    (<= #x20 code #xd7ff)
                    (<= #xe000 code #xfffd)
                    (<= #x10000 code #x10ffff))
          (error "XML export cannot represent character U+~4,'0X in text content." code)))
      (case character
        (#\& (write-string "&amp;" output))
        (#\< (write-string "&lt;" output))
        (#\> (write-string "&gt;" output))
        (#\" (write-string "&quot;" output))
        (#\' (write-string "&apos;" output))
        (otherwise (write-char character output))))))

(defun svg-number (value)
  (unless (realp value)
    (error "SVG coordinates must be real numbers, not ~S." value))
  (let ((text (format nil "~,6F" value)))
    (when (find #\. text)
      (setf text (string-right-trim "0" text))
      (setf text (string-right-trim "." text)))
    (if (member text '("" "-0") :test #'string=) "0" text)))

(defun svg-color-components (ink)
  (if (integerp ink)
      (values (ldb (byte 8 16) ink) (ldb (byte 8 8) ink) (ldb (byte 8 0) ink) 1)
      (handler-case
          (multiple-value-bind (red green blue alpha) (color-rgb ink)
            (values (round (* 255 (clamp-unit red)))
                    (round (* 255 (clamp-unit green)))
                    (round (* 255 (clamp-unit blue)))
                    (clamp-unit alpha)))
        (error () (values 0 0 0 1)))))

(defun svg-paint-attributes (name ink)
  (multiple-value-bind (red green blue alpha) (svg-color-components ink)
    (format nil "~A=\"#~2,'0X~2,'0X~2,'0X\"~@[ ~A-opacity=\"~A\"~]"
            name red green blue
            (and (< alpha 1) name)
            (and (< alpha 1) (svg-number alpha)))))

(defun svg-transform-attribute (medium)
  (multiple-value-bind (xx xy yx yy tx ty) (transform-components (medium-transform medium))
    (format nil " transform=\"matrix(~A ~A ~A ~A ~A ~A)\""
            (svg-number xx) (svg-number yx) (svg-number xy)
            (svg-number yy) (svg-number tx) (svg-number ty))))

(defun svg-stroke-attributes (medium line-width dashes)
  (let* ((pen (drawing-option medium :pen))
         (width (or line-width (pen-width pen)))
         (width (if (eq (pen-units pen) :point) (* width 96/72) width))
         (dashes (if (eq dashes t) '(4 4) dashes))
         (cap (case (pen-cap-shape pen)
                (:round "round") (:square "square") (otherwise "butt")))
         (join (case (pen-joint-shape pen)
                 (:round "round") (:bevel "bevel") (otherwise "miter"))))
    (format nil " stroke-width=\"~A\" stroke-linecap=\"~A\" stroke-linejoin=\"~A\"~@[ stroke-dasharray=\"~{~A~^ ~}\"~]"
            (svg-number (max 1/2 width)) cap join
            (and dashes (map 'list #'svg-number dashes)))))

(defclass svg-medium (medium)
  ((stream :initarg :stream :reader svg-medium-stream)
   (metrics :initarg :metrics :initform nil :reader svg-medium-metrics)
   (path :initform nil :accessor svg-medium-path)
   (clip-stack :initform nil :accessor svg-medium-clip-stack)
   (clip-counter :initform 0 :accessor svg-medium-clip-counter)
   (image-urls :initform (make-hash-table :test #'eq) :reader svg-medium-image-urls)))

(defmethod drawing-color ((medium svg-medium) ink)
  ink)

(defmethod text-size ((medium svg-medium) text &key text-style (start 0) end do-newlines do-tabs)
  (let ((metrics (svg-medium-metrics medium)))
    (if metrics
        (text-size metrics text :text-style text-style :start start :end end
                                :do-newlines do-newlines :do-tabs do-tabs)
        (let* ((string (string text))
               (end (or end (length string)))
               (size (or (and text-style (text-style-size text-style)) 20))
               (size (if (realp size) size 20))
               (width (* size 3/5 (max 0 (- end start))))
               (height (* size 6/5)))
          (declare (ignore do-newlines do-tabs))
          (values width height width 0 (* size 4/5))))))

(defun emit-svg-line-break (medium)
  (terpri (svg-medium-stream medium)))

(defun svg-shape-paint (medium color filled line-width dashes)
  (concatenate 'string
               (if filled (svg-paint-attributes "fill" color) "fill=\"none\"")
               (if filled ""
                   (format nil " ~A~A"
                           (svg-paint-attributes "stroke" color)
                           (svg-stroke-attributes medium line-width dashes)))))

(defmethod draw-line ((medium svg-medium) x1 y1 x2 y2 &key color line-width dashes)
  (format (svg-medium-stream medium)
          "<line x1=\"~A\" y1=\"~A\" x2=\"~A\" y2=\"~A\" fill=\"none\" ~A~A~A/>"
          (svg-number x1) (svg-number y1) (svg-number x2) (svg-number y2)
          (svg-paint-attributes "stroke" color)
          (svg-stroke-attributes medium line-width dashes)
          (svg-transform-attribute medium))
  (emit-svg-line-break medium))

(defmethod draw-rectangle ((medium svg-medium) left top right bottom &key color (filled t))
  (format (svg-medium-stream medium)
          "<rect x=\"~A\" y=\"~A\" width=\"~A\" height=\"~A\" ~A~A/>"
          (svg-number (min left right)) (svg-number (min top bottom))
          (svg-number (abs (- right left))) (svg-number (abs (- bottom top)))
          (svg-shape-paint medium color filled nil nil)
          (svg-transform-attribute medium))
  (emit-svg-line-break medium))

(defmethod draw-polygon ((medium svg-medium) coordinates &rest options
                         &key (closed t) (filled t) (color (medium-brush medium))
                           (pen (medium-pen medium)) (line-width (pen-width pen))
                           (dashes (pen-dashes pen)) &allow-other-keys)
  (declare (ignore options))
  (let ((points (coerce coordinates 'list)))
    (format (svg-medium-stream medium)
            "<~A points=\"~{~A~^ ~}\" ~A~A/>"
            (if closed "polygon" "polyline")
            (loop for (x y) on points by #'cddr
                  append (list (svg-number x) (svg-number y)))
            (svg-shape-paint medium color filled line-width dashes)
            (svg-transform-attribute medium)))
  (emit-svg-line-break medium))

(defun svg-arc-parameters (start-angle end-angle)
  (let* ((start (or start-angle 0))
         (span (mod (- (or end-angle (* 2 pi)) start) (* 2 pi)))
         (span (if (zerop span) (* 2 pi) span)))
    (values start span)))

(defmethod draw-ellipse ((medium svg-medium) center-x center-y ax ay bx by
                         &rest options &key start-angle end-angle (filled t)
                           (color (medium-brush medium)) (pen (medium-pen medium))
                           (line-width (pen-width pen)) (dashes (pen-dashes pen))
                         &allow-other-keys)
  (declare (ignore options))
  (multiple-value-bind (start span) (svg-arc-parameters start-angle end-angle)
    (let* ((radius-x (sqrt (+ (* ax ax) (* ay ay))))
           (radius-y (sqrt (+ (* bx bx) (* by by))))
           (rotation (* 180 (/ (atan ay ax) pi)))
           (full (= span (* 2 pi)))
           (paint (svg-shape-paint medium color filled line-width dashes))
           (transform (svg-transform-attribute medium)))
      (flet ((point (angle)
               (values (+ center-x (* ax (cos angle)) (* bx (sin angle)))
                       (+ center-y (* ay (cos angle)) (* by (sin angle))))))
        (if (and full (zerop rotation))
            (format (svg-medium-stream medium)
                    "<ellipse cx=\"~A\" cy=\"~A\" rx=\"~A\" ry=\"~A\" ~A~A/>"
                    (svg-number center-x) (svg-number center-y)
                    (svg-number radius-x) (svg-number radius-y) paint transform)
            (multiple-value-bind (start-x start-y) (point start)
              (multiple-value-bind (end-x end-y) (point (+ start span))
                (format (svg-medium-stream medium) "<path d=\"")
                (if (and filled (not full))
                    (format (svg-medium-stream medium) "M ~A ~A L ~A ~A "
                            (svg-number center-x) (svg-number center-y)
                            (svg-number start-x) (svg-number start-y))
                    (format (svg-medium-stream medium) "M ~A ~A "
                            (svg-number start-x) (svg-number start-y)))
                (if full
                    (multiple-value-bind (middle-x middle-y) (point (+ start pi))
                      (format (svg-medium-stream medium)
                              "A ~A ~A ~A 0 1 ~A ~A A ~A ~A ~A 0 1 ~A ~A Z"
                              (svg-number radius-x) (svg-number radius-y) (svg-number rotation)
                              (svg-number middle-x) (svg-number middle-y)
                              (svg-number radius-x) (svg-number radius-y) (svg-number rotation)
                              (svg-number start-x) (svg-number start-y)))
                    (format (svg-medium-stream medium) "A ~A ~A ~A ~D 1 ~A ~A~:[~; Z~]"
                            (svg-number radius-x) (svg-number radius-y) (svg-number rotation)
                            (if (> span pi) 1 0) (svg-number end-x) (svg-number end-y) filled))
                (format (svg-medium-stream medium) "\" ~A~A/>" paint transform)))))))
  (emit-svg-line-break medium))

(defmethod draw-bezier-curve ((medium svg-medium) coordinates &rest options
                              &key (filled t) (color (medium-brush medium))
                                (pen (medium-pen medium)) (line-width (pen-width pen))
                                (dashes (pen-dashes pen)) &allow-other-keys)
  (declare (ignore options))
  (let ((coordinates (coerce coordinates 'vector)))
    (unless (and (>= (length coordinates) 8) (= (mod (length coordinates) 6) 2))
      (error "Expected one or more cubic Bezier segments."))
    (format (svg-medium-stream medium) "<path d=\"M ~A ~A"
            (svg-number (aref coordinates 0)) (svg-number (aref coordinates 1)))
    (loop for index from 0 below (- (length coordinates) 2) by 6 do
      (format (svg-medium-stream medium) " C ~{~A~^ ~}"
              (loop for offset from 2 below 8
                    collect (svg-number (aref coordinates (+ index offset))))))
    (format (svg-medium-stream medium) "\" ~A~A/>"
            (svg-shape-paint medium color filled line-width dashes)
            (svg-transform-attribute medium)))
  (emit-svg-line-break medium))

(defun svg-font-size (size)
  (if (realp size)
      size
      (case size
        (:tiny 8) (:very-small 10) ((:small :smaller) 12)
        ((:large :larger) 16) (:very-large 20) (:huge 24)
        (otherwise 14))))

(defun svg-font-weight (weight)
  (case weight
    (:thin "100") (:extra-light "200") (:light "300") (:medium "500")
    (:demibold "600") (:bold "700") (:extra-bold "800") (:black "900")
    (otherwise "400")))

(defmethod draw-text ((medium svg-medium) (text string) x y &key color)
  (let ((style (medium-merged-text-style medium)))
    (multiple-value-bind (family name weight slant size underline strikeout)
        (text-style-components style)
      (declare (ignore family))
      (let ((decorations (remove nil (list (and underline "underline")
                                           (and strikeout "line-through")))))
        (format (svg-medium-stream medium)
                "<text x=\"~A\" y=\"~A\" ~A font-family=\"~A\" font-size=\"~A\" font-weight=\"~A\" font-style=\"~A\"~@[ text-decoration=\"~{~A~^ ~}\"~] xml:space=\"preserve\"~A>~A</text>"
                (svg-number x) (svg-number y) (svg-paint-attributes "fill" color)
                (xml-escaped (or name "sans-serif")) (svg-number (svg-font-size size))
                (svg-font-weight weight) (if (member slant '(:italic :oblique)) "italic" "normal")
                decorations (svg-transform-attribute medium) (xml-escaped text)))))
  (emit-svg-line-break medium))

(defmethod draw-text ((medium svg-medium) (text character) x y &key color)
  (draw-text medium (string text) x y :color color))

(defun read-binary-file (pathname)
  (with-open-file (stream pathname :element-type '(unsigned-byte 8))
    (let ((data (make-array (file-length stream) :element-type '(unsigned-byte 8))))
      (read-sequence data stream)
      data)))

(defun svg-image-data-url (medium image)
  (or (gethash image (svg-medium-image-urls medium))
      (setf (gethash image (svg-medium-image-urls medium))
            (uiop:with-temporary-file (:pathname pathname :stream stream :type "png")
              (close stream)
              (write-image image pathname)
              (format nil "data:image/png;base64,~A"
                      (cl-base64:usb8-array-to-base64-string (read-binary-file pathname)))))))

(defmethod draw-image ((medium svg-medium) (image image) x y)
  (format (svg-medium-stream medium)
          "<image x=\"~A\" y=\"~A\" width=\"~A\" height=\"~A\" preserveAspectRatio=\"none\" href=\"~A\"~A/>"
          (svg-number x) (svg-number y) (svg-number (image-width image))
          (svg-number (image-height image)) (svg-image-data-url medium image)
          (svg-transform-attribute medium))
  (emit-svg-line-break medium))

(defmethod start-path ((medium svg-medium))
  (setf (svg-medium-path medium) nil))

(defmethod move-to ((medium svg-medium) x y)
  (push (list :move x y) (svg-medium-path medium)))

(defmethod line-to ((medium svg-medium) x y)
  (push (list :line x y) (svg-medium-path medium)))

(defmethod close-path ((medium svg-medium))
  (push (list :close) (svg-medium-path medium)))

(defmethod save-clipping-region ((medium svg-medium))
  (push nil (svg-medium-clip-stack medium)))

(defmethod clip-from-path ((medium svg-medium) &key function)
  (declare (ignore function))
  (let ((identifier (format nil "clexdraw-clip-~D" (incf (svg-medium-clip-counter medium))))
        (transform (medium-transform medium)))
    (format (svg-medium-stream medium) "<defs><clipPath id=\"~A\" clipPathUnits=\"userSpaceOnUse\"><path d=\""
            identifier)
    (dolist (command (reverse (svg-medium-path medium)))
      (case (first command)
        (:close (write-string " Z" (svg-medium-stream medium)))
        (otherwise
         (multiple-value-bind (x y) (transform-position transform (second command) (third command))
           (format (svg-medium-stream medium) " ~A ~A ~A"
                   (if (eq (first command) :move) "M" "L")
                   (svg-number x) (svg-number y))))))
    (format (svg-medium-stream medium) "\"/></clipPath></defs><g clip-path=\"url(#~A)\">"
            identifier)
    (emit-svg-line-break medium)
    (if (svg-medium-clip-stack medium)
        (setf (first (svg-medium-clip-stack medium)) identifier)
        (push identifier (svg-medium-clip-stack medium)))))

(defmethod restore-clipping-region ((medium svg-medium))
  (let ((identifier (pop (svg-medium-clip-stack medium))))
    (when identifier
      (write-string "</g>" (svg-medium-stream medium))
      (emit-svg-line-break medium))))

(defun document-to-svg (document &key (padding +export-padding+) (background :drawing) metrics)
  (multiple-value-bind (width height left top right bottom) (export-layout document :padding padding)
    (declare (ignore right bottom))
    (with-output-to-string (output)
      (format output "<?xml version=\"1.0\" encoding=\"UTF-8\"?>~%")
      (format output "<svg xmlns=\"http://www.w3.org/2000/svg\" version=\"1.1\" width=\"~D\" height=\"~D\" viewBox=\"0 0 ~D ~D\">~%"
              width height width height)
      (let ((background-color (export-background-color document background)))
        (when background-color
          (format output "<rect x=\"0\" y=\"0\" width=\"~D\" height=\"~D\" ~A/>~%"
                  width height (svg-paint-attributes "fill" background-color))))
      (let ((medium (make-instance 'svg-medium :stream output :metrics metrics
                                               :transform (make-translation-transform (- left) (- top)))))
        (render-scene-elements medium document (make-hash-table :test #'equal)))
      (write-string "</svg>" output)
      (terpri output))))

(defun write-svg-export (document pathname &key (padding +export-padding+)
                                           (background :drawing) metrics)
  (let ((target (normalized-export-target pathname))
        (svg (document-to-svg document :padding padding :background background :metrics metrics)))
    (call-with-export-target
     target nil
     (lambda (temporary stream)
       (declare (ignore temporary))
       (write-string svg stream)
       (finish-output stream)))))

(defun write-png-export (document source-medium pathname &key (scale 1)
                                                         (padding +export-padding+)
                                                         (background :drawing))
  (let ((target (normalized-export-target pathname)))
    (multiple-value-bind (width height left top right bottom)
        (export-layout document :scale scale :padding padding)
      (declare (ignore right bottom))
      (validate-png-dimensions width height)
      (let ((pixmap
              (with-output-to-pixmap (medium source-medium :width width :height height :clear nil)
                (let ((background-color (export-background-color document background)))
                  (when background-color
                    (draw-rectangle medium 0 0 width height :color background-color :filled t)))
                (with-transform
                    (medium
                     (compose-transforms
                      (make-scaling-transform scale scale)
                      (make-translation-transform (- left) (- top))))
                  (render-scene-elements medium document (make-hash-table :test #'equal))))))
        (unwind-protect
             (call-with-export-target
              target t
              (lambda (temporary stream)
                (close stream)
                (write-image pixmap temporary)))
          (destroy-pixmap pixmap))))))
