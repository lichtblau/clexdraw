(in-package #:clexdraw)

(defun scene-clipping-region (target region)
  (untransform-region (medium-transform target) region))

(defun call-with-rectangle-clip (target left top right bottom continuation)
  (if (typep target 'recording-medium)
      (with-drawing-options
          (target :clipping-region
                  (scene-clipping-region target (make-rectangle left top right bottom)))
        (funcall continuation))
      (progn
        (save-clipping-region target)
        (unwind-protect
             (progn
               (start-path target)
               (move-to target left top)
               (line-to target right top)
               (line-to target right bottom)
               (line-to target left bottom)
               (close-path target)
               (clip-from-path target)
               (funcall continuation))
          (restore-clipping-region target)))))

(defun clamp-unit (value)
  (max 0 (min 1 value)))

(defun parse-hex-digit (character)
  (digit-char-p character 16))

(defun named-scene-color (name)
  (cdr (assoc name '(("black" . #x1e1e1e) ("white" . #xffffff)
                     ("red" . #xff0000) ("green" . #x008000)
                     ("blue" . #x0000ff) ("yellow" . #xffff00)
                     ("orange" . #xffa500) ("purple" . #x800080)
                     ("gray" . #x808080) ("grey" . #x808080))
              :test #'string-equal)))

(defun scene-color (value &optional (opacity 100) fallback)
  (let ((opacity (clamp-unit (/ (if (realp opacity) opacity 100) 100))))
    (labels ((rgb (red green blue &optional (alpha 1))
               (make-rgb-color (/ red 255) (/ green 255) (/ blue 255)
                               :opacity (* opacity alpha)))
             (hex (string)
               (let ((length (length string)))
                 (flet ((hex-byte (start length)
                          (parse-integer string :start start :end (+ start length) :radix 16)))
                   (cond
                     ((= length 3)
                      (rgb (* 17 (hex-byte 0 1)) (* 17 (hex-byte 1 1)) (* 17 (hex-byte 2 1))))
                     ((= length 4)
                      (rgb (* 17 (hex-byte 0 1)) (* 17 (hex-byte 1 1)) (* 17 (hex-byte 2 1))
                           (/ (* 17 (hex-byte 3 1)) 255)))
                     ((= length 6) (rgb (hex-byte 0 2) (hex-byte 2 2) (hex-byte 4 2)))
                     ((= length 8) (rgb (hex-byte 0 2) (hex-byte 2 2) (hex-byte 4 2) (/ (hex-byte 6 2) 255)))
                     (t nil))))))
      (cond
        ((or (null value) (clexdraw.core:json-null-p value)
             (and (stringp value) (string-equal value "transparent")))
         nil)
        ((integerp value) (rgb (ldb (byte 8 16) value) (ldb (byte 8 8) value)
                               (ldb (byte 8 0) value)))
        ((and (stringp value) (> (length value) 1) (char= (char value 0) #\#)
              (every #'parse-hex-digit (subseq value 1)))
         (hex (subseq value 1)))
        ((and (stringp value) (named-scene-color value))
         (hex (format nil "~6,'0X" (named-scene-color value))))
        (fallback (scene-color fallback opacity))
        (t nil)))))

(defun element-stroke-color (element &optional (multiplier 1))
  (let* ((value (clexdraw.core:element-property element "strokeColor"))
         (opacity (clexdraw.core:element-property element "opacity"))
         (opacity (* multiplier (if (realp opacity) opacity 100))))
    (if (and (stringp value) (string-equal value "transparent"))
        (make-rgb-color 0 0 0 :opacity 0)
        (or (scene-color value opacity "#1e1e1e") (scene-color "#1e1e1e" opacity)))))

(defun element-fill-color (element)
  (scene-color (clexdraw.core:element-property element "backgroundColor" "transparent")
               (clexdraw.core:element-property element "opacity" 100)))

(defun element-pen (element &key solid)
  (let* ((raw-width (clexdraw.core:element-property element "strokeWidth" 2))
         (width (if (realp raw-width) (abs raw-width) 2))
         (style (clexdraw.core:element-property element "strokeStyle" "solid"))
         (dashes (and (not solid)
                      (cond ((equal style "dashed") (list 8 (+ 8 width)))
                            ((equal style "dotted") (list 3/2 (+ 6 width)))))))
    (make-pen :width (if (and dashes (plusp width)) (+ width 1/2) (max 1/2 width))
              :dashes dashes :cap-shape :round :joint-shape :round)))

(defun element-radius (element)
  (let* ((roundness (clexdraw.core:element-property element "roundness"))
         (size (min (clexdraw.core:element-width element) (clexdraw.core:element-height element)))
         (proportional-radius (/ size 4)))
    (cond
      ((clexdraw.core:json-null-p roundness) 0)
      ((hash-table-p roundness)
       (let ((value (clexdraw.core:json-get roundness "value"))
             (type (clexdraw.core:json-get roundness "type")))
         (cond ((eql type 3) (min proportional-radius (if (realp value) (max 0 value) 32)))
               ((realp value) (max 0 value))
               (t proportional-radius))))
      (t proportional-radius))))

(defun rectangle-outline (left top width height radius)
  (let ((right (+ left width)) (bottom (+ top height))
        (radius (min radius (/ width 2) (/ height 2))))
    (if (plusp radius)
        (let ((points (make-array 0 :adjustable t :fill-pointer 0))
              (quarter (/ pi 2)))
          (loop for (cx cy) in (list (list (- right radius) (+ top radius))
                                     (list (- right radius) (- bottom radius))
                                     (list (+ left radius) (- bottom radius))
                                     (list (+ left radius) (+ top radius)))
                for turn from -1 do
                  (loop for step from 0 to 8
                        for angle = (* quarter (+ turn (/ step 8))) do
                          (vector-push-extend (+ cx (* radius (cos angle))) points)
                          (vector-push-extend (+ cy (* radius (sin angle))) points)))
          points)
        (vector left top right top right bottom left bottom))))

(defun shape-outline (element &key (segments 48))
  (let ((x (clexdraw.core:element-x element)) (y (clexdraw.core:element-y element))
        (width (clexdraw.core:element-width element))
        (height (clexdraw.core:element-height element))
        (type (clexdraw.core:element-type element)))
    (cond
      ((string= type "diamond")
       (vector (+ x (/ width 2)) y (+ x width) (+ y (/ height 2))
               (+ x (/ width 2)) (+ y height) x (+ y (/ height 2))))
      ((string= type "ellipse")
       (let ((coordinates (make-array (* 2 segments))))
         (dotimes (index segments coordinates)
           (let ((angle (* 2 pi (/ index segments))))
             (setf (aref coordinates (* 2 index))
                   (+ x (/ width 2) (* (/ width 2) (cos angle)))
                   (aref coordinates (1+ (* 2 index)))
                   (+ y (/ height 2) (* (/ height 2) (sin angle))))))))
      (t (rectangle-outline x y width height (element-radius element))))))

(defun cross-2d (ax ay bx by)
  (- (* ax by) (* ay bx)))

(defun point-in-outline-p (x y outline)
  (let ((inside nil)
        (count (floor (length outline) 2)))
    (dotimes (index count inside)
      (let* ((next (mod (1+ index) count))
             (x1 (aref outline (* 2 index))) (y1 (aref outline (1+ (* 2 index))))
             (x2 (aref outline (* 2 next))) (y2 (aref outline (1+ (* 2 next)))))
        (when (and (not (eq (< y y1) (< y y2)))
                   (< x (+ x1 (* (- x2 x1) (/ (- y y1) (- y2 y1))))))
          (setf inside (not inside)))))))

(defun clipped-outline-segments (x1 y1 x2 y2 outline)
  (let* ((dx (- x2 x1)) (dy (- y2 y1))
         (count (floor (length outline) 2))
         (parameters (list 0 1)))
    (dotimes (index count)
      (let* ((next (mod (1+ index) count))
             (ax (aref outline (* 2 index))) (ay (aref outline (1+ (* 2 index))))
             (ex (- (aref outline (* 2 next)) ax))
             (ey (- (aref outline (1+ (* 2 next))) ay))
             (qx (- ax x1)) (qy (- ay y1))
             (denominator (cross-2d dx dy ex ey)))
        (unless (zerop denominator)
          (let ((parameter (/ (cross-2d qx qy ex ey) denominator))
                (edge (/ (cross-2d qx qy dx dy) denominator)))
            (when (and (<= 0 parameter 1) (<= 0 edge 1))
              (push parameter parameters))))))
    (let ((parameters (sort (remove-duplicates parameters :test (lambda (a b) (< (abs (- a b)) 1e-9))) #'<))
          (segments nil))
      (loop for (start end) on parameters while end do
        (let* ((middle (/ (+ start end) 2))
               (mx (+ x1 (* middle dx))) (my (+ y1 (* middle dy))))
          (when (point-in-outline-p mx my outline)
            (push (list (+ x1 (* start dx)) (+ y1 (* start dy))
                        (+ x1 (* end dx)) (+ y1 (* end dy)))
                  segments))))
      (nreverse segments))))

(defun draw-outline-clipped-line (target x1 y1 x2 y2 outline color element random)
  (dolist (segment (clipped-outline-segments x1 y1 x2 y2 outline))
    (destructuring-bind (sx sy ex ey) segment
      (if (plusp (element-roughness element))
          (draw-rough-strokes
           target
           (rough-line-strokes sx sy ex ey random (element-roughness element)
                               :preserve-vertices (rough-preserve-path-vertices-p element))
           color)
          (draw-line target sx sy ex ey :color color)))))

(defun call-with-outline-clip (target outline continuation)
  (if (typep target 'recording-medium)
      (with-drawing-options (target :clipping-region
                                    (scene-clipping-region target (make-polygon outline)))
        (funcall continuation))
      (progn
        (save-clipping-region target)
        (unwind-protect
             (progn
               (start-path target)
               (move-to target (aref outline 0) (aref outline 1))
               (loop for index from 2 below (length outline) by 2 do
                 (line-to target (aref outline index) (aref outline (1+ index))))
               (close-path target)
               (clip-from-path target)
               (funcall continuation))
          (restore-clipping-region target)))))

(defun draw-hatched-fill (target element color outline fill-style &optional random)
  (let* ((left (clexdraw.core:element-x element))
         (top (clexdraw.core:element-y element))
         (width (clexdraw.core:element-width element))
         (height (clexdraw.core:element-height element))
         (right (+ left width)) (bottom (+ top height))
         (roughness (element-roughness element))
         (gap (max 4 (* 4 (pen-width (element-pen element :solid t))))))
    (when (and random (>= roughness 1) (> (rough-next random) 0.7))
      (setf gap (* 2 gap)))
    (call-with-outline-clip
     target outline
     (lambda ()
       (with-drawing-options (target :pen (make-pen :width (max 1/2 (/ gap 8))))
         (cond
           ((equal fill-style "dots")
            (loop for y from (+ top (/ gap 2)) below bottom by gap do
              (loop for x from (+ left (/ gap 2)) below right by gap do
                (when (point-in-outline-p x y outline)
                  (draw-circle target x y (max 1/2 (/ gap 8)) :color color :filled t)))))
           (t
            (loop for x from (- left height) below right by gap do
              (draw-outline-clipped-line
               target x bottom (+ x height) top outline color element random))
            (when (equal fill-style "cross-hatch")
              (loop for x from left below (+ right height) by gap do
                (draw-outline-clipped-line
                 target x top (- x height) bottom outline color element random))))))))))

(defun draw-shape-fill (target element outline &optional random)
  (let ((color (element-fill-color element))
        (fill-style (clexdraw.core:element-property element "fillStyle")))
    (when (and color (>= (length outline) 6))
      (if (member fill-style '("hachure" "cross-hatch" "dots") :test #'equal)
          (draw-hatched-fill target element color outline fill-style random)
          (draw-polygon target outline :closed t :filled t :color color)))))

(defun draw-shape-outline (target element outline color)
  (with-drawing-options (target :pen (element-pen element))
    (if (null outline)
        (let* ((arc (clexdraw.core:element-property element "arc"))
               (rx (/ (clexdraw.core:element-width element) 2))
               (ry (/ (clexdraw.core:element-height element) 2))
               (start (if (hash-table-p arc) (clexdraw.core:json-get arc "start" 0) 0))
               (sweep (if (hash-table-p arc) (clexdraw.core:json-get arc "sweep" (* 2 pi)) (* 2 pi))))
          (draw-ellipse target (+ (clexdraw.core:element-x element) rx)
                        (+ (clexdraw.core:element-y element) ry)
                        rx 0 0 ry :start-angle start :end-angle (+ start sweep)
                        :filled nil :color color))
        (draw-polygon target outline :closed t :filled nil :color color))))

(defun draw-geometric-shape (target element)
  (let* ((outline (shape-outline element))
         (roughness (element-roughness element))
         (ellipse-p (string= "ellipse" (clexdraw.core:element-type element)))
         (arc-p (hash-table-p (clexdraw.core:element-property element "arc")))
         (random (and (plusp roughness) (not arc-p)
                      (make-rough-random-state
                       (clexdraw.core:element-property element "seed"))))
         (multi-stroke (not (pen-dashes (element-pen element))))
         (strokes (when random
                    (if ellipse-p
                        (rough-ellipse-strokes
                         element :multi-stroke multi-stroke :random random)
                        (rough-path-strokes
                         outline element :multi-stroke multi-stroke :random random)))))
    (draw-shape-fill target element outline random)
    (if strokes
        (with-drawing-options (target :pen (element-pen element))
          (draw-rough-strokes target strokes (element-stroke-color element)))
        (draw-shape-outline target element
                            (unless ellipse-p outline)
                            (element-stroke-color element)))))

(defun local-linear-coordinates (element)
  (let* ((points (clexdraw.core:element-points element))
         (coordinates (make-array (* 2 (length points))))
         (x (clexdraw.core:element-x element)) (y (clexdraw.core:element-y element)))
    (loop for point across points for index from 0 do
      (setf (aref coordinates (* 2 index)) (+ x (aref point 0))
            (aref coordinates (1+ (* 2 index))) (+ y (aref point 1))))
    coordinates))

(defun smooth-linear-coordinates (coordinates)
  (let* ((count (floor (length coordinates) 2))
         (result (make-array (+ 2 (* 6 (max 0 (1- count)))))))
    (when (plusp count)
      (setf (aref result 0) (aref coordinates 0) (aref result 1) (aref coordinates 1))
      (dotimes (index (1- count) result)
        (flet ((px (i) (aref coordinates (* 2 (max 0 (min (1- count) i)))))
               (py (i) (aref coordinates (1+ (* 2 (max 0 (min (1- count) i)))))))
          (let ((base (* 6 index)))
            (setf (aref result (+ base 2)) (+ (px index) (/ (- (px (1+ index)) (px (1- index))) 6))
                  (aref result (+ base 3)) (+ (py index) (/ (- (py (1+ index)) (py (1- index))) 6))
                  (aref result (+ base 4)) (- (px (1+ index)) (/ (- (px (+ index 2)) (px index)) 6))
                  (aref result (+ base 5)) (- (py (1+ index)) (/ (- (py (+ index 2)) (py index)) 6))
                  (aref result (+ base 6)) (px (1+ index))
                  (aref result (+ base 7)) (py (1+ index)))))))
    result))

(defun draw-arrowhead (target tip-x tip-y direction-x direction-y type color background)
  (unless (clexdraw.core:json-null-p type)
    (let* ((length (sqrt (+ (* direction-x direction-x) (* direction-y direction-y))))
           (ux (if (zerop length) 1 (/ direction-x length)))
           (uy (if (zerop length) 0 (/ direction-y length)))
           (size 18) (width 16)
           (base-x (- tip-x (* size ux))) (base-y (- tip-y (* size uy)))
           (left-x (+ base-x (* (/ width 2) (- uy))))
           (left-y (+ base-y (* (/ width 2) ux)))
           (right-x (- base-x (* (/ width 2) (- uy))))
           (right-y (- base-y (* (/ width 2) ux))))
      (with-drawing-options (target :pen (make-pen :width 2 :cap-shape :round :joint-shape :round))
        (cond
          ((member type '("arrow" "crowfoot_one") :test #'equal)
           (draw-line target tip-x tip-y left-x left-y :color color)
           (draw-line target tip-x tip-y right-x right-y :color color))
          ((member type '("bar" "crowfoot_many") :test #'equal)
           (draw-line target left-x left-y right-x right-y :color color))
          ((member type '("circle" "circle_outline" "dot") :test #'equal)
           (let ((cx (- tip-x (* 6 ux))) (cy (- tip-y (* 6 uy))))
             (when (or (equal type "circle") (equal type "dot"))
               (draw-circle target cx cy 6 :color color :filled t))
             (when (equal type "circle_outline")
               (draw-circle target cx cy 6 :color background :filled t)
               (draw-circle target cx cy 6 :color color :filled nil))))
          ((member type '("diamond" "diamond_outline") :test #'equal)
           (let ((points (vector tip-x tip-y left-x left-y
                                 (- tip-x (* 2 size ux)) (- tip-y (* 2 size uy))
                                 right-x right-y)))
             (when (equal type "diamond") (draw-polygon target points :filled t :color color))
             (when (equal type "diamond_outline")
               (draw-polygon target points :filled t :color background)
               (draw-polygon target points :filled nil :color color))))
          (t
           (let ((points (vector tip-x tip-y left-x left-y right-x right-y)))
             (when (equal type "triangle") (draw-polygon target points :filled t :color color))
             (when (equal type "triangle_outline")
               (draw-polygon target points :filled t :color background)
               (draw-polygon target points :filled nil :color color)))))))))

(defun arrow-label-bounds (element document)
  (loop for binding across (clexdraw.core:element-bound-elements element)
        for label = (and (hash-table-p binding)
                         (equal (clexdraw.core:json-get binding "type") "text")
                         (clexdraw.core:document-element
                          document (clexdraw.core:json-get binding "id")))
        when label
          do (multiple-value-bind (cx cy) (arrow-label-center label document)
               (when cx
                 (return
                   (values (- cx (+ 5 (/ (clexdraw.core:element-width label) 2)))
                           (- cy (+ 5 (/ (clexdraw.core:element-height label) 2)))
                           (+ cx (+ 5 (/ (clexdraw.core:element-width label) 2)))
                           (+ cy (+ 5 (/ (clexdraw.core:element-height label) 2)))))))))

(defun segment-rectangle-interval (x1 y1 x2 y2 left top right bottom)
  (let ((dx (- x2 x1)) (dy (- y2 y1))
        (enter 0) (exit 1) (valid t))
    (loop for (p q) in (list (list (- dx) (- x1 left)) (list dx (- right x1))
                             (list (- dy) (- y1 top)) (list dy (- bottom y1)))
          while valid do
      (cond
        ((zerop p) (when (minusp q) (setf valid nil)))
        (t
         (let ((ratio (/ q p)))
           (if (minusp p)
               (setf enter (max enter ratio))
               (setf exit (min exit ratio)))))))
    (if (and valid (<= enter exit))
        (values enter exit t)
        (values nil nil nil))))

(defun draw-arrow-segment-with-gap (target x1 y1 x2 y2 color left top right bottom
                                    &key element random)
  (multiple-value-bind (enter exit intersects)
      (segment-rectangle-interval x1 y1 x2 y2 left top right bottom)
    (labels ((draw-segment (sx sy ex ey)
               (if (and element random)
                   (draw-rough-strokes
                    target
                    (rough-line-strokes
                     sx sy ex ey random (element-roughness element)
                     :preserve-vertices (rough-preserve-path-vertices-p element)
                     :multi-stroke (not (pen-dashes (element-pen element))))
                    color)
                   (draw-line target sx sy ex ey :color color)))
             (draw-part (start end)
               (when (> end start)
                 (draw-segment (+ x1 (* start (- x2 x1))) (+ y1 (* start (- y2 y1)))
                               (+ x1 (* end (- x2 x1))) (+ y1 (* end (- y2 y1)))))))
      (if intersects
          (progn (draw-part 0 enter) (draw-part exit 1))
          (draw-segment x1 y1 x2 y2)))))

(defun draw-linear-element (target element document reversed background)
  (let* ((coordinates (local-linear-coordinates element))
         (color (element-stroke-color element))
         (roundness (clexdraw.core:element-property element "roundness"))
         (arrow-p (string= (clexdraw.core:element-type element) "arrow"))
         (polygon (and (not arrow-p)
                       (clexdraw.core:json-true-p (clexdraw.core:element-property element "polygon"))))
         (curve (and (not polygon) (> (length coordinates) 4)
                     (not (clexdraw.core:json-null-p roundness))
                     (smooth-linear-coordinates coordinates)))
         (roughness (element-roughness element))
         (random (and (plusp roughness)
                      (make-rough-random-state
                       (clexdraw.core:element-property element "seed"))))
         (multi-stroke (not (pen-dashes (element-pen element)))))
    (when (>= (length coordinates) 4)
      (when polygon (draw-shape-fill target element coordinates random))
      (with-drawing-options (target :pen (element-pen element))
        (multiple-value-bind (label-left label-top label-right label-bottom)
            (and arrow-p (not curve) (arrow-label-bounds element document))
          (cond
            (curve
             (if random
                 (draw-rough-strokes
                  target
                  (rough-curve-strokes
                   coordinates element :multi-stroke multi-stroke :random random)
                  color)
                 (draw-bezier-curve target curve :filled nil :color color)))
            (label-left
             (loop for index from 0 below (- (length coordinates) 2) by 2 do
               (draw-arrow-segment-with-gap
                target (aref coordinates index) (aref coordinates (1+ index))
                (aref coordinates (+ index 2)) (aref coordinates (+ index 3))
                color label-left label-top label-right label-bottom
                :element element :random random)))
            (random
             (draw-rough-strokes
              target
              (rough-path-strokes coordinates element :closed polygon
                                  :multi-stroke multi-stroke :random random)
              color))
            (t (draw-polygon target coordinates :closed polygon :filled nil :color color)))))
      (when arrow-p
        (let* ((path (or curve coordinates))
               (end (- (length path) 2))
               (start-type (clexdraw.core:element-property element "startArrowhead"))
               (end-type (clexdraw.core:element-property element "endArrowhead")))
          (when reversed (rotatef start-type end-type))
          (draw-arrowhead target (aref path 0) (aref path 1)
                          (- (aref path 0) (aref path 2))
                          (- (aref path 1) (aref path 3))
                          start-type color background)
          (draw-arrowhead target (aref path end) (aref path (1+ end))
                          (- (aref path end) (aref path (- end 2)))
                          (- (aref path (1+ end)) (aref path (1- end)))
                          end-type color background))))))

(defun text-needs-cjk-fallback-p (text)
  (and (stringp text)
       (some (lambda (character) (>= (char-code character) #x2e80)) text)))

(defun text-style-for-element (element)
  (let* ((size (clexdraw.core:element-property element "fontSize" 20))
         (size (if (and (realp size) (plusp size)) size 20))
         (family (clexdraw.core:element-property element "fontFamily" 5))
         (cjk (text-needs-cjk-fallback-p (clexdraw.core:element-property element "text" "")))
         (name (cond ((and cjk (eql family 3)) "Noto Sans Mono CJK SC")
                     (cjk "Noto Sans CJK SC")
                     ((eql family 3) "monospace")
                     ((member family '(1 5)) "Comic Sans MS")
                     ((eql family 9) "Liberation Sans")
                     ((and (stringp family) (position #\: family))
                      (subseq family (1+ (position #\: family))))
                     (t "Liberation Sans"))))
    (make-text-style :name name :size size)))

(defun split-text-lines (text)
  (let ((lines nil) (start 0))
    (loop for position = (position #\Newline text :start start) do
      (push (subseq text start position) lines)
      (if position (setf start (1+ position)) (return)))
    (nreverse lines)))

(defun arrow-label-center (element document)
  (let* ((container (clexdraw.core:document-element
                     document (clexdraw.core:element-container-id element)))
         (points (and container (string= (clexdraw.core:element-type container) "arrow")
                      (local-linear-coordinates container))))
    (when points
      (let* ((segments (1- (floor (length points) 2)))
             (lengths (make-array segments))
             (total 0))
        (dotimes (index segments)
          (let ((length (sqrt (+ (expt (- (aref points (+ (* 2 index) 2)) (aref points (* 2 index))) 2)
                                 (expt (- (aref points (+ (* 2 index) 3)) (aref points (1+ (* 2 index)))) 2)))))
            (setf (aref lengths index) length) (incf total length)))
        (let* ((position (clexdraw.core:element-property element "labelPosition" 1/2))
               (position (if (realp position) (max 0 (min 1 position)) 1/2))
               (remaining (* total position)))
          (dotimes (index segments)
            (let ((length (aref lengths index)))
              (when (or (<= remaining length) (= index (1- segments)))
                (let ((fraction (if (zerop length) 0 (/ remaining length))))
                  (return (values (+ (aref points (* 2 index))
                                     (* fraction (- (aref points (+ (* 2 index) 2))
                                                    (aref points (* 2 index)))))
                                  (+ (aref points (1+ (* 2 index)))
                                     (* fraction (- (aref points (+ (* 2 index) 3))
                                                    (aref points (1+ (* 2 index))))))))))
              (decf remaining length))))))))

(defstruct text-line-layout
  text start anchor top align-x left width height edges)

(defstruct text-element-layout
  style font-size advance lines)

(defun text-line-layout-end (line)
  (+ (text-line-layout-start line) (length (text-line-layout-text line))))

(defun text-element-layout (element document)
  (let* ((style (text-style-for-element element))
         (font-size (text-style-size style))
         (line-height (clexdraw.core:element-property element "lineHeight" 5/4))
         (line-height (if (and (realp line-height) (plusp line-height)) line-height 5/4))
         (text (clexdraw.core:element-property element "text" ""))
         (text (if (stringp text) text ""))
         (lines (split-text-lines text))
         (align (clexdraw.core:element-property element "textAlign" "left"))
         (vertical (clexdraw.core:element-property element "verticalAlign" "top"))
         (width (clexdraw.core:element-width element))
         (height (clexdraw.core:element-height element))
         (x (clexdraw.core:element-x element)) (y (clexdraw.core:element-y element)))
    (multiple-value-bind (arrow-x arrow-y) (arrow-label-center element document)
      (when arrow-x
        (setf x (- arrow-x (/ width 2)) y (- arrow-y (/ height 2)))))
    (let* ((advance (* font-size line-height))
           (text-height (* advance (length lines)))
           (top (+ y (cond ((equal vertical "middle") (/ (- height text-height) 2))
                           ((equal vertical "bottom") (- height text-height))
                           (t 0))))
           (anchor (+ x (cond ((equal align "center") (/ width 2))
                              ((equal align "right") width)
                              (t 0))))
           (align-x (cond ((equal align "center") :center)
                          ((equal align "right") :right)
                          (t :left)))
           (offset 0))
      (make-text-element-layout
       :style style :font-size font-size :advance advance
       :lines (coerce
               (loop for line in lines for index from 0
                     collect (prog1 (make-text-line-layout
                                     :text line :start offset :anchor anchor
                                     :top (+ top (* index advance)) :align-x align-x)
                               (incf offset (1+ (length line)))))
               'vector)))))

(defun measure-text-element-layout (medium layout)
  (let ((style (text-element-layout-style layout)))
    (loop for line across (text-element-layout-lines layout) do
      (let ((text (text-line-layout-text line)))
        (multiple-value-bind (width height)
            (text-size medium text :text-style style)
          (let* ((left (- (text-line-layout-anchor line)
                          (ecase (text-line-layout-align-x line)
                            (:left 0) (:center (/ width 2)) (:right width))))
                 (edges (make-array (1+ (length text)))))
            (dotimes (offset (1+ (length text)))
              (setf (aref edges offset)
                    (+ left (nth-value 0 (text-size medium text :text-style style
                                                    :start 0 :end offset)))))
            (setf (text-line-layout-left line) left
                  (text-line-layout-width line) width
                  (text-line-layout-height line)
                  (max height (text-element-layout-font-size layout))
                  (text-line-layout-edges line) edges))))))
  layout)

(defun draw-text-element (target element document)
  (let ((layout (text-element-layout element document)))
    (with-drawing-options (target :text-style (text-element-layout-style layout))
      (loop for line across (text-element-layout-lines layout) do
        (draw-text target (text-line-layout-text line)
                   (text-line-layout-anchor line) (text-line-layout-top line)
                   :align-x (text-line-layout-align-x line) :align-y :top
                   :color (element-stroke-color element))))))

(defun jpeg-pattern (pathname)
  (multiple-value-bind (buffer height width components) (jpeg:decode-image pathname)
    (when (= components 4)
      (setf buffer (jpeg:convert-cmyk-to-rgb buffer height width) components 3))
    (unless (member components '(1 3)) (error "Unsupported JPEG component count ~D." components))
    (let* ((pixels (make-array (list height width) :element-type 'fixnum))
           (colors (make-array (* height width)))
           (index 0))
      (dotimes (y height)
        (dotimes (x width)
          (let ((offset (* components (+ x (* y width)))))
            (setf (aref pixels y x) index
                  (aref colors index)
                  (if (= components 1)
                      (let ((gray (aref buffer offset))) (make-rgb-color (/ gray 255) (/ gray 255) (/ gray 255)))
                      (make-rgb-color (/ (aref buffer (+ offset 2)) 255)
                                      (/ (aref buffer (+ offset 1)) 255)
                                      (/ (aref buffer offset) 255))))
            (incf index))))
      (make-pattern pixels colors))))

(defun decode-scene-image (asset)
  (let ((data (clexdraw.core:scene-asset-data asset))
        (mime (clexdraw.core:scene-asset-mime-type asset)))
    (uiop:with-temporary-file (:pathname path :stream stream
                                        :type (if (string-equal mime "image/png") "png" "jpg")
                                        :element-type '(unsigned-byte 8))
      (write-sequence data stream)
      (close stream)
      (convert-image (if (string-equal mime "image/png") (read-image path :image-type :png)
                         (jpeg-pattern path))
                     :native))))

(defun crop-scene-image (image crop)
  (if (not (hash-table-p crop))
      image
      (multiple-value-bind (array colors transform) (decode-pattern image)
        (declare (ignore transform))
        (let* ((natural-width (clexdraw.core:json-get crop "naturalWidth" (image-width image)))
               (natural-height (clexdraw.core:json-get crop "naturalHeight" (image-height image)))
               (crop-x (clexdraw.core:json-get crop "x" 0))
               (crop-y (clexdraw.core:json-get crop "y" 0))
               (crop-width (clexdraw.core:json-get crop "width" natural-width))
               (crop-height (clexdraw.core:json-get crop "height" natural-height))
               (width (max 1 (round (* (image-width image) (/ crop-width natural-width)))))
               (height (max 1 (round (* (image-height image) (/ crop-height natural-height)))))
               (result (make-array (list height width) :element-type 'fixnum)))
          (dotimes (y height)
            (dotimes (x width)
              (let ((source-x (round (* (image-width image)
                                        (/ (+ crop-x (* crop-width (/ x width))) natural-width))))
                    (source-y (round (* (image-height image)
                                        (/ (+ crop-y (* crop-height (/ y height))) natural-height)))))
                (setf (aref result y x)
                      (aref array (max 0 (min (1- (image-height image)) source-y))
                                  (max 0 (min (1- (image-width image)) source-x)))))))
          (convert-image (make-pattern result colors) :native)))))

(defun scene-image-opacity (image opacity)
  (if (or (not (realp opacity)) (>= opacity 100))
      image
      (multiple-value-bind (array colors transform) (decode-pattern image)
        (let ((adjusted
                (map 'simple-vector
                     (lambda (color)
                       (multiple-value-bind (red green blue alpha) (color-rgb color)
                         (make-rgb-color red green blue
                                         :opacity (* alpha (clamp-unit (/ opacity 100))))))
                     colors)))
          (convert-image
           (let ((pattern (make-pattern array adjusted)))
             (if transform (transform-image transform pattern) pattern))
           :native)))))

(defun cached-scene-image (document element cache)
  (let* ((file-id (clexdraw.core:element-file-id element))
         (key (clexdraw.core:element-id element))
         (cached (gethash key cache)))
    (cond
      (cached (and (not (eq cached :error)) cached))
      (t
       (let ((asset (and file-id (clexdraw.core:decode-scene-asset document file-id))))
         (if (null asset)
             nil
             (handler-case
                 (let ((image (scene-image-opacity
                               (crop-scene-image (decode-scene-image asset)
                                                 (clexdraw.core:element-property element "crop"))
                               (clexdraw.core:element-property element "opacity" 100))))
                   (setf (gethash key cache) image))
               (error () (setf (gethash key cache) :error) nil))))))))

(defun draw-placeholder (target element text)
  (let* ((x (clexdraw.core:element-x element)) (y (clexdraw.core:element-y element))
         (right (+ x (clexdraw.core:element-width element)))
         (bottom (+ y (clexdraw.core:element-height element)))
         (gray (make-rgb-color 9/10 9/10 9/10))
         (ink (make-rgb-color 2/5 2/5 2/5)))
    (draw-rectangle target x y right bottom :color gray :filled t)
    (with-drawing-options (target :pen (make-pen :width 2 :dashes '(6 4)))
      (draw-rectangle target x y right bottom :color ink :filled nil))
    (draw-line target x y right bottom :color ink)
    (draw-line target x bottom right y :color ink)
    (with-drawing-options (target :text-style (make-text-style :name "Liberation Sans" :size 14))
      (draw-text target text (+ x (/ (clexdraw.core:element-width element) 2))
                 (+ y (/ (clexdraw.core:element-height element) 2))
                 :align-x :center :align-y :center :color +black+))))

(defun draw-image-element (target element document cache)
  (let ((image (cached-scene-image document element cache)))
    (if (null image)
        (draw-placeholder target element
                          (format nil "Missing image ~A" (or (clexdraw.core:element-file-id element) "?")))
        (let* ((x (clexdraw.core:element-x element)) (y (clexdraw.core:element-y element))
               (width (clexdraw.core:element-width element))
               (height (clexdraw.core:element-height element))
               (scale (clexdraw.core:element-property element "scale" #(1 1)))
               (scale-x (if (and (or (vectorp scale) (listp scale)) (> (length scale) 0)
                                 (realp (elt scale 0)) (not (zerop (elt scale 0))))
                            (elt scale 0) 1))
               (scale-y (if (and (or (vectorp scale) (listp scale)) (> (length scale) 1)
                                 (realp (elt scale 1)) (not (zerop (elt scale 1))))
                            (elt scale 1) 1))
               (sx (* (/ width (max 1 (image-width image))) scale-x))
               (sy (* (/ height (max 1 (image-height image))) scale-y))
               (tx (if (minusp scale-x) (+ x width) x))
               (ty (if (minusp scale-y) (+ y height) y)))
          (call-with-rectangle-clip
           target x y (+ x width) (+ y height)
           (lambda ()
             (with-transform (target (make-translation-transform tx ty))
               (with-transform (target (make-scaling-transform sx sy))
                 (draw-image target image 0 0)))))))))

(defun draw-frame-element (target element)
  (let* ((x (clexdraw.core:element-x element)) (y (clexdraw.core:element-y element))
         (right (+ x (clexdraw.core:element-width element)))
         (bottom (+ y (clexdraw.core:element-height element)))
         (name (clexdraw.core:element-property element "name" "Frame"))
         (name (if (and (stringp name) (plusp (length name))) name "Frame"))
         (color (scene-color "#666666" (clexdraw.core:element-property element "opacity"))))
    (with-drawing-options (target :pen (make-pen :width 2))
      (draw-rounded-rectangle target x y right bottom :radius 8 :filled nil :color color))
    (with-drawing-options (target :text-style (make-text-style :name "Liberation Sans" :size 14))
      (draw-text target name x (- y 6) :align-y :bottom :color color))))

(defun call-with-element-rotation (target element continuation)
  (let ((angle (clexdraw.core:element-angle element)))
    (if (zerop angle)
        (funcall continuation)
        (with-transform (target (make-rotation-transform
                                 angle
                                 :origin-x (+ (clexdraw.core:element-x element)
                                              (/ (clexdraw.core:element-width element) 2))
                                 :origin-y (+ (clexdraw.core:element-y element)
                                              (/ (clexdraw.core:element-height element) 2))))
          (funcall continuation)))))

(defun draw-scene-element (target element document cache reversed-arrow-ids background)
  (let ((type (clexdraw.core:element-type element)))
    (call-with-element-rotation
     target element
     (lambda ()
       (cond
         ((member type '("rectangle" "diamond" "ellipse") :test #'string=)
          (draw-geometric-shape target element))
         ((member type '("line" "arrow") :test #'string=)
          (draw-linear-element
           target element document
           (member (clexdraw.core:element-id element) reversed-arrow-ids :test #'string=)
           background))
         ((string= type "freedraw")
          (with-drawing-options (target :pen (element-pen element))
            (let ((coordinates (local-linear-coordinates element)))
              (when (>= (length coordinates) 4)
                (draw-polygon target coordinates :closed nil :filled nil
                              :color (element-stroke-color element))))))
         ((string= type "text") (draw-text-element target element document))
         ((string= type "image") (draw-image-element target element document cache))
         ((member type '("frame" "magicframe") :test #'string=) (draw-frame-element target element))
         (t (draw-placeholder target element (format nil "Unsupported ~A" type))))))))

(defun render-scene-elements (target document image-cache &key reversed-arrow-ids presentation-wrapper background)
  (let ((background (or background
                        (scene-color (clexdraw.core:document-background document))
                        +white+)))
    (loop for element across (clexdraw.core:document-elements document) do
      (let* ((frame (and (clexdraw.core:element-frame-id element)
                         (not (member (clexdraw.core:element-type element) '("arrow" "frame" "magicframe")
                                      :test #'string=))
                         (clexdraw.core:document-element
                          document (clexdraw.core:element-frame-id element))))
             (draw (lambda ()
                     (draw-scene-element target element document image-cache reversed-arrow-ids background)))
             (draw (if presentation-wrapper
                       (lambda () (funcall presentation-wrapper element draw))
                       draw)))
        (if frame
            (call-with-rectangle-clip
             target (clexdraw.core:element-x frame) (clexdraw.core:element-y frame)
             (+ (clexdraw.core:element-x frame) (clexdraw.core:element-width frame))
             (+ (clexdraw.core:element-y frame) (clexdraw.core:element-height frame))
             draw)
            (funcall draw))))))
