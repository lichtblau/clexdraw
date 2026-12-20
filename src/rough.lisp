(in-package #:clexdraw)

(defstruct (rough-random-state (:constructor %make-rough-random-state))
  (value 1 :type integer))

(defun make-rough-random-state (seed)
  (%make-rough-random-state
   :value (logand (if (and (integerp seed) (not (zerop seed))) seed 1)
                  #x7fffffff)))

(defun rough-next (state)
  (let ((next (logand (* 48271 (rough-random-state-value state)) #x7fffffff)))
    (setf (rough-random-state-value state) next)
    (/ next 2147483648d0)))

(defun rough-offset (state min max roughness &optional (gain 1))
  (* roughness gain (+ min (* (rough-next state) (- max min)))))

(defun rough-offset-opt (state offset roughness &optional (gain 1))
  (rough-offset state (- offset) offset roughness gain))

(defun raw-element-roughness (element)
  (let ((roughness (clexdraw.core:element-property element "roughness")))
    (if (realp roughness) (max 0 roughness) 0)))

(defun element-roughness (element)
  (let* ((roughness (raw-element-roughness element))
         (width (abs (clexdraw.core:element-width element)))
         (height (abs (clexdraw.core:element-height element)))
         (max-size (max width height))
         (min-size (min width height))
         (type (clexdraw.core:element-type element))
         (rounded (and (not (clexdraw.core:json-null-p
                             (clexdraw.core:element-property element "roundness")))
                       (member type '("rectangle" "diamond" "line" "arrow")
                               :test #'string=))))
    (if (or (and (>= min-size 20) (>= max-size 50))
            (and rounded (>= min-size 15))
            (and (member type '("line" "arrow") :test #'string=) (>= max-size 50)))
        roughness
        (min (/ roughness (if (< max-size 10) 3 2)) 2.5))))

(defun rough-preserve-vertices-p (element)
  (< (raw-element-roughness element) 2))

(defun rough-preserve-path-vertices-p (element)
  (or (rough-preserve-vertices-p element)
      (not (clexdraw.core:json-null-p
            (clexdraw.core:element-property element "roundness")))))

(defun rough-line-stroke (x1 y1 x2 y2 state roughness preserve-vertices overlay)
  (let* ((dx (- x2 x1))
         (dy (- y2 y1))
         (length-squared (+ (* dx dx) (* dy dy)))
         (length (sqrt length-squared))
         (gain (cond ((< length 200) 1)
                     ((> length 500) 0.4)
                     (t (+ (* -0.0016668 length) 1.233334))))
         (offset 2)
         (offset (if (> (* offset offset 100) length-squared) (/ length 10) offset))
         (half-offset (/ offset 2))
         (diverge-point (+ 0.2 (* (rough-next state) 0.2)))
         (mid-x (/ dy 100))
         (mid-y (/ (- dx) 100))
         (mid-x (rough-offset-opt state mid-x roughness gain))
         (mid-y (rough-offset-opt state mid-y roughness gain))
         (amplitude (if overlay half-offset offset))
         (start-x (if preserve-vertices x1 (+ x1 (rough-offset-opt state amplitude roughness gain))))
         (start-y (if preserve-vertices y1 (+ y1 (rough-offset-opt state amplitude roughness gain))))
         (control-1-x (+ mid-x x1 (* dx diverge-point)
                         (rough-offset-opt state amplitude roughness gain)))
         (control-1-y (+ mid-y y1 (* dy diverge-point)
                         (rough-offset-opt state amplitude roughness gain)))
         (control-2-x (+ mid-x x1 (* 2 dx diverge-point)
                         (rough-offset-opt state amplitude roughness gain)))
         (control-2-y (+ mid-y y1 (* 2 dy diverge-point)
                         (rough-offset-opt state amplitude roughness gain)))
         (end-x (if preserve-vertices x2 (+ x2 (rough-offset-opt state amplitude roughness gain))))
         (end-y (if preserve-vertices y2 (+ y2 (rough-offset-opt state amplitude roughness gain)))))
    (vector start-x start-y control-1-x control-1-y control-2-x control-2-y end-x end-y)))

(defun rough-line-strokes (x1 y1 x2 y2 state roughness
                           &key (preserve-vertices t) (multi-stroke t))
  (let ((primary (rough-line-stroke
                  x1 y1 x2 y2 state roughness preserve-vertices nil)))
    (if multi-stroke
        (list primary
              (rough-line-stroke x1 y1 x2 y2 state roughness preserve-vertices t))
        (list primary))))

(defun rough-path-strokes (coordinates element &key (closed t) (multi-stroke t) random)
  (let* ((state (or random (make-rough-random-state
                            (clexdraw.core:element-property element "seed"))))
         (roughness (element-roughness element))
         (preserve (rough-preserve-path-vertices-p element))
         (count (floor (length coordinates) 2))
         (closed (and closed (> count 2))))
    (loop for index below (max 0 (if closed count (1- count)))
          for next = (mod (1+ index) count)
          append (rough-line-strokes
                  (aref coordinates (* 2 index)) (aref coordinates (1+ (* 2 index)))
                  (aref coordinates (* 2 next)) (aref coordinates (1+ (* 2 next)))
                  state roughness :preserve-vertices preserve :multi-stroke multi-stroke))))

(defun catmull-rom-curve (points)
  (let* ((points (coerce points 'vector))
         (count (length points))
         (coordinates (make-array 0 :adjustable t :fill-pointer 0)))
    (labels ((emit (point)
               (vector-push-extend (first point) coordinates)
               (vector-push-extend (second point) coordinates)))
      (when (> count 3)
        (emit (aref points 1))
        (loop for index from 1 while (< (+ index 2) count) do
          (let ((previous (aref points (1- index)))
                (current (aref points index))
                (next (aref points (1+ index)))
                (after (aref points (+ index 2))))
            (vector-push-extend (+ (first current) (/ (- (first next) (first previous)) 6)) coordinates)
            (vector-push-extend (+ (second current) (/ (- (second next) (second previous)) 6)) coordinates)
            (vector-push-extend (+ (first next) (/ (- (first current) (first after)) 6)) coordinates)
            (vector-push-extend (+ (second next) (/ (- (second current) (second after)) 6)) coordinates)
            (emit next)))))
    (coerce coordinates 'simple-vector)))

(defun rough-curve-with-offset (points offset state roughness)
  (let ((offset-points nil))
    (labels ((offset-point (point)
               (list (+ (first point) (rough-offset-opt state offset roughness))
                     (+ (second point) (rough-offset-opt state offset roughness)))))
      (let ((first-point (first points)))
        (push (offset-point first-point) offset-points)
        (push (offset-point first-point) offset-points))
      (loop for rest on (rest points)
            for point = (first rest) do
        (push (offset-point point) offset-points)
        (unless (rest rest)
          (push (offset-point point) offset-points))))
    (catmull-rom-curve (nreverse offset-points))))

(defun coordinates-points (coordinates)
  (loop for index from 0 below (length coordinates) by 2
        collect (list (aref coordinates index) (aref coordinates (1+ index)))))

(defun rough-curve-strokes (coordinates element &key (multi-stroke t) random)
  (let* ((state (or random (make-rough-random-state
                            (clexdraw.core:element-property element "seed"))))
         (roughness (element-roughness element))
         (points (coordinates-points coordinates))
         (primary (rough-curve-with-offset points (+ 1 (* roughness 0.2)) state roughness)))
    (if multi-stroke
        (list primary
              (rough-curve-with-offset
               points (* 1.5 (+ 1 (* roughness 0.22))) state roughness))
        (list primary))))

(defun rough-ellipse-increment (width height)
  (let* ((rx (/ (abs width) 2))
         (ry (/ (abs height) 2))
         (perimeter-estimate (sqrt (* 2 pi (sqrt (/ (+ (* rx rx) (* ry ry)) 2)))))
         (step-count (ceiling (max 9 (* (/ 9 (sqrt 200)) perimeter-estimate)))))
    (/ (* 2 pi) step-count)))

(defun rough-ellipse-point (cx cy rx ry angle scale offset state roughness)
  (list (+ (rough-offset-opt state offset roughness) cx (* scale rx (cos angle)))
        (+ (rough-offset-opt state offset roughness) cy (* scale ry (sin angle)))))

(defun rough-ellipse-points (cx cy rx ry increment offset overlap state roughness)
  (let ((points nil)
        (rad-offset (- (rough-offset-opt state 0.5 roughness) (/ pi 2))))
    (push (rough-ellipse-point cx cy rx ry (- rad-offset increment) 0.9 offset state roughness)
          points)
    (let ((end-angle (+ (* 2 pi) rad-offset -0.01)))
      (loop for angle = rad-offset then (+ angle increment)
            while (< angle end-angle) do
        (push (rough-ellipse-point cx cy rx ry angle 1 offset state roughness) points)))
    (push (rough-ellipse-point
           cx cy rx ry (+ rad-offset (* 2 pi) (* overlap 0.5)) 1 offset state roughness)
          points)
    (push (rough-ellipse-point cx cy rx ry (+ rad-offset overlap) 0.98 offset state roughness)
          points)
    (push (rough-ellipse-point cx cy rx ry (+ rad-offset (* overlap 0.5)) 0.9 offset state roughness)
          points)
    (nreverse points)))

(defun rough-ellipse-strokes (element &key (multi-stroke t) random)
  (let* ((state (or random (make-rough-random-state
                            (clexdraw.core:element-property element "seed"))))
         (roughness (element-roughness element))
         (width (clexdraw.core:element-width element))
         (height (clexdraw.core:element-height element))
         (rx (/ (abs width) 2))
         (ry (/ (abs height) 2))
         (cx (+ (clexdraw.core:element-x element) (/ width 2)))
         (cy (+ (clexdraw.core:element-y element) (/ height 2)))
         (increment (rough-ellipse-increment width height))
         (overlap (progn
                    (rough-offset-opt state 0 roughness)
                    (rough-offset-opt state 0 roughness)
                    (* increment
                       (rough-offset state 0.1 (rough-offset state 0.4 1 roughness) roughness))))
         (primary (catmull-rom-curve
                   (rough-ellipse-points cx cy rx ry increment 1 overlap state roughness))))
    (if multi-stroke
        (list primary
              (catmull-rom-curve
               (rough-ellipse-points cx cy rx ry increment 1.5 0 state roughness)))
        (list primary))))

(defun draw-rough-strokes (target strokes color)
  (dolist (stroke strokes)
    (draw-bezier-curve target stroke :filled nil :color color)))
