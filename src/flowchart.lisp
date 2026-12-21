(in-package #:clexdraw.core)

(defun flowchart-node-element-p (element)
  (and element
       (member (element-type element) '("rectangle" "diamond" "ellipse") :test #'string=)))

(defun flowchart-style (element &key arrow)
  (loop for key in (if arrow
                       '("strokeColor" "strokeWidth" "strokeStyle" "roughness" "opacity")
                       '("strokeColor" "backgroundColor" "fillStyle" "strokeWidth"
                         "strokeStyle" "roughness" "opacity" "roundness"))
        collect (cons key (element-property element key))))

(defun flowchart-node-position (element direction count index)
  (let* ((horizontal (member direction '(:left :right)))
         (cross-size (if horizontal (element-height element) (element-width element)))
         (cluster-size (+ (* count cross-size) (* (1- count) 100)))
         (cross-center (if horizontal
                           (+ (element-y element) (/ (element-height element) 2))
                           (+ (element-x element) (/ (element-width element) 2))))
         (cross (+ (- cross-center (/ cluster-size 2))
                   (* index (+ cross-size 100))))
         (primary (case direction
                    (:right (+ (element-x element) (element-width element) 100))
                    (:left (- (element-x element) 100 (element-width element)))
                    (:down (+ (element-y element) (element-height element) 100))
                    (:up (- (element-y element) 100 (element-height element))))))
    (if horizontal
        (values primary cross)
        (values cross primary))))

(defun flowchart-arrow-endpoints (source target direction)
  (let ((padding 6))
    (case direction
      (:right
       (values (+ (element-x source) (element-width source) padding)
               (+ (element-y source) (/ (element-height source) 2))
               (- (element-x target) padding)
               (+ (element-y target) (/ (element-height target) 2))))
      (:left
       (values (- (element-x source) padding)
               (+ (element-y source) (/ (element-height source) 2))
               (+ (element-x target) (element-width target) padding)
               (+ (element-y target) (/ (element-height target) 2))))
      (:down
       (values (+ (element-x source) (/ (element-width source) 2))
               (+ (element-y source) (element-height source) padding)
               (+ (element-x target) (/ (element-width target) 2))
               (- (element-y target) padding)))
      (:up
       (values (+ (element-x source) (/ (element-width source) 2))
               (- (element-y source) padding)
               (+ (element-x target) (/ (element-width target) 2))
               (+ (element-y target) (element-height target) padding))))))

(defun build-flowchart (document node-id direction count)
  (unless (member direction '(:up :down :left :right))
    (scene-error (document-pathname document) "Unknown flowchart direction ~S." direction))
  (unless (and (integerp count) (plusp count))
    (scene-error (document-pathname document) "A flowchart requires at least one new node."))
  (let ((source (require-element document node-id :editable t)))
    (unless (flowchart-node-element-p source)
      (scene-error (document-pathname document)
                   "Select one rectangle, diamond, or ellipse to create a flowchart."))
    (let ((current document)
          (first-node-id nil)
          (last-node-id nil))
      (dotimes (index count)
        (multiple-value-bind (x y) (flowchart-node-position source direction count index)
          (multiple-value-bind (next new-node-id)
              (create-shape current (element-type source) x y
                            (element-width source) (element-height source)
                            :style (flowchart-style source))
            (setf current next last-node-id new-node-id)
            (unless first-node-id (setf first-node-id new-node-id))
            (let ((target (document-element current new-node-id)))
              (multiple-value-bind (x1 y1 x2 y2)
                  (flowchart-arrow-endpoints source target direction)
                (multiple-value-bind (next arrow-id)
                    (create-linear current "arrow" x1 y1 x2 y2
                                   :style (flowchart-style source :arrow t)
                                   :start-target-id node-id :end-target-id new-node-id)
                  (declare (ignore arrow-id))
                  (setf current next)))))))
      (values current first-node-id last-node-id))))
