(cl:in-package #:clim3-properties)

;;; Transformations are lists of steps, the last of which is applied first.

(defun transformation-descriptor-p (value)
  (and (listp value)
       (every (lambda (step)
                (and (consp step) (every #'integerp (rest step))
                     (member (first step) '(:translation :scaling :rotation))))
              value)))

(define-generator gen-transformation () #'transformation-descriptor-p
  (list (frequency
         (1 (tuple :translation (gen-integer-in -20 20) (gen-integer-in -20 20)))
         (1 (tuple :scaling (gen-member -3 -2 -1 1 2 3) (gen-member -3 -2 -1 1 2 3)))
         (1 (tuple :rotation (gen-integer-in -12 12))))
        :max-length 5))

(defun descriptor-transformation (steps)
  (apply #'clim3:compose
         (loop for (kind . numbers) in steps
               collect (ecase kind
                         (:translation (apply #'clim3:translation numbers))
                         (:scaling (apply #'clim3:scaling numbers))
                         (:rotation (clim3:rotation (/ (first numbers) 2)))))))

(defun close-points-p (a b)
  (every (lambda (a b) (< (abs (- a b)) 1d-6)) a b))

(defun image-of (transformation point)
  (multiple-value-list
   (clim3:transform-point transformation (first point) (second point))))

(5am:def-test transformation.nearly-canceling-products (:suite :clim3.properties.transformation)
  (let* ((n (ash 1 27))
         (matrix (clim3:make-transformation n (1- n) (1+ n) n 0 0))
         (inverse (clim3:invert matrix)))
    (multiple-value-bind (x y) (clim3:transform-point inverse 1 0)
      (5am:is (= x n))
      (5am:is (= y (- 1 n))))))

(defproperty transformation.composition-is-application-in-sequence
    ((first (gen-transformation)) (second (gen-transformation))
     (point (gen-drawing-point)))
    (:suite :clim3.properties.transformation)
  (let ((first (descriptor-transformation first))
        (second (descriptor-transformation second)))
    (holds (close-points-p (image-of (clim3:compose second first) point)
                           (image-of second (image-of first point))))))

(defproperty transformation.steps-do-what-they-say
    ((point (gen-drawing-point)) (dx (gen-integer-in -9 9)) (dy (gen-integer-in -9 9))
     (center (gen-drawing-point)))
    (:suite :clim3.properties.transformation)
  (destructuring-bind (x y) point
    (destructuring-bind (cx cy) center
      (holds (close-points-p (image-of (clim3:translation dx dy) point)
                             (list (+ x dx) (+ y dy))))
      (holds (close-points-p (image-of (clim3:scaling dx dy) point)
                             (list (* x dx) (* y dy))))
      (holds (close-points-p (image-of (clim3:rotation (/ pi 2)) point)
                             (list (- y) x)))
      (holds (close-points-p (image-of (clim3:scaling dx dy cx cy) center) center))
      (holds (close-points-p (image-of (clim3:rotation dx cx cy) center) center)))))

(defproperty transformation.inverse
    ((steps (gen-transformation)) (point (gen-drawing-point)))
    (:suite :clim3.properties.transformation)
  (let* ((transformation (descriptor-transformation steps))
         (inverse (clim3:invert transformation)))
    (holds (close-points-p point (image-of inverse (image-of transformation point))))
    (holds (close-points-p point (image-of transformation (image-of inverse point))))))

(defproperty transformation.singular-ones-have-no-inverse
    ((steps (gen-transformation)) (sx (gen-integer-in -3 3)))
    (:suite :clim3.properties.transformation)
  (let ((transformation (clim3:compose (clim3:scaling sx 0)
                                       (descriptor-transformation
                                        (remove :rotation steps :key #'first)))))
    (holds (typep (nth-value 1 (ignore-errors (clim3:invert transformation)))
                  'clim3:singular-transformation))))

(defproperty transformation.fit-maps-the-corners
    ((a (gen-drawing-point)) (b (gen-drawing-point))
     (c (gen-drawing-point)) (d (gen-drawing-point)))
    (:suite :clim3.properties.transformation)
  (when (some #'= a b)
    (discard))
  (let ((fit (apply #'clim3:fit (append a b c d))))
    (holds (close-points-p (image-of fit a) c))
    (holds (close-points-p (image-of fit b) d))))

(defproperty transformation.paths-move-with-their-points
    ((segments (gen-segments)) (steps (gen-transformation)) (point (gen-drawing-point)))
    (:suite :clim3.properties.transformation)
  (let* ((path (descriptor-path segments))
         (transformation (descriptor-transformation steps))
         (image (clim3:transform-path transformation path))
         (x (+ (/ (first point) 4) 1/16))
         (y (+ (/ (second point) 4) 1/16)))
    (multiple-value-bind (left top right bottom) (clim3:path-bounds image)
      (loop for (px . py) in (path-points path)
            for (qx qy) = (image-of transformation (list px py))
            do (holds (<= (- left 1d-6) qx (+ right 1d-6)))
               (holds (<= (- top 1d-6) qy (+ bottom 1d-6)))))
    ;; Curves are replaced by other lines after the transformation, so points
    ;; near the edge do not count. No transformation here makes anything smaller, so both
    ;; are at most *FLATNESS* away from the curve, 0.06 together.
    (unless (on-edge-p path x y 1/8)
      (holds (eq (clim3:path-contains-p path x y)
                 (multiple-value-bind (qx qy)
                     (clim3:transform-point transformation x y)
                   (clim3:path-contains-p image qx qy)))))))
