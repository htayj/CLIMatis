(cl:in-package #:clim3-properties)

;;; Model a union of rectangles by enumerating its pixels.

(define-generator gen-region-rectangles ()
    (lambda (value)
      (and (listp value)
           (every (lambda (box) (and (= (length box) 4) (every #'integerp box))) value)))
  (list (tuple (gen-integer-in -4 4) (gen-integer-in -4 4)
               (gen-integer-in -4 4) (gen-integer-in -4 4)) :max-length 4))

(defun rectangles-region (boxes)
  (reduce #'clim3:region-union boxes :initial-value (clim3:empty-region)
          :key (lambda (box) (apply #'clim3:rectangle-region box))))

(defun rectangles-pixels (boxes)
  (let ((pixels '()))
    (loop for (x1 y1 x2 y2) in boxes
          do (loop for y from (min y1 y2) below (max y1 y2)
                   do (loop for x from (min x1 x2) below (max x1 x2)
                            do (pushnew (list x y) pixels :test #'equal))))
    pixels))

(defun mask-at (mask left top x y)
  (if (array-in-bounds-p mask (- y top) (- x left))
      (aref mask (- y top) (- x left))
      0d0))

(defun check-region-pixels (region pixels)
  (holds (eq (null pixels) (clim3:region-empty-p region)))
  (destructuring-bind (x1 y1 x2 y2) (corners-of-points pixels)
    (when pixels
      (incf x2)
      (incf y2))
    (holds (equal (list x1 y1 x2 y2) (multiple-value-list (clim3:region-bounds region))))
    (multiple-value-bind (mask left top) (clim3:region-mask region)
      (holds (equal (list x1 y1 (- y2 y1) (- x2 x1))
                    (list* left top (array-dimensions mask))))
      (loop for y from -5 to 5
            do (loop for x from -5 to 5
                     for inside-p = (not (null (member (list x y) pixels :test #'equal)))
                     do (holds (eq inside-p (clim3:region-contains-p region x y)))
                        (holds (eq inside-p
                                   (clim3:region-contains-p region (+ x 1/2) (+ y 1/2))))
                        (holds (= (if inside-p 1 0) (mask-at mask left top x y))))))))

(defproperty regions.rectangles-agree-with-sets-of-pixels
    ((first (gen-region-rectangles)) (second (gen-region-rectangles)))
    (:suite :clim3.properties.regions)
  (let ((a (rectangles-region first)) (b (rectangles-region second))
        (p (rectangles-pixels first)) (q (rectangles-pixels second)))
    (check-region-pixels (clim3:region-union a b) (union p q :test #'equal))
    (check-region-pixels (clim3:region-intersection a b) (intersection p q :test #'equal))
    (check-region-pixels (clim3:region-difference a b) (set-difference p q :test #'equal))))

(defproperty regions.a-cut-and-a-join-restore-one-band
    ((x (gen-rational)) (y (gen-rational)) (divisor (gen-integer-in 3 100)))
    (:suite :clim3.properties.regions)
  (let* ((right (+ x (/ 1 divisor))) (bottom (+ y (ash 1 80)))
         (whole (clim3:rectangle-region x y right bottom))
         (cut (clim3:rectangle-region (/ (+ x right) 2) (+ y 1/3) right (1- bottom)))
         (part (clim3:region-difference whole cut))
         (joined (clim3:region-union part cut))
         (bands (clim3-rendering::bands joined)))
    (holds (not (clim3:region-empty-p cut)))
    (holds (clim3:region-empty-p (clim3:region-intersection part cut)))
    (holds (equal (list x y right bottom) (multiple-value-list (clim3:region-bounds joined))))
    (holds (= (length bands) 1))
    (holds (= (length (clim3-rendering::band-sides (first bands))) 2))))

;;; The reference uses strict comparisons.  At a pixel center on a side,
;;; look just to its right.  A different crossing of a side with vertices
;;; on the quarter grid is at least 1/128 away from the center.

(defproperty regions.paths-agree-with-winding-and-area
    ((descriptors (gen-drawing-polygons)) (rule (gen-member :nonzero :even-odd))
     (column (gen-integer-in 0 7)) (row (gen-integer-in 0 7)))
    (:suite :clim3.properties.regions :cost :heavy)
  (let* ((polygons (mapcar #'drawing-polygon descriptors))
         (edges (polygon-edges polygons))
         (path (apply #'clim3:combine-paths (mapcar #'clim3:polygon-path polygons)))
         (region (clim3:path-region path :rule rule))
         (pixel (clim3:rectangle-region column row (1+ column) (1+ row)))
         (coverage (exact-coverage polygons column row rule)))
    (dotimes (y 8)
      (dotimes (x 8)
        (let ((n (winding-number (cons (+ x 1/2 1/1024) (+ y 1/2)) edges)))
          (holds (eq (if (eq rule :nonzero) (/= n 0) (oddp n))
                     (clim3:region-contains-p region (+ x 1/2) (+ y 1/2)))))))
    (flet ((check (part expected)
             (multiple-value-bind (mask left top) (clim3:region-mask part)
               (holds (< (abs (- (mask-at mask left top column row) expected)) 1d-5)))))
      (check (clim3:region-intersection pixel region) coverage)
      (check (clim3:region-difference pixel region) (- 1 coverage)))))

(defproperty regions.curves-and-strokes-cover-the-same-pixels-as-the-renderer
    ((rx (gen-integer-in 2 6)) (ry (gen-integer-in 2 6)) (stroke (gen-boolean)))
    (:suite :clim3.properties.regions :cost :heavy)
  (let* ((path (clim3:ellipse-path 8 8 rx ry))
         (style (when stroke (clim3:line-style :thickness 2)))
         (outline (if stroke
                      (clim3-rendering:stroke-outline path style)
                      (clim3-rendering:path-outline path)))
         (pixels (coverage-array outline 16 16 :nonzero)))
    (multiple-value-bind (mask left top)
        (clim3:region-mask (clim3:path-region path :line-style style))
      (dotimes (y 16)
        (dotimes (x 16)
          (holds (< (abs (- (aref pixels y x) (mask-at mask left top x y))) 1d-5)))))))

(defproperty regions.transforming-a-frame-moves-the-hole-too
    ((a (gen-integer-in -3 3)) (b (gen-integer-in -3 3))
     (c (gen-integer-in -3 3)) (d (gen-integer-in -3 3)))
    (:suite :clim3.properties.regions)
  (let* ((transform (clim3:make-transformation a b c d 4 -5))
         (frame (clim3:region-difference (clim3:rectangle-region -3 -2 5 6)
                                         (clim3:rectangle-region 0 0 3 4)))
         (image (clim3:transform-region transform frame))
         (outline (clim3:combine-paths (clim3:rectangle-path -3 -2 5 6)
                                       (clim3:rectangle-path 0 0 3 4)))
         (path (clim3:transform-path transform outline))
         (expected (clim3:path-region path :rule :even-odd)))
    (holds (eq (clim3:region-empty-p image) (= (* a d) (* b c))))
    (unless (clim3:region-empty-p image)
      (holds (equalp (multiple-value-list (clim3:path-bounds path))
                     (multiple-value-list (clim3:region-bounds image)))))
    (holds (clim3:region-empty-p (clim3:region-difference image expected)))
    (holds (clim3:region-empty-p (clim3:region-difference expected image)))))

(defclass sensitive-mask (clim3:visit clim3:masked) ())

(defun visits-mask-p (zone x y)
  (clim3-ext:map-over-zones-at-position
   (lambda (child hpos vpos)
     (declare (ignore hpos vpos))
     (when (eq child zone) (return-from visits-mask-p t)))
   zone x y))

(defproperty regions.mask-and-pointer-use-the-same-origin
    ((quarters (gen-integer-in 1 15)) (left (gen-integer-in -12 12))
     (top (gen-integer-in -12 12)))
    (:suite :clim3.properties.regions)
  (let* ((width (/ quarters 4))
         (region (clim3:rectangle-region left top (+ left width) (+ top 2))))
    (multiple-value-bind (mask x y) (clim3:region-mask region)
      (let* ((zone (make-instance 'sensitive-mask :opacities mask :ink clim3:+black+
                                  :inside-p (clim3:region-hit-test region x y)))
             (pixels (painting (4 2)
                       (give-natural-size zone)
                       (clim3:with-zone zone (clim3-ext:paint zone)))))
        (holds (equal (list left top) (list x y)))
        (dotimes (i 4)
          (let ((opacity (max 0 (min 1 (- width i)))))
            (holds (<= (abs (- (* 255 (- 1 opacity)) (ldb (byte 8 0) (aref pixels 0 i)))) 1))))
        (loop for i from -1 to 16
              do (holds (eq (<= 0 i (1- quarters))
                            (visits-mask-p zone (- (/ i 4) 1/2) 0))))))))
