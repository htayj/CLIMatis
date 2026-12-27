(cl:in-package #:clim3-properties)

;;; Points are lists (x y) in quarters of a pixel.

(defun drawing-point-p (value)
  (and (consp value) (= (length value) 2) (every #'integerp value)))

(defun drawing-points-p (value)
  (and (listp value) (every #'drawing-point-p value)))

(define-generator gen-drawing-point (&optional (low 0) (high 32)) #'drawing-point-p
  (tuple (gen-integer-in low high) (gen-integer-in low high)))

(define-generator gen-drawing-polygons ()
    (lambda (value) (and (listp value) (every #'drawing-points-p value)))
  (list (list (gen-drawing-point) :max-length 7) :max-length 3))

(defun drawing-polygon (points &optional (dx 0) (dy 0))
  "The points as the painting functions want them."
  (loop for (x y) in points collect (cons (+ dx (/ x 4)) (+ dy (/ y 4)))))

;;; Painting without a zone.

(defparameter *drawing-ink* (clim3:make-color 0 0 0))

(defun call-with-painting (function width height)
  "Call FUNCTION with the origin at the upper-left corner of a white array and
return the array."
  (let ((clim3:*port* (make-instance 'test-port))
        (pixels (make-array (list height width) :element-type '(unsigned-byte 32)
                                                :initial-element #xffffff)))
    (clim3-framebuffer::with-entire-array (width height)
      (let ((clim3-framebuffer::*pixel-array* pixels))
        (funcall function)))
    pixels))

(defmacro painting ((width height) &body body)
  `(call-with-painting (lambda () ,@body) ,width ,height))

(defun blank-p (pixels)
  (loop for i from 0 below (array-total-size pixels)
        always (= (row-major-aref pixels i) #xffffff)))

(defun painted-area (pixels)
  "The number of pixels that black ink covers, as a sum of fractions."
  (loop for i from 0 below (array-total-size pixels)
        sum (/ (- 255 (ldb (byte 8 0) (row-major-aref pixels i))) 255)))

;;; Exact areas in rational arithmetic. A square is cut along the line of every
;;; edge of the polygons. All points of a piece then have the same winding
;;; number.

(defun shoelace (points)
  (/ (loop for ((x1 . y1) . rest) on points
           for (x2 . y2) = (or (first rest) (first points))
           sum (- (* x1 y2) (* x2 y1)))
     2))

(defun side-of-line (point a b)
  (- (* (- (car b) (car a)) (- (cdr point) (cdr a)))
     (* (- (cdr b) (cdr a)) (- (car point) (car a)))))

(defun half-of-piece (piece a b sign)
  "The part of the convex polygon PIECE on one side of the line through A and B."
  (loop for (p . rest) on piece
        for q = (or (first rest) (first piece))
        for p-side = (* sign (side-of-line p a b))
        for q-side = (* sign (side-of-line q a b))
        when (>= p-side 0)
          collect p
        when (minusp (* p-side q-side))
          collect (let ((s (/ p-side (- p-side q-side))))
                    (cons (+ (car p) (* s (- (car q) (car p))))
                          (+ (cdr p) (* s (- (cdr q) (cdr p))))))))

(defun cut-piece (piece a b)
  (remove-if (lambda (half) (or (null half) (zerop (shoelace half))))
             (list (half-of-piece piece a b 1) (half-of-piece piece a b -1))))

(defun polygon-edges (polygons)
  (loop for polygon in polygons
        append (loop for (p . rest) on polygon
                     for q = (or (first rest) (first polygon))
                     unless (equal p q) collect (cons p q))))

(defun winding-number (point edges)
  (loop for (a . b) in edges
        for side = (side-of-line point a b)
        when (and (<= (cdr a) (cdr point)) (< (cdr point) (cdr b)) (minusp side))
          sum 1
        when (and (<= (cdr b) (cdr point)) (< (cdr point) (cdr a)) (plusp side))
          sum -1))

(defun piece-center (piece)
  (cons (/ (reduce #'+ piece :key #'car) (length piece))
        (/ (reduce #'+ piece :key #'cdr) (length piece))))

(defun exact-coverage (polygons column row rule)
  "The fraction of the pixel at COLUMN, ROW that is inside POLYGONS."
  (let ((edges (polygon-edges polygons))
        (pieces (list (list (cons column row) (cons (1+ column) row)
                            (cons (1+ column) (1+ row)) (cons column (1+ row))))))
    (loop for (a . b) in edges
          do (setf pieces (loop for piece in pieces
                                append (cut-piece piece a b))))
    (loop for piece in pieces
          for winding = (winding-number (piece-center piece) edges)
          when (ecase rule
                 (:nonzero (/= winding 0))
                 (:even-odd (oddp winding)))
            sum (abs (shoelace piece)))))

;;; Filling.

(defun outline-coverage (polygons left top right bottom rule)
  "An array of what MAP-COVERAGE says about the pixels of an area."
  (let ((result (make-array (list (- bottom top) (- right left))
                            :initial-element 0d0)))
    (clim3-rendering:map-coverage
     (lambda (row coverage start end)
       (loop for column from start below end
             do (setf (aref result (- row top) (- column left))
                      (aref coverage (- column left)))))
     (clim3-rendering:polygons-outline polygons)
     left top right bottom :rule rule)
    result))

(5am:def-test drawing.snapping-respects-the-tie-direction (:suite :clim3.properties.drawing)
  (let* ((path (clim3:line-path 0 1 10 1))
         (style (clim3:line-style))
         (clim3-rendering:*line-alignment* :snap)
         (clim3-rendering:*half-down-p* nil))
    (5am:is (= 1.5d0 (cdr (caar (clim3-rendering:aligned-lines path style)))))
    (let ((clim3-rendering:*half-down-p* t))
      (5am:is (= 0.5d0 (cdr (caar (clim3-rendering:aligned-lines path style))))))))

(defproperty drawing.coverage-is-exact
    ((polygons (gen-drawing-polygons))
     (rule (gen-member :nonzero :even-odd))
     (left (gen-integer-in 0 4))
     (top (gen-integer-in 0 4)))
    (:suite :clim3.properties.drawing :cost :heavy :max-size 20)
  (let* ((polygons (mapcar #'drawing-polygon polygons))
         (coverage (outline-coverage polygons left top 7 7 rule)))
    (loop for row from top below 7
          do (loop for column from left below 7
                   do (holds (< (abs (- (exact-coverage polygons column row rule)
                                        (aref coverage (- row top) (- column left))))
                                1d-4)
                             "at row ~D, column ~D: ~F, not ~F" row column
                             (aref coverage (- row top) (- column left))
                             (exact-coverage polygons column row rule))))))

(defun star-polygon (radii)
  "A simple polygon around the point 20, 20 with corners at the given distances."
  (loop with count = (length radii)
        for radius in radii
        for i from 0
        for angle = (/ (* 2 pi i) count)
        collect (cons (+ 20 (* radius (cos angle))) (+ 20 (* radius (sin angle))))))

(defproperty drawing.painted-area-is-the-area-of-the-polygon
    ((radii (list (gen-integer-in 1 19) :max-length 12)))
    (:suite :clim3.properties.drawing)
  (when (< (length radii) 3)
    (discard))
  (let ((points (star-polygon radii)))
    (holds (< (abs (- (abs (shoelace points))
                      (painted-area
                       (painting (40 40)
                         (clim3:paint-polygons (list points) *drawing-ink*)))))
              2))))

(defproperty drawing.triangles-are-painted
    ((a (gen-drawing-point 0 240)) (b (gen-drawing-point 0 240))
     (c (gen-drawing-point 0 240)))
    (:suite :clim3.properties.drawing)
  (let ((points (drawing-polygon (list a b c))))
    (holds (< (abs (- (abs (shoelace points))
                      (painted-area
                       (painting (60 60)
                         (clim3:paint-polygons (list points) *drawing-ink*)))))
              2))))

(defproperty drawing.degenerate-polygons-paint-nothing
    ((point (gen-drawing-point)) (count (gen-integer-in 0 3))
     (dx (gen-integer-in -4 4)) (dy (gen-integer-in -4 4)))
    (:suite :clim3.properties.drawing)
  (let ((points (loop for i from 0 below count
                      collect (list (+ (first point) (* i dx))
                                    (+ (second point) (* i dy))))))
    (holds (blank-p (painting (10 10)
                      (clim3:paint-polygons
                       (if (zerop count) '() (list (drawing-polygon points)))
                       *drawing-ink*))))))

(defproperty drawing.empty-lists-paint-nothing ((count (gen-integer-in 0 0)))
    (:suite :clim3.properties.drawing)
  (declare (ignore count))
  (holds (blank-p (painting (4 4) (clim3:paint-trapezoids '() *drawing-ink*))))
  (holds (blank-p (painting (4 4) (clim3:paint-polygons '() *drawing-ink*))))
  (holds (blank-p (painting (4 4) (clim3:paint-paths '() *drawing-ink* 3)))))

(defun outside-is-blank-p (pixels left top right bottom)
  (loop for row from 0 below (array-dimension pixels 0)
        always (loop for column from 0 below (array-dimension pixels 1)
                     always (or (and (<= left column (1- right)) (<= top row (1- bottom)))
                                (= (aref pixels row column) #xffffff)))))

(defun same-area-p (a b left top right bottom)
  (loop for row from top below bottom
        always (loop for column from left below right
                     always (= (aref a row column) (aref b row column)))))

(defproperty drawing.clipping-the-painting-equals-painting-through-a-clip
    ((points (list (gen-drawing-point -20 100) :max-length 8))
     (left (gen-integer-in 0 15)) (top (gen-integer-in 0 15))
     (width (gen-integer-in 0 15)) (height (gen-integer-in 0 15)))
    (:suite :clim3.properties.drawing)
  (flet ((draw (dx dy)
           (clim3:paint-polygons (list (drawing-polygon points dx dy)) *drawing-ink*)))
    (let ((all (painting (30 30) (draw 0 0)))
          (part (painting (30 30)
                  (clim3:with-area (left top width height)
                    (draw (- left) (- top))))))
      (holds (same-area-p all part left top (+ left width) (+ top height)))
      (holds (outside-is-blank-p part left top (+ left width) (+ top height))))))

(defproperty drawing.moving-by-whole-pixels-moves-the-pixels
    ((points (list (gen-drawing-point) :max-length 8))
     (dx (gen-integer-in 0 20)) (dy (gen-integer-in 0 20)))
    (:suite :clim3.properties.drawing)
  (flet ((draw () (clim3:paint-polygons (list (drawing-polygon points)) *drawing-ink*)))
    (let ((original (painting (9 9) (draw)))
          (moved (painting (30 30) (clim3:with-position (dx dy) (draw)))))
      (dotimes (row 9)
        (dotimes (column 9)
          (holds (= (aref original row column) (aref moved (+ row dy) (+ column dx)))))))))

(defproperty drawing.large-polygons-cost-what-is-visible
    ((exponent (gen-integer-in 3 6)))
    (:suite :clim3.properties.drawing :max-size 4)
  (let* ((radius (expt 10 exponent))
         (points (loop for i from 0 below 64
                       for angle = (/ (* 2 pi i) 64)
                       collect (cons (* radius (cos angle)) (* radius (sin angle)))))
         (before (sb-ext:get-bytes-consed)))
    (holds (= 2500 (painted-area
                    (painting (50 50)
                      (clim3:paint-polygons (list points) *drawing-ink*)))))
    (holds (< (- (sb-ext:get-bytes-consed) before) 5000000))))
