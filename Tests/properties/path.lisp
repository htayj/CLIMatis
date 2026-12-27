(cl:in-package #:clim3-properties)

;;; A path is described by its segments, with coordinates in quarters of a
;;; pixel. The first segment of a path is replaced by a :MOVE.

(defun segment-descriptor-p (value)
  (and (consp value)
       (every #'integerp (rest value))
       (eql (length (rest value))
            (case (first value) ((:move :line) 2) (:curve 6) (:arc 6) (:close 0)))))

(defun segment-descriptors-p (value)
  (and (listp value) (every #'segment-descriptor-p value)))

(defun gen-quarters ()
  (gen-integer-in 0 48))

(define-generator gen-segment () #'segment-descriptor-p
  (frequency (1 (tuple :move (gen-quarters) (gen-quarters)))
             (4 (tuple :line (gen-quarters) (gen-quarters)))
             (3 (tuple :curve (gen-quarters) (gen-quarters) (gen-quarters)
                       (gen-quarters) (gen-quarters) (gen-quarters)))
             ;; The angles are in eighths of a turn.
             (2 (tuple :arc (gen-quarters) (gen-quarters)
                       (gen-integer-in 0 24) (gen-integer-in 0 24)
                       (gen-integer-in -8 8) (gen-integer-in -8 8)))
             (1 (tuple :close))))

(define-generator gen-segments () #'segment-descriptors-p
  (list (gen-segment) :max-length 6))

(defun descriptor-segments (segments)
  (cons '(:move 3 3)
        (loop for (kind . numbers) in segments
              collect (cons kind
                            (if (eq kind :arc)
                                (append (loop for number in (subseq numbers 0 4)
                                              collect (/ number 4))
                                        (loop for number in (subseq numbers 4)
                                              collect (* number (/ pi 4))))
                                (loop for number in numbers collect (/ number 4)))))))

(defun descriptor-path (segments)
  (clim3:make-path (descriptor-segments segments)))

(defun coverage-array (outline width height rule)
  (let ((result (make-array (list height width) :initial-element 0d0)))
    (clim3-rendering:map-coverage
     (lambda (row coverage start end)
       (loop for column from start below end
             do (setf (aref result row column) (aref coverage column))))
     outline 0 0 width height :rule rule)
    result))

(defun path-points (path)
  "The points of the lines that replace PATH."
  (loop for subpath in (clim3-rendering::path-subpaths path)
        append (clim3-rendering::subpath-polygon subpath)))

(defun on-edge-p (path x y &optional (distance 1d-6))
  "True if the point is that close to the outline of PATH when it is filled. The line that
closes an open subpath is a part of it."
  (loop for subpath in (clim3-rendering::path-subpaths path)
          thereis (clim3-rendering::near-polygon-p
                   x y (clim3-rendering::subpath-polygon subpath) distance)))

(defproperty path.containment-agrees-with-the-pixels
    ((segments (gen-segments)) (rule (gen-member :nonzero :even-odd)))
    (:suite :clim3.properties.path)
  (let* ((path (descriptor-path segments))
         (coverage (coverage-array (clim3-rendering:path-outline path) 20 20 rule)))
    (dotimes (row 20)
      (dotimes (column 20)
        (let ((alpha (aref coverage row column))
              (inside-p (clim3:path-contains-p path (+ column 1/2) (+ row 1/2)
                                               :rule rule)))
          ;; A point on an edge can be inside a path without an area, or in a
          ;; gap without an area.
          (when (or (and (= alpha 0) inside-p)
                    (and (= alpha 1) (not inside-p)))
            (holds (on-edge-p path (+ column 1/2) (+ row 1/2)))))))))

(defproperty path.bounds-are-those-of-the-points
    ((segments (gen-segments)))
    (:suite :clim3.properties.path)
  (let* ((path (descriptor-path segments))
         (points (path-points path)))
    (multiple-value-bind (left top right bottom) (clim3:path-bounds path)
      (loop for (x . y) in points
            do (holds (<= (- left 1d-6) x (+ right 1d-6)))
               (holds (<= (- top 1d-6) y (+ bottom 1d-6))))
      ;; A segment :MOVE alone counts for the bounds but has no points.
      (when (and points (not (find :move segments :key #'first)))
        (flet ((close-p (a b) (< (abs (- a b)) 0.05d0)))
          (holds (close-p left (reduce #'min points :key #'car)))
          (holds (close-p top (reduce #'min points :key #'cdr)))
          (holds (close-p right (reduce #'max points :key #'car)))
          (holds (close-p bottom (reduce #'max points :key #'cdr))))))))

(defproperty path.combining-unites-the-bounds
    ((a (gen-segments)) (b (gen-segments)))
    (:suite :clim3.properties.path)
  (let ((a (descriptor-path a)) (b (descriptor-path b)))
    (holds (equal (multiple-value-list (clim3:path-bounds (clim3:combine-paths a b)))
                  (mapcar #'funcall (list #'min #'min #'max #'max)
                          (multiple-value-list (clim3:path-bounds a))
                          (multiple-value-list (clim3:path-bounds b)))))))

(defproperty path.curves-are-near-their-lines
    ((points (tuple (gen-drawing-point -400 400) (gen-drawing-point -400 400)
                    (gen-drawing-point -400 400) (gen-drawing-point -400 400)))
     (step (gen-integer-in 0 64)))
    (:suite :clim3.properties.path)
  (destructuring-bind ((x0 y0) (x1 y1) (x2 y2) (x3 y3)) points
    (let* ((path (clim3:make-path `((:move ,x0 ,y0) (:curve ,x1 ,y1 ,x2 ,y2 ,x3 ,y3))))
           (s (/ step 64))
           (x (clim3-rendering::cubic x0 x1 x2 x3 s))
           (y (clim3-rendering::cubic y0 y1 y2 y3 s))
           (points (path-points path)))
      (holds (< (loop for ((xa . ya) (xb . yb)) on points
                      while xb
                      minimize (clim3-rendering::distance-to-line x y xa ya xb yb)
                        into result
                      finally (return (or result 0)))
                0.031d0)))))

(defproperty path.ellipses-are-ellipses
    ((cx (gen-integer-in 0 100)) (cy (gen-integer-in 0 100))
     (rx (gen-integer-in 1 900)) (ry (gen-integer-in 1 900))
     (start (gen-integer-in -20 20)) (end (gen-integer-in -20 20)))
    (:suite :clim3.properties.path)
  (dolist (path (list (clim3:ellipse-path cx cy rx ry)
                      (clim3:ellipse-path cx cy rx ry :start start :end end)))
    (loop for (x . y) in (path-points path)
          do (holds (< (abs (- 1 (+ (expt (/ (- x cx) rx) 2)
                                    (expt (/ (- y cy) ry) 2))))
                       1d-4)))))

(defproperty path.rounded-rectangles-are-inside-the-rectangle
    ((x1 (gen-integer-in 0 20)) (y1 (gen-integer-in 0 20))
     (x2 (gen-integer-in 0 20)) (y2 (gen-integer-in 0 20)) (radius (gen-integer-in 0 12)))
    (:suite :clim3.properties.path)
  (when (or (= x1 x2) (= y1 y2))
    (discard))
  (let* ((path (clim3:rectangle-path x1 y1 x2 y2 :radius radius))
         (width (abs (- x2 x1))) (height (abs (- y2 y1)))
         (radius (min radius (/ width 2) (/ height 2)))
         (area (loop for i across (clim3-runtime:storage-vector
                                   (nth-value 0 (clim3-rendering:render-outline
                                                 (clim3-rendering:path-outline path))))
                     sum i)))
    (multiple-value-bind (left top right bottom) (clim3:path-bounds path)
      (loop for (a b) in `((,left ,(min x1 x2)) (,top ,(min y1 y2))
                           (,right ,(max x1 x2)) (,bottom ,(max y1 y2)))
            do (holds (< (abs (- a b)) 1d-3))))
    (holds (< (abs (- area (- (* width height) (* (- 4 pi) radius radius)))) 1))))

(defproperty path.invalid-segments-are-refused
    ((segment (gen-member '(:line 1 2) '(:close) '(:curve 1 2 3 4 5 6) '(:move 1)
                          '(:move 1 nil) '(:arc 1 2 3) '(:jump 1 2) '(:move . 1) 7)))
    (:suite :clim3.properties.path)
  (holds (typep (nth-value 1 (ignore-errors (clim3:make-path (list segment))))
                'simple-error)))
