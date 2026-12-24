(cl:in-package #:clim3-properties)

(defun stroke-coverage (path style width height &rest arguments)
  (coverage-array (apply #'clim3-rendering:stroke-outline path style arguments)
                  width height :nonzero))

(defun array-sum (array)
  (loop for i from 0 below (array-total-size array)
        sum (row-major-aref array i)))

(defun largest-difference (a b)
  (loop for i from 0 below (array-total-size a)
        maximize (abs (- (row-major-aref a i) (row-major-aref b i)))))

(defun distance-coverage (points half width height)
  "The fraction of each pixel that is at most HALF away from the lines between
POINTS, estimated from 8 by 8 samples."
  (let ((result (make-array (list height width) :initial-element 0d0)))
    (dotimes (row height result)
      (dotimes (column width)
        (setf (aref result row column)
              (/ (loop for i from 0 below 64
                       count (multiple-value-bind (v h) (floor i 8)
                               (let ((x (+ column (/ (+ h 0.5d0) 8)))
                                     (y (+ row (/ (+ v 0.5d0) 8))))
                                 (loop for ((x1 . y1) (x2 . y2)) on points
                                       while x2
                                         thereis (<= (clim3-rendering::distance-to-line
                                                      x y x1 y1 x2 y2)
                                                     half)))))
                 64d0))))))

(defproperty stroke.round-strokes-are-what-is-near-the-path
    ((points (list (gen-drawing-point) :max-length 5))
     (thickness (gen-integer-in 1 24)))
    (:suite :clim3.properties.stroke :cost :heavy)
  (when (null (rest points))
    (discard))
  (let* ((points (drawing-polygon points 2 2))
         (thickness (/ thickness 4)))
    (when (every (lambda (point) (equal point (first points))) points)
      (discard))
    (holds (< (largest-difference
               (stroke-coverage (clim3:polyline-path points)
                                (clim3:line-style :thickness thickness
                                                  :joint :round :cap :round)
                                13 13)
               (distance-coverage points (/ thickness 2) 13 13))
              0.2d0))))

(defproperty stroke.rectangles-have-corners
    ((left (gen-integer-in 12 40)) (top (gen-integer-in 12 40))
     (width (gen-integer-in 1 40)) (height (gen-integer-in 1 40))
     (thickness (gen-integer-in 1 24)))
    (:suite :clim3.properties.stroke)
  (destructuring-bind (left top width height half)
      (mapcar (lambda (number) (/ number 4))
              (list left top width height (/ thickness 2)))
    (flet ((rectangle (amount)
             (let ((x1 (- left amount)) (y1 (- top amount))
                   (x2 (+ left width amount)) (y2 (+ top height amount)))
               (if (and (< x1 x2) (< y1 y2))
                   `(((,x1 . ,y1) (,x2 . ,y1) (,x2 . ,y2) (,x1 . ,y2)))
                   '()))))
      (holds (< (largest-difference
                 (stroke-coverage (clim3:rectangle-path left top (+ left width)
                                                        (+ top height))
                                  (clim3:line-style :thickness (* 2 half))
                                  30 30)
                 (coverage-array (clim3-rendering:polygons-outline
                                  (append (rectangle half) (rectangle (- half))))
                                 30 30 :even-odd))
                1d-4)))))

(defproperty stroke.circles-lose-no-ink
    ((radius (gen-integer-in 4 60)) (thickness (gen-integer-in 1 60)))
    (:suite :clim3.properties.stroke)
  (let ((radius (/ radius 4)) (thickness (/ thickness 4)))
    (when (> thickness (* 2 radius))
      (discard))
    (let ((area (* 2 pi radius thickness)))
      (holds (< (abs (- 1 (/ (array-sum
                              (stroke-coverage
                               (clim3:ellipse-path 25 25 radius radius)
                               (clim3:line-style :thickness thickness) 50 50))
                             area)))
                0.03d0)))))

(defun gen-dashes ()
  (generator (list (gen-integer-in 0 20) :max-length 4)))

(defun dashes-length (dashes phase length)
  "How much of a line of the given length is covered by dashes, found by walking
along it in steps of a quarter."
  (let ((dashes (if (oddp (length dashes)) (append dashes dashes) dashes)))
    (loop with period = (reduce #'+ dashes)
          for i from 0 below length
          for position = (mod (+ i phase) period)
          count (evenp (loop for dash in dashes
                             for index from 0
                             when (< position dash) return index
                             do (decf position dash))))))

(defproperty stroke.dashes-follow-the-pattern
    ((dashes (gen-dashes)) (phase (gen-integer-in -50 50))
     (length (gen-integer-in 1 200)))
    (:suite :clim3.properties.stroke)
  (when (every #'zerop dashes)
    (discard))
  (let ((style (clim3:line-style
                :thickness 2 :dash-phase (/ phase 4)
                :dashes (loop for dash in dashes collect (/ dash 4)))))
    (holds (< (abs (- (* 2 (/ (dashes-length dashes phase length) 4))
                      (array-sum (stroke-coverage
                                  (clim3:line-path 0 5 (/ length 4) 5)
                                  style 50 10))))
              1d-1))))

(defun gen-style ()
  "Keyword arguments of LINE-STYLE, with lengths in quarters."
  (generator (tuple (gen-integer-in 1 20) (gen-dashes) (gen-integer-in -30 30)
                    (gen-member :miter :round :bevel)
                    (gen-member :butt :round :square))))

(defun descriptor-style (descriptor)
  (destructuring-bind (thickness dashes phase joint cap) descriptor
    (clim3:line-style :thickness (/ thickness 4)
                      :dashes (if (every #'zerop dashes)
                                  '()
                                  (loop for dash in dashes collect (/ dash 4)))
                      :dash-phase (/ phase 4)
                      :joint joint :cap cap)))

(defproperty stroke.reversing-a-path-changes-nothing
    ((points (list (gen-drawing-point 0 60) :max-length 6))
     (style (gen-style)) (closed-p (gen-boolean)))
    (:suite :clim3.properties.stroke)
  (let ((points (drawing-polygon points))
        (style (descriptor-style (list* (first style) '() (cddr style)))))
    (flet ((coverage (points)
             (stroke-coverage (if closed-p
                                  (clim3:polygon-path points)
                                  (clim3:polyline-path points))
                              style 20 20)))
      (holds (< (largest-difference (coverage points) (coverage (reverse points)))
                1d-4)))))

(defproperty stroke.painting-through-a-clip
    ((segments (gen-segments)) (style (gen-style))
     (left (gen-integer-in 0 12)) (top (gen-integer-in 0 12))
     (width (gen-integer-in 0 8)) (height (gen-integer-in 0 8)))
    (:suite :clim3.properties.stroke)
  (let ((path (descriptor-path segments))
        (style (descriptor-style style)))
    (let ((all (painting (20 20) (clim3:stroke-path path *drawing-ink* style)))
          (part (painting (20 20)
                  (clim3:with-area (left top width height)
                    (clim3:with-position ((- left) (- top))
                      (clim3:stroke-path path *drawing-ink* style))))))
      (dotimes (row 20)
        (dotimes (column 20)
          (holds (close-pixels-p
                  (aref part row column)
                  (if (and (< -1 (- row top) height) (< -1 (- column left) width))
                      (aref all row column)
                      #xffffff))))))))

(defproperty stroke.long-dashed-lines-cost-what-is-visible
    ((exponent (gen-integer-in 3 9)) (phase (gen-integer-in 0 20)))
    (:suite :clim3.properties.stroke)
  (let* ((length (expt 10 exponent))
         (style (clim3:line-style :thickness 2 :dashes '(3 7) :dash-phase phase)))
    (flet ((draw (start)
             (painting (40 5)
               (clim3:stroke-path (clim3:line-path start 2 (+ start length) 2)
                                  *drawing-ink* style))))
      (holds (same-area-p (draw 0) (draw (- (* 10 (floor length 25)))) 0 0 40 5)))))

(defproperty stroke.containment-agrees-with-the-pixels
    ((segments (gen-segments)) (style (gen-style)))
    (:suite :clim3.properties.stroke)
  (let* ((path (descriptor-path segments))
         (style (descriptor-style style))
         (coverage (stroke-coverage path style 16 16)))
    (loop for row from 0 below 16 by 3
          do (loop for column from 0 below 16
                   for alpha = (aref coverage row column)
                   for x = (+ column 1/2)
                   for y = (+ row 1/2)
                   do (when (= alpha 1)
                        (holds (clim3:path-contains-p path x y :line-style style)))
                      (when (= alpha 0)
                        (holds (not (clim3:path-contains-p path x y
                                                           :line-style style))))
                      (when (plusp alpha)
                        (holds (clim3:path-contains-p path x y :line-style style
                                                               :tolerance 3/4)))))))

(defproperty stroke.styles-are-equal-when-their-components-are
    ((style (gen-style)) (other (gen-style)))
    (:suite :clim3.properties.stroke)
  (flet ((components (style)
           (clim3-ext:line-style-components (descriptor-style style))))
    (holds (equal (components style) (components (copy-tree style))))
    (holds (eq (equalp (components style) (components other))
               (equal (components style) (components other))))))

(defproperty stroke.snapped-lines-cover-whole-pixels
    ((x1 (gen-integer-in 6 30)) (y1 (gen-integer-in 6 30)) (x2 (gen-integer-in 6 30))
     (y2 (gen-integer-in 6 30)) (thickness (gen-integer-in 1 6)))
    (:suite :clim3.properties.stroke)
  (let ((coverage (stroke-coverage (clim3:rectangle-path x1 y1 x2 y2)
                                   (clim3:line-style :thickness thickness) 40 40
                                   :alignment :snap)))
    (dotimes (i (array-total-size coverage))
      (holds (member (row-major-aref coverage i) '(0 1) :test #'=)))))

(defproperty stroke.alignment-moves-ink-by-less-than-a-pixel
    ((points (list (gen-drawing-point 0 60) :max-length 6))
     (thickness (gen-integer-in 1 6)) (alignment (gen-member :pixel :snap)))
    (:suite :clim3.properties.stroke)
  (dolist (subpath (clim3-rendering::path-subpaths
                    (clim3:polyline-path (drawing-polygon points))))
    (loop for (x . y) in (clim3-rendering::subpath-polygon subpath)
          for (u . v) in (clim3-rendering::subpath-polygon
                          (clim3-rendering::align-subpath
                           subpath (float thickness 1d0) alignment))
          do (holds (<= (abs (- u x)) 1/2))
             (holds (<= (abs (- v y)) 1/2)))))
