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

;;; Dense dashes

(defun edges-in-rows (outline height)
  "The sum of the numbers of edges that each of HEIGHT rows of pixels has."
  (let ((sum 0))
    (clim3-rendering::map-edges
     (lambda (x1 y1 x2 y2 sign)
       (declare (ignore x1 x2 sign))
       (incf sum (max 0 (- (min height (ceiling y2)) (max 0 (floor y1))))))
     outline)
    sum))

(defun dense-style (style divisor)
  "STYLE with dashes that are DIVISOR times as short."
  (destructuring-bind (thickness dashes phase joint cap) style
    (clim3:line-style :thickness (/ thickness 4)
                      :dashes (if (every #'zerop dashes)
                                  (list (/ 1 4 divisor))
                                  (loop for dash in dashes collect (/ dash 4 divisor)))
                      :dash-phase (/ phase 4) :joint joint :cap cap)))

(defproperty stroke.the-work-for-dense-dashes-is-limited
    ((segments (gen-segments)) (style (gen-style)) (divisor (gen-integer-in 1 4)))
    (:suite :clim3.properties.stroke)
  "Each edge costs a limited amount of work for each row that it is in, no matter
how many edges it crosses."
  (let ((outline (clim3-rendering:stroke-outline
                  (descriptor-path segments) (dense-style style divisor)
                  :area '(0 0 20 20))))
    (holds (<= (clim3-rendering:map-coverage (constantly nil) outline 0 0 20 20)
               (* 1000 (edges-in-rows outline 20))))))

(defun travel-in-row (x1 y1 x2 y2 row)
  "The least and the greatest horizontal position in ROW of the line from X1, Y1 down
to X2, Y2."
  (flet ((position-at (y)
           (+ x1 (* (- x2 x1) (/ (- y y1) (- y2 y1))))))
    (let ((a (if (= y1 y2) x1 (position-at (max y1 row))))
          (b (if (= y1 y2) x2 (position-at (min y2 (1+ row))))))
      (values (min a b) (max a b)))))

(defun travel-in-pixels (polygons width height)
  "The horizontal distance that the sides of POLYGONS travel inside each pixel."
  (let ((result (make-array (list height width) :initial-element 0d0)))
    (flet ((add-side (x1 y1 x2 y2)
             (loop for row from (max 0 (floor y1)) to (min (1- height) (floor y2))
                   do (multiple-value-bind (low high) (travel-in-row x1 y1 x2 y2 row)
                        (loop for column from (max 0 (floor low))
                                to (min (1- width) (floor high))
                              do (incf (aref result row column)
                                       (max 0 (- (min high (1+ column))
                                                 (max low column)))))))))
      (dolist (points polygons result)
        (loop for ((x1 . y1) . rest) on points
              for (x2 . y2) = (if (null rest) (first points) (first rest))
              do (if (< y1 y2)
                     (add-side x1 y1 x2 y2)
                     (add-side x2 y2 x1 y1)))))))

;;; What is covered of a line through a pixel changes only where an edge travels, and the
;;; center of a strip is at most 1/256 away from the other points of the strip.
(defproperty stroke.strips-are-nearly-exact
    ((segments (gen-segments)) (style (gen-style)) (divisor (gen-integer-in 1 3)))
    (:suite :clim3.properties.stroke)
  (let* ((polygons (let ((result '()))
                     (clim3-rendering:map-stroke-polygons
                      (lambda (polygon) (push polygon result))
                      (descriptor-path segments) (dense-style style divisor)
                      :area '(0 0 20 20))
                     result))
         (outline (clim3-rendering:polygons-outline polygons)))
    ;; The exact coverage of more edges takes too long.
    (when (> (clim3-rendering::outline-count outline) 1000)
      (discard))
    (flet ((coverage (maximum-bands)
             (let ((clim3-rendering::*maximum-bands* maximum-bands))
               (coverage-array outline 20 20 :nonzero))))
      (let ((exact (coverage most-positive-fixnum))
            (strips (coverage 0))
            (travel (travel-in-pixels polygons 20 20)))
        (dotimes (row 20)
          (dotimes (column 20)
            (holds (<= (abs (- (aref exact row column) (aref strips row column)))
                       (+ (/ (aref travel row column) 256) 1d-6))
                   "at row ~D, column ~D" row column)))))))

(defproperty stroke.the-number-of-dashes-is-limited
    ((dashes (gen-dashes)) (exponent (gen-integer-in 0 9)) (length (gen-integer-in 1 100))
     (cap (gen-member :butt :round :square)))
    (:suite :clim3.properties.stroke)
  "The number of polygons depends on the length of a line, but not on that of the
dashes."
  (let ((count 0)
        (style (dense-style (list 4 dashes 0 :miter cap) (expt 10 exponent))))
    (block painting
      (clim3-rendering:map-stroke-polygons
       (lambda (polygon)
         (declare (ignore polygon))
         (when (> (incf count) 100000)
           (return-from painting)))
       (clim3:line-path 0 5 length 5) style))
    (holds (<= count (* 200 (1+ length))))))

(defproperty stroke.dashes-without-gaps-are-a-solid-line
    ((segments (gen-segments)) (style (gen-style)) (dash (gen-integer-in 1 20)))
    (:suite :clim3.properties.stroke)
  (flet ((edge-count (dashes)
           (clim3-rendering::outline-count
            (clim3-rendering:stroke-outline
             (descriptor-path segments)
             (descriptor-style (list* (first style) dashes (cddr style)))
             :area '(0 0 20 20)))))
    (holds (= (edge-count '()) (edge-count (list dash 0))))))

(defproperty stroke.short-dashes-cover-their-fraction
    ((dashes (gen-dashes)) (exponent (gen-integer-in 2 9)) (phase (gen-integer-in -50 50))
     (dy (gen-integer-in -20 20)))
    (:suite :clim3.properties.stroke)
  "Where dashes are much shorter than a pixel, the opacity is their part of the line."
  (when (every #'zerop dashes)
    (discard))
  (let* ((all (if (oddp (length dashes)) (append dashes dashes) dashes))
         (fraction (/ (loop for (on) on all by #'cddr sum on) (reduce #'+ all)))
         (path (clim3:line-path 0 10 20 (+ 10 (/ dy 4)))))
    (let ((solid (stroke-coverage path (clim3:line-style :thickness 3) 20 20))
          (dashed (stroke-coverage path (dense-style (list 12 dashes phase :miter :butt)
                                                     (expt 10 exponent))
                                   20 20)))
      (dotimes (i 400)
        (holds (<= (abs (- (* fraction (row-major-aref solid i))
                           (row-major-aref dashed i)))
                   1/16))))))

;;; The paths of these tests also have horizontal and vertical lines.

(defun right-angled-segments (segments)
  (loop with x = 3 and y = 3
        for (kind . numbers) in segments
        for index from 0
        collect (if (eq kind :line)
                    (progn (if (evenp index)
                               (setf x (first numbers))
                               (setf y (second numbers)))
                           (list :line x y))
                    (progn (when (and numbers (not (eq kind :arc)))
                             (setf x (first (last numbers 2))
                                   y (first (last numbers))))
                           (cons kind numbers)))))

(defun segment-end (segment)
  (last (rest segment) 2))

(defun largest-distance (a b)
  (reduce #'max (mapcar (lambda (a b) (abs (- a b))) a b) :initial-value 0))

(defproperty stroke.alignment-keeps-the-pieces-together
    ((segments (gen-segments)) (thickness (gen-integer-in 1 12))
     (alignment (gen-member :snap :pixel)))
    (:suite :clim3.properties.stroke)
  (let* ((path (descriptor-path (right-angled-segments segments)))
         (old (clim3-ext:path-segments path))
         (new (clim3-ext:path-segments
               (clim3-rendering::align-path path (/ thickness 4d0) alignment))))
    (holds (equal (mapcar #'first old) (mapcar #'first new)))
    (loop with start = nil and new-start = nil
          for (segment next) on old
          for (new-segment) on new
          ;; Everything moves by at most 1/2 in each direction.
          do (holds (<= (largest-distance (rest segment) (rest new-segment))
                        (+ 1/2 1d-5)))
             (when (eq (first segment) :move)
               (setf start (rest segment) new-start (rest new-segment)))
             ;; A curve that led back to the start of a closed subpath still
             ;; does.
             (when (and (eq (first next) :close)
                        (< (largest-distance start (segment-end segment)) 1d-9))
               (holds (< (largest-distance new-start (segment-end new-segment))
                         1d-9))))))

;;; The directions in which each segment starts and ends.
(defun segment-directions (segments)
  (loop with x and y and start-x and start-y
        for (kind . numbers) in segments
        for (end-x end-y) = (if (eq kind :close) (list start-x start-y) (last numbers 2))
        unless (eq kind :move)
          collect (destructuring-bind (&optional (x1 end-x) (y1 end-y) (x2 x) (y2 y)
                                       &rest rest)
                      (if (eq kind :curve) numbers '())
                    (declare (ignore rest))
                    (list (list (- x1 x) (- y1 y)) (list (- end-x x2) (- end-y y2))))
        when (eq kind :move)
          do (setf start-x end-x start-y end-y)
        do (setf x end-x y end-y)))

(defun same-direction-or-none-p (a b)
  (let ((size (* (abs (apply #'complex a)) (abs (apply #'complex b))))
        (dot (reduce #'+ (mapcar #'* a b)))
        (cross (- (* (first a) (second b)) (* (second a) (first b)))))
    (or (< (abs (apply #'complex a)) 1d-6)
        (< (abs (apply #'complex b)) 1d-6)
        (and (plusp dot) (< (abs cross) (* 1d-4 size))))))

(defproperty stroke.alignment-keeps-directions
    ((left (gen-integer-in 0 40)) (top (gen-integer-in 0 40))
     (width (gen-integer-in 4 60)) (height (gen-integer-in 4 60))
     (radius (gen-integer-in 1 30)) (thickness (gen-integer-in 1 12)))
    (:suite :clim3.properties.stroke)
  "The sides of a rounded rectangle continue into its corners without a step."
  (let* ((path (clim3:rectangle-path (/ left 4) (/ top 4) (/ (+ left width) 4)
                                     (/ (+ top height) 4) :radius (/ radius 4)))
         (directions (segment-directions
                      (clim3-ext:path-segments
                       (clim3-rendering::align-path path (/ thickness 4d0) :snap)))))
    (loop for ((nil end) . rest) on directions
          for (start) = (first (or rest directions))
          do (holds (same-direction-or-none-p end start)))))
