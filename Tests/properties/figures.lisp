(cl:in-package #:clim3-properties)

;;; Figure descriptors, with lengths in quarters of a pixel:
;;;
;;;   (:line x1 y1 x2 y2) (:arrow x1 y1 x2 y2)
;;;   (:rectangle x1 y1 x2 y2 radius) (:ellipse cx cy rx ry)
;;;   (:polygon points) (:polyline points)

(defun figure-descriptor-p (value)
  (and (consp value)
       (case (first value)
         ((:line :arrow :ellipse)
          (and (= (length value) 5) (every #'integerp (rest value))))
         (:rectangle (and (= (length value) 6) (every #'integerp (rest value))))
         ((:polygon :polyline) (drawing-points-p (second value))))))

(define-generator gen-figure () #'figure-descriptor-p
  (frequency
   (2 (tuple :line (gen-quarters) (gen-quarters) (gen-quarters) (gen-quarters)))
   (2 (tuple :arrow (gen-quarters) (gen-quarters) (gen-quarters) (gen-quarters)))
   (2 (tuple :rectangle (gen-quarters) (gen-quarters) (gen-quarters) (gen-quarters)
             (gen-integer-in 0 12)))
   (2 (tuple :ellipse (gen-quarters) (gen-quarters)
             (gen-integer-in 0 24) (gen-integer-in 0 24)))
   (1 (tuple :polygon (list (gen-drawing-point 0 48) :max-length 5)))
   (1 (tuple :polyline (list (gen-drawing-point 0 48) :max-length 5)))))

(defun descriptor-figure (descriptor style filled)
  (let ((style (descriptor-style style)))
    (flet ((quarters (numbers)
             (loop for number in numbers collect (/ number 4))))
      (destructuring-bind (kind . rest) descriptor
        (ecase kind
          (:line (apply #'clim3:line (append (quarters rest) (list :line-style style))))
          (:arrow (apply #'clim3:arrow
                         (append (quarters rest) (list :line-style style))))
          (:rectangle
           (apply #'clim3:rectangle
                  (append (quarters (subseq rest 0 4))
                          (list :radius (/ (fifth rest) 4)
                                :line-style style :filled filled))))
          (:ellipse
           (apply #'clim3:ellipse
                  (append (quarters rest) (list :line-style style :filled filled))))
          (:polygon (clim3:polygon (drawing-polygon (first rest))
                                   :line-style style :filled filled))
          (:polyline (clim3:polyline (drawing-polygon (first rest))
                                     :line-style style)))))))

(defun give-natural-size (zone)
  (multiple-value-bind (width height) (clim3:natural-size zone)
    (clim3-ext:impose-size zone width height)
    (list width height)))

(defparameter *figure-margin* 40)

(defun paint-figure (figure clip-p)
  (painting (110 110)
    (clim3:with-position (*figure-margin* *figure-margin*)
      (if clip-p
          (clim3:with-zone figure (clim3-ext:paint figure))
          (clim3:with-position ((clim3:hpos figure) (clim3:vpos figure))
            (clim3-ext:paint figure))))))

(defproperty figures.all-ink-is-inside-the-zone
    ((descriptor (gen-figure)) (style (gen-style)) (filled (gen-boolean))
     (alignment (gen-member :exact :snap)))
    (:suite :clim3.properties.figures)
  ;; Square caps on the round corners of a rectangle are clipped.
  (when (and (eq (first descriptor) :rectangle) (plusp (sixth descriptor))
             (eq (fifth style) :square))
    (discard))
  (let* ((clim3-rendering:*line-alignment* alignment)
         (figure (descriptor-figure descriptor style filled)))
    (give-natural-size figure)
    (holds (null (first-difference (paint-figure figure nil)
                                   (paint-figure figure t))))))

;;; The left, top, right and bottom of FIGURE.
(defun figure-rectangle (figure)
  (let ((left (clim3:hpos figure)) (top (clim3:vpos figure)))
    (list left top (+ left (clim3:width figure)) (+ top (clim3:height figure)))))

;;; The same for the pixels touched by a rectangle given in quarters.
(defun enclosing-pixels (corners)
  (destructuring-bind (x1 y1 x2 y2) corners
    (list (floor (min x1 x2) 4) (floor (min y1 y2) 4)
          (ceiling (max x1 x2) 4) (ceiling (max y1 y2) 4))))

;;; A filled polygon can have a part without any area, such as a side that the
;;; next one goes back along. The zone contains it, although it has no ink.
(defun corners-of-points (points)
  (if (null points)
      '(0 0 0 0)
      (loop for (x y) in points
            minimize x into left
            minimize y into top
            maximize x into right
            maximize y into bottom
            finally (return (list left top right bottom)))))

;;; The dashes of a rectangle can leave out a side, but the zone is as large
;;; as the rectangle.
(defun check-ink-reaches-the-sides (figure)
  (let ((pixels (paint-figure figure nil))
        (left 110) (top 110) (right 0) (bottom 0))
    (dotimes (row 110)
      (dotimes (column 110)
        (when (/= (aref pixels row column) #xffffff)
          (setf left (min left column) right (max right (1+ column))
                top (min top row) bottom (max bottom (1+ row))))))
    ;; The corner of a slanted shape can cover too little of a pixel to be
    ;; visible.
    (when (< left right)
      (holds (<= (- left *figure-margin* (clim3:hpos figure)) 2))
      (holds (<= (- top *figure-margin* (clim3:vpos figure)) 2))
      (holds (<= (- (+ *figure-margin* (clim3:hpos figure) (clim3:width figure))
                    right)
                 2))
      (holds (<= (- (+ *figure-margin* (clim3:vpos figure) (clim3:height figure))
                    bottom)
                 2)))))

(defproperty figures.zones-are-not-larger-than-the-ink
    ((descriptor (gen-figure)) (style (gen-style)) (filled (gen-boolean)))
    (:suite :clim3.properties.figures)
  (let ((figure (descriptor-figure descriptor style filled)))
    (give-natural-size figure)
    (cond ((and (eq (first descriptor) :rectangle) (not filled)
                (clim3:dashes (descriptor-style style)))
           (holds (equal (figure-rectangle figure)
                         (enclosing-pixels (subseq descriptor 1 5)))))
          ((and (eq (first descriptor) :polygon) filled)
           (holds (equal (figure-rectangle figure)
                         (enclosing-pixels (corners-of-points (second descriptor))))))
          (t
           (check-ink-reaches-the-sides figure)))))

(defproperty figures.a-figure-is-where-its-coordinates-say
    ((segments (gen-segments)) (style (gen-style)) (filled (gen-boolean)))
    (:suite :clim3.properties.figures)
  (let* ((path (descriptor-path segments))
         (style (descriptor-style style))
         (figure (clim3:figure path :filled filled :line-style style))
         (zone (clim3:bboard* figure))
         (port (make-instance 'test-port)))
    (clim3:connect zone port)
    (let ((entry (clim3-framebuffer:find-zone-entry port zone)))
      (set-test-entry-size entry 20 20)
      (clim3-framebuffer:update-entry entry)
      (let ((expected (painting (20 20)
                        (if filled
                            (clim3:fill-path path *drawing-ink*)
                            (clim3:stroke-path path *drawing-ink* style)))))
        (dotimes (i 400)
          (holds (close-pixels-p (row-major-aref (shown-pixels entry) i)
                                 (row-major-aref expected i))))))
    (clim3:disconnect zone port)))

(defproperty figures.elastic-figures-equal-fixed-ones
    ((width (gen-integer-in 1 30)) (height (gen-integer-in 1 30))
     (style (gen-style)) (filled (gen-boolean)) (radius (gen-integer-in 0 6)))
    (:suite :clim3.properties.figures)
  (let ((style (descriptor-style style)))
    (flet ((show (figure)
             (setf (clim3:hpos figure) 0 (clim3:vpos figure) 0)
             (clim3-ext:impose-size figure width height)
             (paint-figure figure t)))
      (holds (null (first-difference
                    (show (clim3:rectangle 0 0 nil nil :filled filled :radius radius
                                                       :line-style style))
                    (show (clim3:rectangle 0 0 width height
                                           :filled filled :radius radius
                                           :line-style style)))))
      (flet ((path (width height) (clim3:line-path 0 height width 0)))
        (holds (null (first-difference
                      (show (clim3:figure #'path))
                      (show (clim3:figure (path width height))))))))))

(defproperty figures.outlines-stay-inside-the-bounds
    ((width (gen-integer-in 1 20)) (height (gen-integer-in 1 20))
     (thickness (gen-integer-in 1 15)) (radius (gen-integer-in 0 6)))
    (:suite :clim3.properties.figures)
  (dolist (style (list (clim3:line-style :thickness thickness)))
    (let ((figure (clim3:rectangle 3 4 (+ 3 width) (+ 4 height)
                                   :filled nil :radius radius :line-style style)))
      (holds (equal (list (clim3:hpos figure) (clim3:vpos figure)) '(3 4)))
      (holds (equal (give-natural-size figure) (list width height)))
      (when (zerop radius)
        (let ((pixels (paint-figure figure nil)))
          (dotimes (row height)
            (dotimes (column width)
              (holds (= (aref pixels (+ row 4 *figure-margin*)
                              (+ column 3 *figure-margin*))
                        (if (< (min row column (- height row 1) (- width column 1))
                               thickness)
                            0
                            #xffffff))))))))
    (let ((figure (clim3:ellipse 10 12 width height :filled nil :line-style style)))
      (holds (equal (list (clim3:hpos figure) (clim3:vpos figure))
                    (list (- 10 width) (- 12 height))))
      (holds (equal (give-natural-size figure) (list (* 2 width) (* 2 height)))))))

(defclass sensitive-figure (clim3:visit clim3:figure) ())

(defproperty figures.the-pointer-is-inside-near-the-ink
    ((segments (gen-segments)) (filled (gen-boolean)) (thickness (gen-integer-in 1 5))
     (hpos (gen-integer-in -5 20)) (vpos (gen-integer-in -5 20)))
    (:suite :clim3.properties.figures)
  (let* ((clim3-rendering:*line-alignment* :exact)
         (path (descriptor-path segments))
         (style (clim3:line-style :thickness thickness))
         (figure (make-instance 'sensitive-figure
                                :path path :filled filled :line-style style))
         (zone (clim3:bboard* figure))
         (port (make-instance 'test-port)))
    (clim3:connect zone port)
    (let ((entry (clim3-framebuffer:find-zone-entry port zone)))
      (set-test-entry-size entry 20 20)
      (clim3-framebuffer:update-entry entry)
      (holds (eq (and (<= 0 hpos 19) (<= 0 vpos 19)
                      (clim3:path-contains-p path (+ hpos 1/2) (+ vpos 1/2)
                                             :line-style (if filled nil style)
                                             :tolerance (if filled 0 3)))
                 (let ((found-p nil))
                   (clim3-ext:map-over-zones-at-position
                    (lambda (zone hpos vpos)
                      (declare (ignore hpos vpos))
                      (when (eq zone figure) (setf found-p t)))
                    zone hpos vpos)
                   found-p))))
    (clim3:disconnect zone port)))
