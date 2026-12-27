(cl:in-package #:clim3-properties)

;;; The reference paints copies of the image next to one another.

(defun paint-copies (pixels hpos vpos size)
  "Cover the square from 0 to SIZE with copies of PIXELS, one of which has its
corner at HPOS, VPOS."
  (destructuring-bind (height width) (array-dimensions pixels)
    (loop for v from (- (mod vpos height) height) below size by height
          do (loop for h from (- (mod hpos width) width) below size by width
                   do (clim3:with-position (h v)
                        (clim3:paint-image pixels))))))

(5am:def-test tiles.hatches-can-differ-only-when-scaled (:suite :clim3.properties.tiles)
  (flet ((hatch (red)
           (clim3:hatch :vertical (clim3:make-color red 0 0) :spacing 2
                        :thickness 1/16 :background clim3:+black+)))
    (let ((a (hatch 1)) (b (hatch 248/255)))
      (5am:is (equalp (clim3:pixels a) (clim3:pixels b)))
      (5am:is (not (equalp (clim3-color:tile-part a 1/16 0 0 1 1)
                           (clim3-color:tile-part b 1/16 0 0 1 1))))
      (5am:is (not (clim3-ext:same-value-p a b))))))

(defproperty tiles.a-rectangle-shows-copies-of-the-image
    ((width (gen-integer-in 1 9)) (height (gen-integer-in 1 9))
     (hpos (gen-integer-in -12 12)) (vpos (gen-integer-in -12 12)))
    (:suite :clim3.properties.tiles)
  (let ((pixels (random-image width height)))
    (holds (equalp (painting (14 14)
                     (clim3:with-area (2 3 9 8)
                       (clim3:paint-rectangle
                        (clim3:tile pixels :hpos hpos :vpos vpos))))
                   (painting (14 14)
                     (clim3:with-area (2 3 9 8)
                       (clim3:with-position (-2 -3)
                         (paint-copies pixels hpos vpos 14))))))))

(defun tile-pixel (pixels hpos vpos)
  (aref pixels
        (mod vpos (array-dimension pixels 0)) (mod hpos (array-dimension pixels 1))))

;;; Each function paints, at its position, with the pixel that the tile has
;;; there and with the same coverage as black ink.
(defproperty tiles.every-function-paints-with-tiles
    ((width (gen-integer-in 1 9)) (height (gen-integer-in 1 9)))
    (:suite :clim3.properties.tiles)
  (let* ((pixels (random-image width height))
         (black (painting (40 40) (paint-with-every-function clim3:+black+)))
         (tiled (painting (40 40) (paint-with-every-function (clim3:tile pixels)))))
    (dotimes (row 40)
      (dotimes (column 40)
        (let ((coverage (/ (- 255 (ldb (byte 8 0) (aref black row column))) 255))
              (ink (clim3:argb-ink (tile-pixel pixels column row))))
          (holds (close-pixels-p
                  (aref tiled row column)
                  (reference-blend #xffffff (clim3:color ink)
                                   (coerce (* coverage (clim3:opacity ink))
                                           'double-float))
                  2)
                 "at row ~D, column ~D" row column))))))

(defproperty tiles.a-tile-moves-with-its-zone
    ((width (gen-integer-in 1 9)) (height (gen-integer-in 1 9))
     (hpos (gen-integer-in 0 20)) (vpos (gen-integer-in 0 20)))
    (:suite :clim3.properties.tiles)
  (let* ((pixels (random-image width height))
         (brick (clim3:brick 12 11 (clim3:opaque (clim3:tile pixels))))
         (zone (clim3:bboard* brick))
         (port (make-instance 'test-port)))
    (clim3:connect zone port)
    (let ((entry (clim3-framebuffer:find-zone-entry port zone)))
      (flet ((pixels-at (hpos vpos)
               (setf (clim3:hpos brick) hpos (clim3:vpos brick) vpos)
               (set-test-entry-size entry 40 40)
               (clim3-framebuffer:update-entry entry)
               (let ((result (make-array '(11 12))))
                 (dotimes (row 11 result)
                   (dotimes (column 12)
                     (setf (aref result row column)
                           (aref (shown-pixels entry)
                                 (+ vpos row) (+ hpos column))))))))
        (holds (equalp (pixels-at 0 0) (pixels-at hpos vpos)))))
    (clim3:disconnect zone port)))

(defproperty tiles.a-new-tile-is-shown
    ((argb (gen-argb)) (other (gen-argb)))
    (:suite :clim3.properties.tiles)
  (flet ((tile (argb)
           (clim3:tile (make-array '(1 1) :element-type '(unsigned-byte 32)
                                          :initial-element argb))))
    (let ((zone (clim3:opaque (tile argb)))
          (port (make-instance 'test-port)))
      (clim3:connect zone port)
      (let ((entry (clim3-framebuffer:find-zone-entry port zone)))
        (set-test-entry-size entry 3 3)
        (clim3-framebuffer:update-entry entry)
        (setf (clim3:ink zone) (tile other))
        (clim3-framebuffer:update-entry entry)
        (let ((ink (clim3:argb-ink other)))
          (holds (close-pixels-p (aref (shown-pixels entry) 1 1)
                                 (reference-blend #xffffff (clim3:color ink)
                                                  (float (clim3:opacity ink) 1d0))))))
      (clim3:disconnect zone port))))

(defproperty tiles.a-tile-has-pixels
    ((width (gen-integer-in 0 2)) (height (gen-integer-in 0 2)))
    (:suite :clim3.properties.tiles)
  (holds (eq (zerop (* width height))
             (typep (nth-value 1 (ignore-errors
                                  (clim3:tile (random-image width height))))
                    'error))))

(defproperty tiles.a-hatch-covers-its-share
    ((kind (gen-member :horizontal :vertical :rising :falling))
     (spacing (gen-integer-in 2 20)) (quarters (gen-integer-in 0 12)))
    (:suite :clim3.properties.tiles)
  "The mean opacity is the thickness divided by the distance between stripes."
  (let* ((thickness (/ quarters 4))
         (pixels (clim3:pixels (clim3:hatch kind clim3:+red+ :spacing spacing
                                                             :thickness thickness)))
         (distance (if (member kind '(:rising :falling))
                       (/ spacing (sqrt 2))
                       spacing))
         (mean (/ (loop for i from 0 below (array-total-size pixels)
                        sum (ldb (byte 8 24) (row-major-aref pixels i)))
                  (* 255 (array-total-size pixels)))))
    (holds (< (abs (- mean (min 1 (/ thickness distance)))) 1/200))))

(defproperty tiles.a-hatch-has-a-direction ((spacing (gen-integer-in 3 20)))
    (:suite :clim3.properties.tiles)
  (flet ((row (kind row)
           (let ((pixels (clim3:pixels (clim3:hatch kind clim3:+red+
                                                    :spacing spacing))))
             (loop for column from 0 below (* 2 spacing)
                   collect (tile-pixel pixels column row)))))
    (holds (equal (butlast (row :falling 0)) (rest (row :falling 1))))
    (holds (equal (rest (row :rising 0)) (butlast (row :rising 1))))
    (holds (equal (row :vertical 0) (row :vertical 1)))
    (holds (= 1 (length (remove-duplicates (row :horizontal 0)))))
    (holds (not (equal (row :horizontal 0) (row :horizontal 1))))))
