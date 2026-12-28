(cl:in-package #:clim3-properties)

;;; An ink is described by its components and its opacity, in fifths.

(defun ink-descriptor-p (value)
  (and (consp value) (= (length value) 4)
       (every (lambda (fifths) (typep fifths '(integer 0 5))) value)))

(define-generator gen-ink () #'ink-descriptor-p
  (tuple (gen-integer-in 0 5) (gen-integer-in 0 5) (gen-integer-in 0 5)
         (gen-integer-in 0 5)))

(defun descriptor-color (descriptor)
  (destructuring-bind (red green blue opacity) descriptor
    (declare (ignore opacity))
    (clim3:make-color (/ red 5) (/ green 5) (/ blue 5))))

(defun descriptor-ink (descriptor)
  (clim3:make-pixel (descriptor-color descriptor) (/ (fourth descriptor) 5)))

(defun close-pixels-p (a b &optional (tolerance 1))
  (loop for shift in '(0 8 16)
        always (<= (abs (- (ldb (byte 8 shift) a) (ldb (byte 8 shift) b)))
                   tolerance)))

(5am:def-test color.resampling-shrinks-the-long-axis-first (:suite :clim3.properties.color)
  (let* ((pixels (make-array '(512 1) :element-type '(unsigned-byte 32)
                                       :initial-element #xff336699))
         (start (sb-ext:get-bytes-consed))
         (result (clim3-color:scale-image-array pixels 512 1))
         (allocated (- (sb-ext:get-bytes-consed) start)))
    (5am:is (equal '(1 512) (array-dimensions result)))
    (5am:is (= #xff336699 (aref result 0 511)))
    ;; Two 512 by 512 arrays of four doubles would take 16 MiB.
    (5am:is (< allocated (expt 2 23)))))

(defproperty color.compose-over-is-associative
    ((a (gen-ink)) (b (gen-ink)) (c (gen-ink)))
    (:suite :clim3.properties.color)
  (let* ((a (descriptor-ink a)) (b (descriptor-ink b)) (c (descriptor-ink c))
         (left (clim3-color:compose-over (clim3-color:compose-over a b) c))
         (right (clim3-color:compose-over a (clim3-color:compose-over b c))))
    (holds (= (clim3:opacity left) (clim3:opacity right)))
    (unless (zerop (clim3:opacity left))
      (holds (equal (clim3-color:ink-components left)
                    (clim3-color:ink-components right))))))

(defproperty color.compose-over-is-painting-in-sequence
    ((above (gen-ink)) (below (gen-ink)))
    (:suite :clim3.properties.color)
  (let ((above (descriptor-ink above))
        (below (descriptor-ink below)))
    (holds (close-pixels-p
            (aref (painting (1 1)
                    (clim3:paint-rectangle below)
                    (clim3:paint-rectangle above))
                  0 0)
            (aref (painting (1 1)
                    (clim3:paint-rectangle (clim3-color:compose-over above below)))
                  0 0)))))

(defproperty color.a-pixel-takes-an-ink-or-four-components
    ((ink (gen-ink)) (hpos (gen-integer-in -1 4)) (vpos (gen-integer-in -1 4)))
    (:suite :clim3.properties.color)
  (let ((pixel (descriptor-ink ink)))
    (flet ((draw (&rest arguments)
             (painting (7 7)
               (clim3:with-area (1 2 4 4)
                 (clim3:with-position (hpos vpos)
                   (apply #'clim3:paint-pixel arguments))))))
      (holds (equalp (draw pixel) (apply #'draw (clim3-color:ink-components pixel)))))))

(5am:test (color.incomplete-components :suite :clim3.properties.color)
  (painting (1 1)
    (5am:signals error (clim3:paint-pixel 0 1))
    (5am:signals error (clim3:paint-pixel 0 1 0))))

(defun paint-with-every-function (ink)
  (clim3:with-position (37 36) (clim3:paint-pixel ink))
  (clim3:with-area (0 0 6 6) (clim3:paint-rectangle ink))
  (clim3:with-position (6 0)
    (clim3:paint-mask #2A((0 1/2 1) (1/4 1 0)) ink))
  (clim3:with-position (10 0)
    (clim3:paint-polygons '(((0 . 0) (7 . 2) (1 . 8))) ink))
  (clim3:with-position (0 8)
    (clim3:paint-paths '(((1 . 1) (9 . 5))) ink 2))
  (clim3:with-position (0 12)
    (clim3:paint-text "ink" (clim3:text-style :camfer :sans :roman 12) ink)))

(defproperty color.opacity-one-equals-the-color ((ink (gen-ink)))
    (:suite :clim3.properties.color)
  (let ((color (descriptor-color ink)))
    (holds (equalp (painting (40 40) (paint-with-every-function color))
                   (painting (40 40)
                     (paint-with-every-function (clim3:make-pixel color 1)))))))

(defproperty color.opacity-zero-changes-nothing ((ink (gen-ink)))
    (:suite :clim3.properties.color)
  (holds (blank-p (painting (40 40)
                    (paint-with-every-function
                     (clim3:make-pixel (descriptor-color ink) 0))))))

(defproperty color.every-function-honors-the-opacity ((ink (gen-ink)))
    (:suite :clim3.properties.color)
  (let ((solid (painting (40 40)
                 (paint-with-every-function (clim3:make-color 0 0 0))))
        (inked (painting (40 40)
                 (paint-with-every-function (descriptor-ink ink)))))
    (dotimes (i (array-total-size solid))
      (let ((coverage (/ (- 255 (ldb (byte 8 0) (row-major-aref solid i))) 255)))
        (holds (close-pixels-p
                (row-major-aref inked i)
                (reference-blend #xffffff (descriptor-color ink)
                                 (coerce (* coverage (/ (fourth ink) 5))
                                         'double-float))))))))

(defproperty color.rectangles-fill-the-clipping-region
    ((ink (gen-ink)) (hpos (gen-integer-in -5 15)) (vpos (gen-integer-in -5 15)))
    (:suite :clim3.properties.color)
  (let ((color (descriptor-color ink))
        (opacity (/ (fourth ink) 5)))
    (flet ((fill-at (hpos vpos)
             (painting (20 20)
               (clim3:with-area (5 5 10 10)
                 (clim3:with-position (hpos vpos)
                   (clim3:paint-translucent color opacity))))))
      (holds (equalp (fill-at hpos vpos) (fill-at 0 0))))))

(defproperty color.equal-inks-look-unchanged
    ((color (gen-integer-in 0 5)) (quarters (gen-integer-in 0 4)))
    (:suite :clim3.properties.color)
  (dolist (descriptor (list (list :opaque color) (list :translucent color quarters)))
    (with-connected-zone (zone port entry descriptor 10 10)
      (let ((count (test-port-present-count port))
            (old (aref *zone-colors* color)))
        (setf (clim3:color (aref *zone-painted* 0))
              (clim3:make-color (clim3:red old) (clim3:green old) (clim3:blue old)))
        (clim3-framebuffer:update-entry entry)
        (holds (= (test-port-present-count port) count))))))

;;; Images are lists of rows of words.

(defun argb-p (value)
  (typep value '(unsigned-byte 32)))

(define-generator gen-argb () #'argb-p
  (map (lambda (alpha red green blue)
         (logior (ash alpha 24) (ash red 16) (ash green 8) blue))
       (frequency (1 (gen-member 0 255)) (2 (gen-integer-in 0 255)))
       (gen-integer-in 0 255) (gen-integer-in 0 255) (gen-integer-in 0 255)))

(defun random-image (width height)
  "An image with pixels taken from *RANDOM-STATE*, which a trial fixes."
  (let ((pixels (make-array (list height width) :element-type '(unsigned-byte 32))))
    (dotimes (i (* width height) pixels)
      (setf (row-major-aref pixels i)
            (logior (ash (case (random 3) (0 0) (1 255) (t (random 256))) 24)
                    (random (expt 2 24)))))))

(defun argb-inks (pixels)
  (let ((inks (make-array (array-dimensions pixels))))
    (dotimes (i (array-total-size pixels) inks)
      (setf (row-major-aref inks i) (clim3:argb-ink (row-major-aref pixels i))))))

(defproperty color.words-and-inks-are-the-same ((argb (gen-argb)))
    (:suite :clim3.properties.color)
  (holds (= argb (clim3:ink-argb (clim3:argb-ink argb)))))

(defproperty color.both-kinds-of-images-paint-the-same
    ((width (gen-integer-in 0 8)) (height (gen-integer-in 0 8))
     (hpos (gen-integer-in -5 12)) (vpos (gen-integer-in -5 12)))
    (:suite :clim3.properties.color)
  (let ((pixels (random-image width height)))
    (flet ((draw (pixels)
             (painting (15 15)
               (clim3:with-area (2 3 9 9)
                 (clim3:with-position (hpos vpos) (clim3:paint-image pixels))))))
      (let ((painted (draw pixels)))
        (holds (equalp painted (draw (argb-inks pixels))))
        (dotimes (row 15)
          (dotimes (column 15)
            (let ((v (- row vpos 3)) (h (- column hpos 2)))
              (holds (= (aref painted row column)
                        (if (and (<= 3 row 11) (<= 2 column 10)
                                 (array-in-bounds-p pixels v h))
                            (let ((ink (clim3:argb-ink (aref pixels v h))))
                              (reference-blend #xffffff (clim3:color ink)
                                               (float (clim3:opacity ink) 1d0)))
                            #xffffff))))))))))

(defproperty color.image-zones-copy-their-pixels
    ((width (gen-integer-in 1 5)) (height (gen-integer-in 1 5)))
    (:suite :clim3.properties.color)
  (let* ((pixels (random-image width height))
         (copy (alexandria:copy-array pixels))
         (zone (clim3:image pixels)))
    (fill (sb-ext:array-storage-vector pixels) 0)
    (holds (equalp (clim3:pixels zone) copy))
    (holds (equalp (clim3:pixels (clim3:image copy :width width :height height))
                   copy))))

(defproperty color.scaling-keeps-the-mean-and-the-range
    ((width (gen-integer-in 1 6)) (height (gen-integer-in 1 6))
     (new-width (gen-integer-in 1 14)) (new-height (gen-integer-in 1 14)))
    (:suite :clim3.properties.color)
  (let* ((source (random-image width height))
         (scaled (clim3:pixels (clim3:image source :width new-width
                                                   :height new-height))))
    (flet ((alphas (pixels)
             (loop for i from 0 below (array-total-size pixels)
                   collect (ldb (byte 8 24) (row-major-aref pixels i)))))
      (let ((old (alphas source)) (new (alphas scaled)))
        (holds (equal (array-dimensions scaled) (list new-height new-width)))
        (holds (<= (reduce #'min old) (reduce #'min new)))
        (holds (>= (reduce #'max old) (reduce #'max new)))
        (when (and (<= new-width width) (<= new-height height))
          (holds (< (abs (- (alexandria:mean old) (alexandria:mean new))) 1)))))))

(defproperty color.scaling-an-even-image-keeps-the-color
    ((argb (gen-argb)) (width (gen-integer-in 1 6)) (height (gen-integer-in 1 6))
     (new-width (gen-integer-in 1 14)))
    (:suite :clim3.properties.color)
  (let ((scaled (clim3:pixels
                 (clim3:image (make-array (list height width)
                                          :element-type '(unsigned-byte 32)
                                          :initial-element argb)
                              :width new-width))))
    (dotimes (i (array-total-size scaled))
      (when (plusp (ldb (byte 8 24) argb))
        (holds (= (row-major-aref scaled i) argb))))))

(defproperty color.scaling-by-a-whole-factor
    ((factor (gen-integer-in 1 4)) (width (gen-integer-in 1 4))
     (height (gen-integer-in 1 4)))
    (:suite :clim3.properties.color)
  "Shrinking an image of blocks of equal pixels gives one pixel for each block."
  (let ((small (random-image width height))
        (large (make-array (list (* factor height) (* factor width))
                           :element-type '(unsigned-byte 32))))
    (dotimes (i (array-total-size small))
      (when (zerop (ldb (byte 8 24) (row-major-aref small i)))
        (setf (row-major-aref small i) 0)))
    (dotimes (row (* factor height))
      (dotimes (column (* factor width))
        (setf (aref large row column)
              (aref small (floor row factor) (floor column factor)))))
    (holds (equalp small (clim3:pixels (clim3:image large :width width))))))

;;; Names.

(defproperty color.names-ignore-case-spaces-and-hyphens
    ((index (gen-integer-in 0 (1- (length clim3-color::*standard-colors*))))
     (choices (gen-integer-in 0 (1- (expt 2 24)))))
    (:suite :clim3.properties.color)
  (destructuring-bind (name rgb) (nth index clim3-color::*standard-colors*)
    (flet ((choose () (logbitp 0 (setf choices (mix-64 choices)))))
      (let ((variant (with-output-to-string (stream)
                       (loop for character across name
                             do (when (choose)
                                  (write-char (if (choose) #\Space #\-) stream))
                                (unless (char= character #\Space)
                                  (write-char (if (choose)
                                                  (char-upcase character)
                                                  character)
                                              stream))))))
        (holds (typep (clim3:find-color name) 'clim3:color))
        (holds (eq (clim3:find-color name) (clim3:find-color variant :errorp t))
               "for ~S" variant)
        (holds (= rgb (clim3-color:ink-rgb (clim3:find-color name))))))))

(defproperty color.unknown-names-are-not-found ((suffix (gen-natural)))
    (:suite :clim3.properties.color)
  (let ((name (format nil "no such color ~D" suffix)))
    (holds (null (clim3:find-color name)))
    (holds (typep (nth-value 1 (ignore-errors (clim3:find-color name :errorp t)))
                  'error))))

(defproperty color.hsv-and-back ((rgb (gen-integer-in 0 (1- (expt 2 24)))))
    (:suite :clim3.properties.color)
  (let ((color (clim3:argb-ink (logior #xff000000 rgb))))
    (multiple-value-bind (hue saturation value) (clim3:color-hsv color)
      (holds (<= 0 saturation 1))
      (holds (= rgb (clim3-color:ink-rgb
                     (clim3:make-hsv-color hue saturation value))))
      (holds (= rgb (clim3-color:ink-rgb
                     (clim3:make-hsv-color (float hue 1f0) (float saturation 1f0)
                                           (float value 1f0))))))))

(defproperty color.constants-are-the-named-colors ((index (gen-integer-in 0 0)))
    (:suite :clim3.properties.color)
  (declare (ignore index))
  (holds (equal (mapcar #'clim3-color:ink-rgb
                        (list clim3:+black+ clim3:+white+ clim3:+gray+ clim3:+red+
                              clim3:+green+ clim3:+blue+ clim3:+yellow+
                              clim3:+cyan+ clim3:+magenta+ clim3:+orange+))
                '(#x000000 #xffffff #xbebebe #xff0000 #x00ff00 #x0000ff #xffff00
                  #x00ffff #xff00ff #xffa500))))

;;; Contrasting colors and dashes.

(defun contrast (a b)
  "The largest difference between the components of two colors, out of 255."
  (loop for shift in '(0 8 16)
        maximize (abs (- (ldb (byte 8 shift) (clim3-color:ink-rgb a))
                         (ldb (byte 8 shift) (clim3-color:ink-rgb b))))))

(defproperty color.contrasting-colors-differ ((count (gen-integer-in 0 14)))
    (:suite :clim3.properties.color)
  (if (> count 12)
      (holds (typep (nth-value 1 (ignore-errors (clim3:contrasting-colors count)))
                    'error))
      (let ((colors (clim3:contrasting-colors count)))
        (holds (= count (length colors)))
        (loop for (color . rest) on (cons clim3:+white+ colors)
              do (dolist (other rest)
                   (holds (>= (contrast color other) 60)))))))

(defproperty color.contrasting-dashes-differ
    ((count (gen-integer-in 0 10)) (quarters (gen-integer-in 1 20)))
    (:suite :clim3.properties.color)
  (let ((thickness (/ quarters 4)))
    (if (> count 8)
        (holds (typep (nth-value 1 (ignore-errors (clim3:contrasting-dashes count)))
                      'error))
        (let ((patterns (clim3:contrasting-dashes count :thickness thickness)))
          (holds (= count (length patterns)))
          (holds (every #'null (subseq patterns 0 (min 1 count))))
          (holds (= count (length (remove-duplicates patterns :test #'equal))))
          (dolist (pattern patterns)
            (clim3:line-style :dashes pattern)
            (holds (evenp (length pattern)))
            (holds (every (lambda (length) (>= length (* 2 thickness)))
                          pattern)))))))
