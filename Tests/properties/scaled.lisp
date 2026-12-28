(cl:in-package #:clim3-properties)

;;; Zones that are scaled. The reference has one rule for the pointer: it is in a
;;; zone if and only if the center of its pixel is in the exact rectangle of the
;;; zone and of all zones around it. A pixel shows the zones for which this is true,
;;; and in addition, a zone that is visible has at least one pixel.

(defparameter *scale-factors* '(1 5/4 3/2 2 3 1/2 3/4 7/3 11/10))

(define-generator gen-scale-factor () (lambda (value) (member value *scale-factors*))
  (apply #'gen-member *scale-factors*))

(defun gen-scaled-zone (depth)
  (flet ((child () (generator (chain () (gen-scaled-zone (1- depth))))))
    (if (zerop depth)
        (generator
         (frequency (4 (tuple :opaque (gen-integer-in 0 5)))
                    (1 (tuple :translucent (gen-integer-in 0 5) (gen-integer-in 0 4)))
                    (2 (tuple :area (gen-integer-in 0 9) (gen-member :none :all)
                              (gen-member :all)
                              (tuple :opaque (gen-integer-in 0 5))))))
        (generator
         (frequency
          (4 (tuple :scaled (gen-scale-factor) (child)))
          (2 (tuple :brick (gen-integer-in 0 30) (gen-integer-in 0 30) (child)))
          (2 (tuple :hbox (list (child) :max-length 3)))
          (2 (tuple :vbox (list (child) :max-length 3)))
          (2 (tuple :pile (list (child) :max-length 2)))
          (3 (tuple :bboard (list (tuple (gen-integer-in -9 30) (gen-integer-in -9 30)
                                         (child))
                                  :max-length 3)))
          (1 (tuple :scroll (gen-integer-in -5 20) (gen-integer-in -5 20) (child)))
          (1 (tuple :border (gen-integer-in 0 5) (child)))
          (2 (tuple :area (gen-integer-in 0 9) (gen-member :none :all)
                    (gen-member :all) (child)))
          (2 (tuple :slot (child))))))))

(define-generator gen-scaled-hierarchy () #'zone-descriptor-p
  (gen-scaled-zone 4))

(defun factor-below (zone)
  (if (typep zone 'clim3:scaled) (clim3:scale-factor zone) 1))

(defun map-zones-at-point (function zone hpos vpos)
  "Call FUNCTION, bottom to top, with each zone that contains the point HPOS, VPOS
of its parent, and with the position of the point in the zone."
  (let ((hpos (- hpos (clim3:hpos zone)))
        (vpos (- vpos (clim3:vpos zone))))
    (when (and (<= 0 hpos) (< hpos (clim3:width zone))
               (<= 0 vpos) (< vpos (clim3:height zone)))
      (funcall function zone hpos vpos)
      (when (typep zone 'clim3-ext:compound-mixin)
        (let ((factor (factor-below zone)))
          (clim3-ext:map-over-children-bottom-to-top
           (lambda (child)
             (map-zones-at-point function child (/ hpos factor) (/ vpos factor)))
           zone))))))

;;; An extent is an exact interval and a list of pixels, in one direction.

(defun pixels-with-centers (start end pixels)
  (remove-if-not (lambda (pixel) (and (<= start (+ pixel 1/2)) (< (+ pixel 1/2) end)))
                 pixels))

(defun inner-extent (outer start size)
  "The part of the extent OUTER that is between START and START + SIZE, or NIL."
  (destructuring-bind (outer-start outer-end pixels) outer
    (let* ((end (+ start size))
           (visible-start (max start outer-start))
           (visible-end (min end outer-end))
           (inside (pixels-with-centers start end pixels))
           (nowhere (loop for pixel from (1- (floor start)) to (ceiling end) collect pixel)))
      (cond (inside (list visible-start visible-end inside))
            ((or (>= visible-start visible-end)
                 (and (pixels-with-centers start end nowhere)
                      (pixels-with-centers outer-start outer-end pixels)))
             nil)
            (t
             (let ((middle (/ (+ visible-start visible-end) 2)))
               (flet ((distance (pixel) (abs (- (+ pixel 1/2) middle))))
                 (list visible-start visible-end
                       (list (reduce (lambda (a b) (if (<= (distance b) (distance a)) b a))
                                     pixels))))))))))

(defun children-to-paint (zone scale)
  "The children of ZONE from bottom to top, but those that are thinner than a pixel
come last if they have no depth."
  (let ((children '()))
    (when (typep zone 'clim3-ext:compound-mixin)
      (clim3-ext:map-over-children-bottom-to-top (lambda (child) (push child children))
                                                 zone))
    (setf children (nreverse children))
    (if (typep zone 'clim3-ext:child-depth-insignificant-mixin)
        (stable-sort children #'<
                     :key (lambda (child)
                            (if (< (* scale (min (clim3:width child) (clim3:height child))) 1)
                                1 0)))
        children)))

(defun render-by-centers (zone width height)
  (let ((pixels (white-pixels width height)))
    (labels ((all (size) (list 0 size (loop for pixel below size collect pixel)))
             (paint (zone scale hpos vpos columns rows)
               (let* ((hpos (+ hpos (* scale (clim3:hpos zone))))
                      (vpos (+ vpos (* scale (clim3:vpos zone))))
                      (columns (inner-extent columns hpos (* scale (clim3:width zone))))
                      (rows (inner-extent rows vpos (* scale (clim3:height zone))))
                      (paint (reference-paint zone 0 0))
                      (child-scale (* scale (factor-below zone))))
                 (when (and columns rows)
                   (when paint
                     (dolist (row (third rows))
                       (dolist (column (third columns))
                         (setf (aref pixels row column)
                               (funcall paint row column (aref pixels row column))))))
                   (dolist (child (children-to-paint zone child-scale))
                     (paint child child-scale hpos vpos columns rows))))))
      (paint zone 1 0 0 (all width) (all height)))
    pixels))

(defproperty scaled.pixels-belong-to-the-zone-at-their-center
    ((descriptor (gen-scaled-hierarchy))
     (width (gen-integer-in 0 45)) (height (gen-integer-in 0 45)))
    (:suite :clim3.properties.scaled)
  (with-connected-zone (zone port entry descriptor width height)
    (holds (null (first-difference (shown-pixels entry)
                                   (render-by-centers zone width height))))
    (holds (null (test-port-problems port)))))

(defun visited-by-center (zone column row)
  "The visit zones that the pointer is in, innermost first."
  (let ((inside '()))
    (map-zones-at-point (lambda (zone hpos vpos)
                          (declare (ignore hpos vpos))
                          (when (typep zone 'clim3:visit)
                            (push zone inside)))
                        zone (+ column 1/2) (+ row 1/2))
    (loop for zone = (first inside) then (clim3-ext:parent zone)
          while (and zone (clim3:zone-p zone))
          when (member zone inside)
            collect zone)))

(defun place-by-center (zone column row &optional (window-scale 1))
  "The unit of ZONE that contains the center of a pixel."
  (let ((chain (reverse (loop for z = zone then (clim3-ext:parent z)
                              while (clim3:zone-p z) collect z)))
        (hpos (/ (+ column 1/2) window-scale))
        (vpos (/ (+ row 1/2) window-scale)))
    (loop for (outer . rest) on chain
          do (decf hpos (clim3:hpos outer))
             (decf vpos (clim3:vpos outer))
             (when rest
               (setf hpos (/ hpos (factor-below outer))
                     vpos (/ vpos (factor-below outer)))))
    (list (floor hpos) (floor vpos))))

(defproperty scaled.pointer-is-in-the-zone-that-shows-it
    ((descriptor (gen-scaled-hierarchy))
     (places (list (tuple (gen-integer-in 0 44) (gen-integer-in 0 44)) :max-length 12)))
    (:suite :clim3.properties.scaled)
  (with-connected-zone (zone port entry descriptor 45 45)
    (loop for (column row) in places
          do (setf *zone-log* (remove :event *zone-log* :key #'first))
             (clim3-framebuffer:handle-pointer-position entry column row)
             (holds (equal (entered-zones *zone-log*)
                           (visited-by-center zone column row)))
             (loop for (kind nil receiver nil position) in *zone-log*
                   do (when (eq kind :event)
                        (holds (equal position
                                      (place-by-center receiver column row)))
                        (holds (equal position
                                      (multiple-value-list
                                       (clim3-ext:pointer-position port receiver)))))))))

(defproperty scaled.factor-one-changes-nothing
    ((descriptor (gen-zone)) (width (gen-window-size)) (height (gen-window-size))
     (events (list (tuple (gen-integer-in 0 80) (gen-integer-in 0 80)) :max-length 5)))
    (:suite :clim3.properties.scaled)
  (flet ((results (descriptor)
           (with-connected-zone (zone port entry descriptor width height)
             (loop for (hpos vpos) in events
                   do (clim3-framebuffer:handle-pointer-position entry hpos vpos))
             (list (alexandria:copy-array (shown-pixels entry))
                   (loop for (kind id nil nil position) in *zone-log*
                         collect (list kind id position))))))
    (holds (equalp (results descriptor)
                   (results (list :scaled 1 descriptor))))))

(defun magnify (pixels factor)
  (let ((result (make-array (list (* factor (array-dimension pixels 0))
                                  (* factor (array-dimension pixels 1)))
                            :element-type '(unsigned-byte 32))))
    (dotimes (row (array-dimension result 0) result)
      (dotimes (column (array-dimension result 1))
        (setf (aref result row column)
              (aref pixels (floor row factor) (floor column factor)))))))

(defun window-pixels (zone width height)
  (let ((port (make-instance 'test-port)))
    (clim3:connect zone port)
    (let ((entry (clim3-framebuffer:find-zone-entry port zone)))
      (set-test-entry-size entry width height)
      (clim3-framebuffer:update-entry entry)
      (prog1 (alexandria:copy-array (shown-pixels entry))
        (clim3:disconnect zone port)))))

(defproperty scaled.whole-factors-multiply-the-edges
    ((descriptor (gen-scaled-hierarchy)) (factor (gen-integer-in 1 4))
     (width (gen-integer-in 0 20)) (height (gen-integer-in 0 20)))
    (:suite :clim3.properties.scaled)
  (flet ((without-factors (descriptor)
           (labels ((walk (form)
                      (cond ((atom form) form)
                            ((eq (first form) :scaled) (walk (third form)))
                            (t (mapcar #'walk form)))))
             (walk descriptor))))
    (let ((descriptor (without-factors descriptor)))
      (with-zone-registry ()
        (holds (null (first-difference
                      (magnify (window-pixels (build-zone descriptor) width height)
                               factor)
                      (window-pixels (clim3:scaled factor (build-zone descriptor))
                                     (* factor width) (* factor height)))))))))

;;; Zones that have their natural size, and that show everything that can be
;;; painted.

(defun colorful-image (width height)
  (let ((pixels (make-array (list height width) :element-type '(unsigned-byte 32))))
    (dotimes (row height pixels)
      (dotimes (column width)
        (setf (aref pixels row column)
              (logior #xff000000 (ash (mod (* 40 row) 256) 16)
                      (ash (mod (* 70 column) 256) 8) (mod (* 23 row column) 256)))))))

(defun sampler-zone ()
  (clim3:bboard*
   (clim3:at 3 2 (clim3-gadgets::text "Ajfgy"))
   (clim3:at 50 3 (clim3:brick 60 50 (clim3:paragraph "Some words that wrap")))
   (clim3:at 2 25 (clim3:image (colorful-image 7 5)))
   (clim3:circle 25 35 9 :filled nil)
   (clim3:circle 25 35 4)
   (clim3:line 2 50 40 47)
   (clim3:rectangle 2 53 30 70 :filled nil :line-style (clim3:line-style :dashes '(3 2)))
   (clim3:at 35 55 (clim3:brick 20 15 (clim3:opaque (clim3:hatch :rising clim3:+blue+))))
   (clim3:at 57 55 (clim3:brick 20 15 (clim3:opaque (clim3:tile (colorful-image 4 6)))))
   (clim3:at 80 55 (clim3:brick 20 15 (clim3-gadgets::framed (clim3-gadgets:raise))))
   (clim3:at 2 74 (clim3:brick 50 13 (make-instance 'clim3-gadgets-default::hbar)))
   (clim3:at 60 74 (make-instance 'clim3-gadgets-default::vbar))))

(defproperty scaled.nested-factors-multiply
    ((a (gen-scale-factor)) (b (gen-scale-factor)))
    (:suite :clim3.properties.scaled :cost :heavy)
  (let ((size (ceiling (* a b 120))))
    (holds (null (first-difference
                  (window-pixels (clim3:scaled a (clim3:scaled b (sampler-zone)))
                                 size size)
                  (window-pixels (clim3:scaled (* a b) (sampler-zone)) size size))))))

(defproperty scaled.modified-factors-are-shown
    ((factors (list (tuple (gen-integer-in 0 1) (gen-scale-factor)) :max-length 5)))
    (:suite :clim3.properties.scaled :cost :heavy)
  (let* ((inner (clim3:scaled 1 (sampler-zone)))
         (outer (clim3:scaled 1 inner))
         (port (make-instance 'test-port)))
    (clim3:connect outer port)
    (let ((entry (clim3-framebuffer:find-zone-entry port outer)))
      (set-test-entry-size entry 150 100)
      (loop for (index factor) in factors
            do (setf (clim3:scale-factor (if (zerop index) inner outer)) factor)
               (clim3-framebuffer:update-entry entry)
               (let ((new (clim3:scaled (clim3:scale-factor outer)
                                        (clim3:scaled (clim3:scale-factor inner)
                                                      (sampler-zone)))))
                 (holds (null (first-difference (shown-pixels entry)
                                                (window-pixels new 150 100))))
                 (holds (equal (list (clim3-sprawl:size (clim3:hsprawl inner))
                                     (clim3-sprawl:size (clim3:vsprawl inner)))
                               (multiple-value-list
                                (clim3:natural-size (clim3:child new))))))))
    (clim3:disconnect outer port)))

;;; A window that has a scale shows what a window without one shows whose zone is
;;; scaled, and the pointer is in the same zones.

(defproperty scaled.windows-can-have-a-scale
    ((descriptor (gen-scaled-hierarchy)) (scale (gen-scale-factor))
     (steps (list (tuple (gen-scale-factor) (gen-integer-in 0 45) (gen-integer-in 0 45)
                         (gen-integer-in 0 44) (gen-integer-in 0 44))
                  :max-length 3)))
    (:suite :clim3.properties.scaled :cost :window)
  (with-zone-registry ()
    (let ((zone (clim3:bboard* (build-zone descriptor)))
          (port (make-instance 'test-port :scale scale)))
      (clim3:connect zone port)
      (let ((entry (clim3-framebuffer:find-zone-entry port zone)))
        (holds (= scale (clim3-ext:scale zone)))
        (loop for (scale width height column row) in steps
              do (clim3-framebuffer::dispatch-event
                  port (list :resize entry width height scale))
                 (clim3-framebuffer:update-entry entry)
                 (holds (= scale (clim3-ext:scale zone)))
                 (holds (null (first-difference
                               (shown-pixels entry)
                               (window-pixels
                                (clim3:bboard* (clim3:scaled
                                                scale (clim3:bboard* (build-zone descriptor))))
                                width height))))
                 (when (and (< column width) (< row height))
                   (setf *zone-log* (remove :event *zone-log* :key #'first))
                   (clim3-framebuffer:handle-pointer-position entry column row)
                   (loop for (kind nil receiver nil position) in *zone-log*
                         do (when (eq kind :event)
                              (holds (equal position
                                            (place-by-center receiver column row
                                                             scale)))))))
        (holds (null (test-port-problems port))))
      (clim3:disconnect zone port))))

;;; A zone that is moved to where the scale is another one is measured again.
(defproperty scaled.attached-zones-are-measured-again
    ((a (gen-scale-factor)) (b (gen-scale-factor)) (attach-first (gen-boolean))
     (text (gen-text)) (style (gen-text-style)))
    (:suite :clim3.properties.scaled)
  (flet ((content ()
           (clim3:wrap (make-instance 'clim3-text:text
                                      :style (aref *text-styles* style)
                                      :chars text :color clim3:+black+))))
    (let* ((content (content))
           (first (clim3:scaled a content))
           (second (clim3:scaled b nil))
           (port (make-instance 'test-port))
           (root (clim3:bboard* first second)))
      (clim3:connect root port)
      (clim3-framebuffer:update-entry (clim3-framebuffer:find-zone-entry port root))
      (setf (clim3:child first) nil)
      (if attach-first
          (setf (clim3:child second) content)
          (let ((wrap (clim3:wrap)))
            (setf (clim3:children wrap) content)
            (setf (clim3:child second) wrap)))
      (clim3-framebuffer:update-entry (clim3-framebuffer:find-zone-entry port root))
      (holds (= b (clim3-ext:scale content)))
      (holds (= b (clim3-ext:scale (clim3:child content))))
      (let ((expected (clim3:scaled b (content))))
        (window-pixels expected 10 10)
        (holds (= (clim3-sprawl:size (clim3:hsprawl (clim3:child expected)))
                  (clim3-sprawl:size (clim3:hsprawl content))))
        (holds (= (clim3-sprawl:size (clim3:vsprawl (clim3:child expected)))
                  (clim3-sprawl:size (clim3:vsprawl content)))))
      (clim3:disconnect root port))))

;;; Text.

(defun font-of-size (style factor)
  "The font for text that is FACTOR times as large as STYLE says."
  (clim3-fonts:text-style-to-font
   (clim3:make-text-style (clim3:family style) (clim3:face style)
                          (* factor (clim3:size style)))))

(defproperty scaled.text-is-measured-the-way-it-is-painted
    ((style (gen-text-style)) (text (gen-text)) (factor (gen-scale-factor))
     (width (gen-integer-in 0 200)))
    (:suite :clim3.properties.scaled)
  (let* ((port (make-instance 'test-port))
         (style (aref *text-styles* style))
         (clim3-ext:*scale* factor)
         (font (font-of-size style factor))
         (positions (clim3:text-positions port style text)))
    (dotimes (i (length positions))
      (let ((prefix (subseq text 0 i)))
        (holds (= (aref positions i) (clim3:text-width port style prefix)))
        (holds (< -1 (- (/ (clim3-fonts:text-width font prefix) factor)
                        (aref positions i))
                  1/1000000))))
    (holds (= (clim3:text-prefix-length port style text width)
              (or (position-if (lambda (position) (<= position width)) positions
                               :from-end t)
                  0)))))

(defun text-at-scale (style text factor)
  (clim3:scaled factor (make-instance 'clim3-text:text
                                      :style (aref *text-styles* style)
                                      :chars text :color clim3:+black+)))

(defproperty scaled.text-is-sharp-and-not-clipped
    ((style (gen-text-style)) (text (gen-text)) (factor (gen-scale-factor)))
    (:suite :clim3.properties.scaled)
  (let* ((zone (clim3:bboard* (text-at-scale style text factor)))
         (pixels (window-pixels zone 700 150))
         (font (font-of-size (aref *text-styles* style) factor))
         (left (clim3-fonts:text-ink-extents font text))
         (clim3-ext:*scale* factor)
         (reference (white-pixels 700 150)))
    (reference-text reference text font clim3:+black+
                    (ceiling (- (* factor (ceiling (max 0 (- left)) factor)) 1/2))
                    (- (ceiling (- (* factor (ceiling (clim3-fonts:ascent font) factor))
                                   1/2))
                       (clim3-fonts:ascent font)))
    (dotimes (i (array-total-size pixels))
      (holds (close-pixels-p (row-major-aref pixels i) (row-major-aref reference i) 2)))))

(defun lowest-ink (pixels left right)
  (loop for row from (1- (array-dimension pixels 0)) downto 0
        when (loop for column from left below right
                     thereis (/= #xffffff (aref pixels row column)))
          return row))

;;; The letter H stands on the baseline in every font.
(defproperty scaled.texts-are-on-the-same-baseline
    ((factor (gen-scale-factor)) (hpos (gen-integer-in 0 7)) (vpos (gen-integer-in 0 7))
     (a (gen-integer-in 6 30)) (b (gen-integer-in 6 30)))
    (:suite :clim3.properties.scaled)
  (flet ((style (size) (clim3:text-style :free :sans :roman size)))
    (let ((paragraph (clim3:paragraph (list (list "H" :style (style a))
                                            "          "
                                            (list "H" :style (style b))))))
      (let* ((pixels (window-pixels
                      (clim3:scaled factor (clim3:bboard* (clim3:at hpos vpos paragraph)))
                      400 200))
             (columns (loop for column from 0 below 400
                            when (lowest-ink pixels column (1+ column))
                              collect column))
             (gap (loop for (x y) on columns
                        when (and y (> (- y x) (* 10 factor))) return x)))
        (when gap
          (holds (= (lowest-ink pixels 0 (1+ gap))
                    (lowest-ink pixels (1+ gap) 400))))))))

;;; Strokes, bars and inks.

(defproperty scaled.straight-strokes-have-the-edges-times-the-factor
    ((factor (gen-integer-in 1 5)) (thickness (gen-integer-in 1 4))
     (start (gen-integer-in 0 9)) (end (gen-integer-in 10 20)) (place (gen-integer-in 2 15))
     (horizontal (gen-boolean)))
    (:suite :clim3.properties.scaled)
  (flet ((zone ()
           (let ((style (clim3:line-style :thickness thickness)))
             (clim3:bboard* (if horizontal
                                (clim3:line start place end place :line-style style)
                                (clim3:line place start place end :line-style style))))))
    (holds (null (first-difference
                  (magnify (window-pixels (zone) 24 24) factor)
                  (window-pixels (clim3:scaled factor (zone))
                                 (* 24 factor) (* 24 factor)))))))

;;; Any part of a line that is as wide as the scale permits is visible.
(defproperty scaled.straight-strokes-do-not-disappear
    ((factor (gen-member 1 11/10 5/4 3/2 7/3 2)) (place (gen-integer-in 1 30)))
    (:suite :clim3.properties.scaled)
  (let ((pixels (window-pixels
                 (clim3:scaled factor (clim3:bboard* (clim3:line 2 place 20 place)))
                 80 80)))
    (holds (loop for row from 0 below 80
                   thereis (= 0 (aref pixels row (floor (* 10 factor))))))))

(defproperty scaled.bars-are-shaded-pixel-by-pixel
    ((factor (gen-integer-in 1 4)) (length (gen-integer-in 39 60)) (kind (gen-integer-in 0 2)))
    (:suite :clim3.properties.scaled)
  (flet ((zone (factor)
           (clim3:brick (* factor length) (* factor 13)
                        (ecase kind
                          (0 (make-instance 'clim3-gadgets-default::hbar))
                          (1 (make-instance 'clim3-gadgets-default::hditch))
                          (2 (clim3:opaque clim3:+red+))))))
    (holds (null (first-difference
                  (window-pixels (clim3:bboard* (zone factor)) 260 60)
                  (window-pixels (clim3:bboard* (clim3:scaled factor (zone 1)))
                                 260 60))))))

;;; The bar is there at every scale at which it is there at scale 1.
(defproperty scaled.short-bars-do-not-disappear ((factor (gen-scale-factor)))
    (:suite :clim3.properties.scaled)
  (holds (not (blank-p (window-pixels
                        (clim3:bboard* (clim3:scaled
                                        factor (clim3:brick 39 13 (make-instance 'clim3-gadgets-default::hbar))))
                        130 50)))))

(defproperty scaled.fine-hatches-average-to-coarse-ones
    ((kind (gen-member :horizontal :vertical :rising :falling))
     (spacing (gen-integer-in 2 9)) (thickness (gen-integer-in 0 4))
     (factor (gen-integer-in 2 4))
     (step (gen-member 1 4/5 2/3 1/2 2)) (left (gen-rational)) (top (gen-rational)))
    (:suite :clim3.properties.scaled)
  (let* ((hatch (clim3:hatch kind clim3:+black+ :spacing spacing :thickness thickness))
         (coarse (clim3-color:tile-part hatch step left top 6 5))
         (fine (clim3-color:tile-part hatch (/ step factor) left top
                                      (* 6 factor) (* 5 factor))))
    (dotimes (row 5)
      (dotimes (column 6)
        (let ((mean (/ (loop for i below factor
                             sum (loop for j below factor
                                       sum (ldb (byte 8 24)
                                                (aref fine (+ (* factor row) i)
                                                      (+ (* factor column) j)))))
                       (* factor factor))))
          (holds (<= (abs (- mean (ldb (byte 8 24) (aref coarse row column)))) 1)))))))

(defproperty scaled.tiles-repeat-and-move-with-their-zone
    ((width (gen-integer-in 1 6)) (height (gen-integer-in 1 6)) (factor (gen-scale-factor))
     (hpos (gen-integer-in 0 9)) (hatch (gen-boolean)))
    (:suite :clim3.properties.scaled)
  (let* ((tile (if hatch
                   (clim3:hatch :falling clim3:+blue+ :spacing (1+ width))
                   (clim3:tile (colorful-image width height))))
         (pixels (window-pixels
                  (clim3:scaled factor
                                (clim3:bboard* (clim3:at (* hpos (denominator factor)) 0
                                                         (clim3:brick 400 100 (clim3:opaque tile)))))
                  200 40))
         (start (* hpos (numerator factor)))
         (period (numerator (* factor (clim3-color:tile-period tile))))
         (first (clim3-color:tile-part tile (/ factor) 0 0 40 40)))
    (dotimes (row 40)
      (loop for column from start below (- 200 period)
            do (holds (= (aref pixels row column) (aref pixels row (+ column period)))))
      (loop for column from 0 below 40
            for argb = (aref first row column)
            do (holds (close-pixels-p
                       (aref pixels row (+ start column))
                       (reference-blend #xffffff (clim3:color (clim3:argb-ink argb))
                                        (/ (ldb (byte 8 24) argb) 255d0))
                       2))))))

;;; Only the damaged part of a tile is made when a window is painted again.
(defproperty scaled.a-part-of-a-tile-is-the-same-as-in-the-whole
    ((width (gen-integer-in 1 6)) (height (gen-integer-in 1 6)) (factor (gen-scale-factor))
     (left (gen-integer-in 0 11)) (top (gen-integer-in 0 11))
     (part-width (gen-integer-in 1 12)) (part-height (gen-integer-in 1 12)))
    (:suite :clim3.properties.scaled)
  (let* ((tile (clim3:tile (random-image width height)))
         (whole (clim3-color:tile-part tile (/ factor) 0 0 24 24))
         (part (clim3-color:tile-part tile (/ factor) (/ left factor) (/ top factor)
                                      part-width part-height)))
    (dotimes (row part-height)
      (dotimes (column part-width)
        (holds (= (aref whole (+ top row) (+ left column)) (aref part row column))
               "at row ~D, column ~D" row column)))))

;;; An image fills the pixels whose centers are in it, and an image that was made
;;; smaller is painted from the original.
(defproperty scaled.images-fill-their-area
    ((width (gen-integer-in 1 9)) (height (gen-integer-in 1 9)) (factor (gen-scale-factor))
     (hpos (gen-integer-in 0 9)) (vpos (gen-integer-in 0 9)))
    (:suite :clim3.properties.scaled)
  (let ((image (make-array (list height width) :element-type '(unsigned-byte 32)
                                               :initial-element #xff0000ff)))
    (flet ((shown (zone)
             (window-pixels (clim3:scaled factor (clim3:bboard* (clim3:at hpos vpos zone)))
                            60 60)))
      (holds (null (first-difference
                    (shown (clim3:image image))
                    (shown (clim3:brick width height (clim3:opaque clim3:+blue+)))))))))

(5am:test (scaled.small-images-keep-their-pixels :suite :clim3.properties.scaled)
  (let ((image (colorful-image 40 32)))
    (5am:is (null (first-difference
                   (window-pixels (clim3:image image) 40 32)
                   (window-pixels (clim3:scaled 4 (clim3:image image :width 10)) 40 32))))))

;;; Lines, frames and marks that are thinner than a pixel do not vanish, and all
;;; lines of the same kind have the same thickness.

(define-generator gen-small-factor () (lambda (value) (typep value '(rational (0) 1)))
  (gen-member 1/2 3/4 2/3 9/10 1/3 1))

(defun runs-of (color pixels row vertical-p)
  "The lengths of the runs of COLOR in a row, or in a column, of PIXELS."
  (loop with runs = '() with length = 0
        for index from 0 below (array-dimension pixels (if vertical-p 0 1))
        for pixel = (if vertical-p (aref pixels index row) (aref pixels row index))
        do (cond ((= pixel color) (incf length))
                 ((plusp length) (push length runs) (setf length 0)))
        finally (when (plusp length) (push length runs))
                (return (nreverse runs))))

(defproperty scaled.thin-lines-do-not-vanish
    ((factor (gen-small-factor)) (gaps (list (gen-integer-in 7 15) :min-length 1 :max-length 8))
     (hpos (gen-integer-in 0 3)) (vertical-p (gen-boolean))
     (kind (gen-member :box :table :bboard)))
    (:suite :clim3.properties.scaled)
  (flet ((bar (size ink)
           (if vertical-p
               (clim3:brick 30 size (clim3:opaque ink))
               (clim3:brick size 30 (clim3:opaque ink)))))
    (let* ((bars (loop for gap in gaps
                       collect (bar 1 clim3:+black+)
                       collect (bar gap clim3:+green+)))
           (zone (ecase kind
                   (:box (if vertical-p (clim3:vbox bars) (clim3:hbox bars)))
                   (:table (clim3:table (if vertical-p (mapcar #'list bars) (list bars))
                                        :hspacing 0 :vspacing 0))
                   (:bboard
                    (clim3:bboard
                     (loop with place = 0
                           for bar in bars
                           for size in (loop for gap in gaps collect 1 collect gap)
                           collect (if vertical-p
                                       (clim3:at 0 place bar)
                                       (clim3:at place 0 bar))
                           do (incf place size))))))
           (pixels (window-pixels
                    (clim3:scaled factor (clim3:bboard* (clim3:at hpos hpos zone)))
                    150 150)))
      (unless (eq kind :bboard)
        (holds (equal (runs-of 0 pixels 8 vertical-p)
                      (make-list (length gaps) :initial-element 1))))
      (holds (every (lambda (length) (= length 1)) (runs-of 0 pixels 8 vertical-p))))))

(defproperty scaled.frames-have-four-sides
    ((factor (gen-small-factor)) (hpos (gen-integer-in 0 5)) (vpos (gen-integer-in 0 5))
     (width (gen-integer-in 9 40)) (height (gen-integer-in 9 40))
     (kind (gen-member :outline :mark)))
    (:suite :clim3.properties.scaled)
  (let* ((width (if (eq kind :mark) 13 width))
         (height (if (eq kind :mark) 13 height))
         (color (clim3-gadgets:outline-color clim3-gadgets:*theme*))
         (frame (ecase kind
                  (:outline (clim3-gadgets:outline :thickness 1))
                  (:mark (make-instance 'clim3-gadgets-default::check-mark
                                        :gadget (clim3-gadgets:toggle "a")))))
         (pixels (window-pixels
                  (clim3:scaled factor (clim3:bboard* (clim3:at hpos vpos
                                                                (clim3:brick width height frame))))
                  60 60))
         (word (reference-pixel color)))
    (flet ((middle (place size) (floor (* factor (+ place (/ size 2))))))
      (holds (equal '(1 1) (runs-of word pixels (middle vpos height) nil)))
      (holds (equal '(1 1) (runs-of word pixels (middle hpos width) t))))))

;;; A line just outside a view is not visible.
(defproperty scaled.thin-lines-stay-in-their-view
    ((factor (gen-small-factor)) (size (gen-integer-in 5 40)) (distance (gen-integer-in 0 3)))
    (:suite :clim3.properties.scaled)
  (flet ((shown-p (place)
           (not (blank-p
                 (window-pixels
                  (clim3:scaled
                   factor
                   (clim3:bboard*
                    (clim3:at 3 3 (clim3:brick
                                   20 size
                                   (clim3:bboard*
                                    (clim3:at 0 place
                                              (clim3:brick 20 1 (clim3:opaque clim3:+black+))))))))
                  60 60)))))
    (holds (shown-p (1- size)))
    (holds (shown-p 0))
    (holds (not (shown-p (+ size distance))))
    (holds (not (shown-p (- -1 distance))))))

;;; A child never gets more than the largest size that it can have only because
;;; sizes are integers.
(defproperty scaled.natural-sizes-are-kept
    ((factor (gen-scale-factor)) (width (gen-integer-in 1 60)) (height (gen-integer-in 1 60)))
    (:suite :clim3.properties.scaled)
  (let ((brick (clim3:brick width height (clim3:sponge))))
    (window-pixels (clim3:bboard* (clim3:scaled factor brick)) 10 10)
    (holds (equal (list (clim3:width brick) (clim3:height brick)) (list width height)))))

;;; What client code sees is in its own units.

(defproperty scaled.exact-places-decide-what-is-inside
    ((factor (gen-scale-factor)) (hpos (gen-integer-in 0 60)) (vpos (gen-integer-in 0 60)))
    (:suite :clim3.properties.scaled)
  (let* ((places '())
         (visit (make-instance 'probe-zone :id 0
                               :inside-p (lambda (h v) (push (list h v) places) t)))
         (zone (clim3:scaled factor visit))
         (port (make-instance 'test-port)))
    (clim3:connect zone port)
    (let ((entry (clim3-framebuffer:find-zone-entry port zone))
          (*zone-log* '()))
      (set-test-entry-size entry 61 61)
      (clim3-framebuffer:update-entry entry)
      (clim3-framebuffer:handle-pointer-position entry hpos vpos)
      (holds (not (null places)))
      (loop for (h v) in places
            do (holds (= (+ h 1/2) (/ (+ hpos 1/2) factor)))
               (holds (= (+ v 1/2) (/ (+ vpos 1/2) factor))))
      (clim3:disconnect zone port))))

(defproperty scaled.motion-and-tracking-are-in-units
    ((factor (gen-scale-factor)) (offset (gen-integer-in 0 9))
     (places (list (tuple (gen-integer-in 0 80) (gen-integer-in 0 80)) :max-length 8)))
    (:suite :clim3.properties.scaled)
  (let* ((moved '())
         (tracked '())
         (motion (clim3:motion (lambda (zone h v)
                                 (declare (ignore zone))
                                 (push (list h v) moved))))
         (brick (clim3:brick 50 50 motion))
         (zone (clim3:scaled factor (clim3:bboard* (clim3:at offset 0 brick))))
         (port (make-instance 'test-port)))
    (clim3:connect zone port)
    (let ((entry (clim3-framebuffer:find-zone-entry port zone)))
      (set-test-entry-size entry 90 90)
      (clim3-framebuffer:update-entry entry)
      (clim3:track-pointer brick :motion (lambda (h v) (push (list h v) tracked)))
      (loop for (hpos vpos) in places
            for previous = nil then place
            for place = (list hpos vpos)
            do (clim3-framebuffer:handle-pointer-position entry hpos vpos)
               (let ((expected (list (- (floor (+ hpos 1/2) factor) offset)
                                     (floor (+ vpos 1/2) factor))))
                 (holds (equal expected (first moved)))
                 (holds (equal expected (first tracked))))))
    (clim3:disconnect zone port)))

;;; A scaled zone that has lost its child, whose height depended on its width,
;;; is like one that never had a child, also for the scroll zone around it.
(defproperty scaled.children-can-be-taken-away
    ((factor (gen-scale-factor)) (width (gen-integer-in 1 100))
     (area (gen-integer-in 1 9000)) (way (gen-member :child :children :update)))
    (:suite :clim3.properties.scaled)
  (flet ((view (child)
           (clim3:vscroll (clim3:scaled factor child)))
         (content ()
           (make-instance 'puddle :area area :natural-width 30)))
    (let ((holder (clim3:wrap (view (content))))
          (port (make-instance 'test-port)))
      (clim3:connect holder port)
      (let ((entry (clim3-framebuffer:find-zone-entry port holder)))
        (set-test-entry-size entry width 50)
        (labels ((current-view () (clim3:children holder))
                 (scaled-zone () (clim3:children (current-view)))
                 (change-child (child)
                   (ecase way
                     (:child (setf (clim3:child (scaled-zone)) child))
                     (:children (setf (clim3:children (scaled-zone)) child))
                     (:update (clim3:update holder (view child))))
                   (clim3-framebuffer:update-entry entry))
                 (scroll ()
                   (dolist (unit '(:line :page))
                     (dolist (count '(2 -1))
                       (clim3:scroll-by-units (current-view) :vertical unit count)
                       (clim3-framebuffer:update-entry entry)))
                   (clim3-framebuffer:handle-pointer-position entry 0 0)
                   (clim3-framebuffer:handle-scroll entry 0 3 0)
                   (clim3-framebuffer:update-entry entry))
                 (size () (list (clim3:width (scaled-zone)) (clim3:height (scaled-zone))
                                (clim3:vpos (scaled-zone)))))
          (clim3-framebuffer:update-entry entry)
          (scroll)
          (change-child nil)
          (holds (not (clim3-ext:height-depends-on-width-p (scaled-zone))))
          (scroll)
          (holds (equal (list width 0 0) (size)))
          (change-child (content))
          (holds (= (clim3:height (scaled-zone))
                    (ceiling (* factor (puddle-height (clim3:child (scaled-zone))
                                                      (ceiling width factor))))))
          (scroll)))
      (clim3:disconnect holder port))))

(defproperty scaled.zones-are-scrolled-into-view
    ((outer (gen-scale-factor)) (inner (gen-scale-factor)) (row (gen-integer-in 0 19)))
    (:suite :clim3.properties.scaled)
  (let* ((bricks (loop repeat 20 collect (clim3:brick 20 6 (clim3:sponge))))
         (view (clim3:vscroll (clim3:scaled inner (clim3:vbox bricks))))
         (zone (clim3:scaled outer view))
         (port (make-instance 'test-port)))
    (clim3:connect zone port)
    (let ((entry (clim3-framebuffer:find-zone-entry port zone)))
      (set-test-entry-size entry 100 90)
      (clim3-framebuffer:update-entry entry)
      (clim3:scroll-into-view (nth row bricks))
      (clim3-framebuffer:update-entry entry)
      (let ((top (+ (clim3:vpos (clim3:child view)) (* inner 6 row))))
        (holds (<= 0 top))
        (holds (<= (+ top (* inner 6)) (clim3:height view)))))
    (clim3:disconnect zone port)))

(defproperty scaled.paragraph-positions-are-in-units
    ((factor (gen-scale-factor)) (width (gen-integer-in 60 200)))
    (:suite :clim3.properties.scaled)
  (let* ((string "Some words of a text that has more than one line, for all widths")
         (paragraph (clim3:paragraph string))
         (zone (clim3:scaled factor (clim3:bboard* (clim3:brick width 400 paragraph)))))
    (let ((port (make-instance 'test-port)))
      (clim3:connect zone port)
      (clim3-framebuffer:update-entry (clim3-framebuffer:find-zone-entry port zone))
      (loop for (start end) in (clim3-ext:paragraph-lines paragraph width)
            do (loop for index from start below end
                     do (multiple-value-bind (hpos vpos height)
                            (clim3-ext:paragraph-index-position paragraph index)
                          (holds (every #'integerp (list hpos vpos height)))
                          (holds (<= 0 hpos width))
                          (holds (<= 0 vpos (+ vpos height) (clim3:height paragraph)))
                          (when (>= factor 1)
                            (holds (= index (clim3-ext:paragraph-index-at
                                             paragraph hpos
                                             (+ vpos (floor height 2)))))))))
      (clim3:disconnect zone port))))

;;; Lines are divided where they are at scale 1, and what became wider than that
;;; is closed up.
(defun call-with-scaled-paragraph (items width factor function)
  (let* ((paragraph (build-paragraph items))
         (port (make-instance 'test-port))
         (zone (clim3:scaled factor (clim3:bboard* (clim3:brick width 2000 paragraph)))))
    (clim3:connect zone port)
    (clim3-framebuffer:update-entry (clim3-framebuffer:find-zone-entry port zone))
    (multiple-value-prog1 (funcall function paragraph)
      (clim3:disconnect zone port))))

(defproperty scaled.lines-are-divided-where-they-are-at-scale-one
    ((items (gen-paragraph-items)) (width (gen-integer-in 0 300)) (factor (gen-scale-factor)))
    (:suite :clim3.properties.scaled)
  (flet ((results (factor)
           (call-with-scaled-paragraph
            items width factor
            (lambda (paragraph)
              (clim3-ext:ensure-hsprawl-valid paragraph)
              (let ((sprawl (clim3:hsprawl paragraph)))
                (list (clim3-ext:paragraph-lines paragraph width)
                      (clim3-sprawl:min-size sprawl)
                      (clim3-sprawl:size sprawl)))))))
    (holds (equal (results factor) (results 1)))))

;;; A row paints its text itself, and is painted again when something that it
;;; depends on changes: a zone in it that need not be visible, or only a factor.
;;; To ask a row what it looks like does not have an influence.
(defproperty scaled.rows-are-painted-again
    ((kind (gen-member :paragraph :line)) (items (gen-paragraph-items))
     (factor (gen-scale-factor))
     (width (gen-integer-in 20 200)) (height (gen-integer-in 4 30))
     (changes (list (frequency
                     (3 (tuple :zone (gen-natural) (gen-member 0 7 30) (gen-member 0 2 12)))
                     (2 (tuple :factor (gen-scale-factor)))
                     (1 (tuple :window (gen-scale-factor))))
                    :min-length 1 :max-length 5))
     (ask-p (gen-boolean)))
    (:suite :clim3.properties.scaled)
  (let* ((row (build-row-of-items kind items))
         (zones (clim3:children row))
         (sizes (make-array (length zones) :initial-element nil))
         (zone (clim3:scaled factor (clim3:wrap row)))
         (port (make-instance 'test-port))
         (scale 1))
    (flet ((resize (zones)
             (loop for zone in zones
                   for size across sizes
                   when size
                     do (destructuring-bind (width height) size
                          (setf (clim3:hsprawl zone)
                                (clim3-sprawl:sprawl width width width)
                                (clim3:vsprawl zone)
                                (clim3-sprawl:sprawl height height height))))))
      (clim3:connect zone port)
      (let ((entry (clim3-framebuffer:find-zone-entry port zone)))
        (set-test-entry-size entry width height)
        (clim3-framebuffer:update-entry entry)
        (loop for (change a b c) in changes
              do (ecase change
                   (:zone (when zones
                            (setf (aref sizes (mod a (length zones))) (list b c))
                            (resize zones)))
                   (:factor (setf factor a
                                  (clim3:scale-factor zone) a))
                   (:window (setf scale a)
                    (clim3-framebuffer::dispatch-event
                     port (list :resize entry width height a))))
                 (when ask-p (clim3-ext:appearance row))
                 (clim3-framebuffer:update-entry entry)
                 (let ((new (build-row-of-items kind items)))
                   (resize (clim3:children new))
                   (holds (null (first-difference
                                 (shown-pixels entry)
                                 (scaled-window-pixels
                                  (clim3:scaled factor (clim3:wrap new))
                                  scale width height)))))))
      (clim3:disconnect zone port))))

(defproperty scaled.lines-that-fit-still-fit
    ((items (gen-paragraph-items)) (width (gen-integer-in 70 300)) (factor (gen-scale-factor)))
    (:suite :clim3.properties.scaled)
  (call-with-scaled-paragraph
   items width factor
   (lambda (paragraph)
     (clim3-ext:with-scale-of (paragraph)
       (dolist (line (coerce (clim3-text::current-lines paragraph) 'list))
         (when (clim3-text::line-shifts line)
           (classify :closed-up))
         (when (> (- (clim3-text::line-end line) (clim3-text::line-start line)) 1)
           (clim3-text::map-placed-parts
            (lambda (item from to hpos)
              (unless (clim3:zone-p item)
                (let ((font (font-of-size (clim3-text::style item) factor))
                      (string (string-right-trim
                               " " (subseq (clim3-text::chars item) from to))))
                  (holds (<= (+ hpos (clim3-fonts:text-width font string))
                             (1+ (* width factor)))))))
            paragraph line)))))))

(defproperty scaled.pixels-of-a-zone-have-the-scale
    ((scale (gen-scale-factor)))
    (:suite :clim3.properties.scaled :cost :heavy)
  (holds (null (first-difference
                (clim3:zone-pixels (sampler-zone) :scale scale :width 110 :height 90)
                (clim3:zone-pixels (clim3:scaled scale (sampler-zone))
                                   :width (ceiling (- (* 110 scale) 1/2))
                                   :height (ceiling (- (* 90 scale) 1/2))))))
  (let* ((content (clim3:brick 110 90 (sampler-zone)))
         (zone (clim3:bboard* (clim3:scaled scale content)))
         (port (make-instance 'test-port)))
    (clim3:connect zone port)
    (holds (null (first-difference
                  (clim3:zone-pixels content)
                  (clim3:zone-pixels (sampler-zone) :width 110 :height 90 :scale scale))))
    (holds (typep (nth-value 1 (ignore-errors
                                (clim3:zone-pixels content :scale (* 2 scale))))
                  'error))
    (clim3:disconnect zone port)))

(defproperty scaled.zero-size-zones-are-not-thin-and-stay-invisible
    ((width (gen-integer-in 0 4))
     (height (gen-integer-in 0 4))
     (scale (gen-member 1/4 1/3 1/2 2/3 1 3/2 2)))
    (:suite :clim3.properties.scaled)
  (let* ((zone (clim3:brick width height (clim3:opaque clim3:+red+)))
         (min-size (min width height))
         (expected (and (plusp min-size) (< (* scale min-size) 1))))
    (clim3-ext:impose-size zone width height)
    (let ((clim3-ext:*scale* scale))
      (holds (eq (and (clim3-paint:thin-p zone) t) expected)))
    (when (zerop min-size)
      (let* ((background (clim3:opaque clim3:+white+))
             (root (clim3:pile* (clim3:bboard* (clim3:at 5 5 zone)) background)))
        (setf (clim3:depth background) 100)
        (let ((pixels (clim3:zone-pixels root :width 20 :height 20 :scale scale)))
          (dotimes (index (array-total-size pixels))
            (holds (= #xffffff (ldb (byte 24 0) (row-major-aref pixels index))))))))))
