(cl:in-package #:clim3-properties)

;;; What is placed is a rectangle or a text.

(defun placed-descriptor-p (value)
  (and (consp value)
       (case (first value)
         (:brick (every #'integerp (rest value)))
         (:text (stringp (second value))))))

(define-generator gen-placed () #'placed-descriptor-p
  (frequency
   (1 (tuple :brick (gen-integer-in 0 40) (gen-integer-in 0 40)))
   (2 (map (lambda (string size) (list :text string size))
           (gen-member "" "a" "Axis" "fjord" "1.25")
           (gen-integer-in 6 20)))))

(defun build-placed (descriptor)
  (destructuring-bind (kind a b) descriptor
    (ecase kind
      (:brick (clim3:brick a b))
      (:text (clim3-text:text a (clim3:make-text-style :sans :roman b)
                              clim3:+black+)))))

(defun gen-halign () (gen-member :left :center :right))

(defun gen-valign () (gen-member :top :center :baseline :bottom))

(defun anchor-distance (zone x y halign valign)
  "How far, in both directions, the part of ZONE with this name is from X, Y."
  (let ((left (clim3:hpos zone)) (top (clim3:vpos zone))
        (right (+ (clim3:hpos zone) (clim3:width zone)))
        (bottom (+ (clim3:vpos zone) (clim3:height zone))))
    (max (abs (- x (ecase halign
                     (:left left) (:center (/ (+ left right) 2)) (:right right))))
         (abs (- y (ecase valign
                     (:top top) (:center (/ (+ top bottom) 2)) (:bottom bottom)
                     (:baseline (+ top (clim3-ext:baseline zone)))))))))

(defmacro with-placed-zone ((entry zone) &body body)
  (alexandria:with-gensyms (port root)
    `(let ((,port (make-instance 'test-port))
           (,root ,zone))
       (clim3:connect ,root ,port)
       (let ((,entry (clim3-framebuffer:find-zone-entry ,port ,root)))
         (set-test-entry-size ,entry 100 100)
         (clim3-framebuffer:update-entry ,entry)
         (unwind-protect (progn ,@body)
           (clim3:disconnect ,root ,port))))))

(defproperty placement.the-anchor-is-at-the-point
    ((first (gen-placed)) (second (gen-placed))
     (x (gen-quarters)) (y (gen-quarters))
     (halign (gen-halign)) (valign (gen-valign)))
    (:suite :clim3.properties.placement)
  (let* ((x (/ x 4)) (y (/ y 4))
         (zone (clim3:at x y (build-placed first) :halign halign :valign valign)))
    (with-placed-zone (entry (clim3:bboard* zone))
      (holds (<= (anchor-distance zone x y halign valign) 1/2))
      (setf (clim3:children zone) (build-placed second))
      (clim3-framebuffer:update-entry entry)
      (holds (<= (anchor-distance zone x y halign valign) 1/2)))))

(defproperty placement.the-baseline-is-under-the-letters
    ((size (gen-integer-in 6 30)) (y (gen-integer-in 40 60)))
    (:suite :clim3.properties.placement)
  (with-placed-zone (entry (clim3:bboard*
                            (clim3:at 10 y (build-placed (list :text "HHH" size))
                                      :valign :baseline)))
    (let ((pixels (shown-pixels entry)))
      (flet ((ink-p (row)
               (loop for column from 0 below 100
                     thereis (/= #xffffff (aref pixels row column)))))
        (holds (ink-p (1- y)))
        (holds (not (loop for row from y below 100 thereis (ink-p row))))))))

(defproperty placement.the-board-is-large-enough
    ((child (gen-placed)) (x (gen-integer-in 0 50)) (y (gen-integer-in 0 50))
     (halign (gen-halign)) (valign (gen-valign)))
    (:suite :clim3.properties.placement)
  (let* ((zone (clim3:at x y (build-placed child) :halign halign :valign valign))
         (board (clim3:bboard* zone)))
    (with-placed-zone (entry (clim3:top-left board))
      (holds (= (clim3:width board)
                (min 100 (max 0 (+ (clim3:hpos zone) (clim3:width zone))))))
      (holds (= (clim3:height board)
                (min 100 (max 0 (+ (clim3:vpos zone) (clim3:height zone)))))))))

(defproperty placement.other-parents-decide-themselves
    ((child (gen-placed)) (halign (gen-halign)) (valign (gen-valign)))
    (:suite :clim3.properties.placement)
  (flet ((pixels (zone)
           (with-placed-zone (entry (clim3:hbox* (clim3:hbrick 5)
                                                 (clim3:border 3 zone)
                                                 (clim3:sponge)))
             (list (clim3:hpos zone) (clim3:vpos zone)
                   (alexandria:copy-array (shown-pixels entry))))))
    (holds (equalp (pixels (clim3:wrap (build-placed child)))
                   (pixels (clim3:at 40 40 (build-placed child)
                                     :halign halign :valign valign))))))
