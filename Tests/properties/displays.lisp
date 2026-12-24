(cl:in-package #:clim3-properties)

;;; Properties of windows on displays that have a scale.

;;; What a Wayland compositor can ask for, up to 4, and what users choose.
(define-generator gen-display-scale ()
    (lambda (value)
      (and (typep value '(rational 1 4)) (integerp (* 120 value))))
  (frequency
   (3 (gen-member 1 5/4 3/2 2))
   (1 (map (lambda (n) (/ n 120)) (gen-integer-in 120 480)))))

(defun size-in-pixels (points scale)
  "The size that the protocol for fractional scales prescribes."
  (floor (+ (* points scale) 1/2)))

(defproperty displays.scale-is-found-in-spite-of-rounding
    ((scale (gen-display-scale)) (width (gen-integer-in 1 4000))
     (height (gen-integer-in 1 4000)))
    (:suite :clim3.properties.displays)
  (let* ((pixel-width (size-in-pixels width scale))
         (pixel-height (size-in-pixels height scale))
         (found (clim3-sdl::pixel-scale width height pixel-width pixel-height)))
    (holds (integerp (* 120 found)))
    (holds (<= (denominator found) (denominator scale)))
    (holds (<= (abs (- (* found width) pixel-width)) 1/2))
    (holds (<= (abs (- (* found height) pixel-height)) 1/2))
    (when (> (max width height) 120)
      (holds (= found scale)))))

;;; The pointer covers the display evenly: each pixel of the window has the
;;; same share of the positions, and the last one is inside.
(defproperty displays.each-pixel-can-be-pointed-at
    ((scale (gen-display-scale)) (width (gen-integer-in 1 300))
     (pixel (gen-natural)))
    (:suite :clim3.properties.displays)
  (let* ((pixel-width (size-in-pixels width scale))
         (pixel (mod pixel pixel-width)))
    (flet ((at (position)
             (clim3-sdl::pixel-position position 0 width 1 pixel-width 1)))
      (holds (= pixel (at (/ (* pixel width) pixel-width))))
      (holds (= pixel (at (/ (* (+ pixel 99/100) width) pixel-width)))))))

;;; A window that is as large as its zone wants to be stays so when the scale
;;; changes, and a window with some other size keeps that size.

(defun wanted-size (zone scale)
  "The size in units of a new window for ZONE on a display with SCALE."
  (let ((port (make-instance 'test-port :scale scale)))
    (clim3:connect zone port)
    (prog1 (multiple-value-list (clim3-framebuffer::initial-window-size zone))
      (clim3:disconnect zone port))))

(defun grant-window-size (port entry)
  "Do what a window system does when it is asked for a size."
  (let ((size (shiftf (test-port-requested-size port) nil)))
    (when size
      (let ((scale (clim3-framebuffer:window-scale entry)))
        (clim3-framebuffer::dispatch-event
         port (list :resize entry (size-in-pixels (first size) scale)
                    (size-in-pixels (second size) scale) scale))))
    size))

(defproperty displays.windows-keep-their-natural-size
    ((style (gen-text-style)) (text (gen-text)) (first (gen-display-scale))
     (scales (list (gen-display-scale) :max-length 3))
     (chosen (gen-member nil '(400 300))))
    (:suite :clim3.properties.displays :cost :window)
  (flet ((zone ()
           (clim3:bboard* (make-instance 'clim3-text:text
                                         :style (aref *text-styles* style)
                                         :chars text :color clim3:+black+))))
    (let* ((zone (zone))
           (port (make-instance 'test-port :scale first)))
      (clim3:connect zone port)
      (let ((entry (clim3-framebuffer:find-zone-entry port zone))
            (size (wanted-size (zone) first)))
        (grant-window-size port entry)
        (when chosen
          (setf size chosen)
          (clim3-framebuffer::dispatch-event
           port (list :resize entry (size-in-pixels 400 first)
                      (size-in-pixels 300 first) first)))
        (loop for scale in (cons first scales)
              do (clim3-framebuffer::dispatch-event
                  port (list :resize entry
                             (size-in-pixels (first size) scale)
                             (size-in-pixels (second size) scale) scale))
                 (let ((granted (grant-window-size port entry)))
                   (classify (if granted :fitted :kept))
                   (if chosen
                       (holds (null granted))
                       (setf size (wanted-size (zone) scale))))
                 (holds (= (clim3-framebuffer:width entry)
                           (size-in-pixels (first size) scale)))
                 (holds (= (clim3-framebuffer:height entry)
                           (size-in-pixels (second size) scale)))
                 (clim3-framebuffer:update-entry entry)
                 ;; The window system is asked at most once.
                 (holds (null (test-port-requested-size port)))))
      (clim3:disconnect zone port))))

;;; Real windows.  Only the headless compositor of scripts/headless lets us
;;; change its displays.

(defun compositor-command (&rest arguments)
  (uiop:run-program (list* "swaymsg" "-q" arguments) :ignore-error-status t))

(defun displays-skip-reason ()
  (or (sdl-skip-reason)
      (and (null (uiop:getenv "CLIM3_HEADLESS"))
           "the compositor is not the one of scripts/headless")))

(defun scale-argument (scale)
  (format nil "~,4f" scale))

;;; The size is a multiple of each scale that we use. Otherwise grim, which
;;; takes the screenshots, scales them a little.
(defun set-display-scale (output scale)
  (compositor-command "output" output "resolution" "1200x840"
                      "scale" (scale-argument scale)))

(defun screenshot-pixels (output width height)
  "The upper-left corner of what is on the display."
  (let* ((bytes (uiop:run-program (list "grim" "-t" "ppm" "-o" output "-")
                                  :external-format :latin-1 :output :string))
         (position 0)
         (header (loop repeat 4
                       collect (let ((end (position-if (lambda (char)
                                                         (find char '(#\Space #\Newline)))
                                                       bytes :start position)))
                                 (prog1 (subseq bytes position end)
                                   (setf position (1+ end))))))
         (columns (parse-integer (second header)))
         (result (make-array (list height width) :element-type '(unsigned-byte 32))))
    (dotimes (row height result)
      (dotimes (column width)
        (let ((start (+ position (* 3 (+ column (* row columns))))))
          (setf (aref result row column)
                (loop with pixel = 0
                      for i below 3
                      do (setf pixel (+ (* 256 pixel) (char-code (char bytes (+ start i)))))
                      finally (return pixel))))))))

(defun await-display-scale (port entry scale)
  (loop repeat 100
        until (= scale (clim3-framebuffer:window-scale entry))
        do (clim3:process-events port :timeout 1/50))
  (sdl-settle port))

(defun scaled-window-pixels (zone scale width height)
  "What a window with SCALE shows. SCALED.WINDOWS-CAN-HAVE-A-SCALE says what it is."
  (let ((port (make-instance 'test-port :scale scale)))
    (clim3:connect zone port)
    (let ((entry (clim3-framebuffer:find-zone-entry port zone)))
      (set-test-entry-size entry width height)
      (clim3-framebuffer:update-entry entry)
      (prog1 (alexandria:copy-array (shown-pixels entry))
        (clim3:disconnect zone port)))))

(defun screenshot-difference (output pixels)
  "NIL if the upper-left corner of the display shows PIXELS after a while."
  (destructuring-bind (height width) (array-dimensions pixels)
    (loop with difference = nil
          repeat 20
          do (setf difference
                   (first-difference (screenshot-pixels output width height) pixels))
          while difference
          do (sleep 1/50)
          finally (return difference))))

(defun display-difference (descriptor zone port entry output scale)
  "NIL if the display shows ZONE at SCALE, with one pixel for each of its own."
  (let ((width (clim3-framebuffer:width entry))
        (height (clim3-framebuffer:height entry))
        (pixels (clim3-sdl:read-window-pixels zone port)))
    (or (first-difference (shown-pixels entry)
                          (scaled-window-pixels (build-zone descriptor) scale
                                                width height))
        (first-difference pixels (shown-pixels entry))
        (screenshot-difference output pixels))))

(defmacro with-display-scale ((output scale) &body body)
  `(unwind-protect (progn (set-display-scale ,output ,scale) ,@body)
     (set-display-scale ,output 1)))

(defun move-to-corner (output)
  (compositor-command "[app_id=\"clim3\"] move container to output" output)
  (compositor-command "[app_id=\"clim3\"] move position 0 0"))

(defproperty displays.windows-have-the-pixels-of-the-display
    ((descriptor (gen-zone)) (scales (list (gen-member 1 5/4 3/2 2) :min-length 1
                                                                   :max-length 3))
     (width (gen-integer-in 100 180)) (height (gen-integer-in 60 120)))
    (:suite :clim3.properties.displays :cost :window
     :skip-when (displays-skip-reason))
  (with-display-scale ("HEADLESS-1" (first scales))
    (let ((descriptor (list :brick width height descriptor))
          (errors (sdl-errors)))
      (with-sdl-window (zone port entry descriptor)
        (move-to-corner "HEADLESS-1")
        (dolist (scale scales)
          (set-display-scale "HEADLESS-1" scale)
          (await-display-scale port entry scale)
          (move-to-corner "HEADLESS-1")
          (sdl-settle port)
          (holds (= scale (clim3-framebuffer:window-scale entry)))
          (holds (= (clim3-framebuffer:width entry) (size-in-pixels width scale)))
          (holds (= (clim3-framebuffer:height entry) (size-in-pixels height scale)))
          (holds (null (display-difference (list :slot descriptor) zone port entry
                                           "HEADLESS-1" scale)))))
      (holds (eql (sdl-errors) errors)))))

;;; The compositor numbers the displays that it creates.
(defvar *second-display* nil)

(defun second-display ()
  (or *second-display*
      (progn (compositor-command "create_output")
             (sleep 1/10)
             (setf *second-display* "HEADLESS-2"))))

;;; SDL opens each window with the largest scale of all displays.
(defproperty displays.windows-can-move-between-displays
    ((descriptor (gen-zone)) (first (gen-member 1 5/4 3/2 2))
     (second (gen-member 1 5/4 3/2 2)))
    (:suite :clim3.properties.displays :cost :window
     :skip-when (displays-skip-reason))
  (with-display-scale ("HEADLESS-1" first)
    (let ((descriptor (list :brick 100 60 descriptor))
          (outputs (list "HEADLESS-1" (second-display))))
      (with-display-scale ((second outputs) second)
        (with-sdl-window (zone port entry descriptor)
          (loop for output in (append outputs outputs)
                for scale in (list first second first second)
                do (move-to-corner output)
                   (await-display-scale port entry scale)
                   (holds (= scale (clim3-framebuffer:window-scale entry)))
                   (holds (= (clim3-framebuffer:width entry)
                             (size-in-pixels 100 scale)))
                   (holds (null (display-difference (list :slot descriptor) zone port
                                                    entry output scale))))
          (move-to-corner "HEADLESS-1"))))))

(defproperty displays.pointer-is-where-the-window-system-says
    ((scale (gen-member 1 5/4 3/2 2))
     (places (list (tuple (gen-integer-in 0 399) (gen-integer-in 0 239)) :max-length 5)))
    (:suite :clim3.properties.displays :cost :window
     :skip-when (displays-skip-reason))
  (with-display-scale ("HEADLESS-1" scale)
    (with-sdl-window (zone port entry '(:brick 100 60 (:empty)))
      (await-display-scale port entry scale)
      ;; Quarters of a point.
      (loop for (x y) in places
            for expected = (cons (floor (* scale (/ x 4))) (floor (* scale (/ y 4))))
            do (clim3-sdl:inject-event zone port :motion :hpos (/ x 4) :vpos (/ y 4))
               (loop repeat 100
                     until (equal expected (clim3-framebuffer::pointer-position entry))
                     do (clim3:process-events port :timeout 1/50))
               (holds (equal expected (clim3-framebuffer::pointer-position entry)))))))

;;; The window of an input method is placed in points, where the caret is painted.
(defproperty displays.the-caret-is-told-in-points
    ((scale (gen-member 1 5/4 3/2 2)) (text (gen-field-text)))
    (:suite :clim3.properties.displays :cost :window
     :skip-when (displays-skip-reason))
  (with-display-scale ("HEADLESS-1" scale)
    (with-driver-diagnosis ()
      (let* ((port (clim3:make-port :sdl))
             (clim3:*port* port)
             (field (clim3-gadgets:text-field :value text :columns 40))
             (root (clim3:border 20 field)))
        (clim3:connect root port)
        (unwind-protect
             (let ((entry (clim3-framebuffer:find-zone-entry port root)))
               (await-display-scale port entry scale)
               (clim3:focus field)
               (sdl-settle port)
               (holds (= scale (clim3-framebuffer:window-scale entry)))
               (destructuring-bind (hpos vpos width height)
                   (nth-value 1 (clim3-sdl::window-text-input root port))
                 (let ((pixels (clim3-sdl:read-window-pixels root port)))
                   ;; The points of this area are the pixels of the caret.
                   (loop for x in (list hpos (+ hpos width -1))
                         do (loop for y in (list vpos (+ vpos height -1))
                                  do (holds (zerop (aref pixels
                                                         (floor (* scale (+ y 1/2)))
                                                         (floor (* scale (+ x 1/2)))))))))))
          (clim3:disconnect root port))))))
