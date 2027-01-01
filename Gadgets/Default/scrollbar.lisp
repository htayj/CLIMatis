(cl:in-package #:clim3-gadgets-default)

;;; Sliders share the painters, but not the scrollbar treatment.
(defun hatched-scrollbar-p (zone)
  (and (clim3-gadgets::left-scrollbar-p)
       (typep (clim3-ext:parent zone)
              '(or clim3:scrollbar clim3-gadgets:draggable-scrollbar))))

;;; The end squares are outside the thumb's travel. In the Listener captures
;;; a full view fills the intervening space with one ink pixel in three;
;;; a partial view exposes dotted rails, not a second solid rectangle.
(defun stop-length (thickness length)
  (min thickness (floor length 2)))

(defun paint-scroll-rail (width height vertical-p ink paper)
  (let* ((thickness (if vertical-p width height))
         (length (if vertical-p height width))
         (stop (stop-length thickness length))
         (dots (clim3:tile (if vertical-p
                              (make-array '(2 1) :initial-contents `((,ink) (,paper)))
                              (make-array '(1 2) :initial-contents `((,ink ,paper)))))))
    (flet ((area (across along breadth extent color)
             (if vertical-p
                 (clim3:with-area (across along breadth extent) (clim3:paint-rectangle color))
                 (clim3:with-area (along across extent breadth) (clim3:paint-rectangle color)))))
      (dolist (side (list 0 (1- thickness)))
        (area side 0 1 length dots))
      (dolist (end (list 0 (- length stop)))
        (area 0 end thickness stop ink)
        (when (> (min thickness stop) 2)
          (area 1 (1+ end) (- thickness 2) (- stop 2) paper))))))

(defun paint-scroll-thumb (width height ink paper)
  ;; A bitmap tile, not a stroked diagonal with antialiased edges.
  (let ((pixels (make-array '(3 3) :initial-element paper)))
    (dotimes (i 3) (setf (aref pixels i i) ink))
    (clim3:paint-rectangle (clim3:tile pixels))
    (clim3-gadgets::paint-band 1 ink width height)))

;;; Paint a bar with rounded ends that fills ZONE.  The bar is
;;; vertical if VERTICAL-P is true and horizontal otherwise.  If
;;; RAISED-P is true, the bar is shaded so that it looks like it
;;; sticks out, and otherwise so that it looks like a ditch.
;;;
;;; The THICKNESS of the bar is its size in the fixed dimension and
;;; the LENGTH is its size in the variable dimension.  ACROSS is a
;;; coordinate in the fixed dimension and ALONG is a coordinate in the
;;; variable dimension.  The shading is computed for each pixel, so it is
;;; smooth at every scale.  A port that does not paint pixels does it itself.
(defun paint-bar (zone color raised-p vertical-p)
  (let ((width (clim3:width zone))
	(height (clim3:height zone)))
    (when (hatched-scrollbar-p zone)
      (let ((ink (clim3-gadgets:outline-color clim3-gadgets:*theme*))
            (paper (clim3-gadgets:background-color clim3-gadgets:*theme*)))
        (when (and (plusp width) (plusp height))
          (if raised-p
              (paint-scroll-thumb width height ink paper)
              (paint-scroll-rail width height vertical-p ink paper))))
      (return-from paint-bar))
    (when (clim3-gadgets::monochrome-p)
      (let ((ink (clim3-gadgets:outline-color clim3-gadgets:*theme*)))
        (when raised-p
          (clim3:paint-rectangle (clim3-gadgets::stipple ink color)))
        (clim3-gadgets::paint-band (if raised-p 2 1) ink width height))
      (return-from paint-bar))
    (when (long-enough-p (if vertical-p width height)
			 (if vertical-p height width))
      (if (clim3-ext:paints-pixels-p clim3:*port*)
	  (clim3:with-pixels (width height)
	    (paint-bar-pixels width height color raised-p vertical-p))
	  (shade-bar width height color raised-p vertical-p)))))

(defun long-enough-p (thickness length)
  (and (>= thickness 3) (>= length (* 3 thickness))))

;;; The opacity of the shading where the distance from the middle of the bar
;;; is half of its thickness.
(defparameter *shading-factor* 0.5) ; should be less than (/ (sqrt 2))

(defun paint-bar-pixels (width height color raised-p vertical-p)
  (let* ((thickness (if vertical-p width height))
	 (length (if vertical-p height width))
	 (factor *shading-factor*)
	 (half (floor thickness 2))
	 (red (clim3:red color))
	 (green (clim3:green color))
	 (blue (clim3:blue color))
	 (black (clim3:make-color 0d0 0d0 0d0))
	 (white (clim3:make-color 1d0 1d0 1d0)))
    (flet ((paint-end-pixel (across along x y positive-is-white-p)
	     (when (<= (+ (* x x) (* y y)) (/ (* thickness thickness) 4d0))
	       (multiple-value-bind (hpos vpos)
		   (if vertical-p (values across along) (values along across))
		 (clim3:with-position (hpos vpos)
		   (clim3:paint-pixel red green blue 1d0)
		   (let ((opacity (* factor (/ (+ x y) (/ thickness 2)))))
		     (if (eq (plusp opacity) positive-is-white-p)
			 (clim3:paint-pixel 1d0 1d0 1d0 (abs opacity))
			 (clim3:paint-pixel 0d0 0d0 0d0 (abs opacity))))))))
	   (paint-middle-line (across opacity)
	     (multiple-value-bind (hpos vpos width height)
		 (if vertical-p
		     (values across half 1 (- length (* 2 half)))
		     (values half across (- length (* 2 half)) 1))
	       (clim3:with-area (hpos vpos width height)
		 (clim3:paint-opaque color)
		 (if (eq (plusp opacity) raised-p)
		     (clim3:paint-translucent white (abs opacity))
		     (clim3:paint-translucent black (abs opacity)))))))
      (loop for across from 0 below thickness
	    for x = (- (/ thickness 2d0) (+ across 0.5d0))
	    do (loop for along from 0 below half
		     for y = (- (/ thickness 2d0) (+ along 0.5d0))
		     do (paint-end-pixel across along x y raised-p)))
      (loop for across from 0 below thickness
	    for x = (- (/ thickness 2d0) (+ across 0.5d0))
	    do (paint-middle-line across (* factor (/ x (/ thickness 2)))))
      (loop for across from 0 below thickness
	    for x = (- (+ across 0.5d0) (/ thickness 2d0))
	    do (loop for along from (- length half) below length
		     for y = (- (+ along 0.5d0) (- length (/ thickness 2d0)))
		     do (paint-end-pixel across along x y (not raised-p)))))))

;;; The colors of the shading depend on the sum of the coordinates in the
;;; ends, and only on the one across the bar between them.
(defun shade-bar (width height color raised-p vertical-p)
  (let* ((thickness (if vertical-p width height))
	 (length (if vertical-p height width))
	 (radius (/ thickness 2))
	 (diagonal (/ (sqrt 2d0)))
	 (ink (if raised-p 1 0)))
    (labels ((shade (path position start-across start-along end-across end-along
		     opacity)
	       (multiple-value-bind (hpos vpos)
		   (if vertical-p (values 0 position) (values position 0))
		 (clim3:with-position (hpos vpos)
		   (multiple-value-call #'clim3-ext:shade-path
		     clim3:*port* path
		     (place start-across start-along) (place end-across end-along)
		     (list (mixed-color color ink opacity)
			   color
			   (mixed-color color (- 1 ink) opacity))))))
	     (place (across along)
	       (if vertical-p (values across along) (values along across)))
	     (shade-end (start position)
	       (let ((near (* radius (- 1 diagonal)))
		     (far (* radius (+ 1 diagonal))))
		 (shade (multiple-value-call #'clim3:ellipse-path
			  (place radius radius) radius radius
			  :start start :end (+ start pi))
			position near near far far
			(/ *shading-factor* diagonal)))))
      ;; No background is visible where two shadings touch.
      (clim3:fill-path (clim3:rectangle-path 0 0 width height :radius radius)
		       color)
      (shade-end (if vertical-p pi (/ pi 2)) 0)
      (shade (multiple-value-call #'clim3:rectangle-path
	       (place 0 radius) (place thickness (- length radius)))
	     0 0 0 thickness 0 *shading-factor*)
      (shade-end (if vertical-p 0 (- (/ pi 2))) (- length thickness)))))

;;; Return COLOR with a gray of the lightness LIGHTNESS painted over it.
(defun mixed-color (color lightness opacity)
  (flet ((mix (component)
	   (+ (* opacity lightness) (* (- 1 opacity) component))))
    (clim3:make-color (mix (clim3:red color)) (mix (clim3:green color))
		      (mix (clim3:blue color)))))

(defclass bar (clim3:standard-zone
	       clim3-ext:atomic-mixin)
  ()
  (:default-initargs :hsprawl (clim3-sprawl:sprawl 0 0 nil)
		     :vsprawl (clim3-sprawl:sprawl 0 0 nil)))

;;; The size of a scrollbar in the fixed dimension.
(define-symbol-macro *scrollbar-thickness* (clim3-gadgets::metric :scrollbar-thickness))

;;; Rounded bars need space for both ends; the flat thumb can be square.
(defun bar-sprawl (hatched-p)
  (let ((length (* (if hatched-p 1 3) *scrollbar-thickness*)))
    (clim3-sprawl:sprawl length length nil)))

(defclass vbar (bar)
  ()
  (:default-initargs
   :vsprawl (bar-sprawl nil)))

(defclass hbar (bar)
  ()
  (:default-initargs
   :hsprawl (bar-sprawl nil)))

(defmethod clim3-ext:refresh-rendition ((zone vbar))
  (setf (clim3:vsprawl zone) (bar-sprawl (hatched-scrollbar-p zone))))

(defmethod clim3-ext:refresh-rendition ((zone hbar))
  (setf (clim3:hsprawl zone) (bar-sprawl (hatched-scrollbar-p zone))))

(defmethod clim3-ext:appearance :around ((zone bar))
  (list (hatched-scrollbar-p zone) (clim3-gadgets:background-color clim3-gadgets:*theme*)
        (clim3-gadgets::monochrome-p)
        (clim3-gadgets:outline-color clim3-gadgets:*theme*) (call-next-method)))

(defmethod clim3-ext:appearance ((zone vbar))
  (clim3-gadgets:foreground-color clim3-gadgets:*theme*))

(defmethod clim3-ext:appearance ((zone hbar))
  (clim3-gadgets:foreground-color clim3-gadgets:*theme*))

(defmethod clim3-ext:looks-the-same-anywhere-p ((zone vbar))
  :clipped)

(defmethod clim3-ext:paint ((zone vbar))
  (paint-bar zone (clim3-gadgets:foreground-color clim3-gadgets:*theme*) t t))

(defmethod clim3-ext:looks-the-same-anywhere-p ((zone hbar))
  :clipped)

(defmethod clim3-ext:paint ((zone hbar))
  (paint-bar zone (clim3-gadgets:foreground-color clim3-gadgets:*theme*) t nil))

(defclass ditch (clim3:standard-zone
		 clim3-ext:atomic-mixin)
  ()
  (:default-initargs :hsprawl (clim3-sprawl:sprawl 0 0 nil)
		     :vsprawl (clim3-sprawl:sprawl 0 0 nil)))

(defmethod clim3-ext:appearance :around ((zone ditch))
  (list (hatched-scrollbar-p zone) (clim3-gadgets::monochrome-p)
        (clim3-gadgets:outline-color clim3-gadgets:*theme*) (call-next-method)))

(defclass vditch (ditch) ())

(defclass hditch (ditch) ())

(defmethod clim3-ext:appearance ((zone vditch))
  (clim3-gadgets:background-color clim3-gadgets:*theme*))

(defmethod clim3-ext:appearance ((zone hditch))
  (clim3-gadgets:background-color clim3-gadgets:*theme*))

(defmethod clim3-ext:paint :before ((zone ditch))
  (clim3:paint-opaque (clim3-gadgets:background-color clim3-gadgets:*theme*)))

(defmethod clim3-ext:looks-the-same-anywhere-p ((zone vditch))
  :clipped)

(defmethod clim3-ext:paint ((zone vditch))
  (paint-bar zone (clim3-gadgets:background-color clim3-gadgets:*theme*) nil t))

(defmethod clim3-ext:looks-the-same-anywhere-p ((zone hditch))
  :clipped)

(defmethod clim3-ext:paint ((zone hditch))
  (paint-bar zone (clim3-gadgets:background-color clim3-gadgets:*theme*) nil nil))

(defclass vscrollbar (clim3:pile clim3-gadgets:draggable-scrollbar)
  ()
  (:default-initargs :orientation :vertical))

(defmethod initialize-instance :after
    ((zone vscrollbar) &key scroller &allow-other-keys)
  (let* ((vbrick (clim3-gadgets::metric-hframe :scrollbar-thickness))
	 (vbar (make-instance 'vbar :vsprawl (bar-sprawl (clim3-gadgets::left-scrollbar-p))))
	 (abstract-scrollbar (clim3:vscrollbar scroller vbar))
	 (vditch (make-instance 'vditch)))
    (setf (clim3-gadgets:track zone) abstract-scrollbar)
    (setf (clim3:depth vditch) 100)
    (setf (clim3:children zone)
	  (list vbrick vditch abstract-scrollbar))))

(defclass hscrollbar (clim3:pile clim3-gadgets:draggable-scrollbar)
  ()
  (:default-initargs :orientation :horizontal))

(defmethod initialize-instance :after
    ((zone hscrollbar) &key scroller &allow-other-keys)
  (let* ((hbrick (clim3-gadgets::metric-vframe :scrollbar-thickness))
	 (hbar (make-instance 'hbar :hsprawl (bar-sprawl (clim3-gadgets::left-scrollbar-p))))
	 (abstract-scrollbar (clim3:hscrollbar scroller hbar))
	 (hditch (make-instance 'hditch)))
    (setf (clim3-gadgets:track zone) abstract-scrollbar)
    (setf (clim3:depth hditch) 100)
    (setf (clim3:children zone)
	  (list hbrick hditch abstract-scrollbar))))

;;; The drag code measures pointer positions relative to TRACK. Inset the
;;; actual abstract scrollbar, not just the painting of its handle. Impose
;;; only the final bounds: a transient full-size track would dirty each pass.
(defun impose-hatched-scrollbar (zone vertical-p)
  (let* ((width (clim3:width zone)) (height (clim3:height zone))
         (track (clim3-gadgets:track zone))
         (stop (if vertical-p (stop-length width height) (stop-length height width))))
    (flet ((place (child x y w h)
             (clim3-ext:ensure-hsprawl-valid child)
             (clim3-ext:vsprawl-for-width child w)
             (clim3-gadgets::impose-area child x y w h)))
      (dolist (child (clim3:children zone))
        (cond ((not (eq child track)) (place child 0 0 width height))
              (vertical-p (place track 0 stop width (- height (* 2 stop))))
              (t (place track stop 0 (- width (* 2 stop)) height)))))))

(defmethod clim3-ext:impose-child-layouts ((zone vscrollbar))
  (if (clim3-gadgets::left-scrollbar-p)
      (impose-hatched-scrollbar zone t)
      (call-next-method)))

(defmethod clim3-ext:impose-child-layouts ((zone hscrollbar))
  (if (clim3-gadgets::left-scrollbar-p)
      (impose-hatched-scrollbar zone nil)
      (call-next-method)))
