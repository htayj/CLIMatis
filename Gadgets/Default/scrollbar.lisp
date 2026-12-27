(cl:in-package #:clim3-gadgets-default)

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
(defparameter *scrollbar-thickness* 13)

;;; The smallest length of a bar.  A bar that is shorter than three
;;; times its thickness is not painted at all.
(defparameter *smallest-bar-length* (* 3 *scrollbar-thickness*))

(defclass vbar (bar)
  ()
  (:default-initargs
   :vsprawl (clim3-sprawl:sprawl *smallest-bar-length* *smallest-bar-length* nil)))

(defclass hbar (bar)
  ()
  (:default-initargs
   :hsprawl (clim3-sprawl:sprawl *smallest-bar-length* *smallest-bar-length* nil)))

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
  (let* ((vbrick (clim3:hbrick *scrollbar-thickness*))
	 (vbar (make-instance 'vbar))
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
  (let* ((hbrick (clim3:vbrick *scrollbar-thickness*))
	 (hbar (make-instance 'hbar))
	 (abstract-scrollbar (clim3:hscrollbar scroller hbar))
	 (hditch (make-instance 'hditch)))
    (setf (clim3-gadgets:track zone) abstract-scrollbar)
    (setf (clim3:depth hditch) 100)
    (setf (clim3:children zone)
	  (list hbrick hditch abstract-scrollbar))))
