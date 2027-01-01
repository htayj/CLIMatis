(cl:in-package #:clim3-gadgets)

;;; An edge that is there does not disappear when it is made smaller.
(defun thickness-in-pixels (thickness)
  (if (zerop thickness)
      0
      (max 1 (round (* thickness clim3-ext:*scale*)))))

;;; Paint one row or column of pixels at a time.  The edges share the pixels
;;; on the diagonals.
(defun paint-edge-pixels (width height thickness upper-left lower-right)
  (loop for i from 0 below thickness
	for length = (- height (* 2 i))
	do (clim3:with-area (i i 1 length)
	     (clim3:paint-rectangle upper-left)))
  (loop for i from 0 below thickness
	for length = (- height (* 2 i))
	do (clim3:with-area ((- width i 1) i 1 length)
	     (clim3:paint-rectangle lower-right)))
  (loop for i from 0 below thickness
	for length = (- width (* 2 i))
	do (clim3:with-area (i i length 1)
	     (clim3:paint-rectangle upper-left)))
  (loop for i from 0 below thickness
	for length = (- width (* 2 i))
	do (clim3:with-area (i (- height i 1) length 1)
	     (clim3:paint-rectangle lower-right))))

;;; Fill one path for the left and the upper edge, and another one for the
;;; right and the lower edge.
(defun fill-edges (width height thickness upper-left lower-right)
  (let* ((thickness (min thickness (/ width 2) (/ height 2)))
	 (right (- width thickness))
	 (bottom (- height thickness)))
    (flet ((fill-edge (ink corner inner-corner)
	     (clim3:fill-path
	      (clim3:polygon-path
	       (list (cons 0 height) corner (cons width 0)
		     (cons right thickness) inner-corner
		     (cons thickness bottom)))
	      ink)))
      (when (plusp thickness)
	(fill-edge upper-left (cons 0 0) (cons thickness thickness))
	(fill-edge lower-right (cons width height) (cons right bottom))))))

(defun paint-edges (zone thickness upper-left lower-right)
  (let ((width (clim3:width zone))
	(height (clim3:height zone)))
    (if (clim3-ext:paints-pixels-p clim3:*port*)
	(let ((thickness (thickness-in-pixels thickness)))
	  (clim3:with-pixels (width height)
	    (paint-edge-pixels width height thickness upper-left lower-right)))
	(fill-edges width height thickness upper-left lower-right))))

;;; Monochrome relief uses paper and ink, including on option panes.
(defun edge-light ()
  (if (monochrome-p) (background-color *theme*) clim3:+white+))

(defun edge-shadow ()
  (if (monochrome-p) (outline-color *theme*) clim3:+black+))

(defun paint-relief (zone thickness opacity raised-p)
  (let ((light (clim3:make-pixel (edge-light) opacity))
        (shadow (clim3:make-pixel (edge-shadow) opacity)))
    (if raised-p
        (paint-edges zone thickness light shadow)
        (paint-edges zone thickness shadow light))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Raise

(defclass clim3-gadgets:raise (clim3:standard-zone
			       clim3-ext:atomic-mixin)
  ()
  (:default-initargs :hsprawl (clim3-sprawl:sprawl 0 0 nil)
		     :vsprawl (clim3-sprawl:sprawl 0 0 nil)))

(defmethod clim3-ext:appearance ((zone clim3-gadgets:raise))
  (list (raise-border-opacity *theme*) (raise-border-thickness *theme*)
        (edge-light) (edge-shadow)))

(defmethod clim3-ext:looks-the-same-anywhere-p ((zone clim3-gadgets:raise))
  :clipped)

(defmethod clim3-ext:paint ((zone clim3-gadgets:raise))
  (paint-relief zone (raise-border-thickness *theme*) (raise-border-opacity *theme*) t))

(defun clim3-gadgets:raise ()
  (make-instance 'clim3-gadgets:raise))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Sink

(defclass clim3-gadgets:sink (clim3:standard-zone
			      clim3-ext:atomic-mixin)
  ()
  (:default-initargs :hsprawl (clim3-sprawl:sprawl 0 0 nil)
		     :vsprawl (clim3-sprawl:sprawl 0 0 nil)))

(defmethod clim3-ext:appearance ((zone clim3-gadgets:sink))
  (list (sink-border-opacity *theme*) (sink-border-thickness *theme*)
        (edge-light) (edge-shadow)))

(defmethod clim3-ext:looks-the-same-anywhere-p ((zone clim3-gadgets:sink))
  :clipped)

(defmethod clim3-ext:paint ((zone clim3-gadgets:sink))
  (paint-relief zone (sink-border-thickness *theme*) (sink-border-opacity *theme*) nil))

(defun clim3-gadgets:sink ()
  (make-instance 'clim3-gadgets:sink))
