(cl:in-package #:clim3-pdf)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Painting rectangles.

(defmethod clim3-ext:paint-rectangle ((port pdf-port) ink)
  (use-surrounding-clip port)
  (use-ink port ink)
  (emit port "~a re f"
	(decimals (list *hstart* *vstart*
			(- *hend* *hstart*) (- *vend* *vstart*)))))

(defmethod clim3-ext:paint-pixel ((port pdf-port) r g b alpha)
  (clim3-ext:call-with-area
   port
   (lambda ()
     (clim3-ext:paint-rectangle
      port (clim3:make-pixel (clim3:make-color r g b) alpha)))
   0 0 1 1))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Painting paths.

(defun emit-path (port path)
  (loop for (kind . numbers) in (clim3-ext:path-segments path)
	do (emit port "~a~a"
		 (decimals (loop for (x y) on numbers by #'cddr
				 collect (+ *hpos* x)
				 collect (+ *vpos* y)))
		 (ecase kind
		   (:move " m") (:line " l") (:curve " c") (:close "h")))))

(defmethod clim3-ext:fill-path
    ((port pdf-port) path ink &key (rule :nonzero))
  (check-type rule (member :nonzero :even-odd))
  (unless (null (clim3-ext:path-segments path))
    (use-clip port)
    (use-ink port ink)
    (emit-path port path)
    (emit port (if (eq rule :even-odd) "f*" "f"))))

;;; The lines are aligned with pixels in the same way as on the screen,
;;; because the sizes of zones depend on it.
(defmethod clim3-ext:stroke-path ((port pdf-port) path ink line-style)
  (let* ((thickness (clim3:thickness line-style))
	 (path (clim3-rendering:align-path
		path (coerce thickness 'double-float)
		clim3-rendering:*line-alignment*))
	 (dashes (clim3:dashes line-style))
	 ;; Some readers are wrong about the phase of an odd number of
	 ;; dashes.
	 (dashes (if (oddp (length dashes)) (append dashes dashes) dashes)))
    (unless (or (zerop thickness) (null (clim3-ext:path-segments path)))
      (use-clip port)
      (use-ink port ink)
      (emit port "~a w ~d J ~d j ~d M [~a] ~a d"
	    (decimal thickness)
	    (ecase (clim3:cap line-style)
	      (:butt 0) (:round 1) (:square 2))
	    (ecase (clim3:joint line-style)
	      (:miter 0) (:round 1) (:bevel 2))
	    clim3-ext:+miter-limit+
	    (decimals dashes)
	    (decimal (if (null dashes)
			 0
			 (mod (clim3:dash-phase line-style)
			      (reduce #'+ dashes)))))
      (emit-path port path)
      (emit port "S"))))
