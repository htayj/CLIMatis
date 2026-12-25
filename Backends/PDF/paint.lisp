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
				 collect (+ *hpos* (* clim3-ext:*scale* x))
				 collect (+ *vpos* (* clim3-ext:*scale* y))))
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

;;; Return a path the inside of which is the stroke.
(defun stroke-path-outline (path line-style)
  (let ((polygons '()))
    (clim3-rendering:map-stroke-polygons
     (lambda (polygon) (push polygon polygons))
     path line-style :alignment clim3-rendering:*line-alignment*)
    (clim3-rendering:polygons-path polygons)))

(defun emit-stroke (port path ink line-style)
  (let* ((thickness (clim3:thickness line-style))
	 (path (clim3-rendering:align-path
		path (coerce thickness 'double-float)
		clim3-rendering:*line-alignment*))
	 (dashes (clim3:dashes line-style))
	 ;; Some readers are wrong about the phase of an odd number of
	 ;; dashes.
	 (dashes (if (oddp (length dashes)) (append dashes dashes) dashes)))
    (use-clip port)
    (use-ink port ink)
    (emit port "~a w ~d J ~d j ~d M [~a] ~a d"
	  (decimal (* clim3-ext:*scale* thickness))
	  (ecase (clim3:cap line-style)
	    (:butt 0) (:round 1) (:square 2))
	  (ecase (clim3:joint line-style)
	    (:miter 0) (:round 1) (:bevel 2))
	  clim3-ext:+miter-limit+
	  (decimals (loop for length in dashes
			  collect (* clim3-ext:*scale* length)))
	  (decimal (if (null dashes)
		       0
		       ;; If a dash ended exactly at the start of the
		       ;; path, a reader could paint its cap there.
		       (+ 1/1000
			  (* clim3-ext:*scale*
			     (mod (clim3:dash-phase line-style)
				  (reduce #'+ dashes)))))))
    (emit-path port path)
    (emit port "S")))

;;; The lines are aligned with pixels in the same way as on the screen when
;;; nothing is scaled, because the sizes of zones depend on it.  Readers do not agree on the
;;; caps of a single point and of a dash without a length.
(defmethod clim3-ext:stroke-path ((port pdf-port) path ink line-style)
  (cond ((or (zerop (clim3:thickness line-style))
	     (null (clim3-ext:path-segments path))))
	((or (clim3-rendering:path-with-dot-p path)
	     (some #'zerop (clim3:dashes line-style)))
	 (clim3-ext:fill-path port (stroke-path-outline path line-style) ink))
	(t
	 ;; Very short dashes could be rounded to 0.
	 (emit-stroke port path ink
		      (clim3-rendering:visible-line-style line-style)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Shading paths.

;;; Return a function from the interval between 0 and 1 to COLORS, which are
;;; lists of components.
(defun shading-function (colors)
  (let ((count (1- (length colors))))
    (format nil "<< /FunctionType 3 /Domain [0 1] ~
		 /Functions [~{<< /FunctionType 2 /Domain [0 1] /N 1 ~
			       /C0 [~a] /C1 [~a] >>~^ ~}] ~
		 /Bounds [~a] /Encode [~{~a~^ ~}] >>"
	    (loop for (start end) on (mapcar #'decimals colors)
		  until (null end)
		  collect start
		  collect end)
	    (decimals (loop for i from 1 below count collect (/ i count)))
	    (loop repeat count collect "0 1"))))

;;; The coordinates are relative to the origin, so that the same shading can
;;; be used in several places.
(defun shading-name (port coordinates colors)
  (let ((coordinates (decimals coordinates))
	(function (shading-function colors)))
    (format nil "S~d"
	    (ensure-resource
	     (shadings port) (list coordinates function)
	     (lambda ()
	       (add-object (objects port)
			   "<< /ShadingType 2 /ColorSpace /DeviceRGB ~
			    /Coords [~a] /Extend [true true] /Function ~a >>"
			   coordinates function))))))

(defmethod clim3-ext:shade-path
    ((port pdf-port) path start-hpos start-vpos end-hpos end-vpos colors)
  (unless (null (clim3-ext:path-segments path))
    (use-clip port)
    (emit port "q /~a gs" (opacity-name port 1))
    (emit-path port path)
    (emit port "W n 1 0 0 1 ~a cm /~a sh Q"
	  (decimals (list *hpos* *vpos*))
	  (shading-name port
			(loop for position in (list start-hpos start-vpos
						    end-hpos end-vpos)
			      collect (* clim3-ext:*scale* position))
			(loop for color in colors
			      collect (list (clim3:red color)
					    (clim3:green color)
					    (clim3:blue color)))))))
