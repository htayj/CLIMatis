(cl:in-package #:clim3-port)

;;; The parameter INK of the functions below is an instance of the class
;;; CLIM3:INK.

(defgeneric clim3-ext:paint-pixel (port r g b alpha))

;;; PIXELS is an array of the type CLIM3-COLOR:IMAGE-ARRAY.  It fills an
;;; area of WIDTH by HEIGHT units.  The default is that each element is as
;;; large as a unit.
(defgeneric clim3-ext:paint-image (port pixels &key width height))

(defgeneric clim3-ext:paint-mask (port mask ink))

(defgeneric clim3-ext:paint-rectangle (port ink))

(defgeneric clim3-ext:paint-text (port text text-style ink))

;;; Paint the inside of PATH.  RULE is :NONZERO or :EVEN-ODD, and it
;;; determines what is inside a path that crosses itself or that has
;;; several subpaths.
(defgeneric clim3-ext:fill-path (port path ink &key rule))

(defgeneric clim3-ext:stroke-path (port path ink line-style))

;;; Return false if PORT keeps shapes as they are, so that a zone should not
;;; compute what each pixel looks like, but use paths and SHADE-PATH.
(defgeneric clim3-ext:paints-pixels-p (port))

(defmethod clim3-ext:paints-pixels-p (port)
  (declare (ignore port))
  t)

;;; Paint the inside of PATH with COLORS, which are at the same distance from
;;; each other on the line from START-HPOS, START-VPOS to END-HPOS, END-VPOS.
;;; There are at least two of them.  Only ports that do not paint pixels have
;;; a method.
(defgeneric clim3-ext:shade-path
    (port path start-hpos start-vpos end-hpos end-vpos colors))

(defun clim3:paint-image (pixels &rest arguments &key width height)
  (declare (ignore width height))
  (apply #'clim3-ext:paint-image clim3:*port*
	 (clim3-color:ensure-image-array pixels) arguments))

(defun clim3:paint-mask (mask ink)
  (clim3-ext:paint-mask clim3:*port* mask ink))

(defun clim3:paint-rectangle (ink)
  (clim3-ext:paint-rectangle clim3:*port* ink))

;;; The unit square can be painted with any ink, including a tile.
;;; When the components are at hand, pass them straight to the port.
(defun clim3:paint-pixel (ink-or-red &optional (green nil green-p) blue
					     (alpha nil alpha-p))
  (cond (alpha-p (clim3-ext:paint-pixel clim3:*port* ink-or-red green blue alpha))
	(green-p (error "Supply either an ink or all four components to ~s."
			'clim3:paint-pixel))
	(t (check-type ink-or-red clim3:ink)
	   (clim3:with-area (0 0 1 1)
	     (clim3:paint-rectangle ink-or-red)))))

(defun clim3:paint-opaque (color)
  (clim3:paint-rectangle color))

(defun clim3:paint-translucent (color opacity)
  (clim3:paint-rectangle (clim3:make-pixel color opacity)))

(defun clim3:paint-text (text text-style ink)
  (clim3-ext:paint-text clim3:*port* text text-style ink))

(defun clim3:fill-path (path ink &key (rule :nonzero))
  (clim3-ext:fill-path clim3:*port* path ink :rule rule))

(defun clim3:stroke-path
    (path ink &optional (line-style clim3-rendering:*default-line-style*))
  (clim3-ext:stroke-path clim3:*port* path ink line-style))

(defun clim3:paint-trapezoids (trapezoids ink)
  (clim3:fill-path (clim3-rendering:trapezoids-path trapezoids) ink))

(defun clim3:paint-polygons (polygons ink)
  (clim3:fill-path (clim3-rendering:polygons-path polygons) ink
		   :rule :even-odd))

(defun clim3:paint-paths (paths ink stroke-width)
  (clim3:stroke-path
   (apply #'clim3:combine-paths (mapcar #'clim3:polyline-path paths))
   ink (clim3:line-style :thickness stroke-width)))
