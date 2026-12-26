(cl:in-package #:clim3-port)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The current origin and the current clipping region.
;;;
;;; The origin *HPOS*, *VPOS* is the position, in the area that is
;;; painted, of the origin of the coordinate system of the zone being
;;; painted.  The clipping region is the rectangle from *HSTART*,
;;; *VSTART* inclusive to *HEND*, *VEND* exclusive.  It is always inside
;;; that area.
;;;
;;; All of these are in pixels.  The clipping region is between pixels, but
;;; the origin is exact, so it need not be an integer when something is
;;; scaled.  A unit is *SCALE* pixels wide and high.

(defparameter *hpos* 0)
(defparameter *vpos* 0)
(defparameter *hstart* 0)
(defparameter *vstart* 0)
(defparameter *hend* 0)
(defparameter *vend* 0)

;;; The clipping region before its edges were rounded.
(defparameter *exact-hstart* 0)
(defparameter *exact-vstart* 0)
(defparameter *exact-hend* 0)
(defparameter *exact-vend* 0)

;;; The position of the innermost zone being painted.  Unlike the origin,
;;; it is not changed by CALL-WITH-AREA and CALL-WITH-POSITION.
(defparameter *zone-hpos* 0)
(defparameter *zone-vpos* 0)

;;; A port that paints zone hierarchies, whether or not it has windows.
;;; The painting functions of a subclass must only paint what is inside
;;; the clipping region.
(defclass clipping-port (clim3:port)
  (;; Maps a font to what is known about the dimensions of its characters
   ;; and of words.  Each port has its own table, so that ports in
   ;; different threads do not have to wait for each other.
   (%font-metrics :initform (make-hash-table :test #'eq)
		  :reader known-font-metrics)
   (%work-counters :initform (make-counters) :accessor work-counters)))

;;; Return the place where PORT has the edge of an area that is at POSITION
;;; when it is not rounded.  The edges are rounded and not the sizes.  Areas
;;; that touch have the same exact edge, so there is neither a gap between
;;; them nor an overlap.
(defgeneric edge-position (port position))

;;; A half is rounded down.  Then a pixel is in an area if and only if its
;;; center is, where the start of an area belongs to it and the end does not.
(defmethod edge-position (port position)
  (declare (ignore port))
  (values (ceiling (- position 1/2))))

(declaim (inline edge))
(defun edge (position)
  (if (integerp position)
      position
      (edge-position clim3:*port* position)))

(defun without-pixels-p (start end)
  (= (edge start) (edge end)))

;;; Clip the extent of an area from START to END, in one direction.  The
;;; clipping region goes from CLIP-START to CLIP-END in pixels, and from
;;; EXACT-START to EXACT-END before it was rounded.  Return the new values of
;;; these four.
;;;
;;; When something is made smaller, an area can be so thin that it contains
;;; no center of a pixel.  If some of it is visible, then it gets the pixel
;;; that its middle is in, or else some of the lines of a table or some sides
;;; of a frame would vanish and others would not.  This pixel is always
;;; inside the clipping region.
(defun clip-extent (start end clip-start clip-end exact-start exact-end)
  (let ((new-start (max clip-start (edge start)))
	(new-end (min clip-end (edge end)))
	(new-exact-start (max exact-start start))
	(new-exact-end (min exact-end end)))
    (when (and (>= new-start new-end)
	       (< new-exact-start new-exact-end)
	       (< clip-start clip-end)
	       (or (without-pixels-p start end)
		   (without-pixels-p exact-start exact-end)))
      (let ((middle (values (floor (+ new-exact-start new-exact-end) 2))))
	(setf new-start (max clip-start (min (1- clip-end) middle)))
	(setf new-end (1+ new-start))))
    (values new-start new-end new-exact-start new-exact-end)))

(defun call-with-clipped-area (thunk hpos vpos width height)
  (let* ((scale clim3-ext:*scale*)
	 (new-hpos (+ *hpos* (* scale hpos)))
	 (new-vpos (+ *vpos* (* scale vpos))))
    (multiple-value-bind (hstart hend exact-hstart exact-hend)
	(clip-extent new-hpos (+ new-hpos (* scale width))
		     *hstart* *hend* *exact-hstart* *exact-hend*)
      (when (< hstart hend)
	(multiple-value-bind (vstart vend exact-vstart exact-vend)
	    (clip-extent new-vpos (+ new-vpos (* scale height))
			 *vstart* *vend* *exact-vstart* *exact-vend*)
	  (when (< vstart vend)
	    (let ((*hpos* new-hpos)
		  (*vpos* new-vpos)
		  (*hstart* hstart)
		  (*vstart* vstart)
		  (*hend* hend)
		  (*vend* vend)
		  (*exact-hstart* exact-hstart)
		  (*exact-vstart* exact-vstart)
		  (*exact-hend* exact-hend)
		  (*exact-vend* exact-vend))
	      (funcall thunk))))))))

(defmethod clim3-ext:call-with-zone ((port clipping-port) thunk zone)
  (let ((*zone-hpos* (+ *hpos* (* clim3-ext:*scale* (clim3:hpos zone))))
	(*zone-vpos* (+ *vpos* (* clim3-ext:*scale* (clim3:vpos zone))))
	(child-scale (* clim3-ext:*scale* (clim3-ext:child-scale zone))))
    (call-with-clipped-area (lambda ()
			      (let ((clim3-ext:*scale* child-scale))
				(funcall thunk)))
			    (clim3:hpos zone) (clim3:vpos zone)
			    (clim3:width zone) (clim3:height zone))))

(defmethod clim3-ext:call-with-area
    ((port clipping-port) thunk hpos vpos width height)
  (call-with-clipped-area thunk hpos vpos width height))

;;; Do not change the clipping region, just the origin of the
;;; coordinate system.
(defmethod clim3-ext:call-with-position
    ((port clipping-port) thunk hpos vpos)
  (let ((*hpos* (+ *hpos* (* clim3-ext:*scale* hpos)))
	(*vpos* (+ *vpos* (* clim3-ext:*scale* vpos))))
    (funcall thunk)))

;;; Call THUNK with the origin between pixels and with a unit that is one
;;; pixel.
(defun call-in-pixels (thunk)
  (let ((*hpos* (edge *hpos*))
	(*vpos* (edge *vpos*))
	(clim3-ext:*scale* 1))
    (funcall thunk)))

;;; Return the first pixel of an extent of SIZE units that starts at START,
;;; and the number of its pixels.  CLIP-START is the start of the clipping
;;; region, which is inside the extent.
(defun extent-in-pixels (start size clip-start)
  (let ((end (+ start (* clim3-ext:*scale* size))))
    (if (and (plusp size) (without-pixels-p start end))
	(values clip-start 1)
	(values (edge start) (values (round (- (edge end) (edge start))))))))

;;; Call FUNCTION with the size in pixels of the area at the origin that has
;;; the size WIDTH, HEIGHT in units.  The area is clipped, and the origin is
;;; its first pixel.  Do not call FUNCTION if nothing of it is visible.
(defun call-with-pixel-area (function width height)
  (call-with-clipped-area
   (lambda ()
     (multiple-value-bind (hpos width) (extent-in-pixels *hpos* width *hstart*)
       (multiple-value-bind (vpos height)
	   (extent-in-pixels *vpos* height *vstart*)
	 (let ((*hpos* hpos)
	       (*vpos* vpos))
	   (funcall function width height)))))
   0 0 width height))

(defmethod clim3-ext:call-with-pixels
    ((port clipping-port) function width height)
  (call-with-pixel-area
   (lambda (width height)
     (let ((clim3-ext:*scale* 1))
       (funcall function width height)))
   width height))

;;; Return the first of the rows of pixels that can be painted right now, and
;;; the one after the last.
(defgeneric painted-rows (port))

(defmethod painted-rows ((port clipping-port))
  (values *vstart* *vend*))

;;; Return false if nothing that is between the rows of pixels VSTART and
;;; VEND would be painted right now, so that it need not be computed.
(defun rows-painted-p (port vstart vend)
  (multiple-value-bind (first end) (painted-rows port)
    (and (< vstart end) (> vend first))))

;;; Evaluate BODY in order to lay out or to paint ZONE, which is a root.
(defmacro with-root ((zone) &body body)
  `(let ((clim3-ext:*scale* (* (clim3-ext:scale ,zone)
			       (clim3-ext:child-scale ,zone))))
     ,@body))

;;; The area that is painted has its upper-left corner at 0, 0.  WIDTH and
;;; HEIGHT are in pixels.
(defmacro with-entire-array ((width height) &body body)
  `(let* ((*hpos* 0)
	  (*vpos* 0)
	  (*zone-hpos* 0)
	  (*zone-vpos* 0)
	  (*hstart* 0)
	  (*vstart* 0)
	  (*hend* ,width)
	  (*vend* ,height)
	  (*exact-hstart* 0)
	  (*exact-vstart* 0)
	  (*exact-hend* *hend*)
	  (*exact-vend* *vend*))
     ,@body))

;;; Return the number of units that it takes to cover PIXELS pixels.
(defun covering-units (pixels scale)
  (values (ceiling pixels scale)))

;;; Have ZONE place its children.  What is marked from now on has to be laid
;;; out again.
(defun lay-out-zone (zone)
  (unmark zone +layout-needed+)
  (when (typep zone 'clim3-ext:compound-mixin)
    (count-work counters-layouts)
    (clim3-ext:impose-child-layouts zone)))

;;; Call FUNCTION for each visible child of ZONE as if that was painted.
(defun map-over-children-in-place (function zone)
  (when (typep zone 'clim3-ext:compound-mixin)
    (clim3-ext:map-over-children
     (lambda (child)
       (clim3:with-zone child
	 (funcall function child)))
     zone)))

(defun lay-out-hierarchy (zone)
  (lay-out-zone zone)
  (map-over-children-in-place #'lay-out-hierarchy zone))

;;; WIDTH and HEIGHT are the size in pixels of the area that shows ZONE.  Call
;;; FUNCTION for ZONE, which lays out whatever is necessary below it.
(defun layout-visible-zones (zone width height
			     &optional (function #'lay-out-hierarchy))
  ;; No other zone asks for this height, and a zone that can not tell signals
  ;; an error.
  (when (clim3-ext:height-depends-on-width-p zone)
    (clim3-ext:vsprawl-for-width zone (clim3:width zone)))
  (with-entire-array (width height)
    (with-root (zone)
      (funcall function zone))))

(defmethod clim3-ext:notify-child-hsprawl-changed
    (zone (port clipping-port))
  nil)

(defmethod clim3-ext:notify-child-vsprawl-changed
    (zone (port clipping-port))
  nil)

(defmethod clim3-ext:notify-child-position-changed
    (zone (port clipping-port))
  nil)

(defmethod clim3-ext:notify-child-depth-changed
    (zone (port clipping-port))
  nil)

;;; Return the port that the hierarchy that ZONE belongs to is connected
;;; to, or NIL.  The client of a zone does not tell, because a zone keeps
;;; it when it is disconnected.
(defun connected-port (zone)
  (loop for parent = zone then (clim3-ext:parent parent)
	while (clim3:zone-p parent)
	finally (return parent)))
