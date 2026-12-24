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

(defparameter *hpos* 0)
(defparameter *vpos* 0)
(defparameter *hstart* 0)
(defparameter *vstart* 0)
(defparameter *hend* 0)
(defparameter *vend* 0)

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
		  :reader known-font-metrics)))

(defun call-with-clipped-area (thunk hpos vpos width height)
  (let* ((new-hpos (+ *hpos* hpos))
	 (new-vpos (+ *vpos* vpos))
	 (new-hstart (max *hstart* new-hpos))
	 (new-vstart (max *vstart* new-vpos))
	 (new-hend (min *hend* (+ new-hpos width)))
	 (new-vend (min *vend* (+ new-vpos height))))
    (when (and (< new-hstart new-hend)
	       (< new-vstart new-vend))
      (let ((*vpos* new-vpos)
	    (*hpos* new-hpos)
	    (*hstart* new-hstart)
	    (*vstart* new-vstart)
	    (*hend* new-hend)
	    (*vend* new-vend))
	(funcall thunk)))))

(defmethod clim3-ext:call-with-zone ((port clipping-port) thunk zone)
  (let ((*zone-hpos* (+ *hpos* (clim3:hpos zone)))
	(*zone-vpos* (+ *vpos* (clim3:vpos zone))))
    (call-with-clipped-area thunk
			    (clim3:hpos zone) (clim3:vpos zone)
			    (clim3:width zone) (clim3:height zone))))

(defmethod clim3-ext:call-with-area
    ((port clipping-port) thunk hpos vpos width height)
  (call-with-clipped-area thunk hpos vpos width height))

;;; Do not change the clipping region, just the origin of the
;;; coordinate system.
(defmethod clim3-ext:call-with-position
    ((port clipping-port) thunk hpos vpos)
  (let ((*hpos* (+ *hpos* hpos))
	(*vpos* (+ *vpos* vpos)))
    (funcall thunk)))

;;; The area that is painted has its upper-left corner at 0, 0.
(defmacro with-entire-array ((width height) &body body)
  `(let ((*hpos* 0)
	 (*vpos* 0)
	 (*zone-hpos* 0)
	 (*zone-vpos* 0)
	 (*hstart* 0)
	 (*vstart* 0)
	 (*hend* ,width)
	 (*vend* ,height))
     ,@body))

(defun layout-visible-zones (zone width height)
  (labels ((aux (zone)
	     (when (typep zone 'clim3-ext:compound-mixin)
	       (clim3-ext:impose-child-layouts zone)
	       (clim3-ext:map-over-children
		(lambda (child)
		  (clim3:with-zone child
		    (aux child)))
		zone))))
    ;; No other zone asks for this height, and a zone that can not tell
    ;; signals an error.
    (when (clim3-ext:height-depends-on-width-p zone)
      (clim3-ext:vsprawl-for-width zone width))
    (with-entire-array (width height)
      (aux zone))))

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
