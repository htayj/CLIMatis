(cl:in-package #:clim3-framebuffer)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The current origin and the current clipping region.
;;;
;;; The origin *HPOS*, *VPOS* is the position in the pixel array of
;;; the origin of the coordinate system of the zone being painted.
;;; The clipping region is the rectangle from *HSTART*, *VSTART*
;;; inclusive to *HEND*, *VEND* exclusive.  It is always inside the
;;; pixel array.

(defparameter *hpos* 0)
(defparameter *vpos* 0)
(defparameter *hstart* 0)
(defparameter *vstart* 0)
(defparameter *hend* 0)
(defparameter *vend* 0)
(defparameter *pixel-array* nil)

(defclass framebuffer-port (clim3:port)
  ((%zone-entries :initform '() :accessor zone-entries)
   ;; The functions that are to be called by the event loop.  The
   ;; oldest ones are in the first list, in the order in which they are
   ;; to be called.  The others are in the second list, the most recent
   ;; one first.  The lock protects both lists.
   (%next-functions :initform '() :accessor next-functions)
   (%posted-functions :initform '() :accessor posted-functions)
   (%posted-functions-lock :initform (bt:make-lock "CLIM3 posted functions")
			   :reader posted-functions-lock)))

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

(defmethod clim3-ext:call-with-zone ((port framebuffer-port) thunk zone)
  (call-with-clipped-area thunk
			  (clim3:hpos zone) (clim3:vpos zone)
			  (clim3:width zone) (clim3:height zone)))

(defmethod clim3-ext:call-with-area
    ((port framebuffer-port) thunk hpos vpos width height)
  (call-with-clipped-area thunk hpos vpos width height))

;;; Do not change the clipping region, just the origin of the
;;; coordinate system.
(defmethod clim3-ext:call-with-position
    ((port framebuffer-port) thunk hpos vpos)
  (let ((*hpos* (+ *hpos* hpos))
	(*vpos* (+ *vpos* vpos)))
    (funcall thunk)))
