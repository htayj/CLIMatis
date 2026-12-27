(in-package #:clim3-zone)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function HSPRAWL.

(defgeneric clim3:hsprawl (zone))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function (SETF HSPRAWL).

(defgeneric (setf clim3:hsprawl) (new-hsprawl zone))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function (SETF CLIM3-EXT:HSPRAWL).

(defgeneric (setf clim3-ext:hsprawl) (new-hsprawl zone))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function VSPRAWL.

(defgeneric clim3:vsprawl (zone))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function (SETF VSPRAWL).

(defgeneric (setf clim3:vsprawl) (new-vsprawl zone))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function (SETF CLIM3-EXT:VSPRAWL)

(defgeneric (setf clim3-ext:vsprawl) (new-vsprawl zone))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function COMPUTE-HSPRAWL.
;;;
;;; This function is repsonsible for computing and setting the
;;; horizontal sprawls of a zone.  It is only called on a zone with
;;; invalid horizontal sprawls.
;;; 
;;; After a call to this function, the horizontal sprawls of the zone
;;; are valid.

(defgeneric clim3-ext:compute-hsprawl (zone))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function COMPUTE-VSPRAWL.
;;;
;;; This function is repsonsible for computing and setting the
;;; vertical sprawls of a zone.  It is only called on a zone with
;;; invalid vertical sprawls.
;;;
;;; After a call to this function, the vertical sprawls of the zone
;;; are valid.

(defgeneric clim3-ext:compute-vsprawl (zone))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Function ENSURE-HSPRAWL-VALID.
;;;
;;; This function checks whether the horizontal sprawl of the zone is
;;; valid, and if so does nothing.  Otherwise, it calls
;;; COMPUTE-HSPRAWL.

(defun clim3-ext:ensure-hsprawl-valid (zone)
  (when (null (clim3:hsprawl zone))
    (clim3-ext:with-scale-of (zone)
      (clim3-ext:compute-hsprawl zone))
    (setf (hsprawl-computed-p zone) t)))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function NOTIFY-CHILD-HSPRAWL-CHANGED.

(defgeneric clim3-ext:notify-child-hsprawl-changed (child parent))

;;; Default method on NOTIFY-CHILD-HSPRAWL-CHANGED for ZONE and NULL.
;;; This method does nothing, thus allowing this generic function to
;;; be called with any zone and its parent.
(defmethod clim3-ext:notify-child-hsprawl-changed
    ((child clim3:zone) (parent null))
  nil)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function NOTIFY-CHILD-VSPRAWL-CHANGED.

(defgeneric clim3-ext:notify-child-vsprawl-changed (child parent))

;;; Default method on NOTIFY-CHILD-VSPRAWL-CHANGED for ZONE and NULL.
;;; This method does nothing, thus allowing this generic function to
;;; be called with any zone and its parent.
(defmethod clim3-ext:notify-child-vsprawl-changed
    ((child clim3:zone) (parent null))
  nil)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Function ENSURE-VSPRAWL-VALID.
;;;
;;; This function checks whether the vertical sprawl of the zone is
;;; valid, and if so does nothing.  Otherwise, it calls
;;; COMPUTE-VSPRAWL, unless the height of the zone depends on its width.
;;; The vertical sprawl of such a zone is the one that it has when it is
;;; as wide as it prefers to be.

(defun clim3-ext:ensure-vsprawl-valid (zone)
  (when (null (clim3:vsprawl zone))
    (cond ((clim3-ext:height-depends-on-width-p zone)
	   (clim3-ext:ensure-hsprawl-valid zone)
	   (setf (clim3-ext:vsprawl zone)
		 (clim3-ext:vsprawl-for-width
		  zone (clim3-sprawl:size (clim3:hsprawl zone)))))
	  (t
	   (clim3-ext:with-scale-of (zone)
	     (clim3-ext:compute-vsprawl zone))))
    (setf (vsprawl-computed-p zone) t)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function COMPUTE-HEIGHT-DEPENDS-ON-WIDTH-P.
;;;
;;; Return true if the vertical sprawl of the zone depends on the width
;;; that the zone is given.  The default is that it does if this is the
;;; case for some child, and if the vertical sprawl of the zone depends
;;; on those of its children.  A layout zone that gives its children
;;; their preferred width whatever its own width is has a method that
;;; returns NIL.

(defgeneric clim3-ext:compute-height-depends-on-width-p (zone))

;;; This method is not specialized to ZONE, which can come before the
;;; mixins in the class precedence list.
(defmethod clim3-ext:compute-height-depends-on-width-p (zone)
  (declare (ignore zone))
  nil)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Function HEIGHT-DEPENDS-ON-WIDTH-P.

(defun clim3-ext:height-depends-on-width-p (zone)
  (let ((known (height-dependence zone)))
    (if (eq known :unknown)
	(setf (height-dependence zone)
	      (if (clim3-ext:compute-height-depends-on-width-p zone) t nil))
	known)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function COMPUTE-VSPRAWL-FOR-WIDTH.
;;;
;;; Return the vertical sprawl that the zone has when it is WIDTH pixels
;;; wide.  This function is only called on a zone whose height depends
;;; on its width.  A method for a layout zone calls VSPRAWL-FOR-WIDTH
;;; with each child and the width that the child then gets.

(defgeneric clim3-ext:compute-vsprawl-for-width (zone width))

(defmethod clim3-ext:compute-vsprawl-for-width (zone width)
  (declare (ignore width))
  (error "The height of ~s depends on its width, but there is no method~@
	  on ~s for the class ~s."
	 zone 'clim3-ext:compute-vsprawl-for-width (class-name (class-of zone))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Function VSPRAWL-FOR-WIDTH.
;;;
;;; Return the vertical sprawl that ZONE has when it is WIDTH pixels
;;; wide.  The last answer is remembered until one of the sprawls of the
;;; zone is modified.

(defun clim3-ext:vsprawl-for-width (zone width)
  (cond ((not (clim3-ext:height-depends-on-width-p zone))
	 (clim3-ext:ensure-vsprawl-valid zone)
	 (clim3:vsprawl zone))
	((eql width (answered-width zone))
	 (answer zone))
	(t
	 (let ((vsprawl (clim3-ext:with-scale-of (zone)
			  (clim3-ext:compute-vsprawl-for-width zone width))))
	   (setf (vsprawl-computed-p zone) t)
	   (setf (answered-width zone) width)
	   (setf (answer zone) vsprawl)))))

(defclass clim3-ext:sprawls-mixin ()
  ((%hsprawl :initform nil
	     :initarg :hsprawl
	     :accessor clim3:hsprawl
	     :writer (setf clim3-ext:hsprawl))
   (%vsprawl :initform nil
	     :initarg :vsprawl
	     :accessor clim3:vsprawl
	     :writer (setf clim3-ext:vsprawl))
   ;; T, NIL, or :UNKNOWN.
   (%height-dependence :initform :unknown :accessor height-dependence)
   ;; The last answer of VSPRAWL-FOR-WIDTH.
   (%answered-width :initform nil :accessor answered-width)
   (%answer :initform nil :accessor answer)
   ;; True if the sprawl, or the last answer, comes from the methods of the
   ;; zone and not from client code.
   (%hsprawl-computed-p :initform nil :accessor hsprawl-computed-p)
   (%vsprawl-computed-p :initform nil :accessor vsprawl-computed-p)))

;;; The width of a text, in units, is not the same at every scale, so what
;;; has been computed is no longer valid.
(defmethod (setf clim3-ext:scale) :after
    (new-scale (zone clim3-ext:sprawls-mixin))
  (declare (ignore new-scale))
  (when (hsprawl-computed-p zone)
    (setf (clim3:hsprawl zone) nil))
  (when (vsprawl-computed-p zone)
    (setf (clim3:vsprawl zone) nil)))

;;; The height of a zone no longer depends on its width when client code
;;; has set its vertical sprawl.
(defmethod (setf clim3:vsprawl) :after
    (new-vsprawl (zone clim3-ext:sprawls-mixin))
  (setf (vsprawl-computed-p zone) nil)
  (setf (height-dependence zone) (if (null new-vsprawl) :unknown nil))
  (setf (answered-width zone) nil))

;;; When the horizontal sprawl of a zone changes, then so can the widths
;;; of the zones next to it, and the heights that depend on them.  Some
;;; zones above do not care about horizontal sprawls, but they must
;;; know about the heights.
(defmethod (setf clim3:hsprawl) :after
    (new-hsprawl (zone clim3-ext:sprawls-mixin))
  (declare (ignore new-hsprawl))
  (setf (hsprawl-computed-p zone) nil)
  (when (eq (height-dependence zone) t)
    (setf (clim3:vsprawl zone) nil)))

;;; After the hsprawl of a zone has been explicitly modified, we
;;; notify the parent.
(defmethod (setf clim3:hsprawl) :after (new-hsprawl (zone clim3:zone))
  (clim3-ext:notify-child-hsprawl-changed zone (clim3-ext:parent zone)))

;;; After the vsprawl of a zone has been explicitly modified, we
;;; notify the parent.
(defmethod (setf clim3:vsprawl) :after (new-vsprawl (zone clim3:zone))
  (clim3-ext:notify-child-vsprawl-changed zone (clim3-ext:parent zone)))

;;; Only compute the sprawls needed for the dimension asked for.  If
;;; the height depends on the width, use the preferred width.
(defun clim3:natural-width (zone)
  (clim3-ext:ensure-hsprawl-valid zone)
  (clim3-sprawl:size (clim3:hsprawl zone)))

(defun clim3:natural-height (zone)
  (clim3-ext:ensure-vsprawl-valid zone)
  (clim3-sprawl:size (clim3:vsprawl zone)))

;;; Return as two values the natural width and the natural height of
;;; the zone.  We use this function to determine the size of a zone
;;; where the dimensions do not depend on the parent, such as a bboard
;;; zone or a scroller zone.
(defun clim3:natural-size (zone)
  (values (clim3-sprawl:size (clim3:hsprawl zone))
	  (clim3-sprawl:size (clim3:vsprawl zone))))

