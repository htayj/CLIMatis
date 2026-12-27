(in-package #:clim3-zone)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Every zone has a client.  
;;; FIXME: say more
;;;
;;; A zone can belong to at most one client at a time.  The nature of
;;; this object is entirely determined by client code, but it is
;;; typically a port.
;;;
;;; By factoring out this class, we can safely add an :AFTER method to
;;; (SETF PARENT), specialized to this class.  

(defgeneric clim3-ext:client (zone))

(defgeneric (setf clim3-ext:client) (new-client zone))

(defgeneric clim3-ext:scale (zone))

(defgeneric (setf clim3-ext:scale) (new-scale zone))

(defclass clim3-ext:client-mixin ()
  ((%client :initform nil :accessor clim3-ext:client)
   ;; True if the zone is to be told who its client is when it, or some zone
   ;; around it, is attached, even if it is the client that it has.
   (%tell-again-p :initform nil :accessor tell-again-p)
   (%scale :initform 1 :accessor clim3-ext:scale)
   ;; What the texts in the zone were measured with, or NIL.  The root of a
   ;; hierarchy knows it, and a zone that was detached, until it is attached
   ;; to a zone that has a client.
   (%measured-with :initform nil :accessor measured-with)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The scale of a zone.
;;;
;;; Positions and sizes are integers in the UNIT of a zone.  The SCALE of
;;; a zone is the number of pixels that its unit is wide and high.  It is
;;; a positive rational number, and it is the product of the scale of the
;;; window and of the factors of the zones around the zone that scale
;;; their children.  Like the client, it is told to the zones of a
;;; hierarchy when they are attached to a zone that has a client.

;;; Return the number of units of ZONE that a unit of its children has.
(defgeneric clim3-ext:child-scale (zone))

;;; This method is not specialized to ZONE, which can come before the
;;; mixins in the class precedence list.
(defmethod clim3-ext:child-scale (zone)
  (declare (ignore zone))
  1)

;;; Return the scale of the window that shows ZONE, which is the root of a
;;; hierarchy that CLIENT is the client of.
(defgeneric clim3-ext:window-scale (client zone))

(defmethod clim3-ext:window-scale (client zone)
  (declare (ignore client zone))
  1)

;;; The scale of whatever is being measured, laid out or painted, or of
;;; the zone that is handling an event.  The functions that measure text
;;; use it.
(defvar clim3-ext:*scale* 1)

;;; Evaluate BODY as if a method of ZONE were running.  The library does
;;; this around every method that it calls, so only a function that client
;;; code calls with some other zone needs to do it.
(defmacro clim3-ext:with-scale-of ((zone) &body body)
  `(let ((clim3-ext:*scale* (clim3-ext:scale ,zone)))
     ,@body))

(defun intended-scale (zone client)
  (let ((parent (clim3-ext:parent zone)))
    (if (clim3:zone-p parent)
	(* (clim3-ext:scale parent) (clim3-ext:child-scale parent))
	(clim3-ext:window-scale client zone))))

;;; Tell ZONE and the zones below it who their client is, and what their
;;; scales are.  When a zone already has the right client and the right
;;; scale, then so do the zones below it, and we can stop, unless
;;; CONNECTING-P is true or somebody has called TELL-AGAIN.
(defun tell-zones (zone client connecting-p)
  (labels ((aux (zone scale)
	     (let ((other-client-p
		     (or connecting-p
			 (tell-again-p zone)
			 (not (eq (clim3-ext:client zone) client))))
		   (other-scale-p (/= (clim3-ext:scale zone) scale))
		   (measures (measured-with zone)))
	       (unless (null measures)
		 (let ((measures-now (text-measures)))
		   (unless (eq measures measures-now)
		     (clim3-ext:text-dimensions-changed zone))
		   (setf (measured-with zone)
			 (if (clim3:zone-p (clim3-ext:parent zone))
			     nil
			     measures-now))))
	       (when (or other-client-p other-scale-p)
		 (when other-client-p
		   ;; What the zone attaches when it is told can find it here.
		   (setf (tell-again-p zone) nil)
		   (setf (clim3-ext:client zone) client))
		 (when other-scale-p
		   (setf (clim3-ext:scale zone) scale))
		 (let ((child-scale (* scale (clim3-ext:child-scale zone))))
		   (clim3-ext:map-over-children
		    (lambda (child) (aux child child-scale))
		    zone))))))
    (aux zone (intended-scale zone client))))

;;; When ZONE is the root of a hierarchy that is being connected, a client
;;; might need to hear about every zone, even if it is the client that the
;;; zones had before.
(defun clim3-ext:set-clients (zone client)
  (tell-zones zone client (eq (clim3-ext:parent zone) client)))

;;; ZONE is in no window.  Have it told again who its client is when it, or
;;; some zone around it, is attached.  Until then, every zone keeps the client
;;; that it has.
(defun tell-again (zone)
  (loop while (clim3:zone-p zone)
	do (setf (tell-again-p zone) t)
	   (setf zone (clim3-ext:parent zone))))

;;; Tell ZONE, which is the root of a connected hierarchy, and the zones
;;; below it that the scale of the window has changed.
(defun clim3-ext:window-scale-changed (zone)
  (tell-zones zone (clim3-ext:client zone) nil))

;;; Have ZONE, which is the root of a connected hierarchy, and the zones below
;;; it forget the dimensions of all texts.  Zones already do so when they get
;;; another scale.
(defun clim3-ext:text-dimensions-changed (zone)
  (setf (clim3-ext:scale zone) (clim3-ext:scale zone))
  (clim3-ext:map-over-children #'clim3-ext:text-dimensions-changed zone))

;;; What texts are measured with, apart from the port and the scale: functions
;;; without arguments that return objects to be compared with EQUAL.
(defvar *measure-functions* '())

(defvar *text-measures* (list nil))

;;; Return a list that is EQ to the one of before if and only if texts that
;;; were measured then have the same dimensions now.
(defun text-measures ()
  (let ((measures *text-measures*))
    (if (and (= (length (rest measures)) (length *measure-functions*))
	     (every (lambda (known function) (equal known (funcall function)))
		    (rest measures) *measure-functions*))
	measures
	(setf *text-measures*
	      (cons nil (mapcar #'funcall *measure-functions*))))))

;;; Return what the nearest zone around ZONE knows that knows anything, or NIL.
(defun measures-around (zone)
  (loop for around = (clim3-ext:parent zone) then (clim3-ext:parent around)
	while (clim3:zone-p around)
	  thereis (measured-with around)))

;;; Nobody tells a zone that is detached when texts have to be measured
;;; again, so it finds out when it is attached.  The present measures can be
;;; newer than its texts, if the window has not been updated since they
;;; changed, or if a zone around it was detached earlier.
(defmethod (setf clim3-ext:parent) :before
    ((new-parent null) (zone clim3-ext:client-mixin))
  (when (null (measured-with zone))
    (setf (measured-with zone)
	  (or (measures-around zone)
	      (if (null (clim3-ext:client zone)) nil (text-measures))))))

;;; How many times a zone was attached to another one.  As long as this stays
;;; the same, no zone can have got into a window without being told.
(declaim (type fixnum *attachments*))
(defvar *attachments* 0)

;;; A zone keeps its client when it is detached.  It also keeps it when
;;; it is attached to a zone without a client, because the nodes of a
;;; tree are taken apart and put together again on every change, and it
;;; would then take time to tell every zone below them twice.
(defmethod (setf clim3-ext:parent) :after
    ((new-parent clim3:zone) (zone clim3-ext:client-mixin))
  (incf *attachments*)
  (let ((client (clim3-ext:client new-parent)))
    (unless (null client)
      (clim3-ext:set-clients zone client))))



