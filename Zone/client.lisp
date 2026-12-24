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

(defclass clim3-ext:client-mixin ()
  ((%client :initform nil :accessor clim3-ext:client)))

;;; When a zone already has the right client, then so do the zones below
;;; it, and we can stop.  The exception is when ZONE is the root of a
;;; hierarchy that is being connected.  A client might then need to
;;; hear about every zone, even if it is the client that the zones had
;;; before.
(defun clim3-ext:set-clients (zone client)
  (let ((connecting-p (eq (clim3-ext:parent zone) client)))
    (labels ((aux (zone)
	       (when (or connecting-p
			 (not (eq (clim3-ext:client zone) client)))
		 (setf (clim3-ext:client zone) client)
		 (clim3-ext:map-over-children #'aux zone))))
      (aux zone))))

;;; A zone keeps its client when it is detached.  It also keeps it when
;;; it is attached to a zone without a client, because the nodes of a
;;; tree are taken apart and put together again on every change, and it
;;; would then take time to tell every zone below them twice.
(defmethod (setf clim3-ext:parent) :after
    ((new-parent clim3:zone) (zone clim3-ext:client-mixin))
  (let ((client (clim3-ext:client new-parent)))
    (unless (null client)
      (clim3-ext:set-clients zone client))))



