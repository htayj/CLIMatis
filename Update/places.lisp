(cl:in-package #:clim3-update)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Condition MISSING-KEY.
;;;
;;; When a list of zones without keys is reordered, or when one is added
;;; or removed in the middle, then each zone keeps its place, and the
;;; state of a zone ends up at what is now in that place, or it is lost if
;;; that is a zone of another class or nothing at all.  This warning is
;;; signaled by an update that finds that this is about to happen.  There
;;; is one warning for each zone with such children.  No zone has been
;;; changed yet when it is signaled.

(define-condition clim3:missing-key (warning)
  ((%zone :initarg :zone :reader clim3:zone)
   (%child :initarg :child :reader clim3:child)
   ;; True if no new zone takes the place of the child and has its state.
   (%lost-p :initarg :lost-p :initform nil :reader lost-p))
  (:report (lambda (condition stream)
	     (format stream "The children of ~s have changed places, but ~s,~@
			     which has some state, ~:[stays where it was~;~
			     is not used again and its state is lost~], because~@
			     it has no key.  See the function ~s."
		     (clim3:zone condition) (clim3:child condition)
		     (lost-p condition) 'clim3:keyed))))

;;; Return true if OLD has some state that NEW, a new zone of the same
;;; class, does not have.  The children do not count.
(defgeneric clim3-ext:stateful-p (old new))

(defmethod clim3-ext:stateful-p (old new)
  (loop for location across (info-state (zone-info old))
	for old-value = (slot-at old location)
	for new-value = (slot-at new location)
	  thereis (and (typep old-value
			      '(or symbol number character string cons))
		       (not (contains-zones-p old-value))
		       (not (same-p old-value new-value)))))

(defun some-pair-p (predicate old new)
  (loop for old-child in (clim3-ext:described-children old)
	for new-child in (clim3-ext:described-children new)
	  thereis (and (eq (class-of old-child) (class-of new-child))
		       (funcall predicate old-child new-child))))

(defun state-inside-p (old new)
  (let ((focused (clim3:focused-zone (clim3-ext:root-zone old))))
    (labels ((state-p (old new)
	       (or (eq old focused)
		   (clim3-ext:stateful-p old new)
		   (and (not (info-own-children-p (zone-info old)))
			(some-pair-p #'state-p old new)))))
      (state-p old new))))

;;; Return true if the client could have meant the same thing by the two
;;; zones.  Functions and references to other zones do not count.
(defun same-description-p (old new)
  (and (eq (class-of old) (class-of new))
       (equal (clim3:key old) (clim3:key new))
       (let ((info (zone-info old)))
	 (and (loop for location across (info-locations info)
		    for old-value = (slot-at old location)
		    for new-value = (slot-at new location)
		    always (or (functionp new-value)
			       (contains-zones-p new-value)
			       (same-p old-value new-value)))
	      (clim3-ext:same-contents-p old new)
	      (or (info-atomic-p info)
		  (info-own-children-p info)
		  (let ((old-children (clim3-ext:described-children old))
			(new-children (clim3-ext:described-children new)))
		    (and (= (length old-children) (length new-children))
			 (every #'same-description-p
				old-children new-children))))))))

;;; Compare what a class describes by other means than slots and children.
(defgeneric clim3-ext:same-contents-p (old new))

(defmethod clim3-ext:same-contents-p (old new)
  (declare (ignore old new))
  t)

;;; Only this many zones with some state are compared to their siblings, so
;;; that the time for a long list without keys stays proportional to its
;;; length.
(defparameter *suspect-limit* 20)

;;; Each element of SUSPECTS is a pair of a child of ZONE, and the new zone
;;; that corresponds to it, or NIL.  Neither of them has a key, and they
;;; look different.  They can have different classes, and then the child
;;; does not stay.  If one of the other NEW-ZONES looks like the child,
;;; then that is where the child belongs.
(defun check-places (suspects new-zones zone)
  (unless (or (null suspects) *held* (marked-p zone +warned+))
    (let ((candidates (make-hash-table :test #'eq)))
      (loop for new in new-zones
	    do (when (null (clim3:key new))
		 (push new (gethash (class-of new) candidates))))
      (loop with count = 0
	    for (child . partner) in suspects
	    for alike = (gethash (class-of child) candidates)
	    for stays-p = (eq (class-of child) (class-of partner))
	    do (when (and (not (null (if stays-p (rest alike) alike)))
			  (state-inside-p child
					  (if stays-p partner (first alike))))
		 (when (> (incf count) *suspect-limit*)
		   (return))
		 (when (some (lambda (new)
			       (and (not (eq new partner))
				    (same-description-p child new)))
			     alike)
		   (setf (marked-p zone +warned+) t)
		   (warn 'clim3:missing-key
			 :zone zone :child child :lost-p (not stays-p))
		   (return)))))))
