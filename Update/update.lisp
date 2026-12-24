(cl:in-package #:clim3-update)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Macro UPDATE.
;;;
;;; Evaluate FORM, which returns a new zone or NIL, and make the child of
;;; HOLDER look like that.  HOLDER is a zone with at most one child, for
;;; instance a WRAP.  Each zone inside HOLDER stays if there is one like it
;;; in the same place in what FORM returned, or with the same key among the
;;; same siblings.  Such a zone gets the slots of the new one that have an
;;; initarg, and keeps everything else: the scroll position, the focus, and
;;; other state.  The functions of the zones are always the new ones.
;;;
;;; An error in FORM leaves HOLDER as it was.
;;;
;;; The zone that has captured the pointer is left alone, together with
;;; what it contains, except that it gets the new functions and commands.
;;; When the capture is over, the zone is what the user has made of it until
;;; the next update.  An application that updates during a drag must
;;; therefore do it at the end as well.
;;;
;;; Return the child of HOLDER.  It need not be the zone that FORM
;;; returned.

(defmacro clim3:update (holder form)
  `(clim3-ext:call-update ,holder (lambda () ,form)))

(defun find-captured-zone (holder)
  (let ((client (clim3-ext:client holder)))
    (if (typep client 'clim3:port)
	(clim3:captured-zone client)
	nil)))

(defun merge-into (holder new)
  (let ((*work* '())
	(*held* nil)
	(*captured* (find-captured-zone holder))
	(old (clim3:children holder)))
    (cond ((null new)
	   (unless (null old)
	     (setf (clim3:children holder) nil)))
	  (t
	   (visit (if (and (not (null old))
			   (equal (clim3:key old) (clim3:key new)))
		      old
		      nil)
		  new)
	   (commit (nreverse *work*))
	   (let ((zone (clim3-ext:successor-for new holder)))
	     (unless (eq zone old)
	       (setf (clim3:children holder) zone)))))))

(defun light-up-again (zones holder)
  (loop with root = (clim3-ext:root-zone holder)
	for zone in zones
	do (when (eq (clim3-ext:root-zone zone) root)
	     (clim3:highlight zone))))

(defun clim3-ext:call-update (holder function)
  (check-type holder clim3-ext:at-most-one-child-mixin)
  (forget-old-infos)
  (let ((scope (make-scope holder (memo holder)))
	(*entries* '())
	(*highlighted* '()))
    (unwind-protect
	 (let ((new (let ((*scope* scope)) (funcall function))))
	   (check-type new (or null clim3:standard-zone))
	   (let ((*scope* nil))
	     (merge-into holder new))
	   (finish-entries *entries*)
	   (forget-lost-entries (scope-new scope))
	   (setf (memo holder) (scope-new scope)))
      (loop for entry in *entries*
	    for new = (entry-new entry)
	    for zone = (if (null new) (entry-zone entry) (zone-successor new))
	    do (unless (null zone)
		 (setf (marked-p zone +claimed+) nil))
	       (setf (entry-new entry) nil))
      (light-up-again *highlighted* holder)))
  (clim3:children holder))
