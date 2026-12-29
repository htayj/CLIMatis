;;; What the keys are for when they are used in the place of the pointer.

(cl:in-package #:clim3-framebuffer)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Where a zone is on top.
;;;
;;; An area is a list of the smallest horizontal and vertical position in it,
;;; and of the smallest ones after it.

(defun area-intersection (area1 area2)
  (list (max (first area1) (first area2))
	(max (second area1) (second area2))
	(min (third area1) (third area2))
	(min (fourth area1) (fourth area2))))

(defun empty-area-p (area)
  (destructuring-bind (hmin vmin hmax vmax) area
    (or (>= hmin hmax) (>= vmin vmax))))

(defun in-area-p (area hpos vpos)
  (destructuring-bind (hmin vmin hmax vmax) area
    (and (<= hmin hpos) (< hpos hmax) (<= vmin vpos) (< vpos vmax))))

;;; Return at most four areas that contain what is in AREA but not in HOLE.
(defun area-difference (area hole)
  (let ((hole (area-intersection area hole)))
    (if (empty-area-p hole)
	(list area)
	(destructuring-bind (hmin vmin hmax vmax) area
	  (destructuring-bind (hole-hmin hole-vmin hole-hmax hole-vmax) hole
	    (remove-if #'empty-area-p
		       (list (list hmin vmin hmax hole-vmin)
			     (list hmin hole-vmin hole-hmin hole-vmax)
			     (list hole-hmax hole-vmin hmax hole-vmax)
			     (list hmin hole-vmax hmax vmax))))))))

;;; Return the area in pixels where ZONE would be seen if nothing covered it,
;;; which can be empty.  If there is a PART, which is an area in units of ZONE,
;;; it is only about that.
(defun visible-area (entry zone &optional part)
  (let ((area (list 0 0 (clim3:width zone) (clim3:height zone))))
    (unless (null part)
      (setf area (area-intersection area part)))
    (loop for child = zone then parent
	  for parent = (clim3-ext:parent child)
	  while (clim3:zone-p parent)
	  do (let ((scale (clim3-ext:child-scale parent))
		   (hpos (clim3:hpos child))
		   (vpos (clim3:vpos child)))
	       (destructuring-bind (hmin vmin hmax vmax) area
		 (setf area
		       (area-intersection
			(list (* scale (+ hpos hmin)) (* scale (+ vpos vmin))
			      (* scale (+ hpos hmax)) (* scale (+ vpos vmax)))
			(list 0 0
			      (clim3:width parent) (clim3:height parent)))))))
    (loop for position in area
	  collect (ceiling (* (window-scale entry) position)))))

;;; The corners tell whether all of ZONE takes part in the search for what
;;; the pointer is on.
(defun rectangular-p (zone)
  (let ((right (1- (clim3:width zone)))
	(bottom (1- (clim3:height zone))))
    (loop for (hpos vpos) in (list '(0 0) (list right 0)
				   (list 0 bottom) (list right bottom))
	  always (funcall (clim3:inside-p zone) hpos vpos))))

;;; ZONE, which is in the path PATH, is in the way at the pixel HPOS, VPOS.
;;; Return an area around that pixel where it certainly is, too.  What it
;;; contains there is in the way as well.
(defun area-in-the-way (entry zone path hpos vpos)
  (let ((areas (loop for obstacle
		       in (list (if (or (null zone)
					(and (typep zone 'clim3:visit)
					     (not (rectangular-p zone))))
				    nil
				    zone)
				(second (member zone (reverse path)
						:test #'eq)))
		     unless (null obstacle)
		       collect (visible-area entry obstacle))))
    (or (find-if (lambda (area) (in-area-p area hpos vpos)) areas)
	(list (- hpos 4) (- vpos 4) (+ hpos 4) (+ vpos 4)))))

;;; The number of places to look at before giving up on a zone.
(defparameter *place-count* 64)

;;; Return the position of a pixel in AREA for which TEST returns true, as two
;;; values, or two times NIL if there is none.  The third value is how many of
;;; COUNT places are left to look at.  See FIND-PLACE.
(defun find-place-in-area (entry area test count)
  (loop with areas = (remove-if #'empty-area-p (list area))
	until (or (null areas) (zerop count))
	do (decf count)
	   (destructuring-bind (hmin vmin hmax vmax) (pop areas)
	     (let* ((hpos (floor (+ hmin hmax) 2))
		    (vpos (floor (+ vmin vmax) 2))
		    (path (path-at-pixel entry hpos vpos)))
	       (multiple-value-bind (found-p obstacle) (funcall test path hpos vpos)
		 (when found-p
		   (return (values hpos vpos count)))
		 (setf areas
		       (append areas
			       (area-difference
				(list hmin vmin hmax vmax)
				(area-in-the-way entry obstacle path
						 hpos vpos)))))))
	finally (return (values nil nil count))))

;;; Return the position of a pixel of ZONE for which TEST returns true, as two
;;; values, or NIL if there is none.  TEST is called with the path at the
;;; pixel, innermost zone first, and with the position.  If it returns false,
;;; its second value is the zone that is in the way, or NIL if that is not
;;; known.
;;;
;;; What is in the way can itself be covered in a part of its area, and ZONE
;;; can be found there.  What covers it is inside ZONE as well, so those zones
;;; are looked at last, outermost ones first.
(defun find-place (entry zone test)
  (let ((zones (list zone))
	(count *place-count*))
    (loop until (or (null zones) (zerop count))
	  do (let ((next (pop zones)))
	       (multiple-value-bind (hpos vpos left)
		   (find-place-in-area entry (visible-area entry next) test count)
		 (unless (null hpos)
		   (return (values hpos vpos)))
		 (setf count left
		       zones (append zones (zones-to-look-at entry next))))))))

(defun zones-to-look-at (entry zone)
  (children-in-view entry zone nil))

;;; Return true if the pointer could be on ZONE.
(defun on-top-p (entry zone)
  (flet ((test (path hpos vpos)
	   (declare (ignore hpos vpos))
	   (or (and (member zone path :test #'eq) t)
	       (values nil
		       (find-if (lambda (other)
				  (and (typep other 'clim3:visit)
				       (not (inside-p other zone))))
				path :from-end t)))))
    (not (null (find-place entry zone #'test)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The target of the keys.  See the function KEY-TARGET-P.
;;;
;;; There is at most one in all windows of a port.  It ends when the user does
;;; something else, and also when the zone is removed or hidden, or is no
;;; longer good for what is asked for.  It never moves to another zone by
;;; itself, because the user has not seen that one.  Where it was is
;;; remembered, and the next one is looked for from there.

(defstruct (target (:copier nil) (:predicate nil))
  (entry nil :read-only t)
  (zone nil :read-only t)
  ;; The value of KEY-OBJECT when the zone was chosen.
  (object nil :read-only t)
  (ended-p nil))

;;; Return true if TARGET is good, and :LATER if there is nothing that says
;;; the contrary.
(defun target-state (target)
  (let ((entry (target-entry target))
	(zone (target-zone target)))
    (and (attached-p entry zone)
	 (reachable-p entry zone)
	 (eql (target-object target) (clim3-ext:key-object zone))
	 (let ((good-p (clim3-ext:key-target-p zone (clim3-ext:key-gestures))))
	   (and good-p (on-top-p entry zone) good-p)))))

(defun end-target (port)
  (unless (null (target port))
    (setf (target-ended-p (target port)) t)))

;;; Return the target right now, or NIL.
(defun current-target (port)
  (let ((target (target port)))
    (if (or (null target) (target-ended-p target))
	nil
	(let ((state (target-state target)))
	  (when (null state)
	    (end-target port))
	  (if (eq state t) target nil)))))

;;; Return the children of ZONE that can be seen, in the order of the
;;; hierarchy.
(defun children-in-view (entry zone reverse-p)
  (let ((children '()))
    (clim3-ext:map-over-children
     (lambda (child)
       (unless (empty-area-p (visible-area entry child))
	 (push child children)))
     zone)
    (if reverse-p children (nreverse children))))

;;; Return the zone to continue from, or NIL if the last target is not in view
;;; any more.
(defun last-target-zone (entry root)
  (let* ((target (target (port entry)))
	 (zone (if (null target) nil (target-zone target))))
    (if (and (not (null zone))
	     (eq (target-entry target) entry)
	     (attached-p entry zone)
	     (inside-p root zone)
	     (on-top-p entry zone))
	zone
	nil)))

;;; Choose the next target in the window of ENTRY, or the previous one if
;;; REVERSE-P is true, and scroll it into view.  Return true if there is one.
(defun step-target (entry reverse-p)
  (multiple-value-bind (layer blocked-p) (input-layer entry)
    (if blocked-p
	nil
	(let* ((root (or layer (zone entry)))
	       (gestures (clim3-ext:key-gestures))
	       (last (last-target-zone entry root)))
	  (loop with first = nil
		for zone = (if (null last)
			       (or (clim3-ext:first-key-target
				    root gestures reverse-p
				    (lambda (zone reverse-p)
				      (children-in-view entry zone reverse-p)))
				   (clim3-ext:first-key-target
				    root gestures reverse-p))
			       (clim3-ext:next-key-target
				root last gestures reverse-p))
		  then (clim3-ext:next-key-target root zone gestures reverse-p)
		until (or (null zone) (eq zone first))
		do (clim3:scroll-into-view zone)
		   (when (on-top-p entry zone)
		     (setf (target (port entry))
			   (make-target :entry entry :zone zone
					:object (clim3-ext:key-object zone)))
		     (return t))
		   (when (null first)
		     (setf first zone)))))))

;;; Return true if EVENT, which is the press of a key, is for the target.  If
;;; some zone has the focus, the next such key is for that one again.
(defun offer-to-target (entry event)
  (let ((target (current-target (port entry))))
    (if (or (null target) (not (eq (target-entry target) entry)))
	nil
	(let ((zone (target-zone target)))
	  (clim3-ext:with-scale-of (zone)
	    (let ((action (clim3-ext:key-action zone event)))
	      (cond ((null action)
		     nil)
		    ((clim3:event-repeat-p event)
		     t)
		    (t
		     (unless (null (focused-zone entry))
		       (end-target (port entry)))
		     (funcall action)
		     t))))))))

(defun offer-target-key (entry event)
  (cond ((offer-to-target entry event) t)
	((clim3:event-matches-p event :next-target) (step-target entry nil))
	((clim3:event-matches-p event :previous-target) (step-target entry t))
	(t nil)))

;;; Call FUNCTION, which returns true if the user has done something that has
;;; nothing to do with the target.  It can transfer control, and then that is
;;; also the case.
(defun call-and-end-target (port function)
  (let ((done-p t))
    (unwind-protect (setf done-p (funcall function))
      (when done-p
	(end-target port)))))
