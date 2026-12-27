(cl:in-package #:clim3-update)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The second half of an update.

;;; Return the successor of CHILD, which can be made a child of ZONE.  It
;;; does not lose anything that depends on its previous parent, because
;;; that is in the same window.
(defun clim3-ext:successor-for (child zone)
  (let ((successor (zone-successor child)))
    (unless (eq (clim3-ext:parent successor) zone)
      (forget-parent successor))
    successor))

(defmethod clim3-ext:install-children
    ((zone clim3-ext:simple-children-mixin) new)
  (flet ((successor (child)
	   (clim3-ext:successor-for child zone)))
    (let ((children (clim3:children new)))
      (setf (clim3:children zone)
	    (etypecase children
	      (list
	       (mapcar #'successor children))
	      (clim3:zone
	       (successor children))
	      (array
	       (let ((result (make-array (array-dimensions children))))
		 (dotimes (index (array-total-size result) result)
		   (setf (row-major-aref result index)
			 (successor (row-major-aref children index)))))))))))

;;; A zone that an update has changed must be painted again, also if its
;;; class does not have a method that says so.
(defmethod clim3-ext:appearance :around ((zone clim3-ext:update-mixin))
  (if (zerop (revision zone))
      (call-next-method)
      (cons (revision zone) (call-next-method))))

;;; What a zone looks like does not depend on which function it calls, but
;;; it can depend on whether there is one.  Only a class that has been
;;; declared can say something else, because the others are asked, and one
;;; that can not answer.
(defun same-look-p (new-value old-value zone)
  ;; SAME-P bounds its comparison of lists, which can be circular.
  (or (same-p new-value old-value)
      (and (functionp new-value)
	   (functionp old-value)
	   (clim3-zone::look-known-p zone)
	   (not (eq (declared-zone-class-p (class-of zone)) t)))))

(defun copy-slots (old new)
  (loop for location across (info-locations (zone-info old))
	for old-value = (slot-at old location)
	for value = (slot-at new location)
	do (unless (eq value old-value)
	     (let ((new-value (clim3-ext:successor value)))
	       (setf (slot-at old location) new-value)
	       (unless (same-look-p new-value old-value old)
		 (clim3-ext:note-changed old))))))

;;; What the user is busy with does not change its size, but it calls the
;;; functions and the commands of now.  A gadget can show whether it has one,
;;; and whether its command is available.
(defun copy-functions (old new)
  (loop with info = (zone-info old)
	for location across (info-locations info)
	for role across (info-roles info)
	for value = (slot-at new location)
	for old-value = (slot-at old location)
	do (when (or (functionp value) (eq role :invisible))
	     (unless (or (and (eq role :invisible)
			      (functionp value)
			      (functionp old-value))
			 (same-look-p value old-value old))
	       (clim3-ext:note-changed old))
	     (setf (slot-at old location) value))))

;;; The width comes first, because setting it can make a zone forget its
;;; height.
(defun copy-sprawls (old new resized-p)
  (flet ((new-sprawl (new-sprawl old-sprawl mark)
	   (cond ((not (null new-sprawl))
		  (if (same-sprawl-p new-sprawl old-sprawl)
		      old-sprawl
		      new-sprawl))
		 ((or resized-p (marked-p old mark))
		  nil)
		 (t
		  old-sprawl))))
    (let ((hsprawl (new-sprawl (clim3:hsprawl new) (clim3:hsprawl old)
			       +hsprawl-described+)))
      (unless (eq hsprawl (clim3:hsprawl old))
	(setf (clim3:hsprawl old) hsprawl)))
    (let ((vsprawl (new-sprawl (clim3:vsprawl new) (clim3:vsprawl old)
			       +vsprawl-described+)))
      ;; Forget the dependence on width and any remembered height, unless
      ;; setting the horizontal sprawl has already done that.
      (when (or (not (eq vsprawl (clim3:vsprawl old)))
		(and resized-p (null vsprawl)
		     (typep old 'clim3-ext:sprawls-mixin)
		     (not (eq :unknown (clim3-zone::height-dependence old)))))
	(setf (clim3:vsprawl old) vsprawl)))
    (note-described-sprawls old new)))

(defun copy-places (old new)
  (let ((moved '()))
    (loop for child in (clim3-ext:described-children new)
	  for zone = (zone-successor child)
	  do (when (place-differs-p zone child)
	       (setf (clim3-ext:hpos zone) (clim3:hpos child))
	       (setf (clim3-ext:vpos zone) (clim3:vpos child))
	       (push zone moved)))
    (unless (null moved)
      (clim3-ext:notify-child-position-changed (first moved) old))))

(defun commit-pair (flags old new)
  (when (logtest flags +children+)
    (clim3-ext:install-children old new))
  (when (logtest flags +places+)
    (copy-places old new))
  (when (logtest flags +slots+)
    (copy-slots old new))
  (let ((new-look-p (logtest flags +look+)))
    (when new-look-p
      (clim3-ext:note-changed old))
    (when (or new-look-p (logtest flags +sprawls+))
      (copy-sprawls old new new-look-p)))
  (when (logtest flags +depth+)
    (setf (clim3:depth old) (clim3:depth new)))
  (when (logtest flags +special+)
    (clim3-ext:take-over old new)))

(defun commit-new (flags new)
  (when (logtest flags +children+)
    ;; The new children make the zone forget its sprawls.
    (let ((hsprawl (clim3:hsprawl new))
	  (vsprawl (clim3:vsprawl new)))
      (clim3-ext:install-children new new)
      (unless (null hsprawl)
	(setf (clim3:hsprawl new) hsprawl))
      (unless (null vsprawl)
	(setf (clim3:vsprawl new) vsprawl))))
  (loop for location across (info-references (zone-info new))
	for value = (slot-at new location)
	do (when (contains-zones-p value)
	     (setf (slot-at new location) (clim3-ext:successor value)))))

(defun commit-stand-in (flags old new)
  (setf (clim3:key old) (clim3:key new))
  (unless (eql (clim3:depth old) (clim3:depth new))
    (setf (clim3:depth old) (clim3:depth new)))
  (when (logtest flags +places+)
    (setf (clim3-ext:hpos old) (clim3:hpos new))
    (setf (clim3-ext:vpos old) (clim3:vpos new))))

(defun commit (work)
  (loop for (flags old . new) in work
	do (cond ((logtest flags +held+) (copy-functions old new))
		 ((logtest flags +stand-in+) (commit-stand-in flags old new))
		 ((logtest flags +new+) (commit-new flags new))
		 (t (commit-pair flags old new)))))
