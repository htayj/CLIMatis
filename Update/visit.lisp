(cl:in-package #:clim3-update)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The first half of an update finds the old zone that takes the place of
;;; each new one, and what has to be done.  It does not change anything
;;; that is on display, so an error leaves the window as it was.  The
;;; second half does what has been found.
;;;
;;; An old zone takes the place of a new one that has the same class, the
;;; same key, and the same place among its siblings, or if there is a key,
;;; any place among them.

;;; A list of elements of the form (FLAGS OLD . NEW), or (FLAGS NEW . NEW)
;;; if NEW gets a place of its own.  Children come after their parents.
(defvar *work*)

(defconstant +children+ 1)
(defconstant +places+ 2)
(defconstant +slots+ 4)
(defconstant +sprawls+ 8)
(defconstant +depth+ 16)
(defconstant +special+ 32)
(defconstant +new+ 64)
(defconstant +held+ 128)
(defconstant +stand-in+ 256)
;;; The new slots make a visible difference.
(defconstant +look+ 512)

(defun note-work (flags old new)
  (push (list* flags old new) *work*))

;;; The zone that has the pointer, or NIL.  Neither it nor what it
;;; contains is changed.
(defvar *captured* nil)

;;; True while the zones inside the captured zone are visited.
(defvar *held* nil)

;;; The highlighted zones that were met.  HIGHLIGHT can change anything,
;;; so UNHIGHLIGHT is called before a zone is compared to the new one, and
;;; HIGHLIGHT at the end.
(defvar *highlighted*)

(defmethod clim3:highlight :after ((zone clim3-ext:update-mixin))
  (setf (marked-p zone +highlighted+) t))

(defmethod clim3:unhighlight :after ((zone clim3-ext:update-mixin))
  (setf (marked-p zone +highlighted+) nil))

;;; A STAND-IN is a new zone that MEMO-ZONE returned in the place of an old
;;; one, its partner.
(defclass stand-in (clim3:standard-zone clim3-ext:atomic-mixin) ())

(defparameter *stand-in-class* (find-class 'stand-in))

(declaim (inline stand-in-p))
(defun stand-in-p (zone)
  (eq (class-of zone) *stand-in-class*))

;;; The value that identifies the update in progress.  See the slot %CLAIM.
(defvar *claim*)

(defun claimed-p (zone)
  (eq (claim zone) *claim*))

;;; The new zones that were visited.  They are known when the update is
;;; done, and not if it fails, because then nobody has looked at what is
;;; inside them, or it was not accepted.
(defvar *newcomers*)

;;; Return the zone that is on display in the place of ZONE after the
;;; update.
(declaim (inline zone-successor))
(defun zone-successor (zone)
  (or (partner zone) zone))

(defun replace-zone (object)
  (if (typep object 'clim3-ext:update-mixin)
      (zone-successor object)
      object))

(defun contains-zones-p (value)
  (typecase value
    (clim3-ext:update-mixin
     t)
    (cons
     ;; Unlike a comparison, this search must reach even the last cons.
     ;; A second pointer moving half as fast detects a cycle.
     (loop with slow = value
	   for step from 1
	   while (consp value)
	   when (typep (pop value) 'clim3-ext:update-mixin)
	     return t
	   when (evenp step)
	     do (setf slow (cdr slow))
		(when (eq slow value) (return nil))
	   finally (return (typep value 'clim3-ext:update-mixin))))
    (vector
     (and (eq (array-element-type value) t)
	  (some (lambda (element) (typep element 'clim3-ext:update-mixin))
		value)))
    (t
     nil)))

(defun circular-list-successor (list)
  (loop with seen = (make-hash-table :test #'eq)
	with head = (list (replace-zone (first list)))
	  initially (setf (gethash list seen) head)
	for tail = head then (cdr tail)
	for rest = (rest list) then (rest rest)
	for known = (gethash rest seen)
	do (setf (cdr tail)
		 (or known
		     (setf (gethash rest seen)
			   (list (replace-zone (first rest))))))
	until known
	finally (return head)))

(defun list-successor (list)
  (if (alexandria:circular-list-p list)
      (circular-list-successor list)
      (loop with head = (list (replace-zone (first list)))
	    with tail = head
	    for rest = (rest list) then (rest rest)
	    while (consp rest)
	    do (setf tail (setf (cdr tail)
				(list (replace-zone (first rest)))))
	    finally (setf (cdr tail) (replace-zone rest))
		    (return head))))

(defun vector-successor (vector)
  (let* ((fill-p (array-has-fill-pointer-p vector))
	 (result (make-array (array-dimension vector 0)
			     :element-type (array-element-type vector)
			     :adjustable (adjustable-array-p vector)
			     :fill-pointer (if fill-p (fill-pointer vector) nil)
			     :initial-element nil)))
    (dotimes (index (length vector) result)
      (setf (aref result index) (replace-zone (aref vector index))))))

;;; Return VALUE with each zone replaced by its successor.
(defun clim3-ext:successor (value)
  (cond ((typep value 'clim3-ext:update-mixin)
	 (zone-successor value))
	((not (contains-zones-p value))
	 value)
	((consp value)
	 (list-successor value))
	(t
	 (vector-successor value))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Comparing two zones.

(defmacro slot-at (zone location)
  `(closer-mop:standard-instance-access ,zone ,location))

;;; Return true if the slots of NEW make a visible difference, and as a
;;; second value true if some value must be given to OLD.  A function can
;;; not be compared, so there is always a difference if an atomic zone has
;;; a new one.
(defun compare-slots (info old new)
  (let ((visible-p nil) (work-p nil))
    (loop for location across (info-locations info)
	  for role across (info-roles info)
	  for old-value = (slot-at old location)
	  for new-value = (slot-at new location)
	  do (unless (eq old-value new-value)
	       (cond ((contains-zones-p new-value)
		      (setf work-p t))
		     ((functionp new-value)
		      (setf work-p t)
		      (when (and (info-atomic-p info) (not (eq role :invisible)))
			(setf visible-p t)))
		     ((same-p old-value new-value)
		      (when (or (eq role :object) (consp new-value))
			(setf work-p t)))
		     (t
		      (setf work-p t)
		      (unless (eq role :invisible)
			(setf visible-p t))))))
    (values visible-p work-p)))

;;; The sprawls that a client has given to a zone are a part of the
;;; description.  Those of a new zone have not been computed yet, so if
;;; there is one, it comes from the client.
(defun sprawl-differs-p (new-sprawl old-sprawl described-p)
  (if (null new-sprawl)
      described-p
      (not (same-sprawl-p new-sprawl old-sprawl))))

(defun sprawls-differ-p (old new)
  (or (sprawl-differs-p (clim3:hsprawl new) (clim3:hsprawl old)
			(marked-p old +hsprawl-described+))
      (sprawl-differs-p (clim3:vsprawl new) (clim3:vsprawl old)
			(marked-p old +vsprawl-described+))))

(defun note-described-sprawls (zone new)
  (setf (marked-p zone +hsprawl-described+) (not (null (clim3:hsprawl new))))
  (setf (marked-p zone +vsprawl-described+) (not (null (clim3:vsprawl new)))))

(defun sprawls-described-p (zone)
  (marked-p zone (logior +hsprawl-described+ +vsprawl-described+)))

;;; Return true if some child of NEW, whose position the client has chosen,
;;; is not there.
(defun places-differ-p (new)
  (loop for child in (clim3-ext:described-children new)
	  thereis (place-differs-p (zone-successor child) child)))

(defun place-differs-p (zone new)
  (not (or (eq zone new)
	   (eq zone *captured*)
	   (and (eql (clim3:hpos zone) (clim3:hpos new))
		(eql (clim3:vpos zone) (clim3:vpos new)))
	   (info-places-itself-p (zone-info zone)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Visiting the zones.  Each of these functions returns true if NEW looks
;;; different from OLD.

;;; OLD is NIL, or the zone that is in the place of NEW and has the same
;;; key.
(defun visit (old new)
  (cond ((stand-in-p new)
	 (visit-stand-in new)
	 (not (eq old (partner new))))
	((and (not (null old))
	      (eq (class-of old) (class-of new))
	      (not (marked-p new +known+))
	      (not (claimed-p old))
	      (info-updatable-p (zone-info old)))
	 (visit-pair old new))
	(t
	 (visit-new new)
	 (not (eq old new)))))

;;; A stand-in is from an earlier update if the client has kept what
;;; contains it, and that update has failed.  Its partner can have got
;;; another place since then.
(defun claim-partner (stand-in)
  (unless (claimed-p stand-in)
    (let ((zone (partner stand-in)))
      (when (claimed-p zone)
	(error "The zone ~s, which comes from MEMO-ZONE, is in two places."
	       zone))
      (setf (claim zone) *claim*)
      (setf (claim stand-in) *claim*))))

(defun visit-stand-in (new &optional copy-place-p)
  (claim-partner new)
  (let* ((old (partner new))
	 (place-p (and copy-place-p (place-differs-p old new))))
    (setf (marked-p new +visited+) t)
    (unless (or *held*
		(and (eq (clim3:key old) (clim3:key new))
		     (eql (clim3:depth old) (clim3:depth new))
		     (not place-p)))
      (note-work (if place-p (logior +stand-in+ +places+) +stand-in+)
		 old new))))

(defun visit-pair (old new)
  (setf (partner new) old)
  (setf (claim old) *claim*)
  (cond (*held*
	 (visit-held old new))
	((eq old *captured*)
	 (forget-visit new)
	 (let ((*held* t))
	   (visit-held old new)))
	(t
	 (when (marked-p old +highlighted+)
	   (push old *highlighted*)
	   (clim3:unhighlight old))
	 (setf (marked-p new +visited+) t)
	 (let ((info (zone-info old))
	       (flags (if (eql (clim3:depth old) (clim3:depth new)) 0 +depth+))
	       (changed-p nil))
	   (unless (or (info-atomic-p info) (info-own-children-p info))
	     (multiple-value-bind (different-p moved-p)
		 (clim3-ext:visit-children old new)
	       (when different-p
		 (setf changed-p t))
	       (when moved-p
		 (setf flags (logior flags +children+))))
	     (when (and (info-positions-described-p info) (places-differ-p new))
	       (setf changed-p t)
	       (setf flags (logior flags +places+))))
	   (multiple-value-bind (visible-p work-p) (compare-slots info old new)
	     (when visible-p
	       (setf changed-p t))
	     (when work-p
	       (setf flags (logior flags +slots+ (if visible-p +look+ 0)))))
	   (cond ((sprawls-differ-p old new)
		  (setf changed-p t)
		  (setf flags (logior flags +sprawls+)))
		 ;; A change inside OLD makes it forget its sprawls.
		 ((and changed-p (sprawls-described-p old))
		  (setf flags (logior flags +sprawls+))))
	   (when (info-special-p info)
	     (setf flags (logior flags +special+)))
	   (unless (zerop flags)
	     (note-work flags old new))
	   (or changed-p (logtest flags +depth+))))))

;;; What contains NEW will not be what was asked for, so MEMO-ZONE must
;;; not remember it.
(defun forget-visit (new)
  (loop for zone = new then (clim3-ext:parent zone)
	while (clim3:zone-p zone)
	do (setf (marked-p zone +visited+) nil)))

;;; Only find out which zones correspond to each other.
(defun visit-held (old new)
  (let ((info (zone-info old)))
    (unless (or (info-atomic-p info) (info-own-children-p info))
      (clim3-ext:visit-children old new))
    (note-work +held+ old new)
    nil))

;;; A zone that the client has kept, and that is known from an earlier
;;; update, is what the client wants it to be.
(defun visit-new (new)
  (cond (*held*
	 nil)
	((marked-p new +known+)
	 (setf (marked-p new +visited+) t))
	(t
	 (visit-new-hierarchy new))))

(defun visit-new-hierarchy (new)
  (setf (partner new) nil)
  (setf (marked-p new +visited+) t)
  (push new *newcomers*)
  (note-described-sprawls new new)
  (let ((info (zone-info new))
	(flags 0))
    (unless (info-atomic-p info)
      (let ((children (clim3-ext:described-children new))
	    (copy-place-p (info-positions-described-p info)))
	(mapc #'check-keys (clim3-ext:sibling-groups new))
	(loop for child in children
	      do (cond ((stand-in-p child)
			(visit-stand-in child copy-place-p)
			(setf flags (logior +new+ +children+)))
		       (t
			(visit-new child)))))
      (when (and (logtest flags +children+) (not (info-updatable-p info)))
	(error "MEMO-ZONE does not work inside ~s, because there is no method~@
		on ~s for its class."
	       new 'clim3-ext:install-children)))
    (when (or (logtest flags +children+)
	      (loop for location across (info-references info)
		      thereis (contains-zones-p (slot-at new location))))
      (note-work (logior flags +new+) new new))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Visiting children.

(defun signal-duplicate-key (key)
  (error "Two siblings have the same key ~s." key))

;;; The key of a stand-in is unique, because MEMO-ZONE has checked that.
(defun check-keys (zones)
  (let ((keys nil))
    (loop for zone in zones
	  for key = (if (stand-in-p zone) nil (clim3:key zone))
	  do (unless (null key)
	       (when (null keys)
		 (when (null (rest zones))
		   (return))
		 (setf keys (make-hash-table :test #'equal
					     :size (length zones))))
	       (when (gethash key keys)
		 (signal-duplicate-key key))
	       (setf (gethash key keys) t)))))

(defun table-of-keys (zones)
  (let ((table (make-hash-table :test #'equal :size (length zones))))
    (loop for zone in zones
	  do (unless (null (clim3:key zone))
	       (setf (gethash (clim3:key zone) table) zone)))
    table))

;;; Visit the children of NEW, and find for each one the child of OLD that
;;; corresponds to it.  Return true as the first value if some child looks
;;; different or is somewhere else, and as the second value if the children
;;; of OLD are not the zones that it needs.
(defgeneric clim3-ext:visit-children (old new))

(defmethod clim3-ext:visit-children (old new)
  (visit-siblings (clim3-ext:described-children old)
		  (clim3-ext:described-children new)
		  old))

(defmethod clim3-ext:visit-children
    ((old clim3-ext:at-most-one-child-mixin) new)
  (let ((old-child (clim3:children old))
	(new-child (clim3:children new)))
    (cond ((null new-child)
	   (let ((different-p (not (null old-child))))
	     (values different-p different-p)))
	  (t
	   (let ((different-p
		   (visit (if (and (not (null old-child))
				   (equal (clim3:key old-child)
					  (clim3:key new-child)))
			      old-child
			      nil)
			  new-child)))
	     (values different-p
		     (not (eq old-child (zone-successor new-child)))))))))

;;; The children of OLD are OLD-ZONES.  The Nth zone without a key
;;; corresponds to the Nth one without a key.
(defun visit-siblings (old-zones new-zones old)
  (let ((old-rest old-zones)
	(new-rest new-zones)
	(different-p nil)
	(moved-p nil)
	;; Pairs of zones without a key that look different.
	(suspects '()))
    (flet ((visit-child (old-child new-child)
	     (when (visit old-child new-child)
	       (setf different-p t)
	       (when (and (null (clim3:key new-child)) (not (null old-child)))
		 (push (cons old-child new-child) suspects)))))
      (loop while (and (not (null new-rest))
		       (not (null old-rest))
		       (equal (clim3:key (first new-rest))
			      (clim3:key (first old-rest))))
	    do (let ((old-child (pop old-rest))
		     (new-child (pop new-rest)))
		 (visit-child old-child new-child)
		 (unless (eq (zone-successor new-child) old-child)
		   (setf moved-p t))))
      (unless (and (null new-rest) (null old-rest))
	(setf different-p t)
	(setf moved-p t)
	(check-keys new-zones)
	(let ((with-key nil)
	      (without-key (remove-if-not #'null old-rest :key #'clim3:key)))
	  (loop for new-child in new-rest
		for key = (clim3:key new-child)
		do (visit-child
		    (cond ((stand-in-p new-child)
			   (partner new-child))
			  ((null key)
			   (pop without-key))
			  (t
			   (when (null with-key)
			     (setf with-key (table-of-keys old-rest)))
			   (values (gethash key with-key))))
		    new-child))
	  (loop for zone in without-key
		do (push (cons zone nil) suspects)))))
    (check-places suspects new-zones old)
    (values different-p moved-p)))

(defmethod clim3-ext:visit-children
    ((old clim3-ext:matrix-children-mixin) new)
  (visit-matrix (clim3:children old) (clim3:children new) #'identity old))

;;; A zone without a key in some row corresponds to the zone without a key
;;; in the same column and in the row of the old matrix that ROW-MAP
;;; returns for it, or to none if that is NIL.
(defun visit-matrix (old-matrix new-matrix row-map old)
  (let ((same-size-p (equal (array-dimensions old-matrix)
			    (array-dimensions new-matrix)))
	(different-p nil)
	(moved-p nil)
	(with-key nil)
	(new-zones (matrix-zones new-matrix))
	(suspects '()))
    (check-keys new-zones)
    (unless same-size-p
      (setf different-p t moved-p t))
    (dotimes (row (array-dimension new-matrix 0))
      (let ((old-row (funcall row-map row)))
	(dotimes (column (array-dimension new-matrix 1))
	  (let* ((new-child (aref new-matrix row column))
		 (key (clim3:key new-child))
		 (candidate
		   (if (and (not (null old-row))
			    (array-in-bounds-p old-matrix old-row column))
		       (aref old-matrix old-row column)
		       nil))
		 (old-child
		   (cond ((and (not (null candidate))
			       (equal key (clim3:key candidate)))
			  candidate)
			 ((null key)
			  nil)
			 (t
			  (when (null with-key)
			    (setf with-key (table-of-keys
					    (matrix-zones old-matrix))))
			  (gethash key with-key)))))
	    (when (visit old-child new-child)
	      (setf different-p t)
	      (when (and (null key) (not (null old-child)))
		(push (cons old-child new-child) suspects)))
	    (unless (and same-size-p
			 (eq (zone-successor new-child)
			     (aref old-matrix row column)))
	      (setf different-p t moved-p t))))))
    (check-places suspects new-zones old)
    (values different-p moved-p)))

(defun matrix-zones (matrix)
  (loop for index from 0 below (array-total-size matrix)
	collect (row-major-aref matrix index)))
