(cl:in-package #:clim3-zone)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; What has changed since a window was last updated.
;;;
;;; Whatever modifies a zone marks it, and each zone has a list of those
;;; of its children that are marked or that contain a marked zone.  So a
;;; port finds what has changed without looking at anything else.
;;;
;;; A zone that is +LISTED+ is in the list of its parent, and so on up to
;;; the root of the hierarchy.  This is why MARK can stop at the first zone
;;; that is.

(defun link-to-parent (zone parent)
  (let ((next (first-listed parent)))
    (setf (marked-p zone +listed+) t)
    (setf (next-listed zone) next)
    (unless (null next)
      (setf (previous-listed next) zone))
    (setf (first-listed parent) zone)))

(defun unlink-from-parent (zone)
  (when (marked-p zone +listed+)
    (let ((next (next-listed zone))
	  (previous (previous-listed zone)))
      (if (null previous)
	  (setf (first-listed (clim3-ext:parent zone)) next)
	  (setf (next-listed previous) next))
      (unless (null next)
	(setf (previous-listed next) previous))
      (setf (next-listed zone) nil)
      (setf (previous-listed zone) nil)
      (setf (marked-p zone +listed+) nil))))

;;; How many times MARK has been called.
(declaim (type fixnum *marks-set*))
(defvar *marks-set* 0)

(defun mark (zone marks)
  (incf *marks-set*)
  (setf (marks zone) (logior (the fixnum (marks zone)) marks))
  (loop for child = zone then parent
	for parent = (clim3-ext:parent child)
	until (or (marked-p child +listed+)
		  (not (typep parent 'clim3-ext:update-mixin)))
	do (link-to-parent child parent)))

(defun mark-parent (zone marks)
  (let ((parent (clim3-ext:parent zone)))
    (when (typep parent 'clim3-ext:update-mixin)
      (mark parent marks))))

;;; A zone that is not a standard zone has no marks.
;;; This and the next one are called for each zone in a window.  A method
;;; for the class is found in much less time than TYPEP takes.
(defgeneric unmark (zone marks)
  (:method (zone marks)
    (declare (ignore zone marks))
    nil)
  (:method ((zone clim3-ext:update-mixin) marks)
    (when (marked-p zone marks)
      (setf (marked-p zone marks) nil))))

;;; Return true if ZONE can be marked, so that others hear of its changes.
(defgeneric has-marks-p (zone)
  (:method (zone)
    (declare (ignore zone))
    nil)
  (:method ((zone clim3-ext:update-mixin))
    t))

;;; Return true if ZONE or some zone below it is marked.
(defun changed-p (zone)
  (and (typep zone 'clim3-ext:update-mixin)
       (or (marked-p zone +new-zone+)
	   (not (null (first-listed zone))))))

;;; Make the list of ZONE and those of the zones in it empty, because a zone
;;; that is +LISTED+ must have a parent that is.  The zones keep their other
;;; marks.
(defun forget-listed-children (zone)
  (unless (null (first-listed zone))
    (loop for child = (shiftf (first-listed zone) nil) then next
	  until (null child)
	  for next = (next-listed child)
	  do (setf (next-listed child) nil)
	     (setf (previous-listed child) nil)
	     (setf (marked-p child +listed+) nil)
	     (forget-listed-children child))))

(defun listed-children (zone)
  (loop for child = (first-listed zone) then (next-listed child)
	until (null child)
	collect child))

;;; Make the list of ZONE empty, but not those of the zones in it, and return
;;; what it contained.  Whoever calls this must go on with these zones.
(defun take-listed-children (zone)
  (loop for child = (shiftf (first-listed zone) nil) then next
	until (null child)
	for next = (next-listed child)
	do (setf (next-listed child) nil)
	   (setf (previous-listed child) nil)
	   (setf (marked-p child +listed+) nil)
	collect child))

;;; Have the display show ZONE as it is now, even if its appearance is the
;;; same as before.  See the function DECLARE-CHANGES-NOTED for when this is
;;; necessary.
(defgeneric clim3-ext:note-changed (zone))

;;; Return false if a port can not find out whether ZONE looks the same as
;;; before.  The system CLIM3-PAINT knows.
(defgeneric look-known-p (zone)
  (:method (zone)
    (declare (ignore zone))
    t))

;;; Have the next update look at ZONE.  Nothing is painted when its
;;; appearance is the same, unless that does not tell.
(defun mark-changed (zone)
  (if (look-known-p zone)
      (mark zone +new-zone+)
      (clim3-ext:note-changed zone)))

;;; Like MARK-CHANGED, for a change that has no influence on where the zones
;;; in ZONE are.
(defun mark-look-changed (zone)
  (if (look-known-p zone)
      (mark zone +look-changed+)
      (clim3-ext:note-changed zone)))

(defmethod clim3-ext:note-changed ((zone clim3-ext:update-mixin))
  (incf (revision zone))
  (mark zone +new-zone+)
  zone)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The parent.  A zone that leaves its parent also leaves the list, so
;;; that a list never contains more than the children that there are, even
;;; if the parent is never displayed.

;;; How many times a zone in a window has left its parent while a port was
;;; making something out of the zones.  So the port can find out whether they
;;; have stayed where they were.
(declaim (type fixnum *moves*))
(defvar *moves* 0)

;;; True while a port does that.
(defvar *moves-count-p* nil)

(defun in-window-p (zone)
  (loop for ancestor = (clim3-ext:parent zone) then (clim3-ext:parent ancestor)
	while (clim3:zone-p ancestor)
	finally (return (not (null ancestor)))))

(defun note-move (zone)
  (when (and *moves-count-p* (in-window-p zone))
    (incf *moves*)))

;;; This is for every zone, because one without marks can contain others that
;;; have a node.
(defmethod (setf clim3-ext:parent) :before (new-parent (zone clim3:zone))
  (declare (ignore new-parent))
  (note-move zone))

;;; A port must find out again whether it hears of all changes below PARENT.
;;; Nothing that is visible has to be different, so a mark is not enough.
(defun note-child-without-marks (parent)
  (when (has-marks-p parent)
    (clim3-ext:note-changed parent)))

(defmethod (setf clim3-ext:parent) :after (new-parent (zone clim3:zone))
  (unless (has-marks-p zone)
    (note-child-without-marks new-parent)))

(defun leave-parent (zone)
  (unlink-from-parent zone)
  (mark-parent zone +new-zone+))

(defmethod (setf clim3-ext:parent) :before
    (new-parent (zone clim3-ext:update-mixin))
  (declare (ignore new-parent))
  (leave-parent zone))

(defmethod (setf clim3-ext:parent) :after
    (new-parent (zone clim3-ext:update-mixin))
  (declare (ignore new-parent))
  (mark zone +new-zone+)
  (mark-parent zone +new-zone+))

;;; Detach ZONE without telling anybody.  It is about to get another parent
;;; in the same window.
(defun forget-parent (zone)
  (note-move zone)
  (leave-parent zone)
  (setf (slot-value zone '%parent) nil))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The other properties of a zone.

(defmethod (setf clim3:children) :around
    (new-children (zone clim3-ext:simple-children-mixin))
  (let* ((same-p (certainly-same-children-p new-children zone))
	 (*zone-with-same-children* (if same-p zone nil)))
    (multiple-value-prog1 (call-next-method)
      (when (and (not same-p) (typep zone 'clim3-ext:update-mixin))
	(mark zone +new-zone+)))))

(defmethod (setf clim3-ext:client) :after
    (new-client (zone clim3-ext:update-mixin))
  (declare (ignore new-client))
  (mark zone +new-zone+))

(defmethod (setf clim3-ext:scale) :after
    (new-scale (zone clim3-ext:update-mixin))
  (declare (ignore new-scale))
  (mark zone +new-zone+))

;;; The layout sets the place of every zone that it comes across, and most
;;; of them are already there.  Then nothing is written, because the garbage
;;; collector looks at everything that was modified.
(macrolet ((define-place-marks (reader slot marks)
	     (let ((internal-name (find-symbol (symbol-name reader) '#:clim3-ext)))
	       `(progn
		  (defmethod (setf ,internal-name)
		      (new-value (zone clim3:standard-zone))
		    (unless (eql new-value (slot-value zone ',slot))
		      (mark zone ,marks)
		      (setf (slot-value zone ',slot) new-value))
		    new-value)
		  (defmethod (setf ,reader) :before
		      (new-value (zone clim3:standard-zone))
		    (unless (eql new-value (,reader zone))
		      (mark zone ,marks)
		      (mark-parent zone +new-zone+)))))))
  (define-place-marks clim3:hpos %hpos +look-changed+)
  (define-place-marks clim3:vpos %vpos +look-changed+)
  (define-place-marks clim3:width %width +new-zone+)
  (define-place-marks clim3:height %height +new-zone+))

(defmethod (setf clim3-ext:depth) :after
    (new-depth (zone clim3:standard-zone))
  (declare (ignore new-depth))
  (mark-parent zone +look-changed+))

(defmethod (setf clim3:depth) :after (new-depth (zone clim3:standard-zone))
  (declare (ignore new-depth))
  (mark-parent zone +look-changed+))

;;; How many times a sprawl has been set.
(declaim (type fixnum *sprawls-set*))
(defvar *sprawls-set* 0)

;;; The look of a zone can depend on what its sprawls were computed from.
(defmethod (setf clim3:hsprawl) :after
    (new-hsprawl (zone clim3:standard-zone))
  (declare (ignore new-hsprawl))
  (incf *sprawls-set*)
  (mark zone +new-zone+)
  (mark-parent zone +layout-needed+))

(defmethod (setf clim3:vsprawl) :after
    (new-vsprawl (zone clim3:standard-zone))
  (declare (ignore new-vsprawl))
  (incf *sprawls-set*)
  (mark zone +new-zone+)
  (mark-parent zone +layout-needed+))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The slots and the class.

(defmethod reinitialize-instance :after ((zone clim3-ext:update-mixin) &key)
  (clim3-ext:note-changed zone))

;;; ZONE has had no list until now.
(defun list-changed-children (zone)
  (clim3-ext:map-over-children
   (lambda (child)
     (when (changed-p child)
       (mark child 0)))
   zone))

;;; The new class can be one without marks, and then ZONE can not have a list.
;;; Those of the zones in it stay in any case, because a port finds what has
;;; changed below them only by means of these lists.
(defmethod change-class :before
    ((zone clim3-ext:update-mixin) new-class &key)
  (note-move zone)
  (leave-parent zone)
  (unless (subtypep new-class 'clim3-ext:update-mixin)
    (note-child-without-marks (clim3-ext:parent zone))
    (take-listed-children zone)))

;;; A zone that had marks before it had a class without them can still be
;;; displayed with the revision that it had then, so it must not count from the
;;; same number again.
(defvar *first-revision* 0)

(defmethod update-instance-for-different-class :after
    (previous (current clim3-ext:update-mixin) &key)
  (unless (typep previous 'clim3-ext:update-mixin)
    (setf (revision current) (incf *first-revision* (ash 1 32)))
    (list-changed-children current))
  (clim3-ext:note-changed current)
  (mark-parent current +new-zone+))
