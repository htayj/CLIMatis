(cl:in-package #:clim3-input)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The target of the keys.
;;;
;;; The user can choose a zone with the keyboard that a gesture is then for,
;;; as if the pointer were on it.  That zone is the target of the keys.  It
;;; takes the place of the pointed zone until the pointer moves.  The zone
;;; that has the focus keeps it meanwhile.
;;;
;;; A zone that can have the focus is not a target, because the tab key
;;; goes to it.

(clim3:define-gesture :next-target (:key :down :meta))
(clim3:define-gesture :previous-target (:key :up :meta))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Hints.
;;;
;;; Hints are letters at everything that can be clicked.  The first gesture
;;; shows them at any time.  The second one is for a key that also has other
;;; meanings, and it counts only if there is no such meaning right now.

(clim3:define-gesture :hints (:key #\j :meta))
(clim3:define-gesture :hints-if-free (:key #\f))

;;; Show hints in all windows of PORT that can get input.  Return true if
;;; there is anything to click.
(defgeneric clim3-ext:show-hints (port))

(defmethod clim3-ext:show-hints (port)
  (declare (ignore port))
  nil)

;;; Return true if something else than an action is asked for.
(defgeneric clim3-ext:argument-wanted-p ()
  (:method () nil))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; What can be the target.

;;; Return true if ZONE can be the target right now, and :LATER if that is
;;; not known because nothing is asked for.  GESTURES is the value of
;;; KEY-GESTURES.
(defgeneric clim3-ext:key-target-p (zone gestures))

(defmethod clim3-ext:key-target-p (zone gestures)
  (declare (ignore zone gestures))
  nil)

;;; Return what a gesture on ZONE is about.  When that is no longer the same
;;; object, the user has to choose ZONE again.
(defgeneric clim3-ext:key-object (zone))

(defmethod clim3-ext:key-object (zone)
  zone)

;;; Return a function without parameters that does what EVENT, which is the
;;; press of a key, means for ZONE as the target, or NIL if it means nothing.
(defgeneric clim3-ext:key-action (zone event))

(defmethod clim3-ext:key-action (zone event)
  (declare (ignore zone event))
  nil)

(defun ordered-children (zone reverse-p)
  (let ((children '()))
    (clim3-ext:map-over-children (lambda (child) (push child children)) zone)
    (if reverse-p children (nreverse children))))

;;; The following functions go through a hierarchy from the start to the
;;; end, or the other way around if REVERSE-P is true.  A zone comes before
;;; the ones that it contains.

;;; Return the first target in the hierarchy with the root ZONE.  If
;;; CHILDREN is given, it is called with a zone and REVERSE-P and returns
;;; the children to look at.
(defun clim3-ext:first-key-target
    (zone gestures reverse-p &optional (children #'ordered-children))
  (labels ((itself (zone)
	     (when (eq (clim3-ext:key-target-p zone gestures) t)
	       (return-from clim3-ext:first-key-target zone)))
	   (traverse (zone)
	     (unless reverse-p
	       (itself zone))
	     (mapc #'traverse (funcall children zone reverse-p))
	     (when reverse-p
	       (itself zone))))
    (traverse zone)
    nil))

;;; Return the first target after ZONE and what is inside it, or NIL.
(defun target-after (root zone gestures reverse-p)
  (if (eq zone root)
      nil
      (let ((parent (clim3-ext:parent zone)))
	(or (loop for sibling in (rest (member zone (ordered-children
						     parent reverse-p)
					       :test #'eq))
		    thereis (clim3-ext:first-key-target
			     sibling gestures reverse-p))
	    (if (and reverse-p
		     (eq (clim3-ext:key-target-p parent gestures) t))
		parent
		(target-after root parent gestures reverse-p))))))

;;; Return the target that comes after ZONE in the hierarchy with the root
;;; ROOT.  After the last one, start again with the first one.
(defun clim3-ext:next-key-target (root zone gestures reverse-p)
  (or (if reverse-p
	  nil
	  (loop for child in (ordered-children zone nil)
		  thereis (clim3-ext:first-key-target child gestures nil)))
      (target-after root zone gestures reverse-p)
      (clim3-ext:first-key-target root gestures reverse-p)))
