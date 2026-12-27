(cl:in-package #:clim3-layout)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The place at the top of a view.
;;;
;;; When text is broken into lines for another width, everything in it
;;; moves.  A place says what is at some vertical position in a way that
;;; does not depend on the width: a zone, and maybe an index in it, such
;;; as the one of the first character of a line.

;;; Return what is at VPOS in ZONE: a child, or an index that PART-EXTENT
;;; understands, or NIL if it is ZONE as a whole.  The children of ZONE have
;;; their layouts.
(defgeneric part-at (zone vpos))

;;; Return the vertical position in ZONE of what has the index INDEX, and
;;; its height, or NIL if that part is no longer there.
(defgeneric part-extent (zone index))

(defmethod part-extent (zone (index null))
  (values 0 (clim3:height zone)))

;;; Of children side by side, one that is broken into lines is better.  In
;;; a space between two children, it is the one above.
(defmethod part-at (zone vpos)
  (let ((inside nil)
	(above nil))
    (clim3-ext:map-over-children
     (lambda (child)
       (let ((top (clim3:vpos child)))
	 (when (<= top vpos)
	   (when (or (null above) (> top (clim3:vpos above)))
	     (setf above child))
	   (when (and (< vpos (+ top (clim3:height child)))
		      (or (null inside)
			  (and (not (clim3-ext:height-depends-on-width-p
				     inside))
			       (clim3-ext:height-depends-on-width-p child))))
	     (setf inside child)))))
     zone)
    (or inside above)))

;;; Return true if ZONE has had a layout in which there was something to see.
(defun laid-out-p (zone)
  (let ((width (clim3:width zone)))
    (not (or (null width) (zerop width)))))

;;; DISTANCE is the distance from the top of what the place is to the top of
;;; the view, and HEIGHT is how high that was then.  VIEW-HEIGHT is the height
;;; of the view at the last layout.
(defstruct (place (:constructor make-place (zone index distance height)))
  zone index distance height view-height)

(defun has-children-p (zone)
  (clim3-ext:map-over-children
   (lambda (child)
     (declare (ignore child))
     (return-from has-children-p t))
   zone)
  nil)

(defun find-place (zone vpos)
  (loop
    (when (has-children-p zone)
      (clim3-ext:impose-child-layouts zone))
    (let ((part (part-at zone vpos)))
      (unless (clim3:zone-p part)
	(return (multiple-value-bind (top height) (part-extent zone part)
		  (make-place zone part (- vpos top) height))))
      (setf vpos (- (/ vpos (clim3-ext:child-scale zone)) (clim3:vpos part))
	    zone part))))

;;; Return the vertical position of PLACE in ANCESTOR, which has a size, or NIL
;;; if it is not there any more.  With a scale in between, it is rounded so that
;;; nothing above the place is visible, unless nothing of the place would be.
(defun place-position (place ancestor)
  (let ((path (loop for zone = (place-zone place) then (clim3-ext:parent zone)
		    while (clim3:zone-p zone)
		    collect zone
		    until (eq zone ancestor))))
    (when (eq (first (last path)) ancestor)
      (mapc #'clim3-ext:impose-child-layouts (reverse (rest path)))
      (multiple-value-bind (top height)
	  (part-extent (place-zone place) (place-index place))
	(when (null top) (return-from place-position nil))
	(let* ((distance (place-distance place))
	       (beyond (- distance (place-height place)))
	       (inside-p (minusp beyond))
	       (start (+ top (cond ((not inside-p) (+ height beyond))
				   ((< distance height) distance)
				   (t (max 0 (1- height))))))
	       (end (if inside-p (+ top height) (1+ start))))
	  (loop for (child parent) on path
		until (null parent)
		do (let ((scale (clim3-ext:child-scale parent)))
		     (setf start (* scale (+ start (clim3:vpos child)))
			   end (* scale (+ end (clim3:vpos child))))))
	  (values (if (< (ceiling start) end)
		      (ceiling start)
		      (floor start))))))))

;;; Call THUNK, which moves the view of ZONE because something above it goes
;;; away.  What the user sees stays, and so does the place.
(defgeneric call-keeping-place (zone thunk))

(defmethod call-keeping-place (zone thunk)
  (declare (ignore zone))
  (funcall thunk))

;;; Return the place at the top of the view of ZONE, whose child CHILD still
;;; has its old width, or NIL if the view is at the start.  OLD-PLACE is what
;;; the last call has returned if the user has not moved the view since then.
;;; It is used again if it is where the last layout has put it, so that the
;;; view does not creep.
;;;
;;; Lines can have been added and deleted since the last layout, so CHILD is
;;; laid out again.
(defun place-to-keep (child old-place)
  (let ((width (clim3:width child))
	(view-position (- (clim3:vpos child)))
	(top (shiftf (unrounded-top (clim3-ext:parent child)) nil)))
    (clim3-ext:impose-size child width (height-for-width child width))
    (let ((position (if (null old-place)
			nil
			(place-position old-place child))))
      (cond ((and (not (null position))
		  (= view-position
		     (- (limit-position (- position)
					(clim3:height child)
					(place-view-height old-place)))))
	     old-place)
	    ((plusp view-position)
	     ;; Rounding up after a trim can cross into the following line.
	     (find-place child (if (and top (= (ceiling top) view-position))
				   top view-position)))
	    (t
	     nil)))))
