(cl:in-package #:clim3-input)

(defparameter clim3-ext:*command-table* nil)

;;; While this is true, a command that is in the command table counts as
;;; active even if it is not enabled.  This is for showing what could be done
;;; at some other time.
(defvar clim3-ext:*disabled-commands-count-p* nil)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic functions HIGHLIGHT and UNHIGHLIGHT.
;;;
;;; HIGHLIGHT is called when ZONE becomes the zone that a click is for,
;;; and UNHIGHLIGHT when it stops being that zone.  They are also called
;;; by the methods of the class HIGHLIGHT.  Client code supplies the
;;; methods.

(defgeneric clim3:highlight (zone))

(defgeneric clim3:unhighlight (zone))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function SENSITIVE-P.
;;;
;;; Return true if clicking on ZONE does something right now.  This
;;; depends on the input context and on the command table, so it is asked
;;; for each time that it matters, and never remembered.
;;;
;;; At most one of the zones that contain the pointer is highlighted.  See
;;; FIND-SENSITIVE-ZONE.

(defgeneric clim3:sensitive-p (zone))

(defmethod clim3:sensitive-p (zone)
  (declare (ignore zone))
  nil)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The pointed zone.
;;;
;;; The pointed zone is the zone that is highlighted, that the
;;; documentation of the pointer is about, and that does something when a
;;; button is pressed.  Other zones can also accept a press, provided
;;; that they are not presentations.  If such a zone is inside another
;;; one, then the gestures that it accepts are not for the outer one.
;;;
;;; Usually, the pointed zone is the innermost sensitive one, or none if
;;; no gesture is left for it.  However, a presentation can be good for
;;; an outer request only, while one around it is good for an inner
;;; request.  Therefore, among presentations the request comes first.
;;; A sensitive zone that is not such a presentation, for instance a
;;; button, is a boundary: a presentation inside it is not compared to
;;; one outside.

;;; While a press is offered to the zones, the zone that is pointed at.
;;; A presentation accepts a press only if it is this zone.
(defvar clim3-ext:*pointed-zone* nil)

;;; ZONE is sensitive, and GESTURES is as for PRESS-GESTURES.  Return NIL
;;; if none of the gestures does anything to ZONE.  Otherwise, return T
;;; if ZONE is a boundary, and the position in the input context of the
;;; request that it is for if it is not.
(defgeneric clim3-ext:request-rank (zone gestures))

(defmethod clim3-ext:request-rank (zone gestures)
  (loop for (nil . event) in gestures
	  thereis (and (clim3-ext:accepts-press-p zone event) t)))

;;; Gestures reserved by a container, and a short note for the pointer.
;;; Predictions, documentation and actual presses must agree, even for
;;; a translator whose gesture is T.
(defgeneric reserved-gestures (zone)
  (:method (zone) (declare (ignore zone)) nil))

(defun reserved-press-p (zone event)
  (loop for name in (reserved-gestures zone)
	  thereis (clim3:event-matches-p event name)))

(defun offered-gestures (zone gestures)
  (let ((names (reserved-gestures zone)))
    (if (null names)
	gestures
	(remove-if (lambda (gesture)
		     (some (lambda (name) (clim3:event-matches-p (cdr gesture) name)) names))
		   gestures))))

;;; Return the pointed zone if the pointer is in ZONES, which are in order
;;; from the innermost one to the outermost one, or NIL if there is none.
;;; The second value contains the elements of GESTURES that no zone
;;; inside the pointed zone accepts, or no zone at all if there is no
;;; pointed zone.  This function does not have side effects.
(defun clim3-ext:find-sensitive-zone
    (zones &optional (gestures (clim3-ext:press-gestures)))
  (let ((clim3-ext:*pointed-zone* nil)
	(best nil)
	(best-rank nil)
	(best-gestures '())
	(remaining gestures))
    (loop for zone in zones
	  do (when (and (typep zone 'clim3:visit) (clim3:sensitive-p zone))
	       (when (and (not (null best))
			  (eq (clim3-ext:request-rank zone gestures) t))
		 (return))
	       (let* ((offered (offered-gestures zone remaining))
		      (rank (clim3-ext:request-rank zone offered)))
		 (when (and (not (null rank))
			    (or (null best) (< rank best-rank)))
		   (setf best zone
			 best-rank rank
			 best-gestures offered)
		   (when (eq rank t)
		     (return)))))
	     (setf remaining
		   (remove-if (lambda (gesture)
				(clim3-ext:accepts-press-p zone (cdr gesture)))
			      remaining)))
    (values best (if (null best) remaining best-gestures))))

;;; The port calls this function each time the pointer or the zones might
;;; have changed.  ZONES and the other two arguments are the argument and
;;; the values of FIND-SENSITIVE-ZONE.  ZONES is empty if the pointer is
;;; not in the window.
(defgeneric clim3-ext:note-sensitive-zone (zones zone gestures))

(defmethod clim3-ext:note-sensitive-zone (zones zone gestures)
  (declare (ignore zones zone gestures))
  nil)
