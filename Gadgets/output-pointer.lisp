(cl:in-package #:clim3-gadgets)

;;; A press normally has its usual meaning on a presentation.  Reserve
;;; only the explicit marking gesture, and only inside a selection surface.
(defun output-reservations (zone)
  (let ((surface (enclosing-output-surface zone)))
    (when surface
      (if (select-next-p surface)
	  (values '(:select :extend-selection) "Mark text")
	  (values '(:extend-selection) "Shift-1 marks text")))))

(defmethod clim3-input::reserved-gestures ((zone clim3-ext:presented-line))
  (output-reservations zone))

(defmethod clim3-input::reserved-gestures ((zone clim3-presentation::presented-block))
  (output-reservations zone))

(defmethod clim3:cursor ((surface output-surface)) :text)

(defun output-presentation-cursor (zone)
  (let ((surface (enclosing-output-surface zone)))
    (when (and surface (not (select-next-p surface)) (clim3:sensitive-p zone))
      :pointer)))

(defmethod clim3:cursor ((zone clim3-ext:presented-line))
  (or (output-presentation-cursor zone) (call-next-method)))

(defmethod clim3:cursor ((zone clim3-presentation::presented-block))
  (or (output-presentation-cursor zone) (call-next-method)))

;;; The wash covers the document, but the pointer is on what is in the
;;; document.
(defun below-pointer-p (child)
  (not (typep child 'output-wash)))

(defmethod clim3-ext:map-over-children-at-position
    (function (surface output-surface) hpos vpos)
  (call-next-method (lambda (child hpos vpos)
		      (when (below-pointer-p child)
			(funcall function child hpos vpos)))
		    surface hpos vpos))

(defun clamp-output-hit (position low high)
  (max low (min position (1- high))))

(defun output-pointer-bounds (surface event unit)
  (let ((output (document-of surface)))
    (multiple-value-bind (x y) (clim3:event-position event output)
      (multiple-value-bind (gap char)
	  (multiple-value-bind (left top right bottom) (output-view surface)
	    (clim3-text::output-hit output (clamp-output-hit x left right)
				    (clamp-output-hit y top bottom) (output-edge-cache surface)))
	(if (or (null gap) (eq unit :character))
	    (values gap gap)
	    (let ((at (cond (char char)
			    ((and (eq unit :word) (clim3-text::output-place-upstream-p gap)
				  (plusp (clim3-text::output-place-index gap)))
			     (clim3-text::move-output-place output gap -1))
			    (t gap))))
	      (clim3-text::output-unit-bounds output at unit)))))))

(defun extend-output-drag (surface drag event)
  (multiple-value-bind (left right)
      (output-pointer-bounds surface event (output-drag-unit drag))
    (when left
      (let ((start (output-drag-start drag)) (end (output-drag-end drag)))
	(if (clim3-text::output-place< left start)
	    (setf (output-anchor surface) end (output-point surface) left)
	    (setf (output-anchor surface) start
		  (output-point surface) (if (clim3-text::output-place< right end) end right)))
	(output-changed surface)))))

(defun output-overshoot (position low high)
  (- position (clamp-output-hit position low high)))

(defun output-scroll-view (surface axis distance)
  (unless (zerop distance)
    (loop for zone = (clim3-ext:parent surface) then (clim3-ext:parent zone)
	  while (clim3:zone-p zone)
	  when (and (typep zone 'clim3-ext:scroll-mixin)
		    (clim3-layout::room-p zone axis distance))
	    return zone)))

;;; At the edge, five lines per second.  Reach three views per second
;;; a quarter of a view outside.  Never catch up by skipping a whole view.
(defun output-scroll-amount (distance line size seconds fraction)
  (let* ((fast (* 3 size)) (slow (min fast (* 5 line)))
	 (part (min 1 (/ (max 0 (1- (abs distance))) (max 1 (/ size 4)))))
	 (speed (+ slow (* part (- fast slow))))
	 (direction (signum distance))
	 (carry (if (= direction (signum fraction)) fraction 0)))
    (truncate (+ carry (* direction (min size (* speed seconds)))))))

(defun scroll-output-axis (surface axis distance seconds)
  (let ((view (output-scroll-view surface axis distance))
	(drag (output-tracking surface)))
    (when seconds
      (let ((horizontal-p (eq axis :horizontal)))
	(multiple-value-bind (amount fraction)
	    (if view
		(output-scroll-amount distance (clim3:scroll-step (clim3:children view) axis :line)
				      (clim3-layout::view-size view axis) seconds
				      (if horizontal-p (output-drag-horizontal-remainder drag)
					  (output-drag-vertical-remainder drag)))
		(values 0 0))
	  (if horizontal-p (setf (output-drag-horizontal-remainder drag) fraction)
	      (setf (output-drag-vertical-remainder drag) fraction))
	  (unless (zerop amount) (clim3-layout::scroll-along view axis amount)))))
    view))

(defun output-outside-p (surface event seconds)
  (multiple-value-bind (x y) (clim3:event-position event surface)
    (multiple-value-bind (left top right bottom) (output-view surface)
      (let ((h (scroll-output-axis surface :horizontal (output-overshoot x left right) seconds))
	    (v (scroll-output-axis surface :vertical (output-overshoot y top bottom) seconds)))
	(or h v)))))

;;; Keep the event in window coordinates.  An old tick cannot act on a
;;; later excursion, even within the same drag.
(defun track-output-position (surface drag event)
  (setf (output-drag-event drag) event)
  (extend-output-drag surface drag event)
  (cond ((not (output-outside-p surface event nil)) (stop-output-timer drag))
	((not (output-drag-timer drag))
	 (let ((tag (list :output-scroll)))
	   (setf (output-drag-tag drag) tag
		 (output-drag-last-tick drag) (get-internal-real-time)
		 (output-drag-timer drag) (clim3:schedule surface 1/60 :tag tag :repeat 1/60))))))

(defmethod clim3:handle-event ((surface output-surface) (event clim3:timer-event))
  (let ((drag (output-tracking surface)))
    (when (and (output-drag-p drag) (output-drag-timer drag)
	       (eq (clim3:event-tag event) (output-drag-tag drag)))
      (let ((pointer (output-drag-event drag)) (now (clim3:event-timestamp event)))
	(when (> now (output-drag-last-tick drag))
	  (output-outside-p surface pointer
			    (/ (- now (output-drag-last-tick drag)) internal-time-units-per-second))
	  (setf (output-drag-last-tick drag) now)
	  (track-output-position surface drag pointer)))
      t)))

(defmethod clim3:handle-event ((surface output-surface) (event clim3:scroll-event))
  (let ((drag (output-tracking surface)))
    (cond ((output-drag-p drag)
	   (flet ((wheel (axis lines)
		    (let ((view (output-scroll-view surface axis lines)))
		      (when view (clim3-layout::turn-wheel view axis lines)))))
	     (wheel :horizontal (* clim3-layout::*horizontal-wheel-lines* (clim3:event-dx event)))
	     (wheel :vertical (* clim3-layout::*vertical-wheel-lines* (clim3:event-dy event))))
	   (track-output-position surface drag event) t)
	  (drag t)
	  (t (call-next-method)))))

;;; A request with no interactor is shared by the input context.  An
;;; interactor binds the window in which it asks its question, or a function
;;; that returns it, because the question can move.
(defvar *question-window* nil)

(defun question-window ()
  (if (functionp *question-window*)
      (funcall *question-window*)
      *question-window*))

(defun keep-input-focus-p (surface)
  (let* ((root (clim3-ext:root-zone surface)) (focus (clim3:focused-zone root))
	 (request (clim3-ext:current-request)))
    (or (typep focus 'text-control) (and focus (clim3:accepts-text-p focus))
	(and request (not (typep (clim3:input-context-type request) 'clim3:command-type))
	     (member (question-window) (list nil root) :test #'eq)))))

(defun begin-output-drag (surface event)
  (let* ((unit (case (clim3:event-click-count event) (1 :character) (2 :word) (t :line)))
	 (anchor (and (eq unit :character) (clim3:event-matches-p event :extend-selection)
		      (or (output-anchor surface) (output-point surface)))))
    (multiple-value-bind (left right) (output-pointer-bounds surface event unit)
      (when left
	(let ((drag (make-output-drag
		     :button (clim3:event-button event) :unit unit
		     :start (or anchor left) :end (or anchor right)
		     :previous-anchor (output-anchor surface)
		     :previous-point (output-point surface))))
	  (when (clim3-ext:capture-pointer (clim3-ext:client surface) surface surface)
	    (setf (output-tracking surface) drag (select-next-p surface) nil
		  (output-goal-x surface) nil (output-marking-p surface) nil)
	    (unless (keep-input-focus-p surface) (clim3:focus surface))
	    (when (eq drag (output-tracking surface))
	      (extend-output-drag surface drag event))))))))

(defmethod clim3-ext:accepts-press-p ((surface output-surface) event)
  (or (selecting-gesture-p event) (call-next-method)))

(defmethod clim3:handle-event ((surface output-surface) (event clim3:button-press-event))
  (cond ((output-tracking surface) t)
	((selecting-gesture-p event) (begin-output-drag surface event) t)
	(t (call-next-method))))

(defmethod clim3:handle-event ((surface output-surface) (event clim3:motion-event))
  (let ((drag (output-tracking surface)))
    (when (output-drag-p drag)
      (track-output-position surface drag event)
      t)))

(defmethod clim3:handle-event ((surface output-surface) (event clim3:button-release-event))
  (let ((drag (output-tracking surface)))
    (when (and (output-drag-p drag) (eq (clim3:event-button event) (output-drag-button drag)))
      (extend-output-drag surface drag event)
      (setf (output-tracking surface) :released)
      (remember-output surface)
      (publish-output-selection surface)
      t)))

;;; The port sends CAPTURE-LOST after normal release too.  A second
;;; button can keep capture alive, but cannot commit the selection again.
(defmethod clim3:handle-event ((surface output-surface) (event clim3:capture-lost-event))
  (let ((drag (shiftf (output-tracking surface) nil)))
    (when (output-drag-p drag)
      (setf (output-anchor surface) (output-drag-previous-anchor drag)
	    (output-point surface) (output-drag-previous-point drag))
      (output-changed surface))))
