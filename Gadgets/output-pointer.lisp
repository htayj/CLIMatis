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

(defun output-pointer-bounds (surface event unit)
  (let ((output (document-of surface)))
    (multiple-value-bind (x y) (clim3:event-position event output)
      (multiple-value-bind (gap char)
	  (clim3-text::output-hit output x y (output-edge-cache surface))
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
	    (clim3:focus surface)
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
      (extend-output-drag surface drag event)
      t)))

(defmethod clim3:handle-event ((surface output-surface) (event clim3:button-release-event))
  (let ((drag (output-tracking surface)))
    (when (and (output-drag-p drag) (eq (clim3:event-button event) (output-drag-button drag)))
      (extend-output-drag surface drag event)
      (setf (output-tracking surface) :released)
      t)))

;;; The port sends CAPTURE-LOST after normal release too.  A second
;;; button can keep capture alive, but cannot commit the selection again.
(defmethod clim3:handle-event ((surface output-surface) (event clim3:capture-lost-event))
  (let ((drag (shiftf (output-tracking surface) nil)))
    (when (output-drag-p drag)
      (setf (output-anchor surface) (output-drag-previous-anchor drag)
	    (output-point surface) (output-drag-previous-point drag))
      (output-changed surface))))
