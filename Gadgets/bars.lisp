(cl:in-package #:clim3-gadgets)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class BAR-CONTROL.
;;;
;;; A bar control has a bar that the user can drag along a track.  The
;;; TRACK is a zone that has the bar as its only child, and that decides
;;; where the bar is.  The point of the bar where the button was pressed
;;; stays under the pointer.
;;;
;;; The position of the bar is the distance from the start of the track
;;; to the start of the bar.  Its largest possible value is the TRAVEL.

(defclass bar-control (clim3:visit)
  ((%track :initarg :track :accessor track)
   (%orientation :initarg :orientation :reader orientation)
   ;; The distance from the start of the bar to the pointer, or NIL if
   ;; the bar is not being dragged.
   (%grab :initform nil :accessor grab)
   ;; The name of the button that the bar is dragged with.
   (%drag-button :initform nil :accessor drag-button)))

(defun size-along (zone orientation)
  (ecase orientation
    (:horizontal (clim3:width zone))
    (:vertical (clim3:height zone))))

(defun bar (control)
  (clim3:children (track control)))

(defun bar-start (control)
  (ecase (orientation control)
    (:horizontal (clim3:hpos (bar control)))
    (:vertical (clim3:vpos (bar control)))))

(defun bar-size (control)
  (size-along (bar control) (orientation control)))

(defun travel (control)
  (max 0 (- (size-along (track control) (orientation control))
	    (bar-size control))))

(defun event-distance (control event)
  (multiple-value-bind (hpos vpos) (clim3:event-position event (track control))
    (ecase (orientation control)
      (:horizontal hpos)
      (:vertical vpos))))

;;; Return true if the user can move the bar right now.
(defgeneric operable-p (control)
  (:method (control)
    (declare (ignore control))
    t))

;;; The button has been pressed on the bar, which is at POSITION.
(defgeneric start-dragging (control position))

;;; The pointer is where it would drag the bar to POSITION, which can be
;;; negative, or greater than the travel.
(defgeneric drag-bar (control position))

;;; The bar is no longer being dragged.
(defgeneric stop-dragging (control))

;;; The button has been pressed next to the bar, at DISTANCE from the
;;; start of the track.
(defgeneric press-track (control distance))

(defmethod clim3-ext:accepts-press-p ((control bar-control) event)
  (or (and (clim3:event-matches-p event :select) (operable-p control) t)
      (call-next-method)))

(defmethod clim3:handle-event
    ((control bar-control) (event clim3:button-press-event))
  (cond ((and (clim3:event-matches-p event :select) (operable-p control))
	 (setf (drag-button control) (clim3:event-button event))
	 (let* ((distance (event-distance control event))
		(start (bar-start control))
		(grab (- distance start)))
	   (cond ((< -1 grab (bar-size control))
		  (setf (grab control) grab)
		  (start-dragging control start))
		 (t
		  (press-track control distance))))
	 t)
	(t
	 (call-next-method))))

(defmethod clim3:handle-event
    ((control bar-control) (event clim3:motion-event))
  (cond ((and (not (null (grab control))) (operable-p control))
	 (drag-bar control (- (event-distance control event) (grab control)))
	 t)
	(t
	 (call-next-method))))

(defun release-bar (control)
  (unless (null (shiftf (grab control) nil))
    (stop-dragging control)))

(defmethod clim3:handle-event
    ((control bar-control) (event clim3:button-release-event))
  (when (eq (clim3:event-button event) (drag-button control))
    (release-bar control))
  t)

(defmethod clim3:handle-event
    ((control bar-control) (event clim3:capture-lost-event))
  (release-bar control)
  t)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class DRAGGABLE-SCROLLBAR.
;;;
;;; The superclass of the scrollbars of a theme.  The track is an
;;; abstract scrollbar.
;;;
;;; While the bar is being dragged, the ANCHOR is a pair of a position of
;;; the bar and the scroll position that belongs to it.  The two ends of
;;; the track belong to the two ends of the scrollee, and in between, the
;;; scroll position is interpolated.  So the bar reaches an end exactly
;;; when the scrollee does, and dragging it back to where it came from
;;; restores the scroll position.
;;;
;;; The contents can grow, shrink, or be moved by something else while the
;;; bar is being dragged.  Then the current scroll position belongs to
;;; the current position of the pointer.  That way, the view only moves
;;; as far as the pointer does, and never because the contents changed.

(defclass draggable-scrollbar (bar-control)
  ((%scroller :initarg :scroller :reader scrolled-zone)
   (%anchor :initform nil :accessor anchor)
   ;; The position that the bar was most recently dragged to.
   (%dragged-to :initform nil :accessor dragged-to)
   ;; What GEOMETRY returned after that.
   (%expected-geometry :initform nil :accessor expected-geometry)))

(defun scroll-position (control)
  (clim3-ext:scroll-position (scrolled-zone control) (orientation control)))

(defun scroll-limit (control)
  (clim3-ext:scroll-limit (scrolled-zone control) (orientation control)))

(defun geometry (control)
  (list (scroll-position control) (scroll-limit control) (travel control)))

(defun interpolate-scroll-position (position anchor limit travel)
  (destructuring-bind (anchor-position . anchor-scroll-position) anchor
    (cond ((= position anchor-position)
	   anchor-scroll-position)
	  ((>= position travel)
	   limit)
	  ((<= position 0)
	   0)
	  (t
	   (let ((middle (max 0 (min travel anchor-position)))
		 (scroll-position (min limit anchor-scroll-position)))
	     (if (< position middle)
		 (round (* scroll-position position) middle)
		 (+ scroll-position
		    (round (* (- limit scroll-position) (- position middle))
			   (- travel middle)))))))))

(defmethod start-dragging ((control draggable-scrollbar) position)
  (setf (dragged-to control) position)
  (setf (anchor control) (cons position (scroll-position control)))
  (setf (expected-geometry control) (geometry control)))

(defmethod drag-bar ((control draggable-scrollbar) position)
  (unless (equal (geometry control) (expected-geometry control))
    (start-dragging control (dragged-to control)))
  (unless (= position (dragged-to control))
    (setf (dragged-to control) position)
    (let ((scroll-position
	    (interpolate-scroll-position position (anchor control)
					 (scroll-limit control)
					 (travel control))))
      (ecase (orientation control)
	(:horizontal
	 (clim3:scroll-to (scrolled-zone control) scroll-position nil))
	(:vertical
	 (clim3:scroll-to (scrolled-zone control) nil scroll-position))))
    (setf (expected-geometry control) (geometry control))))

(defmethod stop-dragging ((control draggable-scrollbar))
  nil)

(defmethod press-track ((control draggable-scrollbar) distance)
  (clim3:scroll-by-units (scrolled-zone control) (orientation control) :page
			 (if (< distance (bar-start control)) -1 1)))

(defmethod clim3:handle-event
    ((control draggable-scrollbar) (event clim3:scroll-event))
  (or (clim3:handle-event (scrolled-zone control) event)
      (call-next-method)))
