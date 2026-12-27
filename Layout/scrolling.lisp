(cl:in-package #:clim3-layout)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Function ENSURE-LAYOUT-VALID.
;;;
;;; Lay out every zone that contains ZONE, outermost zone first, and
;;; then ZONE itself, so that the size of ZONE and the positions and
;;; the sizes of its children are the final ones.  A zone whose layout
;;; depends on some zone elsewhere in the hierarchy calls this function,
;;; because the other zone might be laid out later.  It must not be
;;; called for a zone that contains the caller.

(defun clim3-ext:ensure-layout-valid (zone)
  (let ((zones (list zone)))
    (loop for parent = (clim3-ext:parent zone) then (clim3-ext:parent parent)
	  while (clim3:zone-p parent)
	  do (push parent zones))
    (loop for zone in zones
	  do (when (typep zone 'clim3-ext:compound-mixin)
	       (clim3-port:with-root (zone)
		 (clim3-ext:impose-child-layouts zone))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Moving the view of a scroll zone.
;;;
;;; The child of a scroll zone is called the SCROLLEE.  The SCROLL
;;; POSITION in some dimension is the distance from the start of the
;;; scrollee to the start of the view, so that it is never negative.
;;; ORIENTATION is :HORIZONTAL or :VERTICAL.

(defun view-size (zone orientation)
  (ecase orientation
    (:horizontal (clim3:width zone))
    (:vertical (clim3:height zone))))

(defun scrollee-position (scrollee orientation)
  (ecase orientation
    (:horizontal (clim3:hpos scrollee))
    (:vertical (clim3:vpos scrollee))))

(defun clim3-ext:scroll-position (zone orientation)
  (let ((scrollee (clim3:children zone)))
    (if (null scrollee)
	0
	(max 0 (- (scrollee-position scrollee orientation))))))

;;; The width at which to measure the height of the scrollee when the view
;;; is WIDTH pixels wide.  Some views fill even when they can scroll.
(defgeneric scrollee-width (zone width natural-width))

(defmethod scrollee-width (zone width natural-width)
  (if (clim3-ext:scrollable-p zone :horizontal) natural-width width))

;;; Return the size needed by SCROLLEE.  It is up to date even if SCROLLEE
;;; has changed since the last layout.
(defun scrollee-size (zone scrollee orientation)
  (clim3-ext:ensure-hsprawl-valid scrollee)
  (let ((natural-width (clim3-sprawl:size (clim3:hsprawl scrollee))))
    (ecase orientation
      (:horizontal
       natural-width)
      (:vertical
       (height-for-width scrollee
			 (scrollee-width zone (clim3:width zone) natural-width))))))

;;; Return the largest possible scroll position.
(defun clim3-ext:scroll-limit (zone orientation)
  (let ((scrollee (clim3:children zone)))
    (if (or (null scrollee) (not (clim3-ext:scrollable-p zone orientation)))
	0
	(max 0 (- (scrollee-size zone scrollee orientation)
		  (view-size zone orientation))))))

;;; Move the view of the scroll zone ZONE so that the scroll position is
;;; HPOS, VPOS, or as close to it as possible.  Either one can be NIL,
;;; which means that the view does not move in that dimension.  Return
;;; true if the view has moved.
(defgeneric clim3:scroll-to (zone hpos vpos))

(defmethod clim3:scroll-to ((zone clim3-ext:scroll-mixin) hpos vpos)
  (let ((scrollee (clim3:children zone))
	(moved-p nil))
    (flet ((new-position (position orientation)
	     (let ((old-position (clim3-ext:scroll-position zone orientation))
		   ;; The size of a zone that is not connected is not
		   ;; known.  The layout then limits the position.
		   (position (if (null (clim3-ext:client zone))
				 (max 0 position)
				 (max 0 (min position
					     (clim3-ext:scroll-limit
					      zone orientation))))))
	       (unless (= position old-position)
		 (setf moved-p t))
	       (- position))))
      (unless (null scrollee)
	(when (and (not (null hpos)) (clim3-ext:scrollable-p zone :horizontal))
	  (setf (clim3:hpos scrollee) (new-position hpos :horizontal)))
	(when (and (not (null vpos)) (clim3-ext:scrollable-p zone :vertical))
	  (setf (clim3:vpos scrollee) (new-position vpos :vertical)))))
    moved-p))

;;; Show what is DH pixels further to the right and DV pixels further
;;; down.  Either distance can be negative.  Return true if the view has
;;; moved.
(defgeneric clim3:scroll-by (zone dh dv))

(defmethod clim3:scroll-by ((zone clim3-ext:scroll-mixin) dh dv)
  (flet ((new-position (distance orientation)
	   (if (zerop distance)
	       nil
	       (+ (clim3-ext:scroll-position zone orientation) distance))))
    (clim3:scroll-to zone
		     (new-position dh :horizontal)
		     (new-position dv :vertical))))

;;; The distance in pixels that a line stands for unless client code
;;; says otherwise.
(defparameter *line-size* 20)

;;; Return the distance in pixels that UNIT, which is :LINE or :PAGE,
;;; stands for when SCROLLEE is the child of a scroll zone.  Client code
;;; can supply methods for its own classes of zones.
(defgeneric clim3:scroll-step (scrollee orientation unit))

(defmethod clim3:scroll-step (scrollee orientation (unit (eql :line)))
  (declare (ignore scrollee orientation))
  *line-size*)

;;; One line of the old page remains visible.
(defmethod clim3:scroll-step (scrollee orientation (unit (eql :page)))
  (let ((line (clim3:scroll-step scrollee orientation :line)))
    (max line (- (view-size (clim3-ext:parent scrollee) orientation) line))))

(defun scroll-along (zone orientation distance)
  (ecase orientation
    (:horizontal (clim3:scroll-by zone distance 0))
    (:vertical (clim3:scroll-by zone 0 distance))))

;;; Move the view by COUNT times UNIT, forward if COUNT is positive.
;;; Return true if the view has moved.
(defun clim3:scroll-by-units (zone orientation unit count)
  (let ((scrollee (clim3:children zone)))
    (if (null scrollee)
	nil
	(scroll-along zone orientation
		      (round (* count (clim3:scroll-step
				       scrollee orientation unit)))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Function SCROLL-INTO-VIEW.
;;;
;;; Move the views of the scroll zones that contain ZONE no further than
;;; it takes to make ZONE visible.  If ZONE is larger than the view, its
;;; start is shown.  Return true if some view has moved.

;;; Return the distance that the view must move by, given the POSITION
;;; relative to the view and the SIZE of what is to be shown.  If PARTLY-P is
;;; true, a part of something that is larger than the view is enough.
(defun distance-into-view (position size view-size partly-p)
  (cond ((and partly-p (> size view-size)
	      (< position view-size) (plusp (+ position size)))
	 0)
	((or (minusp position) (> size view-size))
	 position)
	((> (+ position size) view-size)
	 (- (+ position size) view-size))
	(t
	 0)))

(defun scroll-dimension-into-view (zone orientation position size partly-p)
  (let ((distance (distance-into-view position size
				      (view-size zone orientation) partly-p))
	(old-position (clim3-ext:scroll-position zone orientation)))
    (unless (zerop distance)
      (let ((new-position (+ old-position distance)))
	(ecase orientation
	  (:horizontal (clim3:scroll-to zone new-position nil))
	  (:vertical (clim3:scroll-to zone nil new-position)))))
    (- (clim3-ext:scroll-position zone orientation) old-position)))

;;; Return the position and the size of the part that is in the view.
(defun visible-part (position size view-size)
  (let ((start (max 0 (min view-size position)))
	(end (max 0 (min view-size (+ position size)))))
    (values start (- end start))))

;;; Return the position and the size of the units that contain an area, when
;;; SCALE of them make one of the units that POSITION and SIZE are in.
(defun covering-part (position size scale)
  (let ((start (floor (* scale position))))
    (values start (- (ceiling (* scale (+ position size))) start))))

;;; Do the same for an area of ZONE, the layout of which is valid.
(defun clim3-ext:scroll-area-into-view (zone hpos vpos width height
					&key partly-p)
  (let ((moved-p nil))
    (loop for child = zone then parent
	  for parent = (clim3-ext:parent child)
	  while (clim3:zone-p parent)
	  do (incf hpos (clim3:hpos child))
	     (incf vpos (clim3:vpos child))
	     (let ((scale (clim3-ext:child-scale parent)))
	       (setf (values hpos width) (covering-part hpos width scale)
		     (values vpos height) (covering-part vpos height scale)))
	     (when (typep parent 'clim3-ext:scroll-mixin)
	       (let ((dh (scroll-dimension-into-view
			  parent :horizontal hpos width partly-p))
		     (dv (scroll-dimension-into-view
			  parent :vertical vpos height partly-p)))
		 (unless (and (zerop dh) (zerop dv))
		   (setf moved-p t))
		 (setf (values hpos width)
		       (visible-part (- hpos dh) width (clim3:width parent)))
		 (setf (values vpos height)
		       (visible-part (- vpos dv) height
				     (clim3:height parent))))))
    moved-p))

(defun clim3:scroll-into-view (zone)
  (let ((container (clim3-ext:parent zone)))
    (when (clim3:zone-p container)
      (clim3-ext:ensure-layout-valid container)))
  (clim3-ext:scroll-area-into-view
   zone 0 0 (clim3:width zone) (clim3:height zone)))

(defmethod clim3-ext:show-focus ((zone clim3:focusable))
  (clim3:scroll-into-view zone)
  (clim3-ext:show-focus-area zone))

(defun inside-scroll-zone-p (zone)
  (loop for parent = (clim3-ext:parent zone) then (clim3-ext:parent parent)
	while (clim3:zone-p parent)
	  thereis (typep parent 'clim3-ext:scroll-mixin)))

;;; This happens for each key, so the layout is left alone if no view can
;;; move.
(defmethod clim3-ext:show-focus-area :around ((zone clim3:focusable))
  (when (inside-scroll-zone-p zone)
    (clim3-ext:ensure-layout-valid zone)
    (clim3-ext:with-scale-of (zone)
      (call-next-method))))

(defmethod clim3-ext:show-focus-area ((zone clim3:focusable))
  (clim3-ext:scroll-area-into-view
   zone 0 0 (clim3:width zone) (clim3:height zone) :partly-p t))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Function KEEP-VIEW.
;;;
;;; The first HEIGHT units of ZONE are about to be deleted.  Move the view of
;;; the innermost zone around ZONE that scrolls vertically, so that what is
;;; visible stays where it is.  Nothing is moved if the view is above what is
;;; deleted, or if it is at the end; see AT-END-P.  All of this is about the
;;; last layout, so nothing is laid out.
;;;
;;; When there is a scale in between, the distance may not be an integer.
;;; REMAINDER is what the last call for ZONE has returned, or 0.

(defun move-view-back (zone scrollee top height remainder)
  (let* ((position (- (clim3:vpos scrollee)))
	 (hidden-height (min height (- position top))))
    (if (or (not (plusp hidden-height))
	    (at-end-p scrollee (clim3:height zone)))
	0
	(multiple-value-bind (distance remainder)
	    (floor (+ hidden-height remainder))
	  (call-keeping-place
	   zone
	   (lambda ()
	     (setf (clim3:vpos scrollee) (- (max 0 (- position distance))))))
	  (when (and (typep zone 'clim3:vscroll) (plusp remainder))
	    (setf (unrounded-top zone) (- position distance remainder)))
	  remainder))))

(defun keep-view (zone height remainder)
  (loop with top = 0
	for child = zone then parent
	for parent = (clim3-ext:parent child)
	while (and (clim3:zone-p parent)
		   (not (null (clim3:height child)))
		   (not (null (clim3:height parent))))
	do (when (and (typep parent 'clim3-ext:scroll-mixin)
		      (clim3-ext:scrollable-p parent :vertical))
	     (return (move-view-back parent child top height remainder)))
	   (let ((scale (clim3-ext:child-scale parent)))
	     (setf top (* scale (+ top (clim3:vpos child)))
		   height (* scale height)))
	finally (return 0)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The wheel.
;;;
;;; An event of the wheel is handled by the innermost scroll zone that
;;; can still move in the direction of the event.  This does not involve
;;; any command, so it also works while a command waits for an argument.
;;;
;;; Together with the shift key, the wheel only moves the view sideways.
;;; Some window systems have already turned such an event around, so the
;;; larger one of its distances counts.

;;; The number of lines that one step of the wheel stands for.
(defparameter *vertical-wheel-lines* 3)

(defparameter *horizontal-wheel-lines* 2)

;;; Return true if there is anything to show in the direction that
;;; DISTANCE has the sign of.
(defun room-p (zone orientation distance)
  (let ((position (clim3-ext:scroll-position zone orientation)))
    (cond ((plusp distance)
	   (< position (clim3-ext:scroll-limit zone orientation)))
	  ((minusp distance)
	   (and (clim3-ext:scrollable-p zone orientation) (plusp position)))
	  (t
	   nil))))

;;; Return true if the event has been handled.  A distance of less than
;;; a pixel is remembered until the next event.
(defun turn-wheel (zone orientation lines)
  (cond ((room-p zone orientation lines)
	 (multiple-value-bind (distance remainder)
	     (truncate (+ (wheel-remainder zone orientation)
			  (* lines (clim3:scroll-step (clim3:children zone)
						      orientation :line))))
	   (setf (wheel-remainder zone orientation) remainder)
	   (unless (zerop distance)
	     (scroll-along zone orientation distance))
	   t))
	(t
	 (unless (zerop lines)
	   (setf (wheel-remainder zone orientation) 0))
	 nil)))

;;; Return the number of steps to the right and the number of steps down.
(defun wheel-steps (event)
  (let ((dx (clim3:event-dx event))
	(dy (clim3:event-dy event)))
    (cond ((not (member :shift (clim3:event-modifiers event)))
	   (values dx dy))
	  ((> (abs dy) (abs dx))
	   (values dy 0))
	  (t
	   (values dx 0)))))

(defmethod clim3:handle-event
    ((zone clim3-ext:scroll-mixin) (event clim3:scroll-event))
  (multiple-value-bind (dx dy) (wheel-steps event)
    (let ((horizontal-p (turn-wheel zone :horizontal
				    (* *horizontal-wheel-lines* dx)))
	  (vertical-p (turn-wheel zone :vertical
				  (* *vertical-wheel-lines* dy))))
      (or horizontal-p vertical-p (call-next-method)))))
