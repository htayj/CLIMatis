(cl:in-package #:clim3-gadgets)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class SLIDER.
;;;
;;; The value of a slider is a real number between two others.  It is
;;; larger to the right, or at the top if the slider is vertical.
;;;
;;; If the slider has a step, then the values that the user can choose are
;;; MIN + K * STEP where K is a non-negative integer.  The value is
;;; computed from the numbers given by the client and not from pixels, so
;;; it is exact if they are.

(defclass slider (decorated bar-control value-gadget focus-mixin
		  highlight-mixin)
  ((%themed-p :initform nil :initarg :themed-p :reader themed-slider-p)
   (%parts :initarg :parts :initform (clim3:wrap) :reader parts-holder)
   (%min-value :initarg :min :reader min-value)
   (%max-value :initarg :max :reader max-value)
   (%value-step :initarg :step :reader value-step)
   ;; The value before the user started dragging, and the position of the
   ;; bar at that time or NIL.
   (%value-before :initform nil :accessor value-before)
   ;; The value that dragging has given the slider most recently.
   (%dragged-value :initform nil :accessor dragged-value)
   ;; The value that the slider gets back if the client is not told about
   ;; the one that dragging has given it.
   (%client-value :initform nil :accessor client-value)
   (%position-before :initform nil :accessor position-before)
   ;; NIL, or a function that returns a string for a value, and the zone that
   ;; contains the text.
   (%value-text :initform nil :initarg :value-text :accessor value-text)
   (%value-wrap :initform nil :accessor value-wrap)))

;;; Return the bar, the zone behind it, and the size of both across the
;;; track.  A theme has a method for its own subclass of SLIDER.
(defgeneric slider-parts (slider))

;;; Return the largest K, or NIL if there is no step.  The quotient of two
;;; floating point numbers can be a little less than the integer that it
;;; ought to be.
(defun step-count (slider)
  (if (null (value-step slider))
      nil
      (let ((quotient (/ (- (max-value slider) (min-value slider))
			 (value-step slider))))
	(values (floor (if (floatp quotient) (+ quotient 1/1000) quotient))))))

(defun value-of-step (slider k)
  (min (max-value slider)
       (+ (min-value slider) (* k (value-step slider)))))

;;; Return the largest value that the user can choose.
(defun last-value (slider)
  (if (null (value-step slider))
      (max-value slider)
      (value-of-step slider (step-count slider))))

;;; Return the value for FRACTION, which is between 0 and 1.
(defun value-of-fraction (slider fraction)
  (cond ((not (null (value-step slider)))
	 (value-of-step slider (round (* fraction (step-count slider)))))
	((= fraction 1)
	 (max-value slider))
	(t
	 (+ (min-value slider)
	    (* fraction (- (max-value slider) (min-value slider)))))))

(defun fraction-of-value (slider value)
  (let ((range (- (last-value slider) (min-value slider))))
    (if (zerop range)
	0
	(max 0 (min 1 (/ (- value (min-value slider)) range))))))

;;; Convert between a fraction and a position of the bar, in either
;;; direction.
(defun flip-if-vertical (slider position travel)
  (ecase (orientation slider)
    (:horizontal position)
    (:vertical (- travel position))))

(defun position-of-value (slider value travel)
  (flip-if-vertical
   slider (round (* travel (fraction-of-value slider value))) travel))

(defun value-of-position (slider position travel)
  (if (zerop travel)
      (value slider)
      (value-of-fraction
       slider
       (/ (flip-if-vertical slider (max 0 (min travel position)) travel)
	  travel))))

;;; The zone that puts the bar where the value of the slider says.

(defclass slider-track (clim3:sponge)
  ((%slider :initarg :slider :reader track-slider)))

(defmethod clim3-ext:impose-child-layouts ((zone slider-track))
  (let ((slider (track-slider zone))
	(bar (clim3:children zone))
	(width (clim3:width zone))
	(height (clim3:height zone)))
    (clim3-ext:ensure-hsprawl-valid bar)
    (clim3-ext:ensure-vsprawl-valid bar)
    (multiple-value-bind (bar-width bar-height) (clim3:natural-size bar)
      (ecase (orientation slider)
	(:horizontal
	 (let ((bar-width (min width bar-width)))
	   (impose-area bar (position-of-value slider (value slider)
					       (- width bar-width))
			0 bar-width height)))
	(:vertical
	 (let ((bar-height (min height bar-height)))
	   (impose-area bar 0 (position-of-value slider (value slider)
						 (- height bar-height))
			width bar-height)))))))

(defun check-slider-value (slider value)
  (unless (and (realp value)
	       (<= (min-value slider) value (max-value slider)))
    (error "The value ~s of a slider is not a number between ~s and ~s."
	   value (min-value slider) (max-value slider))))

;;; A theme can have a bar that shows the value, also when it stays where
;;; it is.
(defmethod (setf value) :before (new-value (slider slider))
  (check-slider-value slider new-value)
  (unless (eql new-value (value slider))
    (clim3-zone::mark-changed (track slider))
    (clim3-zone::mark-changed (clim3:children (track slider)))))

;;; If the client sets the value while the user is dragging, then that is
;;; the value from before the drag from now on.  A client that only repeats
;;; the value that it has been told does not change anything.
(defmethod (setf value) :after (new-value (slider slider))
  (setf (client-value slider) new-value)
  (show-value slider)
  (unless (or (null (value-before slider))
	      (= new-value (dragged-value slider)))
    (setf (value-before slider) new-value)
    (setf (dragged-value slider) new-value)
    (setf (position-before slider) nil)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The value as a text.

(defparameter *largest-digit-count* 4)

;;; Return the number of digits after the point with which all values that
;;; have the distance STEP can be told from each other, or a hundred values
;;; if there is no step.
(defun digit-count (min max step)
  (flet ((enough-p (scale)
	   (if (null step)
	       (>= (* scale (- max min)) 100)
	       (and (integerp (* scale (rationalize step)))
		    (integerp (* scale (rationalize min)))))))
    (if (and (null step) (= min max))
	0
	(or (loop for count from 0 below *largest-digit-count*
		  when (enough-p (expt 10 count))
		    return count)
	    *largest-digit-count*))))

(defun number-text (number digit-count)
  (let ((scaled (round (* (rationalize number) (expt 10 digit-count)))))
    (multiple-value-bind (whole rest)
	(truncate (abs scaled) (expt 10 digit-count))
      (format nil "~:[~;-~]~d~:[.~v,'0d~;~]"
	      (minusp scaled) whole (zerop digit-count) digit-count rest))))

(defun show-value (slider)
  (unless (null (value-wrap slider))
    (setf (clim3:children (value-wrap slider))
	  (text (funcall (value-text slider) (value slider))))))

;;; Return a zone that shows the value.  It is wide enough for the smallest
;;; and for the largest one, so that the track does not move with the value.
(defun make-value-zone (slider)
  (let ((wrap (clim3:wrap)))
    (setf (value-wrap slider) wrap)
    (show-value slider)
    (metric-border
     :item-padding
     (clim3:vbox
      (cons (if (eq (orientation slider) :horizontal)
		(clim3:right wrap)
		(clim3:center wrap))
	    (loop for value in (list (min-value slider) (max-value slider))
		  collect (clim3:vbrick
			   0 (text (funcall (value-text slider) value)))))))))

;;; Return a zone that keeps the size of ZONE across the track, with ZONE
;;; in the middle, when something larger is next to the slider.
(defun center-across (zone horizontal-p)
  (if horizontal-p
      (clim3:vsnug (clim3:vbox* (clim3:sponge) zone (clim3:sponge)))
      (clim3:hsnug (clim3:hbox* (clim3:sponge) zone (clim3:sponge)))))

(defun install-slider-parts (slider)
  (multiple-value-bind (bar ditch thickness) (slider-parts slider)
    (let* ((track (make-instance 'slider-track :slider slider :children bar))
           (pile (clim3:pile* track ditch)))
      (setf (track slider) track (clim3:depth ditch) 100
            (clim3:child (parts-holder slider))
            (if (eq (orientation slider) :horizontal)
                (clim3:vbrick thickness pile) (clim3:hbrick thickness pile))))))

(defmethod clim3-ext:refresh-rendition ((slider slider))
  ;; Keep the object that holds focus, the label, callbacks, and even an
  ;; unfinished drag. Only the private track and ditch are disposable.
  (when (themed-slider-p slider)
    (let ((class (slider-class *theme*)))
      (unless (eq (class-of slider) (if (symbolp class) (find-class class) class))
        (change-class slider class)))
    (install-slider-parts slider)))

(defmethod initialize-instance :after ((slider slider) &key label)
  (check-slider-value slider (slot-value slider '%value))
  (install-slider-parts slider)
  (let* ((horizontal-p (eq (orientation slider) :horizontal))
         (zone (center-across
                (metric-border :item-padding
                               (funcall (if horizontal-p #'metric-hframe #'metric-vframe)
                                        :slider-length (parts-holder slider) :natural))
                horizontal-p)))
	(unless (null (value-text slider))
	  (setf zone (labelled zone (make-value-zone slider)
			       :side (if horizontal-p :right :bottom)
			       :align :center)))
	(setf (content slider)
	      (if (null label)
		  zone
		  (labelled zone (if (stringp label)
                                     (metric-border :item-padding (text label))
				     label)
			    :side (if horizontal-p :left :top)
                            :align :center)))
    (setf (clim3:children slider)
	  (list (content slider)
		(make-instance 'backdrop :gadget slider)
		(make-instance 'focus-mark :gadget slider)
		(make-instance 'cover :gadget slider)))))

;;; ON-CHANGE is performed when the button is released, and ON-DRAG for
;;; each different value until then.  LABEL is a string or a zone that is
;;; shown next to the slider.  If SHOW-VALUE is true, then the value is shown
;;; on the other side.  It can be a function that returns a string for a
;;; value, and otherwise there are as many digits as it takes to tell the
;;; values from each other.
(defun slider (&key (min 0) (max 1) (value min) step
		 (orientation :horizontal) label show-value
		 on-change on-drag (enabled-p t))
  (check-type min real)
  (check-type max real)
  (check-type step (or null (real (0))))
  (check-type orientation (member :horizontal :vertical))
  (unless (<= min max)
    (error "The smallest value ~s of a slider is greater than the largest ~s."
	   min max))
  (make-instance (slider-class *theme*)
    :themed-p t :value-text (if (eq show-value t)
		    (let ((digit-count (digit-count min max step)))
		      (lambda (value) (number-text value digit-count)))
		    show-value)
    :min min :max max :step step :value value
    :orientation orientation :label label
    :on-change on-change :on-drag on-drag :enabled-p enabled-p))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Operating a slider.

(defmethod clim3:sensitive-p ((slider slider))
  (active-p slider))

(defmethod operable-p ((slider slider))
  (active-p slider))

(defmethod start-dragging ((slider slider) position)
  (setf (value-before slider) (value slider))
  (setf (dragged-value slider) (value slider))
  (setf (client-value slider) (value slider))
  (setf (position-before slider) position))

;;; Several values can belong to one position, so the value at the
;;; position where the bar was is the one that the slider had.
(defmethod drag-bar ((slider slider) position)
  (let ((new-value (if (eql position (position-before slider))
		       (value-before slider)
		       (value-of-position slider position (travel slider)))))
    (unless (= new-value (value slider))
      (setf (dragged-value slider) new-value)
      (let ((client-value (client-value slider)))
	(setf (value slider) new-value)
	(setf (client-value slider) client-value))
      (value-dragged slider new-value))))

;;; If the user gives up, a client that follows the drag is told about the
;;; old value in the same way.
(defun abandon-value (slider value-before)
  (let ((old-value (if (null (on-drag slider))
		       (client-value slider)
		       value-before)))
    (unless (= (value slider) old-value)
      (setf (value slider) old-value)
      (value-dragged slider old-value))))

;;; If the client can not be told about the value, then the slider does not
;;; keep it.  A slider that is disabled during the drag has told the client
;;; about values that do not count, so this is like giving up.
(defmethod stop-dragging ((slider slider) completed-p)
  (let ((value-before (shiftf (value-before slider) nil))
	(new-value (value slider)))
    (cond ((not (and (in-window-p slider) (available-p (on-drag slider))))
	   (setf (value slider) (client-value slider)))
	  ((not (and completed-p (active-p slider)))
	   (abandon-value slider value-before))
	  ((not (= new-value value-before (client-value slider)))
	   (value-changed slider new-value)))))

;;; The bar moves so that its center is under the pointer, and it can be
;;; dragged from there.
(defmethod press-track ((slider slider) distance)
  (let ((grab (floor (bar-size slider) 2)))
    (setf (grab slider) grab)
    (start-dragging slider nil)
    (drag-bar slider (- distance grab))))

;;; Without a step, a key moves the bar by a hundredth of the track.
(defparameter *key-step-count* 100)

(defparameter *steps-per-page* 10)

(defun move-slider (slider count)
  (let* ((step-count (or (step-count slider) *key-step-count*))
	 (fraction (fraction-of-value slider (value slider)))
	 (k (max 0 (min step-count
			(+ (round (* fraction step-count)) count)))))
    (if (zerop step-count)
	(value slider)
	(value-of-fraction slider (/ k step-count)))))

(defun value-for-key (slider keystroke)
  (cond ((member keystroke '((:right) (:up)) :test #'equal)
	 (move-slider slider 1))
	((member keystroke '((:left) (:down)) :test #'equal)
	 (move-slider slider -1))
	((equal keystroke '(:page-up))
	 (move-slider slider *steps-per-page*))
	((equal keystroke '(:page-down))
	 (move-slider slider (- *steps-per-page*)))
	((equal keystroke '(:home))
	 (min-value slider))
	((equal keystroke '(:end))
	 (last-value slider))
	(t
	 nil)))

(defmethod clim3:handle-event
    ((slider slider) (event clim3:key-press-event))
  (let ((new-value (if (and (active-p slider) (null (grab slider)))
		       (value-for-key slider (clim3:event-keystroke event))
		       nil)))
    (cond ((null new-value)
	   (call-next-method))
	  (t
	   (unless (= new-value (value slider))
	     (commit-value slider new-value))
	   t))))
