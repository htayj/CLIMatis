(cl:in-package #:clim3-gadgets)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class SPLIT.
;;;
;;; A split shows its panes next to each other, with a divider between each
;;; two of them that the user can move.  Its value is a list of the
;;; proportions of the panes.  Only the ratios count.  What the user has set
;;; is a list of the sizes that the panes had then.

(defclass split (clim3:standard-zone
		 clim3-ext:list-children-mixin
		 clim3-ext:changing-child-hsprawl-changes-hsprawl-mixin
		 clim3-ext:changing-child-vsprawl-changes-vsprawl-mixin
		 clim3-ext:changing-children-changes-both-sprawls-mixin
		 clim3-ext:changing-child-position-not-allowed-mixin
		 clim3-ext:child-depth-insignificant-mixin
		 value-gadget)
  (;; What a double click restores, or NIL if all panes get the same then.
   (%default :initform nil :initarg :default :reader default-proportions)
   ;; What the user or the client has set, or NIL.
   (%current :initform nil :accessor current-proportions)
   ;; What the client has given when the split was made or updated.
   (%known-value :initform nil :accessor known-proportions)
   ;; What the sprawls were computed with.
   (%noted-value :initform nil :accessor noted-proportions)
   ;; The value before the user started dragging, or NIL.
   (%value-before :initform nil :accessor value-before)))

(defclass hsplit (split) ())

(defclass vsplit (split) ())

(defmethod clim3-text::text-of-children ((zone vsplit))
  (clim3-text::join-texts (clim3-text::texts-of-children zone) #\Newline))

(defun check-proportions (proportions count)
  (unless (and (listp proportions)
	       (= (length proportions) count)
	       (every (lambda (number) (typep number '(real 0))) proportions)
	       (or (null proportions) (some #'plusp proportions)))
    (error "The proportions ~s of a split are not a list of ~d numbers~@
	    that are not negative and not all zero."
	   proportions count)))

(defun panes (split)
  (remove-if (lambda (zone) (typep zone 'divider)) (clim3:children split)))

;;; Proportions for another number of panes than there are now do not count.
(defun fitting-proportions (split &rest candidates)
  (let ((panes (panes split)))
    (or (find-if (lambda (proportions)
		   (and (not (null proportions))
			(= (length proportions) (length panes))))
		 candidates)
	(mapcar (constantly 1) panes))))

(defmethod value ((split split))
  (fitting-proportions split (current-proportions split)
		       (slot-value split '%value)
		       (default-proportions split)))

;;; The heights of the panes can depend on their widths.
(defun note-proportions (split)
  (let ((value (value split)))
    (unless (equal value (shiftf (noted-proportions split) value))
      (when (clim3-ext:height-depends-on-width-p split)
	(setf (clim3:vsprawl split) nil))
      (clim3-zone::mark-changed split))))

;;; What the client has described is not a setting, so that the split
;;; follows the next description after the user has gone back to this one.
(defun set-proportions (split proportions)
  (setf (current-proportions split)
	(if (equal proportions
		   (fitting-proportions split (slot-value split '%value)
					(default-proportions split)))
	    nil
	    proportions))
  (note-proportions split))

;;; If the client sets the value while the user is dragging, then that is
;;; the value from before the drag from now on.
(defmethod (setf value) (new-value (split split))
  (check-proportions new-value (length (panes split)))
  (set-proportions split new-value)
  (unless (null (value-before split))
    (setf (value-before split) new-value))
  new-value)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The sizes of the panes.

(define-symbol-macro *divider-thickness* (metric :divider-thickness))

;;; Return SIZE divided by PROPORTIONS.  A pane that would get less than
;;; its element of MINIMA gets that, and the others share the rest.  When
;;; the minima do not fit, each pane gets the same part of its minimum.
(defun divide-size (size proportions minima)
  (let ((smallest (reduce #'+ minima)))
    (clim3-sprawl::round-preserving-sum
     (if (<= size smallest)
	 (loop for minimum in minima
	       collect (if (zerop smallest) 0 (/ (* size minimum) smallest)))
	 (loop with weights = (mapcar #'rational proportions)
	       with sizes = (mapcar (constantly nil) minima)
	       for rest = (- size (loop for minimum in minima
					for size in sizes
					unless (null size) sum minimum))
	       for total = (loop for weight in weights
				 for size in sizes
				 when (null size) sum weight)
	       for shares = (loop for weight in weights
				  for size in sizes
				  collect (or size (/ (* rest weight) total)))
	       until (every #'>= shares minima)
	       do (setf sizes (loop for share in shares
				    for size in sizes
				    for minimum in minima
				    collect (if (< share minimum) minimum size)))
	       finally (return shares)))
     (if (null minima) 0 size))))

(defun divider-size (split size)
  (let ((count (1- (length (panes split)))))
    (if (plusp count)
	(min *divider-thickness* (floor size count))
	0)))

(defun size-for-panes (split size)
  (- size (* (divider-size split size) (max 0 (1- (length (panes split)))))))

(defgeneric split-orientation (split)
  (:method ((split hsplit)) :horizontal)
  (:method ((split vsplit)) :vertical))

;;; Return the smallest sizes of the panes along SPLIT when it is WIDTH
;;; units wide.
(defgeneric smallest-sizes (split width))

(defmethod smallest-sizes ((split hsplit) width)
  (declare (ignore width))
  (loop for pane in (panes split)
	do (clim3-ext:ensure-hsprawl-valid pane)
	collect (clim3-sprawl:min-size (clim3:hsprawl pane))))

(defmethod smallest-sizes ((split vsplit) width)
  (loop for pane in (panes split)
	collect (clim3-sprawl:min-size
		 (clim3-ext:vsprawl-for-width pane width))))

;;; Return the sizes of the panes for PROPORTIONS when SPLIT has the size
;;; SIZE along, and is WIDTH units wide.
(defun pane-sizes (split proportions size width)
  (divide-size (size-for-panes split size) proportions
	       (smallest-sizes split width)))

(defun current-sizes (split proportions)
  (pane-sizes split proportions (size-along split (split-orientation split))
	      (clim3:width split)))

;;; Return SIZES with the ones of the dividers in between.
(defun sizes-of-children (split sizes size)
  (loop with divider-size = (divider-size split size)
	for child in (clim3:children split)
	collect (if (typep child 'divider) divider-size (pop sizes))))

(defun child-widths (split width)
  (sizes-of-children split (pane-sizes split (value split) width width) width))

;;; The user decides, so the largest sizes of the panes do not count.
(defun without-limit (sprawl)
  (clim3-sprawl:sprawl (clim3-sprawl:min-size sprawl)
		       (clim3-sprawl:size sprawl) nil))

(defmethod clim3-ext:compute-hsprawl ((zone split))
  (clim3-ext:map-over-children #'clim3-ext:ensure-hsprawl-valid zone)
  (setf (clim3-ext:hsprawl zone)
	(without-limit
	 (funcall (ecase (split-orientation zone)
		    (:horizontal #'clim3-sprawl:combine-in-series)
		    (:vertical #'clim3-sprawl::combine-by-maximum))
		  (mapcar #'clim3:hsprawl (clim3:children zone))))))

(defun combined-vsprawls (split sprawls)
  (without-limit
   (funcall (ecase (split-orientation split)
	      (:horizontal #'clim3-sprawl::combine-by-maximum)
	      (:vertical #'clim3-sprawl:combine-in-series))
	    sprawls)))

(defmethod clim3-ext:compute-vsprawl ((zone split))
  (clim3-ext:map-over-children #'clim3-ext:ensure-vsprawl-valid zone)
  (setf (clim3-ext:vsprawl zone)
	(combined-vsprawls
	 zone (mapcar #'clim3:vsprawl (clim3:children zone)))))

(defmethod clim3-ext:compute-vsprawl-for-width ((zone hsplit) width)
  (combined-vsprawls
   zone (mapcar #'clim3-ext:vsprawl-for-width
		(clim3:children zone) (child-widths zone width))))

(defmethod clim3-ext:compute-vsprawl-for-width ((zone vsplit) width)
  (combined-vsprawls
   zone (loop for child in (clim3:children zone)
	      collect (clim3-ext:vsprawl-for-width child width))))

(defmethod clim3-ext:impose-child-layouts ((zone hsplit))
  (loop with height = (clim3:height zone)
	for child in (clim3:children zone)
	for width in (child-widths zone (clim3:width zone))
	for hpos = 0 then next
	for next = (+ hpos width)
	do (clim3-ext:ensure-hsprawl-valid child)
	   (clim3-ext:vsprawl-for-width child width)
	   (impose-area child hpos 0 width height)))

(defmethod clim3-ext:impose-child-layouts ((zone vsplit))
  (clim3-ext:map-over-children #'clim3-ext:ensure-hsprawl-valid zone)
  (loop with width = (clim3:width zone)
	with size = (clim3:height zone)
	with sizes = (pane-sizes zone (value zone) size width)
	for child in (clim3:children zone)
	for height in (sizes-of-children zone sizes size)
	for vpos = 0 then next
	for next = (+ vpos height)
	do (clim3-ext:vsprawl-for-width child width)
	   (impose-area child 0 vpos width height)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class DIVIDER.
;;;
;;; The divider captures the pointer, and not the split, so that an update
;;; during a drag still reaches the panes.

(defclass divider (decorated clim3:visit gadget focus-mixin highlight-mixin)
  (;; That of the split.
   (%orientation :initarg :orientation :reader orientation)
   ;; The distance from the start of the divider to the pointer, or NIL if
   ;; the divider is not being dragged.
   (%grab :initform nil :accessor grab)))

(defclass divider-line (part) ())

(defmethod clim3-ext:appearance ((zone divider-line))
  (list (orientation (gadget zone))
	(background-color *theme*) (outline-color *theme*)))

(defmethod clim3-ext:looks-the-same-anywhere-p ((zone divider-line))
  :clipped)

(defmethod clim3-ext:paint ((zone divider-line))
  (let ((width (clim3:width zone))
	(height (clim3:height zone)))
    (clim3:paint-opaque (background-color *theme*))
    (multiple-value-bind (hpos vpos width height)
	(ecase (orientation (gadget zone))
	  (:horizontal (values (floor width 2) 0 (min 1 width) height))
	  (:vertical (values 0 (floor height 2) width (min 1 height))))
      (clim3:with-area (hpos vpos width height)
	(clim3:paint-opaque (outline-color *theme*))))))

(defmethod initialize-instance :after ((divider divider) &key)
  (let ((line (make-instance 'divider-line :gadget divider)))
    (setf (content divider)
	  (ecase (orientation divider)
            (:horizontal (metric-hframe :divider-thickness line))
            (:vertical (metric-vframe :divider-thickness line)))))
  (setf (clim3:children divider)
	(list (content divider)
	      (make-instance 'backdrop :gadget divider :depth -10)
	      (make-instance 'focus-mark :gadget divider)
	      (make-instance 'cover :gadget divider))))

;;; Return the split that DIVIDER belongs to, or NIL.
(defun divided-split (divider)
  (let ((parent (clim3-ext:parent divider)))
    (if (typep parent 'split) parent nil)))

;;; The split says whether the dividers can be moved.
(defmethod active-p ((divider divider))
  (let ((split (divided-split divider)))
    (and (not (null split)) (active-p split))))

(defmethod enabled-p ((divider divider))
  (let ((split (divided-split divider)))
    (or (null split) (enabled-p split))))

(defmethod actions ((divider divider))
  (let ((split (divided-split divider)))
    (if (null split) '() (actions split))))

(defmethod distant-parts ((gadget split))
  (loop for child in (clim3:children gadget)
	when (typep child 'divider)
	  append (remove-if-not (lambda (zone) (typep zone 'part))
				(clim3:children child))))

(defmethod clim3:sensitive-p ((divider divider))
  (active-p divider))

(defmethod clim3:cursor ((divider divider))
  (cond ((not (active-p divider)) nil)
	((eq (orientation divider) :horizontal) :ew-resize)
	(t :ns-resize)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Moving a divider.

(defun pane-index (divider)
  (count-if-not (lambda (zone) (typep zone 'divider))
		(ldiff (clim3:children (divided-split divider))
		       (member divider (clim3:children (divided-split divider))))))

(defun divider-start (divider)
  (ecase (orientation divider)
    (:horizontal (clim3:hpos divider))
    (:vertical (clim3:vpos divider))))

;;; Return the value that SPLIT gets when DIVIDER is moved to START, or as
;;; close to that as the smallest sizes of the panes on both sides allow.
;;; The other panes keep their sizes.
(defun value-for-start (split divider start)
  (let* ((size (size-along split (split-orientation split)))
	 (value (value split))
	 (sizes (current-sizes split value))
	 (minima (smallest-sizes split (clim3:width split)))
	 (after (pane-index divider))
	 (before (1- after)))
    (if (<= (size-for-panes split size) (reduce #'+ minima))
	value
	(let* ((origin (+ (reduce #'+ sizes :end before)
			  (* before (divider-size split size))))
	       (both (+ (elt sizes before) (elt sizes after)))
	       (new-size (max (elt minima before)
			      (min (- start origin)
				   (- both (elt minima after))))))
	  (if (= new-size (elt sizes before))
	      value
	      (loop for size in sizes
		    for index from 0
		    collect (cond ((= index before) new-size)
				  ((= index after) (- both new-size))
				  (t size))))))))

;;; When the panes are as large as they were before the drag, the split has
;;; the value that it had then.
(defun drag-divider (split divider start)
  (let ((new-value (value-for-start split divider start))
	(value-before (value-before split)))
    (when (and (= (length value-before) (length new-value))
	       (equal (current-sizes split new-value)
		      (current-sizes split value-before)))
      (setf new-value value-before))
    (unless (equal new-value (value split))
      (set-proportions split new-value)
      (value-dragged split new-value))))

;;; Someone who gives up, or whose split is disabled during the drag, gets
;;; back what was there before.  A client that follows the drag hears of it.
(defun stop-dragging-divider (split completed-p)
  (let ((value-before (shiftf (value-before split) nil))
	(value (value split)))
    (cond ((or (/= (length value-before) (length value))
	       (equal value value-before))
	   nil)
	  ((and completed-p (in-window-p split) (active-p split))
	   (value-changed split value))
	  (t
	   (set-proportions split value-before)
	   (when (and (in-window-p split) (available-p (on-drag split)))
	     (value-dragged split value-before))))))

(defun track-divider (split divider)
  (flet ((along (hpos vpos)
	   (ecase (orientation divider)
	     (:horizontal hpos)
	     (:vertical vpos))))
    (clim3:track-pointer divider
      :relative-to split
      :motion (lambda (hpos vpos)
		(when (and (not (null (grab divider)))
			   (eq (divided-split divider) split)
			   (active-p split))
		  (drag-divider split divider
				(- (along hpos vpos) (grab divider)))))
      :end (lambda (hpos vpos)
	     (declare (ignore vpos))
	     (unless (null (shiftf (grab divider) nil))
	       (stop-dragging-divider split (not (null hpos))))))))

(defmethod clim3-ext:accepts-press-p ((divider divider) event)
  (or (and (clim3:event-matches-p event :select) (active-p divider))
      (call-next-method)))

(defun set-back (split)
  (let ((default (fitting-proportions split (default-proportions split))))
    (unless (equal default (value split))
      (commit-value split default))))

(defmethod clim3:handle-event
    ((divider divider) (event clim3:button-press-event))
  (cond ((not (and (clim3:event-matches-p event :select) (active-p divider)))
	 (call-next-method))
	((= (clim3:event-click-count event) 2)
	 (set-back (divided-split divider))
	 t)
	(t
	 (let ((split (divided-split divider)))
	   (multiple-value-bind (hpos vpos) (clim3:event-position event divider)
	     (setf (grab divider)
		   (ecase (orientation divider)
		     (:horizontal hpos)
		     (:vertical vpos))))
	   (setf (value-before split) (value split))
	   (track-divider split divider))
	 t)))

(defparameter *divider-step* 8)

;;; Return where KEYSTROKE moves DIVIDER, or NIL.
(defun start-for-key (divider keystroke)
  (let ((start (divider-start divider))
	(page (* 10 *divider-step*)))
    (destructuring-bind (less more)
	(ecase (orientation divider)
	  (:horizontal '((:left) (:right)))
	  (:vertical '((:up) (:down))))
      (cond ((equal keystroke less) (- start *divider-step*))
	    ((equal keystroke more) (+ start *divider-step*))
	    ((equal keystroke '(:page-up)) (- start page))
	    ((equal keystroke '(:page-down)) (+ start page))
	    ((equal keystroke '(:home)) 0)
	    ((equal keystroke '(:end))
	     (size-along (divided-split divider) (orientation divider)))
	    (t nil)))))

(defmethod clim3:handle-event
    ((divider divider) (event clim3:key-press-event))
  (let* ((keystroke (clim3:event-keystroke event))
	 ;; Another divider of the same split can be held.
	 (operable-p (and (active-p divider)
			  (null (value-before (divided-split divider)))))
	 (start (if operable-p (start-for-key divider keystroke) nil)))
    (cond ((not (null start))
	   (let* ((split (divided-split divider))
		  (new-value (value-for-start split divider start)))
	     (unless (equal new-value (value split))
	       (commit-value split new-value)))
	   t)
	  ((and operable-p (equal keystroke '(#\Return)))
	   (set-back (divided-split divider))
	   t)
	  (t
	   (call-next-method)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Making a split.

(defmethod initialize-instance :after ((split split) &key panes)
  (let ((value (slot-value split '%value))
	(default (default-proportions split))
	(count (length panes)))
    (unless (null value)
      (check-proportions value count))
    (unless (null default)
      (check-proportions default count))
    (setf (clim3:children split)
	  (loop for (pane . more) on panes
		collect pane
		unless (null more)
		  collect (make-instance 'divider
			    :orientation (split-orientation split))))
    (setf (known-proportions split) value)
    (setf (noted-proportions split) (value split))))

(defun make-split (class panes arguments)
  (apply #'make-instance class
	 :panes (clim3-layout::coerce-to-list-of-zones panes) arguments))

;;; The panes are next to each other, the first one at the left.  DEFAULT
;;; and VALUE are lists of proportions.  ON-CHANGE is performed when the
;;; button is released, and ON-DRAG for each different value until then.
(defun hsplit (panes &rest arguments
	       &key default value on-change on-drag enabled-p)
  (declare (ignore default value on-change on-drag enabled-p))
  (make-split 'hsplit panes arguments))

;;; The same with the first pane at the top.
(defun vsplit (panes &rest arguments
	       &key default value on-change on-drag enabled-p)
  (declare (ignore default value on-change on-drag enabled-p))
  (make-split 'vsplit panes arguments))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; What an update does with a split.
;;;
;;; If the client gives the value that it has given before, or the one that
;;; is there, then the panes stay as the user has made them.

(defmethod clim3-ext:slot-roles append ((zone split))
  '((%known-value :derived) (%noted-value :derived) (%value-before :derived)))

(defmethod clim3-ext:slot-roles append ((zone divider))
  '((%grab :derived)))

(defmethod clim3-ext:take-over ((old split) new)
  (declare (ignore new))
  (let ((given (slot-value old '%value)))
    (unless (or (equal given (shiftf (known-proportions old) given))
		(equal given (current-proportions old)))
      (setf (current-proportions old) nil)))
  (unless (= (length (current-proportions old)) (length (panes old)))
    (setf (current-proportions old) nil))
  (note-proportions old))
