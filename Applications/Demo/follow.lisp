(cl:in-package #:clim3-demo)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; A FOLLOW-SCROLL shows a part of a column of rows.  Rows are added
;;; at the bottom, and the oldest ones, at the top, can be removed.
;;;
;;; When the last row is entirely visible, the zone follows: the last
;;; row remains visible when rows are added.  Otherwise the view is
;;; locked: the rows that are visible do not move, neither when rows
;;; are added nor when others are removed.  If a row is removed that is
;;; itself visible, then the view starts with the oldest row left.
;;;
;;; The view is moved by setting the vertical position of the rows, as
;;; for any other scroll zone.  Whether the zone follows afterwards
;;; depends only on where the view ends up.  Rows can be added faster
;;; than the user can scroll, so SCROLL-DOWN has another way to reach
;;; the bottom; see below.  When the user drags the bar of the scrollbar
;;; to the end, the view goes to the bottom, however many rows have been
;;; added since the button was pressed.
;;;
;;; The rows can be any zones.  Each is as wide as the view, and has the
;;; height that it needs for that width.  Only the last row may change
;;; its height, except when the width changes.

(defclass follow-scroll (clim3:scroll clim3:visit)
  ((%following-p :initform t :accessor following-p)
   ;; The number of rows added since the view was locked.
   (%unseen-count :initform 0 :accessor unseen-count)
   ;; The width of the rows, or NIL before the first layout.
   (%row-width :initform nil :accessor row-width)
   ;; What stays at the top of the view when the width changes, or NIL.
   (%anchor :initform nil :accessor anchor)
   ;; The number of rows that have been removed.  A row is identified by
   ;; the number of rows that were added before it.
   (%removed-count :initform 0 :accessor removed-count)
   ;; The gesture in progress, or NIL.
   (%gesture :initform nil :accessor gesture))
  (:default-initargs :children (clim3:vtree)))

;;; What is moved, which is the rows or a zone that lets the user mark them.
(defun contents-of (scroller)
  (clim3:children scroller))

(defun rows-of (scroller)
  (let ((contents (contents-of scroller)))
    (if (typep contents 'clim3:vtree)
	contents
	(first (clim3:children contents)))))

;;; Return the contents for rows with text that can be marked and copied.  The
;;; text of a row is what CLIM3-EXT:OUTPUT-CONTENT returns.
(defun selectable-rows ()
  (clim3:selectable-output (clim3:transcript)))

;;; The rows are as wide as the view.
(defmethod clim3-ext:scrollable-p ((scroller follow-scroll) orientation)
  (eq orientation :vertical))

;;; Return the height that ZONE, which is a row or all rows, has when it
;;; is as wide as the view.
(defun row-height (scroller zone)
  (if (null (row-width scroller))
      0
      (clim3-sprawl:size
       (clim3-ext:vsprawl-for-width zone (row-width scroller)))))

;;; The position of the rows for which the last row is at the bottom of
;;; the view, or at its place below the others if there is room for all
;;; of them.
(defgeneric bottom-position (scroller)
  (:method (scroller)
    (- (clim3-ext:scroll-limit scroller :vertical))))

(defmethod bottom-position ((scroller follow-scroll))
  (min 0 (- (clim3:height scroller) (row-height scroller (contents-of scroller)))))

(defun move-rows-to (scroller position)
  (let* ((bottom (bottom-position scroller))
	 (position (max bottom (min 0 position))))
    (setf (clim3-ext:vpos (contents-of scroller)) position)
    (setf (following-p scroller) (= position bottom))
    (when (following-p scroller)
      (setf (anchor scroller) nil)
      (setf (unseen-count scroller) 0))))

(defmethod clim3-ext:notify-child-position-changed :after
    (child (scroller follow-scroll))
  (setf (gesture scroller) nil)
  (setf (anchor scroller) nil)
  (move-rows-to scroller (clim3:vpos child)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Changing the rows.

(defun append-row (scroller row)
  (let ((rows (rows-of scroller)))
    (clim3:insert-zone rows row (clim3:zone-count rows))
    (unless (following-p scroller)
      (incf (unseen-count scroller)))))

(defun remove-oldest-row (scroller)
  (let* ((rows (rows-of scroller))
	 (height (row-height scroller (clim3:find-zone rows 0)))
	 (position (min 0 (+ (clim3:vpos (contents-of scroller)) height))))
    (clim3:delete-zone rows 0)
    (incf (removed-count scroller))
    ;; When following, the position is not up to date before the next
    ;; layout, but it must remain what the user sees.
    (if (following-p scroller)
	(setf (clim3-ext:vpos (contents-of scroller)) position)
	(move-rows-to scroller position))))

(defun remove-all-rows (scroller)
  (let ((rows (rows-of scroller)))
    (loop until (zerop (clim3:zone-count rows))
	  do (clim3:delete-zone rows 0)
	     (incf (removed-count scroller)))
    (setf (gesture scroller) nil)
    (move-rows-to scroller 0)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Layout.

;;; Return the row at the top of the view.  There is at least one row.
(defun top-row (scroller)
  (let* ((rows (rows-of scroller))
	 (distance (- (clim3:vpos (contents-of scroller))))
	 (low 0)
	 (high (clim3:zone-count rows)))
    ;; The row LOW starts at or above the top of the view, and the row
    ;; HIGH, if there is one, starts below it.
    (loop while (> (- high low) 1)
	  do (let ((middle (floor (+ low high) 2)))
	       (if (<= (clim3:offset (clim3:find-zone rows middle)) distance)
		   (setf low middle)
		   (setf high middle))))
    (clim3:find-zone rows low)))

;;; Return the first paragraph in ZONE, or NIL if there is none.
(defun find-paragraph (zone)
  (labels ((search-zone (zone)
	     (when (typep zone 'clim3:paragraph)
	       (return-from find-paragraph zone))
	     (clim3-ext:map-over-children #'search-zone zone)))
    (search-zone zone)
    nil))

;;; An anchor is a line of a paragraph, given by the index of its first
;;; character, or a row, for which INDEX is NIL.  HIDDEN is the number of
;;; pixels of it that are above the view.
(defstruct (anchor (:constructor make-anchor (zone index hidden)))
  zone index hidden)

(defun find-anchor (scroller)
  (let* ((row (top-row scroller))
	 (paragraph (find-paragraph row))
	 (zone (or paragraph row))
	 (distance (- (+ (clim3:vpos (contents-of scroller))
			 (clim3:offset zone)))))
    (if (null paragraph)
	(make-anchor row nil distance)
	(let ((index (clim3-ext:paragraph-index-at paragraph 0 distance)))
	  (make-anchor paragraph index
		       (- distance
			  (nth-value 1 (clim3-ext:paragraph-index-position
					paragraph index))))))))

;;; Return the position of the rows for which ANCHOR is at the top of the
;;; view.
(defun anchored-position (scroller anchor)
  (let* ((zone (anchor-zone anchor))
	 (offset (clim3:offset zone)))
    (multiple-value-bind (hpos vpos height)
	(if (null (anchor-index anchor))
	    (values 0 0 (row-height scroller zone))
	    (clim3-ext:paragraph-index-position zone (anchor-index anchor)))
      (declare (ignore hpos))
      (- (+ offset vpos (max 0 (min (anchor-hidden anchor) (1- height))))))))

(defun inside-p (zone ancestor)
  (loop for z = zone then (clim3-ext:parent z)
	while (clim3:zone-p z)
	  thereis (eq z ancestor)))

;;; Give the rows a new width.  What is at the top of the view stays
;;; there, also when the width changes several times before the view is
;;; moved.
(defun change-row-width (scroller width)
  (let ((contents (contents-of scroller)))
    (cond ((following-p scroller)
	   (setf (row-width scroller) width))
	  (t
	   (when (or (null (anchor scroller))
		     (not (inside-p (anchor-zone (anchor scroller)) contents)))
	     (setf (anchor scroller) (find-anchor scroller)))
	   (setf (row-width scroller) width)
	   (clim3-ext:impose-size contents width (row-height scroller contents))
	   ;; The rows need their new width as well.
	   (clim3-ext:impose-child-layouts contents)
	   (setf (clim3-ext:vpos contents)
		 (anchored-position scroller (anchor scroller)))))))

(defmethod clim3-ext:impose-child-layouts ((scroller follow-scroll))
  (let ((contents (contents-of scroller))
	(width (clim3:width scroller)))
    (clim3-ext:ensure-hsprawl-valid contents)
    (unless (eql width (row-width scroller))
      (change-row-width scroller width))
    (setf (clim3-ext:hpos contents) 0)
    (clim3-ext:impose-size contents width (row-height scroller contents))
    (move-rows-to scroller
		  (if (following-p scroller)
		      (bottom-position scroller)
		      (clim3:vpos contents)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Updating.  The rows that an update adds and removes are treated like
;;; those of APPEND-ROW and REMOVE-OLDEST-ROW.  The new zone, which is not
;;; going to be shown, remembers how the old one was before the update.

(defmethod clim3-ext:stateful-p ((old follow-scroll) new)
  (declare (ignore new))
  (not (following-p old)))

(defmethod clim3-ext:visit-children :before ((old follow-scroll) new)
  (setf (row-width new) (clim3:zone-count (rows-of old)))
  (setf (anchor new)
	(cond ((or (following-p old) (null (row-width old))
		   (zerop (clim3:zone-count (rows-of old))))
	       nil)
	      (t
	       (or (anchor old) (find-anchor old))))))

(defmethod clim3-ext:take-over ((old follow-scroll) new)
  (let* ((new-rows (clim3-ext:described-children (rows-of new)))
	 (last (position-if-not (lambda (row) (eq row (clim3-ext:successor row)))
				new-rows :from-end t))
	 (added-count (- (length new-rows) (if (null last) 0 (1+ last))))
	 (kept-count (- (length new-rows) added-count)))
    (incf (removed-count old) (max 0 (- (row-width new) kept-count)))
    (setf (gesture old) nil)
    (unless (following-p old)
      (incf (unseen-count old) added-count)
      (when (and (not (null (anchor new)))
		 (not (null (row-width old))))
	(setf (anchor old)
	      (if (inside-p (anchor-zone (anchor new)) (rows-of old))
		  (anchor new)
		  nil))
	(setf (clim3-ext:vpos (contents-of old))
	      (if (null (anchor old))
		  0
		  (anchored-position old (anchor old))))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Moving the view.  A demo that has a FOLLOW-SCROLL, or any other scroll
;;; zone that is to be moved with the keyboard, has a method on FOLLOWER,
;;; and the names of these commands among its own.

(defgeneric follower (demo))

;;; Several downward scrolls in quick succession are a gesture.  It ends
;;; when the view moves in any other way.  The user wants to go to what
;;; was the end when the gesture started, but by the time the view gets
;;; there, there can be any number of new rows below.  The view then
;;; goes to the bottom, so that the zone follows again.

(defstruct (gesture (:constructor make-gesture (row-number height)))
  ;; The number of the row that was the last one when the gesture
  ;; started, and its height at that time.  That row can grow.
  row-number
  height
  ;; The time of the most recent scroll.
  time)

;;; A scroll belongs to the gesture in progress if fewer than this many
;;; seconds have passed since the previous one.
(defparameter *gesture-seconds* 1)

;;; A function that returns the current time in seconds.
(defvar *clock* 'seconds-now)

(defun gesture-continues-p (gesture time)
  (and (not (null gesture))
       (< (- time (gesture-time gesture)) *gesture-seconds*)))

(defun start-gesture (scroller)
  (let* ((rows (rows-of scroller))
	 (count (clim3:zone-count rows)))
    (make-gesture (+ (removed-count scroller) count -1)
		  (row-height scroller
			      (clim3:find-zone rows (1- count))))))

;;; Return true if the view reaches what was the end when GESTURE
;;; started, or if that has been removed.
(defun gesture-complete-p (scroller gesture)
  (let ((rows (rows-of scroller))
	(index (- (gesture-row-number gesture) (removed-count scroller))))
    (or (minusp index)
	(let ((row (clim3:find-zone rows index)))
	  (<= (+ (clim3:vpos (contents-of scroller))
		 (clim3:offset row)
		 (min (gesture-height gesture) (row-height scroller row)))
	      (clim3:height scroller))))))

;;; Show what is DISTANCE pixels further down, or further up if it is
;;; negative.
(defun scroll-down (scroller distance)
  (if (or (following-p scroller) (not (plusp distance)))
      (decf (clim3:vpos (contents-of scroller)) distance)
      (let* ((time (funcall *clock*))
	     (gesture (if (gesture-continues-p (gesture scroller) time)
			  (gesture scroller)
			  (start-gesture scroller))))
	(setf (gesture-time gesture) time)
	(decf (clim3:vpos (contents-of scroller)) distance)
	(cond ((following-p scroller)
	       nil)
	      ((gesture-complete-p scroller gesture)
	       (move-rows-to scroller (bottom-position scroller)))
	      (t
	       (setf (gesture scroller) gesture))))))

;;; The wheel, a click next to the bar, and the commands below all end up
;;; here.
(defmethod clim3:scroll-by ((scroller follow-scroll) dh dv)
  (declare (ignore dh))
  (let ((position (clim3-ext:scroll-position scroller :vertical)))
    (unless (zerop dv)
      (scroll-down scroller dv))
    (/= position (clim3-ext:scroll-position scroller :vertical))))

(clim3:define-command view-lines ((count integer))
  (clim3:scroll-by-units (follower (current-demo)) :vertical :line count))

(clim3:define-command view-pages ((count integer))
  (clim3:scroll-by-units (follower (current-demo)) :vertical :page count))

(clim3:define-command view-oldest ()
  (setf (clim3:vpos (contents-of (follower (current-demo)))) 0))

(clim3:define-command jump-to-bottom ()
  (let ((scroller (follower (current-demo))))
    (setf (clim3:vpos (contents-of scroller)) (bottom-position scroller))))

(clim3:define-command view-sideways ((distance integer))
  (clim3:scroll-by (follower (current-demo)) distance 0))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; A zone in front of a FOLLOW-SCROLL that says how many rows have
;;; been added while the view was locked, next to a button that jumps
;;; to the bottom.  Nothing is shown when the scroll zone follows.
;;;
;;; Whether it follows is known only when it has been laid out.  This
;;; zone must therefore be laid out later, and that is when it decides
;;; what to show.

(defclass unseen-notice (clim3:scroll)
  ((%scroller :initarg :scroller :reader scroller)
   ;; What a row is called.
   (%noun :initarg :noun :reader noun)
   (%shown-count :initform nil :accessor shown-count)
   (%count-wrap :initform (clim3:wrap) :reader count-wrap)
   (%notice :accessor notice)))

(defmethod initialize-instance :after ((zone unseen-notice) &key)
  (setf (notice zone)
	(panel (clim3:border
		6
		(clim3:hbox*
		 (clim3:hbrick 8)
		 (clim3:center (count-wrap zone))
		 (clim3:hbrick 12)
		 (command-button "Jump to the bottom" 'jump-to-bottom)))
	       (clim3-gadgets:themed-background :role 'clim3:informational-message))))

(defmethod clim3-ext:impose-child-layouts :before ((zone unseen-notice))
  (let ((scroller (scroller zone)))
    (cond ((following-p scroller)
	   (setf (clim3:children zone) nil))
	  (t
	   (unless (eql (shown-count zone) (unseen-count scroller))
	     (setf (shown-count zone) (unseen-count scroller))
	     (setf (clim3:children (count-wrap zone))
		   (let ((count (unseen-count scroller)))
		     (label (format nil "~a new ~a~p"
				    (if (zerop count) "No" count)
				    (noun zone) count)
			    'clim3:informational-message))))
	   (setf (clim3:children zone) (notice zone))))))

(defmethod clim3-ext:impose-child-layouts :after ((zone unseen-notice))
  (let ((child (clim3:children zone)))
    (unless (null child)
      (setf (clim3-ext:hpos child)
	    (max 0 (floor (- (clim3:width zone) (clim3:width child)) 2)))
      (setf (clim3-ext:vpos child)
	    (max 0 (- (clim3:height zone) (clim3:height child) 12))))))

(defmethod clim3-ext:own-children-p ((zone unseen-notice))
  t)

;;; Return a zone that shows SCROLLER, its notice, and a scrollbar.
(defun follow-zone (scroller noun &optional color)
  (let ((background (if color (clim3:opaque color) (clim3-gadgets:themed-background)))
	(notice (make-instance 'unseen-notice :scroller scroller :noun noun)))
    (setf (clim3:depth background) 1000)
    (setf (clim3:depth scroller) 100)
    (clim3:hbox* (clim3:pile* scroller notice background)
		 (clim3-gadgets:vscrollbar scroller))))
