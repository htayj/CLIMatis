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
;;; depends only on where the view ends up.
;;;
;;; The rows can be any zones.  A row whose height depends on its width
;;; has a method on FIT-ROW.  Only the last row may change its height,
;;; except when the width changes.

(defclass follow-scroll (clim3:scroll clim3:visit clim3:clickable)
  ((%following-p :initform t :accessor following-p)
   ;; The number of rows added since the view was locked.
   (%unseen-count :initform 0 :accessor unseen-count)
   ;; The width that the rows have been told to fit in, or NIL.
   (%row-width :initform nil :accessor row-width))
  (:default-initargs :children (clim3:vtree)))

(defun rows-of (scroller)
  (clim3:children scroller))

;;; Have ROW choose its height so that it fits in WIDTH, and record
;;; both by calling SET-ROW-SIZE.
(defgeneric fit-row (row width)
  (:method (row width)
    (declare (ignore row width))
    nil))

(defun set-row-size (row width height)
  (setf (clim3:hsprawl row) (clim3-sprawl:sprawl width width width))
  (setf (clim3:vsprawl row) (clim3-sprawl:sprawl height height height)))

(defun natural-height (zone)
  (clim3-ext:ensure-vsprawl-valid zone)
  (clim3-sprawl:size (clim3:vsprawl zone)))

;;; The position of the rows for which the last row is at the bottom of
;;; the view, or at its place below the others if there is room for all
;;; of them.
(defun bottom-position (scroller)
  (min 0 (- (clim3:height scroller) (natural-height (rows-of scroller)))))

(defun move-rows-to (scroller position)
  (let* ((bottom (bottom-position scroller))
	 (position (max bottom (min 0 position))))
    (setf (clim3-ext:vpos (rows-of scroller)) position)
    (setf (following-p scroller) (= position bottom))
    (when (following-p scroller)
      (setf (unseen-count scroller) 0))))

(defmethod clim3-ext:notify-child-position-changed :after
    (child (scroller follow-scroll))
  (move-rows-to scroller (clim3:vpos child)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Changing the rows.

;;; Give ROW the height that it needs.  This function must be called
;;; when the contents of a row have changed.
(defun refit-row (scroller row)
  (unless (null (row-width scroller))
    (fit-row row (row-width scroller))))

(defun append-row (scroller row)
  (let ((rows (rows-of scroller)))
    (refit-row scroller row)
    (clim3:insert-zone rows row (clim3:zone-count rows))
    (unless (following-p scroller)
      (incf (unseen-count scroller)))))

(defun remove-oldest-row (scroller)
  (let* ((rows (rows-of scroller))
	 (height (natural-height (clim3:find-zone rows 0)))
	 (position (min 0 (+ (clim3:vpos rows) height))))
    (clim3:delete-zone rows 0)
    ;; When following, the position is not up to date before the next
    ;; layout, but it must remain what the user sees.
    (if (following-p scroller)
	(setf (clim3-ext:vpos rows) position)
	(move-rows-to scroller position))))

(defun remove-all-rows (scroller)
  (let ((rows (rows-of scroller)))
    (loop until (zerop (clim3:zone-count rows))
	  do (clim3:delete-zone rows 0))
    (move-rows-to scroller 0)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Layout.

;;; Return the row at the top of the view.  There is at least one row.
(defun top-row (scroller)
  (let* ((rows (rows-of scroller))
	 (distance (- (clim3:vpos rows)))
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

(defun fit-all-rows (scroller width)
  (let ((rows (rows-of scroller)))
    (setf (row-width scroller) width)
    (dotimes (index (clim3:zone-count rows))
      (fit-row (clim3:find-zone rows index) width))))

;;; Make the rows fit in WIDTH.  The row at the top of the view stays
;;; there.
(defun change-row-width (scroller width)
  (if (following-p scroller)
      (fit-all-rows scroller width)
      (let* ((rows (rows-of scroller))
	     (row (top-row scroller))
	     (hidden (- (+ (clim3:vpos rows) (clim3:offset row)))))
	(fit-all-rows scroller width)
	(setf (clim3-ext:vpos rows)
	      (- (+ (clim3:offset row)
		    (max 0 (min hidden (1- (natural-height row))))))))))

(defmethod clim3-ext:impose-child-layouts ((scroller follow-scroll))
  (let ((rows (rows-of scroller))
	(width (clim3:width scroller)))
    (unless (eql width (row-width scroller))
      (change-row-width scroller width))
    (setf (clim3-ext:hpos rows) 0)
    (clim3-ext:impose-size rows width (natural-height rows))
    (move-rows-to scroller
		  (if (following-p scroller)
		      (bottom-position scroller)
		      (clim3:vpos rows)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Moving the view.  A demo that has a FOLLOW-SCROLL has a method on
;;; FOLLOWER, and the names of these commands among its own.

(defgeneric follower (demo))

(defparameter *scrolled-line-height* 20)

;;; Show what is DISTANCE pixels further down.
(defun scroll-down (scroller distance)
  (decf (clim3:vpos (rows-of scroller)) distance))

(clim3:define-command view-lines ((count integer))
  (scroll-down (follower (current-demo)) (* count *scrolled-line-height*)))

(clim3:define-command view-pages ((count integer))
  (let ((scroller (follower (current-demo))))
    (scroll-down scroller
		 (* count (max *scrolled-line-height*
			       (- (clim3:height scroller)
				  *scrolled-line-height*))))))

(clim3:define-command view-oldest ()
  (setf (clim3:vpos (rows-of (follower (current-demo)))) 0))

(clim3:define-command jump-to-bottom ()
  (let ((scroller (follower (current-demo))))
    (setf (clim3:vpos (rows-of scroller)) (bottom-position scroller))))

;;; The wheel arrives as buttons 4 and 5.
(defmethod clim3:enter progn ((scroller follow-scroll))
  (clim3:attention scroller))

(defmethod clim3:leave progn ((scroller follow-scroll))
  (clim3:at-ease scroller))

(defmethod clim3:button-press progn ((scroller follow-scroll) button)
  (case (first button)
    (:button-4 (scroll-down scroller (* -3 *scrolled-line-height*)))
    (:button-5 (scroll-down scroller (* 3 *scrolled-line-height*)))))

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
	       (clim3:make-color 1.0 0.93 0.65))))

(defmethod clim3-ext:impose-child-layouts :before ((zone unseen-notice))
  (let ((scroller (scroller zone)))
    (cond ((following-p scroller)
	   (setf (clim3:children zone) nil))
	  (t
	   (unless (eql (shown-count zone) (unseen-count scroller))
	     (setf (shown-count zone) (unseen-count scroller))
	     (setf (clim3:children (count-wrap zone))
		   (label (format nil "~d new ~a~:*~:*~p"
				  (unseen-count scroller) (noun zone)))))
	   (setf (clim3:children zone) (notice zone))))))

(defmethod clim3-ext:impose-child-layouts :after ((zone unseen-notice))
  (let ((child (clim3:children zone)))
    (unless (null child)
      (setf (clim3-ext:hpos child)
	    (max 0 (floor (- (clim3:width zone) (clim3:width child)) 2)))
      (setf (clim3-ext:vpos child)
	    (max 0 (- (clim3:height zone) (clim3:height child) 12))))))

;;; Return a zone that shows SCROLLER, its notice, and a scrollbar.
(defun follow-zone (scroller noun &optional (color (clim3:make-color 1 1 1)))
  (let ((background (clim3:opaque color))
	(notice (make-instance 'unseen-notice :scroller scroller :noun noun)))
    (setf (clim3:depth background) 1000)
    (setf (clim3:depth scroller) 100)
    (clim3:hbox* (clim3:pile* scroller notice background)
		 (clim3-gadgets:vscrollbar scroller))))
