(cl:in-package #:clim3-gadgets)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class SCROLLER.
;;;
;;; A scroller shows a part of a zone, together with scrollbars.  The
;;; VIEWPORT is the scroll zone that has the zone as its child.
;;;
;;; A key that moves the view is handled if it is offered to the scroller,
;;; which is the case when the scroller has the focus, or when a zone inside
;;; it has the focus and does not handle the key itself.

(defclass scroller (focus-mixin clim3:pile)
  ((%viewport :initarg :viewport :reader viewport)))

(defun overflows-p (viewport)
  (some (lambda (orientation)
	  (plusp (clim3-ext:scroll-limit viewport orientation)))
	'(:horizontal :vertical)))

(defun accepting-zone-inside-p (zone)
  (clim3-ext:map-over-children
   (lambda (child)
     (when (or (and (typep child 'clim3:focusable)
		    (clim3:accepts-focus-p child))
	       (accepting-zone-inside-p child))
       (return-from accepting-zone-inside-p t)))
   zone)
  nil)

(defun part-of-control-p (zone)
  (loop for ancestor = (clim3-ext:parent zone)
	  then (clim3-ext:parent ancestor)
	while (clim3:zone-p ancestor)
	  thereis (and (typep ancestor 'clim3:focusable)
		       (not (typep ancestor 'scroller)))))

;;; The scroller only needs the focus if there is no other way to have a key
;;; offered to it.
(defmethod clim3:accepts-focus-p ((zone scroller))
  (and (overflows-p (viewport zone))
       (not (part-of-control-p zone))
       (not (accepting-zone-inside-p (viewport zone)))))

;;; Otherwise a click on what a command has written would take the focus from
;;; the field in which the next command is typed.
(defmethod clim3-ext:press-gives-focus-p ((zone scroller) event)
  (declare (ignore event))
  nil)

;;; The mark is in front of the contents, but the pointer is never on it, or
;;; the wheel would not reach the view.
(defmethod clim3-ext:map-over-children-at-position
    (function (zone scroller) hpos vpos)
  (call-next-method (lambda (child hpos vpos)
		      (unless (typep child 'focus-mark)
			(funcall function child hpos vpos)))
		    zone hpos vpos))

(defun scroll-for-key (viewport keystroke)
  (flet ((scroll (orientation unit count)
	   (clim3:scroll-by-units viewport orientation unit count)))
    (cond ((equal keystroke '(:up)) (scroll :vertical :line -1))
	  ((equal keystroke '(:down)) (scroll :vertical :line 1))
	  ((equal keystroke '(:page-up)) (scroll :vertical :page -1))
	  ((equal keystroke '(:page-down)) (scroll :vertical :page 1))
	  ((equal keystroke '(:left)) (scroll :horizontal :line -1))
	  ((equal keystroke '(:right)) (scroll :horizontal :line 1))
	  ((equal keystroke '(:home)) (clim3:scroll-to viewport nil 0))
	  ((equal keystroke '(:end))
	   (clim3:scroll-to viewport nil
			    (clim3-ext:scroll-limit viewport :vertical)))
	  (t nil))))

(defmethod clim3:handle-event
    ((zone scroller) (event clim3:key-press-event))
  (or (scroll-for-key (viewport zone) (clim3:event-keystroke event))
      (call-next-method)))

;;; With :WHEN-NEEDED, ZONE fills the view and only a dimension in which
;;; it needs more room gets a scrollbar.
(defun scroller (zone &key (horizontal t) (vertical t) (bars :always))
  (unless (or horizontal vertical)
    (error "A scroller needs at least one scrollbar."))
  (ecase bars
    (:always
     (make-scroller (cond ((and horizontal vertical) (clim3:scroll zone))
			  (vertical (clim3:vscroll zone))
			  (t (clim3:hscroll zone)))))
    (:when-needed
     (make-automatic-scroller zone horizontal vertical))))

;;; The scroll position belongs to the viewport, not to this disposable
;;; visual. Keep the grid/box, viewport and focus owner connected even if
;;; the new scrollbar class has an entirely different child hierarchy.
(defclass scrollbar-holder (clim3:wrap)
  ((%viewport :initarg :viewport :reader viewport)
   (%orientation :initarg :orientation :reader orientation)))

(defun current-scrollbar (old viewport orientation)
  (let ((class (ecase orientation
                 (:vertical (vscrollbar-class *theme*))
                 (:horizontal (hscrollbar-class *theme*)))))
    (if (and old (eq (class-of old) (if (symbolp class) (find-class class) class)))
        old (make-instance class :scroller viewport))))

(defmethod clim3-ext:refresh-rendition ((holder scrollbar-holder))
  (let* ((old (clim3:child holder))
         (bar (current-scrollbar old (viewport holder) (orientation holder))))
    (unless (eq old bar) (setf (clim3:child holder) bar))))

(defun scrollbar-holder (viewport orientation)
  (let ((holder (make-instance 'scrollbar-holder :viewport viewport :orientation orientation)))
    (clim3-ext:refresh-rendition holder)
    holder))

(defun left-scrollbar-p ()
  (eq (treatment :scrollbar) :left-hatched))

;;; Keep the gaps outside the controls, so a press in the margin never
;;; pages the view. Changing the matrix leaves the view and holders attached
;;; to the very same parent, including while a control has focus.
(defun arrange-scrollbars (grid view)
  (let* ((left (left-scrollbar-p))
         (horizontal (clim3-ext:scrollable-p view :horizontal))
         (vertical (clim3-ext:scrollable-p view :vertical))
         (rows (cond ((not horizontal) 1) (left 3) (t 2)))
         (cols (cond ((not vertical) 1) (left 3) (t 2)))
         (column (if left (1- cols) 0))
         (old (clim3:children grid)))
    (unless (equal (array-dimensions old) (list rows cols))
      (let ((cells (make-array (list rows cols) :initial-element nil)))
        (flet ((holder (axis)
                 (or (loop for i below (array-total-size old)
                           for child = (row-major-aref old i)
                           when (and (typep child 'scrollbar-holder)
                                     (eq axis (orientation child))) return child)
                     (scrollbar-holder view axis))))
          (setf (aref cells 0 column) view)
          (when vertical
            (setf (aref cells 0 (if left 0 1)) (holder :vertical))
            (when left (setf (aref cells 0 1) (metric-hframe :scrollbar-gutter))))
          (when horizontal
            (setf (aref cells (1- rows) column) (holder :horizontal))
            (when left (setf (aref cells 1 column) (metric-vframe :scrollbar-bottom-gap))))
          (dotimes (i (array-total-size cells))
            (unless (row-major-aref cells i)
              (setf (row-major-aref cells i) (clim3:sponge))))
          (setf (clim3:children grid) cells))))))

(defmethod clim3-ext:refresh-rendition ((zone scroller))
  (arrange-scrollbars (first (clim3:children zone)) (viewport zone)))

(defun make-scroller (viewport)
  (let ((contents (clim3:grid (make-array '(0 0))))
        (scroller (make-instance 'scroller :viewport viewport)))
    (arrange-scrollbars contents viewport)
    (setf (clim3:children scroller)
          (list contents (make-instance 'focus-mark :gadget scroller)))
    scroller))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; A view that fills the space left by the bars.  Unlike VSCROLL it
;;; passes both sprawls on, because the bars depend on them.

(defclass filling-viewport
    (clim3-ext:changing-child-vsprawl-changes-vsprawl-mixin
     clim3-ext:changing-children-changes-vsprawl-mixin
     clim3:vscroll)
  ((%horizontal :initarg :horizontal :reader horizontal-p)
   (%vertical :initarg :vertical :reader vertical-p))
  (:default-initargs :vsprawl nil))

(defmethod clim3-ext:scrollable-p ((zone filling-viewport) orientation)
  (ecase orientation
    (:horizontal (horizontal-p zone))
    (:vertical (vertical-p zone))))

(defmethod clim3-layout::scrollee-width ((zone filling-viewport) width natural-width)
  (max width (call-next-method)))

(defun filling-width (zone width)
  (clim3-ext:ensure-hsprawl-valid zone)
  (clim3-layout::scrollee-width zone width (clim3-sprawl:size (clim3:hsprawl zone))))

(defmethod clim3-ext:compute-vsprawl ((zone filling-viewport))
  (let ((child (clim3:child zone)))
    (setf (clim3-ext:vsprawl zone)
	  (if (null child)
	      (clim3-sprawl:sprawl 0 0 nil)
	      (progn (clim3-ext:ensure-vsprawl-valid child)
		     (clim3:vsprawl child))))))

(defmethod clim3-ext:compute-vsprawl-for-width ((zone filling-viewport) width)
  (clim3-ext:vsprawl-for-width (clim3:child zone) (filling-width zone width)))

(defmethod clim3-ext:impose-child-layouts ((zone filling-viewport))
  (let ((child (clim3:child zone))
	(width (filling-width zone (clim3:width zone)))
	(height (clim3:height zone)))
    (cond ((vertical-p zone)
	   (clim3-layout::impose-vscroll-layout zone width height))
	  ((not (null child))
	   (clim3-ext:vsprawl-for-width child width)
	   (clim3-ext:impose-size child width height)
	   (clim3-layout::limit-child-position zone child)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class AUTOMATIC-SCROLLER.

(defclass automatic-scroller (scroller)
  ((%horizontal-bar :initarg :horizontal-bar :accessor horizontal-bar)
   (%vertical-bar :initarg :vertical-bar :accessor vertical-bar)))

;;; Automatic bars must be direct children. In particular, a bar that
;;; disappears mid-drag must immediately see its zero imposed width.
(defmethod clim3-ext:refresh-rendition ((zone automatic-scroller))
  (let* ((view (viewport zone)) (old-h (horizontal-bar zone)) (old-v (vertical-bar zone))
         (h (and old-h (current-scrollbar old-h view :horizontal)))
         (v (and old-v (current-scrollbar old-v view :vertical))))
    (unless (and (eq old-h h) (eq old-v v))
      (setf (horizontal-bar zone) h (vertical-bar zone) v
            (clim3:children zone)
            (remove nil (list view (second (clim3:children zone)) h v))))))

(defun make-automatic-scroller (child horizontal vertical)
  (let* ((view (make-instance 'filling-viewport :child child
		 :horizontal horizontal :vertical vertical))
	 (hbar (and horizontal (hscrollbar view)))
         (vbar (and vertical (vscrollbar view)))
	 (zone (make-instance 'automatic-scroller :viewport view
		 :horizontal-bar hbar :vertical-bar vbar)))
    (setf (clim3:children zone)
	  (remove nil (list view (make-instance 'focus-mark :gadget zone)
			    hbar vbar)))
    zone))

(defun scroll-sprawl (sprawl bar)
  (if (null bar)
      sprawl
      (clim3-sprawl:sprawl 0 (clim3-sprawl:size sprawl) nil)))

(defmethod clim3-ext:compute-hsprawl ((zone automatic-scroller))
  (clim3-ext:ensure-hsprawl-valid (viewport zone))
  (setf (clim3-ext:hsprawl zone)
	(scroll-sprawl (clim3:hsprawl (viewport zone)) (horizontal-bar zone))))

(defmethod clim3-ext:compute-vsprawl ((zone automatic-scroller))
  (clim3-ext:ensure-vsprawl-valid (viewport zone))
  (setf (clim3-ext:vsprawl zone)
	(scroll-sprawl (clim3:vsprawl (viewport zone)) (vertical-bar zone))))

(defmethod clim3-ext:compute-height-depends-on-width-p ((zone automatic-scroller))
  (or (horizontal-bar zone)
      (clim3-ext:height-depends-on-width-p (viewport zone))))

(defun needed-bar-height (zone width)
  (let ((bar (horizontal-bar zone)))
    (if (and bar (> (filling-width (viewport zone) width) width))
	(+ (metric :scrollbar-bottom-gap)
           (clim3-sprawl:size (clim3-ext:vsprawl-for-width bar width)))
	0)))

(defmethod clim3-ext:compute-vsprawl-for-width ((zone automatic-scroller) width)
  (scroll-sprawl (add-space (clim3-ext:vsprawl-for-width (viewport zone) width)
			    (needed-bar-height zone width))
		 (vertical-bar zone)))

;;; The client can set the sprawls of the scroller.  Ask the view itself
;;; what it needs at the full width.  If a vertical bar is needed then,
;;; keep it and check once more whether a horizontal one is needed too.
(defun automatic-view-size (zone width height)
  (let ((bar (vertical-bar zone))
	(h (max 0 (- height (needed-bar-height zone width)))))
    (if (and bar (> (clim3-sprawl:size
		     (clim3-ext:vsprawl-for-width (viewport zone) width)) h))
	(let ((w (max 0 (- width (metric :scrollbar-gutter)
                            (clim3-sprawl:size (clim3:hsprawl bar))))))
	  (values w (max 0 (- height (needed-bar-height zone w)))))
	(values width h))))

(defmethod clim3-ext:impose-child-layouts ((zone automatic-scroller))
  (clim3-ext:map-over-children #'clim3-ext:ensure-hsprawl-valid zone)
  (let ((width (clim3:width zone)) (height (clim3:height zone)))
    (multiple-value-bind (w h) (automatic-view-size zone width height)
      (flet ((place (child x y width height)
	       (when child
		 (clim3-ext:vsprawl-for-width child width)
		 (impose-area child x y width height))))
        (let* ((left (left-scrollbar-p))
               (x (if left (- width w) 0))
               (vwidth (max 0 (- width w (metric :scrollbar-gutter))))
               (hheight (max 0 (- height h (metric :scrollbar-bottom-gap)))))
          (place (viewport zone) x 0 w h)
          (place (second (clim3:children zone)) 0 0 width height)
          (place (horizontal-bar zone) x (- height hheight) w hheight)
          (place (vertical-bar zone) (if left 0 (- width vwidth)) 0 vwidth h))))))
