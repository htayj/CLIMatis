(cl:in-package #:clim3-gadgets)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class LIST-BOX.
;;;
;;; A list box is a choice that shows its items below each other in a
;;; scroller.  It is fast enough for thousands of items, because only the
;;; rows that are visible are laid out.
;;;
;;; A click selects one item.  If the mode is :SOME, then the gesture
;;; :SELECT-ALSO adds or removes an item, and :SELECT-RANGE selects
;;; everything between the item and the one that was clicked on before.
;;; A method on CLICK-ITEM can change this.

(defclass list-box (choice)
  ((%rows :initform (clim3:vtree) :reader rows)
   (%scroller :accessor list-scroller)
   ;; The index of the item where a range starts.
   (%range-start :initform 0 :accessor range-start)))

(defparameter *list-background* (clim3:make-color 1.0 1.0 1.0))

(defmethod make-item-container ((choice list-box))
  (setf (list-scroller choice) (scroller (rows choice) :horizontal nil))
  (framed (list-scroller choice) :background *list-background*))

(defmethod make-item-zone ((choice list-box) item)
  (make-standard-item-zone
   choice item
   (lambda (zone)
     (declare (ignore zone))
     (clim3:border 2 (clim3:left (coerce-to-label
				  (funcall (label-function choice) item)))))))

(defmethod backdrop-opacity ((zone item-zone))
  (+ (call-next-method)
     (if (and (typep (choice zone) 'list-box) (selected-p zone)) 0.5 0)))

(clim3:define-gesture :select-also (:button-press :button-1 :control))
(clim3:define-gesture :select-range (:button-press :button-1 :shift))

(defmethod click-gesture ((zone item-zone) event)
  (or (call-next-method)
      (if (typep (choice zone) 'list-box)
	  (find-if (lambda (name) (clim3:event-matches-p event name))
		   '(:select-also :select-range))
	  nil)))

;;; Return true if the zones of ROWS that are among ZONES are already in
;;; the right order.  POSITIONS maps each zone to its new position.
(defun rows-in-order-p (rows positions)
  (loop for index from 0 below (clim3:zone-count rows)
	for position = (gethash (clim3:find-zone rows index) positions)
	for previous = -1 then previous-position
	for previous-position = position
	always (< previous position)))

;;; Rows that stay are left alone, unless the order changes.
(defmethod arrange-item-zones ((choice list-box) zones)
  (let ((rows (rows choice))
	(positions (make-hash-table :test #'eq)))
    (loop for zone in zones
	  for position from 0
	  do (setf (gethash zone positions) position))
    (loop for index downfrom (1- (clim3:zone-count rows)) to 0
	  do (when (null (gethash (clim3:find-zone rows index) positions))
	       (clim3:delete-zone rows index)))
    (unless (rows-in-order-p rows positions)
      (loop until (zerop (clim3:zone-count rows))
	    do (clim3:delete-zone rows (1- (clim3:zone-count rows)))))
    (loop for zone in zones
	  for index from 0
	  do (unless (and (< index (clim3:zone-count rows))
			  (eq zone (clim3:find-zone rows index)))
	       (clim3:insert-zone rows zone index)))))

(defmethod (setf items) :after (new-items (choice list-box))
  (declare (ignore new-items))
  (setf (range-start choice) (cursor choice)))

(defun select-range (choice index)
  (setf (cursor choice) index)
  (let ((start (range-start choice)))
    (select-indexes choice (loop for i from (min start index)
				   to (max start index)
				 collect i))))

(defmethod click-item ((choice list-box) index gesture)
  (let ((gesture (if (eq (mode choice) :some) gesture :select)))
    (cond ((eq gesture :select-range)
	   (select-range choice index))
	  (t
	   (setf (cursor choice) index)
	   (setf (range-start choice) index)
	   (if (eq gesture :select-also)
	       (flip-index choice index)
	       (select-indexes choice (list index)))))))

;;; The number of rows to move by for a page.  One row of the old page
;;; remains visible.
(defun rows-per-page (choice)
  (let ((row (aref (item-zones choice) (cursor choice))))
    (clim3-ext:ensure-vsprawl-valid row)
    (max 1 (1- (floor (clim3:height (viewport (list-scroller choice)))
		      (max 1 (clim3-sprawl:size (clim3:vsprawl row))))))))

(defun row-for-key (choice key)
  (let ((last (1- (length (item-zones choice))))
	(cursor (cursor choice)))
    (flet ((limit (index) (max 0 (min last index))))
      (case key
	(:up (limit (1- cursor)))
	(:down (limit (1+ cursor)))
	(:page-up (limit (- cursor (rows-per-page choice))))
	(:page-down (limit (+ cursor (rows-per-page choice))))
	(:home 0)
	(:end last)
	(t nil)))))

(defun show-item (choice index)
  (clim3:scroll-into-view (aref (item-zones choice) index)))

(defmethod handle-choice-key ((choice list-box) keystroke)
  (destructuring-bind (&optional key &rest modifiers) keystroke
    (let ((index (row-for-key choice key)))
      (cond ((and (not (null index))
		  (or (null modifiers)
		      (and (equal modifiers '(:shift))
			   (eq (mode choice) :some))))
	     ;; What the client does can transfer control.
	     (show-item choice index)
	     (click-item choice index
			 (if (null modifiers) :select :select-range))
	     t)
	    ((equal keystroke '(#\Space))
	     (click-item choice (cursor choice)
			 :select-also)
	     t)
	    (t
	     nil)))))

;;; A list box can have any height, so client code decides on one, for
;;; example by means of a VFRAME.
(defun list-box (items &key (mode :one) value (label #'princ-to-string)
			 (test #'eql) on-change (enabled-p t))
  (check-type mode (member :one :some))
  (make-instance 'list-box
    :items items :mode mode :value value :label label :test test
    :on-change on-change :enabled-p enabled-p))
