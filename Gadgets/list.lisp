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
;;;
;;; A key that moves the mark also selects the item, or everything up to it
;;; together with the shift key.  If the mode is :SOME, then the control key
;;; leaves the selected items alone, and the space key adds or removes the
;;; item with the mark.

(defclass list-box (choice)
  ((%rows :initform (clim3:vtree) :reader rows)
   (%scroller :accessor list-scroller)
   ;; The index of the item where a range starts.
   (%range-start :initform 0 :accessor range-start)))

(defmethod make-item-container ((choice list-box))
  (setf (list-scroller choice) (scroller (rows choice) :horizontal nil))
  (framed (list-scroller choice) :background (themed-background :role 'clim3:editable-field)))

(defmethod make-item-zone ((choice list-box) item)
  (make-standard-item-zone
   choice item
   (lambda (zone)
     (declare (ignore zone))
     (metric-border :item-padding (clim3:left (coerce-to-label
				  (funcall (label-function choice) item)))))))

(defmethod feedback-thickness ((zone item-zone))
  (if (and (typep (choice zone) 'list-box) (selected-p zone)) 2 1))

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

(defmethod arrange-item-zones ((choice list-box) zones)
  (clim3-ext:set-tree-zones (rows choice) zones))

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

(defun move-cursor (choice index)
  (show-item choice index)
  (setf (cursor choice) index))

(defmethod handle-choice-key ((choice list-box) keystroke)
  (destructuring-bind (&optional key &rest modifiers) keystroke
    (let ((index (row-for-key choice key))
	  (some-p (eq (mode choice) :some)))
      (flet ((modifiers-p (&rest names)
	       (and (equal modifiers names)
		    (or (null names) some-p))))
	(cond ((and (not (null index)) (modifiers-p :control))
	       (move-cursor choice index)
	       t)
	      ((and (not (null index)) (or (modifiers-p) (modifiers-p :shift)))
	       ;; What the client does can transfer control.
	       (show-item choice index)
	       (click-item choice index
			   (if (null modifiers) :select :select-range))
	       t)
	      ((and (eql key #\Space) (or (modifiers-p) (modifiers-p :control)))
	       (click-item choice (cursor choice) :select-also)
	       t)
	      (t
	       nil))))))

;;; A list box can have any height, so client code decides on one, for
;;; example by means of a VFRAME.
(defun list-box (items &key (mode :one) value (label #'princ-to-string)
			 (test #'eql) on-change (enabled-p t))
  (check-type mode (member :one :some))
  (make-instance 'list-box
    :items items :mode mode :value value :label label :test test
    :on-change on-change :enabled-p enabled-p))
