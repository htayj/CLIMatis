(cl:in-package #:clim3-gadgets)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Marks.
;;;
;;; A mark is next to a label, and it shows whether what the label stands
;;; for is selected.  The GADGET of a mark is a toggle or an item zone.
;;; The classes are supplied by the theme.

(defclass selection-mark (part) ())

(defgeneric selected-p (gadget))

(defmethod clim3-ext:appearance ((mark selection-mark))
  (selected-p (gadget mark)))

(defun coerce-to-label (label)
  (if (stringp label) (text label) label))

(defclass mark-holder (clim3:wrap) ())

(defun marked-label (mark label)
  (metric-border
   :choice-padding
   (clim3:hbox* (clim3:hsnug (clim3:center (make-instance 'mark-holder :child mark)))
                (metric-hframe :choice-gap)
                (clim3:left (coerce-to-label label)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class TOGGLE.
;;;
;;; The value of a toggle is true or false.  It changes when the user
;;; clicks on the toggle, or types a space while the toggle has the
;;; focus.

(defclass toggle (decorated release-mixin value-gadget focus-mixin
		  highlight-mixin)
  ())

(defmethod selected-p ((toggle toggle))
  (not (null (value toggle))))

(defmethod (setf value) :around (new-value (toggle toggle))
  (call-next-method (not (null new-value)) toggle)
  new-value)

(defmethod initialize-instance :after ((toggle toggle) &key label)
  (setf (content toggle)
	(marked-label (make-instance (check-mark-class *theme*) :gadget toggle)
		      label))
  (setf (clim3:children toggle)
	(list (content toggle)
	      (make-instance 'backdrop :gadget toggle)
	      (make-instance 'focus-mark :gadget toggle)
	      (make-instance 'cover :gadget toggle))))

;;; LABEL is a string or a zone.
(defun toggle (label &key value on-change (enabled-p t))
  (make-instance 'toggle
    :label label :value (not (null value))
    :on-change on-change :enabled-p enabled-p))

(defun flip (toggle)
  (commit-value toggle (not (value toggle))))

(defmethod clicked ((toggle toggle) gesture)
  (declare (ignore gesture))
  (flip toggle))

(defmethod clim3:handle-event
    ((toggle toggle) (event clim3:key-press-event))
  (cond ((and (equal (clim3:event-keystroke event) '(#\Space))
	      (active-p toggle))
	 (flip toggle)
	 t)
	(t
	 (call-next-method))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class CHOICE.
;;;
;;; A choice shows a list of items, which can be any objects.  If the MODE
;;; is :ONE, then the value is the item that is selected, or NIL if there
;;; is none.  If it is :SOME, then the value is a list of the items that
;;; are selected, in the order of the items.
;;;
;;; Two items are the same if they satisfy TEST.  LABEL is a function
;;; that returns a string or a zone for an item.

(defclass choice (decorated value-gadget focus-mixin)
  ((%items :initform '() :reader items)
   ;; A vector with the zone of each item.
   (%item-zones :initform #() :accessor item-zones)
   ;; A table that maps an item to its index, or NIL if there can not be
   ;; any for the test.
   (%item-table :initform nil :accessor item-table)
   (%mode :initarg :mode :reader mode)
   (%label :initarg :label :reader label-function)
   (%test :initarg :test :reader test)
   ;; The index of the item that the next key is for.
   (%cursor :initform 0 :accessor cursor)))

(defgeneric (setf items) (new-items choice))

;;; Return a new zone for ITEM.
(defgeneric make-item-zone (choice item))

;;; Return a zone that will contain the zones of the items.
(defgeneric make-item-container (choice))

;;; Make ZONES, some of which can already be there, what the container
;;; contains.
(defgeneric arrange-item-zones (choice zones))

(defun item-index (choice item)
  (if (null (item-table choice))
      (position item (items choice) :test (test choice))
      (values (gethash item (item-table choice)))))

(defun make-item-table (items test)
  (let ((standard-test
	  (find-if (lambda (name)
		     (or (eq test name) (eq test (fdefinition name))))
		   '(eq eql equal equalp))))
    (cond ((null standard-test)
	   (loop for (item . rest) on items
		 do (when (member item rest :test test)
		      (duplicate-item item)))
	   nil)
	  (t
	   (let ((table (make-hash-table :test standard-test)))
	     (loop for item in items
		   for index from 0
		   do (unless (null (gethash item table))
			(duplicate-item item))
		      (setf (gethash item table) index))
	     table)))))

(defun duplicate-item (item)
  (error "The item ~s occurs more than once." item))

(defun existing-index (choice item)
  (or (item-index choice item)
      (error "The value ~s is not one of the items." item)))

(defun items-at (choice indexes)
  (loop for index in indexes
	collect (item (aref (item-zones choice) index))))

;;; Return a sorted list of the indexes of the items that are selected.
;;; The value can come from the client, so an object in it that is not an
;;; item is ignored.
(defun selected-indexes (choice)
  (let ((value (value choice)))
    (ecase (mode choice)
      (:one (let ((index (item-index choice value)))
	      (if (null index) '() (list index))))
      (:some (sort (remove nil (mapcar (lambda (item) (item-index choice item))
				       value))
		   #'<)))))

(defun value-for-indexes (choice indexes)
  (let ((items (items-at choice indexes)))
    (ecase (mode choice)
      (:one (first items))
      (:some items))))

;;; The value is made to consist of the items themselves instead of
;;; objects that are the same according to the test.
(defun normalized-value (choice value)
  (ecase (mode choice)
    (:one
     (if (and (null value) (null (item-index choice value)))
	 nil
	 (value-for-indexes choice (list (existing-index choice value)))))
    (:some
     (value-for-indexes
      choice
      (sort (remove-duplicates
	     (mapcar (lambda (item) (existing-index choice item)) value))
	    #'<)))))

(defmethod (setf value) :around (new-value (choice choice))
  (call-next-method (normalized-value choice new-value) choice)
  new-value)

;;; An item that is EQL to an old one keeps its zone.  The items that are
;;; still there according to the test remain selected.
(defmethod (setf items) (new-items (choice choice))
  (let* ((new-items (copy-list new-items))
	 (new-table (make-item-table new-items (test choice)))
	 (selected (items-at choice (selected-indexes choice)))
	 (current (if (< (cursor choice) (length (item-zones choice)))
		      (items-at choice (list (cursor choice)))
		      '()))
	 (old-zones (make-hash-table :test #'eql)))
    (loop for zone across (item-zones choice)
	  do (setf (gethash (item zone) old-zones) zone))
    (let ((zones (loop for item in new-items
		       collect (or (gethash item old-zones)
				   (make-item-zone choice item)))))
      (setf (slot-value choice '%items) new-items)
      (setf (item-table choice) new-table)
      (setf (item-zones choice) (coerce zones 'vector))
      (loop for zone in zones
	    for index from 0
	    do (setf (index zone) index))
      (arrange-item-zones choice zones))
    (setf (cursor choice)
	  (or (if (null current) nil (item-index choice (first current)))
	      (max 0 (min (cursor choice) (1- (length new-items))))))
    (setf (value choice)
	  (value-for-indexes
	   choice
	   (sort (remove nil (mapcar (lambda (item) (item-index choice item))
				     selected))
		 #'<))))
  new-items)

(defmethod initialize-instance :after
    ((choice choice) &key items value &allow-other-keys)
  (setf (slot-value choice '%value) nil)
  (setf (content choice) (make-item-container choice))
  (setf (clim3:children choice)
	(list (content choice)
	      (make-instance 'cover :gadget choice)))
  (setf (items choice) items)
  (setf (value choice) value)
  (let ((selected (selected-indexes choice)))
    (unless (null selected)
      (setf (cursor choice) (first selected)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class ITEM-ZONE.

(defclass item-zone (decorated release-mixin highlight-mixin)
  ((%choice :initarg :choice :reader choice)
   (%item :initarg :item :reader item)
   (%index :accessor index)))

(defmethod active-p ((zone item-zone))
  (active-p (choice zone)))

(defmethod selected-p ((zone item-zone))
  (let ((choice (choice zone))
	(item (item zone)))
    (ecase (mode choice)
      (:one (eql (item-index choice (value choice)) (index zone)))
      (:some (and (member item (value choice) :test (test choice)) t)))))

(defmethod marked-p ((zone item-zone))
  (and (focused-p (choice zone))
       (= (index zone) (cursor (choice zone)))))

(defun make-standard-item-zone (choice item content)
  (let ((zone (make-instance 'item-zone :choice choice :item item)))
    (setf (content zone) (funcall content zone))
    (setf (clim3:children zone)
	  (list (content zone)
		(make-instance 'backdrop :gadget zone)
		(make-instance 'focus-mark :gadget zone)))
    zone))

;;; This function is called when the user clicks on the item with the
;;; index INDEX.  GESTURE is what CLICK-GESTURE returned.
(defgeneric click-item (choice index gesture))

(defmethod clicked ((zone item-zone) gesture)
  (click-item (choice zone) (index zone) gesture))

;;; The item takes the press, so the choice does not see it.
(defmethod clim3:handle-event :before
    ((zone item-zone) (event clim3:button-press-event))
  (when (and (not (null (click-gesture zone event))) (active-p zone))
    (clim3-ext:focus-in-place (choice zone))))

;;; The choice can be larger than the view, and the mark is on one item.
(defmethod clim3-ext:show-focus-area ((choice choice))
  (let ((zones (item-zones choice))
	(cursor (cursor choice)))
    (when (< cursor (length zones))
      (clim3:scroll-into-view (aref zones cursor)))))

;;; Make the items at INDEXES, which is a sorted list, the selected ones
;;; on behalf of the user.
(defun select-indexes (choice indexes)
  (unless (equal indexes (selected-indexes choice))
    (commit-value choice (value-for-indexes choice indexes))))

(defun flip-index (choice index)
  (let ((indexes (selected-indexes choice)))
    (select-indexes choice (if (member index indexes)
			       (remove index indexes)
			       (merge 'list (list index) indexes #'<)))))

;;; Handle the key KEYSTROKE and return true, or return NIL if it means
;;; nothing.  There is at least one item.
(defgeneric handle-choice-key (choice keystroke))

(defmethod clim3:handle-event
    ((choice choice) (event clim3:key-press-event))
  (or (and (active-p choice)
	   (not (null (items choice)))
	   (handle-choice-key choice (clim3:event-keystroke event)))
      (call-next-method)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Classes RADIO-BOX and CHECK-BOX.
;;;
;;; All items are visible, below each other or next to each other.

(defclass box (choice)
  ((%orientation :initarg :orientation :reader orientation)))

(defclass radio-box (box)
  ()
  (:default-initargs :mode :one))

(defclass check-box (box)
  ()
  (:default-initargs :mode :some))

(defmethod make-item-container ((choice box))
  (ecase (orientation choice)
    (:horizontal (clim3:hbox '()))
    (:vertical (clim3:vbox '()))))

(defmethod arrange-item-zones ((choice box) zones)
  (setf (clim3:children (content choice)) zones))

(defgeneric mark-class (box))

(defmethod mark-class ((choice radio-box))
  (radio-mark-class *theme*))

(defmethod mark-class ((choice check-box))
  (check-mark-class *theme*))

(defmethod clim3-ext:refresh-rendition ((holder mark-holder))
  (let* ((old (clim3:child holder)) (owner (gadget old))
         (class (if (typep owner 'toggle) (check-mark-class *theme*)
                    (mark-class (choice owner)))))
    (unless (eq (class-of old) (if (symbolp class) (find-class class) class))
      (setf (clim3:child holder) (make-instance class :gadget owner)))))

(defmethod make-item-zone ((choice box) item)
  (make-standard-item-zone
   choice item
   (lambda (zone)
     (marked-label (make-instance (mark-class choice) :gadget zone)
		   (funcall (label-function choice) item)))))

(defmethod click-item ((choice radio-box) index gesture)
  (declare (ignore gesture))
  (setf (cursor choice) index)
  (select-indexes choice (list index)))

(defmethod click-item ((choice check-box) index gesture)
  (declare (ignore gesture))
  (setf (cursor choice) index)
  (flip-index choice index))

(defun next-index (choice keystroke)
  (let ((distance (cond ((member keystroke '((:up) (:left)) :test #'equal) -1)
			((member keystroke '((:down) (:right)) :test #'equal) 1)
			(t nil))))
    (if (null distance)
	nil
	(max 0 (min (1- (length (item-zones choice)))
		    (+ (cursor choice) distance))))))

;;; In a radio box, the item that the cursor moves to is selected.
(defmethod handle-choice-key ((choice radio-box) keystroke)
  (let ((index (if (equal keystroke '(#\Space))
		   (cursor choice)
		   (next-index choice keystroke))))
    (unless (null index)
      (click-item choice index :select)
      t)))

(defmethod handle-choice-key ((choice check-box) keystroke)
  (let ((index (next-index choice keystroke)))
    (cond ((not (null index))
	   (setf (cursor choice) index)
	   t)
	  ((equal keystroke '(#\Space))
	   (click-item choice (cursor choice) :select)
	   t)
	  (t
	   nil))))

(defun make-box (class items &key value (label #'princ-to-string) (test #'eql)
			       (orientation :vertical) on-change (enabled-p t))
  (check-type orientation (member :horizontal :vertical))
  (make-instance class
    :items items :value value :label label :test test
    :orientation orientation :on-change on-change :enabled-p enabled-p))

(defun radio-box (items &rest arguments
		  &key value label test orientation on-change enabled-p)
  (declare (ignore value label test orientation on-change enabled-p))
  (apply #'make-box 'radio-box items arguments))

(defun check-box (items &rest arguments
		  &key value label test orientation on-change enabled-p)
  (declare (ignore value label test orientation on-change enabled-p))
  (apply #'make-box 'check-box items arguments))
