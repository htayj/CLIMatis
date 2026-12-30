(cl:in-package #:clim3-application)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Pickers.
;;;
;;; A picker is a zone beside a field, in which the user can point at an
;;; object in place of typing it, such as a calendar for a date.  It is for
;;; the innermost part of the text at the caret that has one, and it follows
;;; the text and the caret.
;;;
;;; A picker answers as any other zone does, with presentations or by calling
;;; SUPPLY.  The field has the focus all the time, so nothing in a picker ever
;;; gets it, and the picker goes away when the user leaves the field.

;;; Return a zone in which the user can choose a member of TYPE, or NIL.
;;; OBJECT is the one that the text stands for, or NIL if there is none.  A
;;; method has no effects.  It is called again when OBJECT is another one, and
;;; what is shown is updated then.
(defgeneric clim3:make-picker (type object view))

(defmethod clim3:make-picker (type object view)
  (declare (ignore type object view))
  nil)

(defmethod clim3:make-picker ((type clim3:and-type) object view)
  (clim3:make-picker (clim3-presentation::leading-type type) object view))

(defmethod clim3:make-picker ((type clim3:satisfying-type) object view)
  (clim3:make-picker (clim3-presentation::leading-type type) object view))

;;; Either :ON-DEMAND, if the user has to ask for a picker with the gesture
;;; :PICKER, or :ALWAYS.
(defvar clim3:*show-pickers* :on-demand)

(defclass picker-zone (clim3-gadgets:transient-zone) ())

;;; The picker begins where the part of the text begins that it is for.
(defmethod clim3-layout::anchor-indent ((floating picker-zone))
  (let* ((field (clim3-layout::anchor floating))
	 (picker (picker field))
	 (indices (indices field)))
    (if (or (null picker) (null indices))
	0
	(clim3-gadgets::index-hpos
	 field
	 (aref indices (min (start picker) (1- (length indices))))))))

(defclass picker ()
  ((%wrap :initform (clim3:wrap) :reader picker-wrap)
   ;; The zone around the wrap while it is shown, or NIL.
   (%transient :initform nil :accessor transient)
   ;; Where the part starts that the picker is for.
   (%start :initform 0 :accessor start)
   ;; Only this request can be answered from inside the picker.
   (%requests :initform '() :accessor picker-requests)
   ;; What the picker was made for.  See PICKER-PLACES.
   (%places :initform '() :accessor places)))

(defun picker-shown-p (field)
  (let ((picker (picker field)))
    (and (not (null picker))
	 (not (null (transient picker)))
	 (not (null (clim3-ext:parent (transient picker)))))))

(defun inside-picker-p (zone)
  (loop for ancestor = (clim3-ext:parent zone)
	  then (clim3-ext:parent ancestor)
	while (clim3:zone-p ancestor)
	  when (typep ancestor 'picker-zone) return ancestor))

(defmethod clim3:accepts-focus-p :around ((zone clim3:focusable))
  (and (call-next-method) (not (inside-picker-p zone))))

;;; Return a list with an element (TYPE START OBJECTS) for each part of the
;;; text at the caret, innermost first, and one for all of the text.  OBJECTS
;;; is a list of the object that the part stands for, or NIL.
(defun picker-places (reading caret)
  (append (loop for (type start) in (clim3-presentation::parts-at reading caret)
		collect (list type start
			      (loop for (parsed-type parsed-start nil object)
				      in (clim3-presentation::parsed reading)
				    when (and (eq parsed-type type)
					      (= parsed-start start))
				      return (list object))))
	  (list (list (clim3-presentation::reading-type reading)
		      0 (objects-of reading)))))

;;; A parser can make a fresh type each time.  Compare its parameters,
;;; including types inside them, without following a circular value forever.
;;; When in doubt, make a new picker.
(defun same-picker-type-p (type1 type2)
  (let ((left 256))
    (labels ((same-slot-p (a b name)
	       (if (slot-boundp a name)
		   (and (slot-boundp b name)
			;; Identical labels need not mean identical choices.
			(if (eq name 'clim3-presentation::%choices)
			    (same-choices-p (slot-value a name) (slot-value b name))
			    (same (slot-value a name) (slot-value b name))))
		   (not (slot-boundp b name))))
	     (same-choices-p (a b)
	       (or (eq a b)
		   (and (plusp (decf left)) (consp a) (consp b)
			(eql (car a) (car b)) (same-choices-p (cdr a) (cdr b)))))
	     (same (a b)
	       (cond ((eql a b) t)
		     ((minusp (decf left)) nil)
		     ((typep a 'clim3:presentation-type)
		      (and (eq (class-of a) (class-of b))
			   (loop for slot in (closer-mop:class-slots (class-of a))
				 always (same-slot-p a b (closer-mop:slot-definition-name slot)))))
		     ((and (consp a) (consp b))
		      (and (same (car a) (car b)) (same (cdr a) (cdr b))))
		     ((and (simple-vector-p a) (simple-vector-p b))
		      (and (= (length a) (length b)) (every #'same a b)))
		     (t (clim3-ext:same-value-p a b)))))
      (same type1 type2))))

(defun same-places-p (places1 places2)
  (and (= (length places1) (length places2))
       (loop for (type1 start1 objects1) in places1
	     for (type2 start2 objects2) in places2
	     always (and (= start1 start2)
			 (clim3-update::same-p objects1 objects2)
			 (same-picker-type-p type1 type2)))))

;;; The last place is for the entire field, after all the parts.
(defun make-picker-for (places view)
  (loop for (type start objects) in places
	for index from 0
	for zone = (clim3:make-picker type (first objects) view)
	do (unless (null zone)
	     (return (values zone start type index)))))

(defun hide-picker (field)
  (let ((picker (shiftf (picker field) nil)))
    (unless (or (null picker) (null (transient picker)))
      (clim3-gadgets:hide-edge-zone (transient picker)))))

;;; With :ALWAYS, the picker comes back when there is something new to choose.
(defun dismiss-picker (field)
  (let ((places (places (picker field))))
    (hide-picker field)
    (when (eq clim3:*show-pickers* :always)
      (let ((picker (make-instance 'picker)))
	(setf (places picker) places
	      (picker field) picker)))))

(defun show-picker (field picker zone)
  (clim3:update (picker-wrap picker) zone)
  (when (null (transient picker))
    (setf (transient picker)
	  (clim3-gadgets:show-edge-zone
	   (clim3-ext:root-zone field) (picker-wrap picker) :below 'picker-zone
	   :anchor field))))

(defun picker-possible-p (field)
  (and (in-window-of-p field clim3:*port*)
       (eq (focused-zone-of field) field)
       (field-current-p (host field) field)))

;;; A picker has a private destination, even for a field that asks for
;;; nothing.  Do not add it to the requests of the rest of the window.
(defclass picker-request (part-request)
  ((%index :initarg :index :reader place-index)))

;;; Use the same insertion and labeling as for any other part.  A picker
;;; for the entire field replaces all its text without leaving the field.
(defmethod range ((request picker-request))
  (let* ((field (field request))
	 (part (nth (place-index request)
		    (clim3-presentation::parts-at (reading field) (known-caret field)))))
    (if (null part)
	(cons 0 (length (clim3-gadgets:value field)))
	(cons (aref (indices field) (second part)) (aref (indices field) (third part))))))

(defmethod clim3-presentation::requests-for-zone ((zone clim3:zone))
  (let ((floating (inside-picker-p zone)))
    (if (null floating)
	(call-next-method)
	(let* ((field (clim3-layout::anchor floating))
	       (picker (picker field)))
	  (when (and (not (null picker)) (eq floating (transient picker))
		     (picker-possible-p field))
	    (picker-requests picker))))))

;;; The callback can dismiss or replace the picker before supplying an
;;; object.  Keep its private destination and never fall back to the
;;; requests of the window.  SUPPLY-TO checks that it is still current.
(defun supply-source (zone)
  (let ((floating (inside-picker-p zone)))
    (if floating
	(or (first (clim3-presentation::requests-for-zone zone)) floating)
	zone)))

(defmethod clim3-presentation::requests-for-zone ((request picker-request))
  (list request))

(defmethod clim3-presentation::requests-for-zone ((zone picker-zone))
  nil)

;;; A gadget can supply an object in its event handler or in a callback
;;; such as the one at the end of a drag.
(defmethod clim3:handle-event :around ((zone clim3:zone) event)
  (let ((clim3-presentation::*supply-source* (supply-source zone)))
    (call-next-method)))

(defmethod clim3-gadgets:value-changed :around
    ((gadget clim3-gadgets:value-gadget) value)
  (let ((clim3-presentation::*supply-source* (supply-source gadget)))
    (call-next-method)))

(defmethod clim3-gadgets:value-dragged :around
    ((gadget clim3-gadgets:value-gadget) value)
  (let ((clim3-presentation::*supply-source* (supply-source gadget)))
    (call-next-method)))

(defmethod clim3-presentation::supply-to
    ((request picker-request) object label gesture)
  (declare (ignore object label gesture))
  (let* ((field (field request))
	 (picker (picker field))
	 (clim3-presentation::*supply-source* nil))
    (when (and (not (null picker)) (picker-shown-p field)
	       (eq request (first (picker-requests picker)))
	       (picker-possible-p field) (up-to-date-p field))
      (call-next-method))))

;;; Show the picker for what is at the caret now, or none if there is none.
(defun update-picker (field)
  (let* ((reading (reading field))
	 (places (picker-places reading (known-caret field)))
	 (picker (picker field)))
    (unless (and (not (null picker)) (same-places-p places (places picker)))
      (multiple-value-bind (zone start type index)
	  (make-picker-for places (clim3-presentation::view reading))
	(cond ((null zone)
	       (hide-picker field))
	      (t
	       (when (null picker)
		 (setf picker (make-instance 'picker)
		       (picker field) picker))
	       (setf (places picker) places
		     (start picker) start
		     (picker-requests picker)
		     (list (make-instance 'picker-request
			     :type type :field field :index index :tag nil)))
	       (show-picker field picker zone)))))))

;;; This function is called when the contents of FIELD have been read.
(defun follow-picker (field)
  (cond ((and (null (picker field)) (not (eq clim3:*show-pickers* :always)))
	 nil)
	((not (picker-possible-p field))
	 (hide-picker field))
	((null (known-caret field))
	 nil)
	(t
	 (update-picker field))))

(defun toggle-picker (field)
  (cond ((picker-shown-p field)
	 (dismiss-picker field))
	((picker-possible-p field)
	 (hide-picker field)
	 (unless (up-to-date-p field)
	   (show-contents field))
	 (update-picker field))))

(defclass picker-button (clim3-gadgets:button) ())

(defmethod clim3:accepts-focus-p ((zone picker-button))
  nil)

;;; Return a button that does what the gesture :PICKER does in the field that
;;; FUNCTION returns.
(defun picker-button (function enabled-p)
  (make-instance 'picker-button
    :label (make-instance 'clim3-gadgets::option-mark)
    :enabled-p enabled-p
    :action (lambda (button)
	      (declare (ignore button))
	      (let ((field (funcall function)))
		(unless (null field)
		  (clim3-ext:focus-in-place field)
		  (toggle-picker field))))))

(defmethod clim3:focus-gained :around ((field clim3:typed-field))
  (call-next-method)
  (unless (null (reading field))
    (follow-picker field)))

(defmethod clim3:focus-lost :around ((field clim3:typed-field))
  (call-next-method)
  (hide-picker field))
