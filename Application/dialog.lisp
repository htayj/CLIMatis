(cl:in-package #:clim3-application)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Dialogs.
;;;
;;; A dialog asks for several values at once.  Its body is a function that
;;; returns the zones to show, and it has no effects.  It is called again
;;; when a value changes that it has read, and the dialog is updated.  So
;;; what a dialog shows and returns only depends on what is in its fields,
;;; and not on how that came about.
;;;
;;; What is in a field belongs to the dialog and not to the zone, so nothing
;;; is lost when the body leaves out a field for a while.

(define-condition clim3:no-dialog (error)
  ((%operator :initarg :operator :reader operator))
  (:report (lambda (condition stream)
	     (format stream "~s has been called outside of a dialog."
		     (operator condition)))))

(define-condition clim3:duplicate-field (error)
  ((%id :initarg :id :reader duplicated-id))
  (:report (lambda (condition stream)
	     (format stream "There is more than one field with the id ~s."
		     (duplicated-id condition)))))

(define-condition clim3:dialog-effect-in-body (error)
  ((%operator :initarg :operator :reader operator))
  (:report (lambda (condition stream)
	     (format stream "~s has been called by a function that must not ~
			     have any effects."
		     (operator condition)))))

(define-condition clim3:dialog-does-not-settle (error) ()
  (:report "Each evaluation of the body of a dialog changes a value that it ~
	    has read."))

;;; What the dialog knows about the field with some id.
(defclass dialog-entry ()
  ((%id :initarg :id :reader id)
   (%entry-type :initarg :type :accessor entry-type)
   ;; What the body gave for the type.
   (%designator :initarg :designator :accessor designator)
   ;; See FIELD-STYLE.
   (%style :initarg :style :accessor style)
   (%prompt :initform nil :accessor entry-prompt)
   (%required-p :initform t :accessor required-p)
   (%enabled-p :initform t :accessor entry-enabled-p)
   ;; What a field for text shows while it is empty, or NIL.
   (%placeholder :initform nil :accessor placeholder)
   ;; The contents of a field for text, as a string or a fragment and as the
   ;; parser wants them.
   (%text :initform "" :accessor entry-text)
   (%elements :initform #() :accessor entry-elements)
   (%caret :initform nil :accessor entry-caret)
   ;; True if the contents are not the default any more.
   (%touched-p :initform nil :accessor touched-p)
   ;; A list of the object that the contents stand for, or NIL.
   (%objects :initform '() :accessor entry-objects)
   ;; The gadget that the user operates, or NIL.
   (%control :initform nil :accessor control)
   ;; A list of a type and whether it has a picker, or NIL.
   (%picker-known :initform '() :accessor picker-known)))

(defclass dialog (status-mixin)
  ((%body :initarg :body :reader body)
   (%check :initarg :check :reader check)
   ;; A table from the ids to the entries of all fields that there have been.
   (%entries :initform (make-hash-table :test #'equal) :reader entries)
   ;; The ids of the fields in the most recent evaluation, in their order, and
   ;; those of the values that it has read.
   (%ids :initform '() :accessor ids)
   (%read-ids :initform '() :accessor read-ids)
   ;; Messages about the values together, each with the ids that it is about.
   (%complaints :initform '() :accessor complaints)
   ;; After the first complaint, check every complete set of values.
   (%checking-p :initform nil :accessor checking-p)
   ;; True if the user has tried to finish.
   (%finish-requested-p :initform nil :accessor finish-requested-p)
   (%open-p :initform nil :accessor open-p)
   ;; The entry of the field that had the focus last, or NIL.
   (%last-entry :initform nil :accessor last-entry)
   (%refreshing-p :initform nil :accessor refreshing-p)
   (%tag :initform (list 'dialog) :reader tag)
   (%body-wrap :initform (clim3:wrap) :reader body-wrap)
   (%outer-requests :initform '() :accessor outer-requests)))

(defclass evaluation ()
  ((%ids :initform '() :accessor ids)
   (%read-ids :initform '() :accessor read-ids)
   ;; True if a value has changed after it was read.
   (%outdated-p :initform nil :accessor outdated-p)))

(defun check-dialog (operator)
  (when (null *dialog*)
    (error 'clim3:no-dialog :operator operator)))

(defun check-effects-allowed (operator)
  (unless (null *evaluation*)
    (error 'clim3:dialog-effect-in-body :operator operator)))

(defmethod clim3-ext:wait-for-answer :before
    ((application clim3:application) context &key incomplete-command-p)
  (declare (ignore context incomplete-command-p))
  (check-effects-allowed 'clim3:accept))

(defun find-dialog-entry (dialog id)
  (values (gethash id (entries dialog))))

;;; A body can also leave the zone of a field out of what it returns.
(defun shown-entries (dialog)
  (loop for id in (ids dialog)
	for entry = (find-dialog-entry dialog id)
	unless (null (control entry))
	  collect entry))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Entries.

(defun text-entry-p (entry)
  (eq (style entry) :text))

(defun blank-entry-p (entry)
  (if (text-entry-p entry)
      (clim3-presentation::blank-p (entry-elements entry))
      (null (entry-objects entry))))

;;; A typed object, too, can match a choice without being that object.
;;; A client's subtype can also admit a value outside the list.
(defun objects-for-entry (entry objects)
  (let ((type (entry-type entry)))
    (if (and objects (typep type 'clim3-presentation::choice-type))
	(or (current-selection objects type type (text-entry-p entry)) objects)
	objects)))

;;; A field that can stay blank has no value then, even if there is an object
;;; without a text.
(defun value-of-reading (entry reading)
  (if (and (not (required-p entry)) (blank-entry-p entry))
      '()
      (objects-for-entry entry (objects-of reading))))

;;; Find out again what the entry stands for, and return true if that is
;;; something else than before.
(defun read-entry (entry)
  (let ((objects (if (text-entry-p entry)
		     (value-of-reading
		      entry (clim3-presentation::read-contents
			     (entry-type entry) (entry-elements entry)))
		     (remove-if-not (lambda (object)
				      (clim3:ptypep object (entry-type entry)))
				    (entry-objects entry)))))
    (not (equal objects (shiftf (entry-objects entry) objects)))))

;;; Each extent is one element.  Keep the characters between them as well.
(defun elements-of-text (text)
  (if (stringp text)
      (coerce text 'simple-vector)
      (let ((string (clim3-edit:text-string text))
	    (index 0)
	    (elements '()))
	(flet ((copy-until (end)
		 (loop while (< index end)
		       do (push (char string index) elements)
			  (incf index))))
	  (loop for (start end object) in (clim3-edit:text-extents text)
		do (copy-until start)
		   (push object elements)
		   (setf index end))
	  (copy-until (length string)))
	(coerce (nreverse elements) 'simple-vector))))

(defun put-text-into-entry (entry text)
  (setf (entry-text entry) text
	(entry-caret entry) nil
	(entry-elements entry) (elements-of-text text)))

;;; Give ENTRY the value OBJECT without asking the user.
(defun put-object-into-entry (entry object)
  (let ((objects (objects-for-entry entry (list object))))
    (if (text-entry-p entry)
	(put-text-into-entry entry (text-for-object (first objects) (entry-type entry)))
	(setf (entry-objects entry) objects))))

;;; Take what is in FIELD, which READING is about.  Return true if it stands
;;; for something else than before.
(defun take-contents (entry field reading)
  (let ((buffer (clim3-gadgets::buffer field))
	(elements (clim3-presentation::elements reading)))
    (unless (and (= (length elements) (length (entry-elements entry)))
		 (every #'eql elements (entry-elements entry)))
      (setf (touched-p entry) t))
    (setf (entry-text entry) (clim3-edit::region-text
			      buffer '(0 . 0) (clim3-gadgets::text-end buffer))
	  (entry-elements entry) elements
	  (entry-caret entry) (clim3-gadgets:caret-index field))
    (let ((objects (value-of-reading entry reading)))
      (not (equal objects (shiftf (entry-objects entry) objects))))))

;;; Return true if the user has to do something to the field of ENTRY.  A
;;; field that is not enabled does not keep the user from finishing.
(defun unfinished-p (entry)
  (and (entry-enabled-p entry)
       (null (entry-objects entry))
       (or (required-p entry) (not (blank-entry-p entry)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class FIELD.

(defclass clim3:field (clim3:wrap)
  ((%id :initarg :id :reader id)
   (%prompt :initarg :prompt :reader entry-prompt)))

(defmethod clim3-ext:slot-roles append ((zone clim3:field))
  '((%id :invisible) (%prompt :invisible)))

;;; The host is a dialog.
(defclass dialog-field (clim3:typed-field)
  ((%entry :initarg :entry :reader entry)))

(defmethod clim3-ext:slot-roles append ((zone dialog-field))
  '((%entry :invisible)))

(defmethod clim3-gadgets::make-control-buffer ((field dialog-field) string)
  (declare (ignore string))
  (clim3-edit:make-one-line-buffer (entry-text (entry field))))

(defmethod initialize-instance :after ((field dialog-field) &key)
  (let ((caret (entry-caret (entry field))))
    (unless (null caret)
      (clim3-gadgets::move-caret field (cons 0 caret)))))

(defun find-gadget (zone)
  (labels ((search-zone (zone)
	     (when (typep zone 'clim3-gadgets:value-gadget)
	       (return-from find-gadget zone))
	     (clim3-ext:map-over-children #'search-zone zone)))
    (search-zone zone)
    (error "There is no instance of ~s in ~s."
	   'clim3-gadgets:value-gadget zone)))

;;; The menu of a gadget can still be open when the field has got another one.
;;; What is chosen in it then does not count, because nothing would show it.
(defun shown-gadget-p (gadget entry)
  (eq gadget (control entry)))

;;; The user has given the gadget of ENTRY the value OBJECT.
(defun note-object (dialog entry object)
  (setf (touched-p entry) t)
  (unless (equal (list object)
		 (shiftf (entry-objects entry) (list object)))
    (when (member (id entry) (read-ids dialog) :test #'equal)
      (refresh dialog))
    (check-again dialog))
  (when (current-dialog-p dialog)
    (show-current-status dialog)))

;;; A gadget can have a value from the start.
(defun make-gadget-control (dialog entry)
  (let* ((objects (entry-objects entry))
	 (type (entry-type entry))
	 (zone (clim3-ext:make-field-control
		(style entry) type
		:value (first objects) :value-p (not (null objects))
		:enabled-p (entry-enabled-p entry)
		:on-change (lambda (gadget object)
			     (when (shown-gadget-p gadget entry)
			       (let ((*dialog* dialog))
				 (note-object dialog entry object)))))))
    (when (null objects)
      (let ((value (clim3-gadgets:value (find-gadget zone))))
	(when (clim3:ptypep value type)
	  (setf (entry-objects entry) (list value)))))
    zone))

;;; Return true if there is a picker while the field for ENTRY is empty.
(defun has-picker-p (entry)
  (let ((type (entry-type entry)))
    (unless (eq type (first (picker-known entry)))
      (let ((reading (clim3-presentation::read-contents type #())))
	(setf (picker-known entry)
	      (list type
		    (not (null (make-picker-for
				(picker-places reading 0)
				(clim3-presentation::view reading))))))))
    (second (picker-known entry))))

(defun make-text-control (dialog entry)
  (let ((field (make-instance 'dialog-field
		 :host dialog :entry entry :type (entry-type entry)
		 :prompt (placeholder entry)
		 :enabled-p (entry-enabled-p entry))))
    (if (has-picker-p entry)
	(clim3:hbox*
	 field
	 (clim3:hbrick 2)
	 (clim3:hsnug
	  (picker-button (lambda () (control entry)) (entry-enabled-p entry))))
	field)))

(defun make-control (dialog entry)
  (if (text-entry-p entry)
      (make-text-control dialog entry)
      (make-gadget-control dialog entry)))

;;; TEXT is what the user has typed already, or NIL.
(defun make-dialog-entry (id type designator style default text)
  (let ((entry (make-instance 'dialog-entry
		 :id id :type type :designator designator :style style)))
    (unless (null default)
      (unless (clim3:ptypep (first default) type)
	(error "The default ~s of the field ~s is not ~a."
	       (value-for-error type (first default))
	       id (clim3-presentation:type-description type)))
      (put-object-into-entry entry (first default)))
    (unless (null text)
      (put-text-into-entry entry text)
      (setf (touched-p entry) t))
    entry))

;;; OFFER is a list of an object, or NIL.  A field for text only shows it, and
;;; stays blank.  A gadget has it as its value until the user has chosen
;;; something.
(defun take-offer (entry offer)
  (let ((type (entry-type entry)))
    (cond ((text-entry-p entry)
	   (setf (placeholder entry)
		 (clim3-presentation:default-text type offer)))
	  ((and (not (null offer)) (not (touched-p entry)))
	   (put-object-into-entry entry (first offer))))))

;;; The value stays when the field looks different from now on.
(defun change-style (entry style)
  (unless (eq style (style entry))
    (setf (style entry) style)
    (unless (or (null (entry-objects entry)) (not (text-entry-p entry)))
      (put-object-into-entry entry (first (entry-objects entry))))))

;;; Equal designators can offer different objects.  In that case the new
;;; type is needed even when the field can keep its control.
(defun type-for-entry (entry designator)
  (if (and entry (eq designator (designator entry)))
      (entry-type entry)
      (let ((type (clim3:ptype designator)))
	;; This also checks choices inside compound types.  When the
	;; comparison reaches its limit, use the new type.
	(if (and entry (same-picker-type-p (entry-type entry) type))
	    (entry-type entry)
	    type))))

;;; When the choices are equal row for row, keep the selection by row.
;;; Otherwise keep only the items that still occur under the new test.
;;; In either case the value must consist of the new objects, not merely
;;; of objects that pass the test.  A selected NIL is not an empty field.
;;; In a text field the order and repetitions are those of the text.
(defun current-selection (objects before after &optional text-p)
  (let* ((choices (clim3:choices after))
	 (type (if (equal (clim3:choices before) choices) before after)))
    (flet ((index (item)
	     (position item (clim3:choices type) :test (clim3-presentation::test type))))
      (if (typep after 'clim3:subset-type)
	  (let ((rows (remove nil (mapcar #'index (first objects)))))
	    (unless text-p
	      (setf rows (sort (delete-duplicates rows) #'<)))
	    (list (loop for row in rows collect (nth row choices))))
	  (let ((row (index (first objects))))
	    (when row (list (nth row choices))))))))

;;; Reading the same rows again can give the body fresh objects without
;;; changing anything that would require another evaluation.
(defun same-selection-p (objects selection type)
  (let ((test (clim3-presentation::test type)))
    (cond ((null selection) nil)
	  ((typep type 'clim3:subset-type)
	   (and (= (length (first objects)) (length (first selection)))
		(every test (first objects) (first selection))))
	  (t (funcall test (first objects) (first selection))))))

;;; Return the field with the id ID, for the zone that the body of a dialog
;;; returns.  Ids are compared using EQUAL.  DEFAULT is what the field
;;; contains when there has not been any with that id.  The type can be
;;; another one each time, and the text stays.  STYLE is a style, or NIL for
;;; the one that FIELD-STYLE returns.
(defun clim3:field (id type &key prompt (default nil default-p) style
			      (required t) (enabled-p t))
  (make-field id type :prompt prompt
		      :default (if default-p (list default) '())
		      :style style :required required :enabled-p enabled-p))

;;; DEFAULT is a list of an object, or NIL.  For TEXT, see MAKE-DIALOG-ENTRY,
;;; and for OFFER, see TAKE-OFFER.
(defun make-field (id type &key prompt default style required (enabled-p t)
			     text offer)
  (check-dialog 'clim3:field)
  (check-type prompt (or null string))
  (let ((evaluation *evaluation*))
    (unless (typep evaluation 'evaluation)
      (error 'clim3:no-dialog :operator 'clim3:field))
    (when (member id (ids evaluation) :test #'equal)
      (error 'clim3:duplicate-field :id id))
    (push id (ids evaluation))
    (let* ((designator type)
	   (known (find-dialog-entry *dialog* id))
	   (before (and known (entry-type known)))
	   (type (type-for-entry known designator))
	   (style (or style (clim3:field-style type)))
	   (entry (or known
		      (make-dialog-entry id type designator style default
					 text)))
	   (objects (if (null known) '() (entry-objects entry)))
	   (same-p (and (not (null known))
			(eq type (entry-type entry))
			(eq style (style entry))
			(eq required (required-p entry)))))
      (when (and objects (or (not (eq before type)) (not (eq style (style entry))))
		 (or (and (typep before 'clim3:member-type) (typep type 'clim3:member-type))
		     (and (typep before 'clim3:subset-type) (typep type 'clim3:subset-type))))
	(let ((selection (current-selection objects before type (eq style :text))))
	  ;; Changing just the style cannot invalidate a client's value.
	  ;; Let the control report that it cannot show it.
	  (setf (entry-objects entry) (or selection (and (eq before type) objects)))
	  (when (same-selection-p objects selection type)
	    (setf objects selection))))
      (setf (entry-type entry) type
	    (designator entry) designator
	    (entry-prompt entry) prompt
	    (required-p entry) required
	    (entry-enabled-p entry) enabled-p
	    (gethash id (entries *dialog*)) entry)
      (change-style entry style)
      (take-offer entry offer)
      (unless same-p
	(read-entry entry))
      (let ((control (make-control *dialog* entry)))
	(when (and (not (equal objects (entry-objects entry)))
		   (member id (read-ids evaluation) :test #'equal))
	  (setf (outdated-p evaluation) t))
	(clim3:keyed id (make-instance 'clim3:field
			  :id id :prompt prompt :child control))))))

(defun splice (items)
  (loop for item in items
	append (if (listp item) (splice item) (list item))))

;;; Return a zone with a row for each of ITEMS, which are zones and lists of
;;; them.  The prompt of a field is on its left.
(defun clim3:fields (&rest items)
  (clim3:table
   (loop for item in (splice items)
	 collect (if (typep item 'clim3:field)
		     (list (clim3:keyed
			    (list 'prompt (id item))
			    (clim3-gadgets:text (or (entry-prompt item) "")))
			   item)
		     (list (clim3:wrap) item)))
   :columns '((:align :right) (:align :left))
   :hspacing 8 :vspacing 6))

;;; Return the value of the field with the id ID, and true, or OTHERWISE and
;;; NIL if there is no such field, or if what is in it is not right.
(defun clim3:field-value (id &optional otherwise)
  (check-dialog 'clim3:field-value)
  (when (typep *evaluation* 'evaluation)
    (pushnew id (read-ids *evaluation*) :test #'equal))
  (let ((entry (find-dialog-entry *dialog* id)))
    (if (or (null entry) (null (entry-objects entry)))
	(values otherwise nil)
	(values (first (entry-objects entry)) t))))

;;; This is for what the user does to a gadget in the dialog.  The user can
;;; undo it.
(defun (setf clim3:field-value) (object id)
  (check-dialog '(setf clim3:field-value))
  (check-effects-allowed '(setf clim3:field-value))
  (let* ((dialog *dialog*)
	 (entry (or (find-dialog-entry dialog id)
		    (error "There is no field with the id ~s." id)))
	 (type (entry-type entry))
	 (field (control entry)))
    (unless (clim3:ptypep object type)
      (error "The object ~s is not ~a."
	     (value-for-error type object) (clim3-presentation:type-description type)))
    (cond ((or (null field) (not (text-entry-p entry)))
	   (put-object-into-entry entry object)
	   (read-entry entry))
	  (t
	   (put-objects field (list object))
	   (take-contents entry field (parse-again field))))
    (setf (touched-p entry) t)
    (refresh dialog)
    (check-again dialog)
    (show-current-status dialog))
  object)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Evaluating the body.

(defparameter *settling-rounds* 3)

;;; Return the zone, and true if it is right.  It is not if a field that is
;;; new, or has another type, came after some place where it was read.
(defun evaluate (dialog)
  (let* ((evaluation (make-instance 'evaluation))
	 (zone (let ((*evaluation* evaluation))
		 (body-zone (funcall (body dialog)))))
	 (right-p (not (outdated-p evaluation))))
    (when right-p
      (setf (ids dialog) (reverse (ids evaluation))
	    (read-ids dialog) (read-ids evaluation)))
    (values zone right-p)))

(defun body-zone (result)
  (if (or (listp result) (typep result 'clim3:field))
      (clim3:fields result)
      result))

(defun update-body (dialog)
  (loop repeat *settling-rounds*
	do (block round
	     (clim3:update (body-wrap dialog)
			   (multiple-value-bind (zone right-p)
			       (evaluate dialog)
			     (unless right-p
			       (return-from round))
			     zone))
	     (return-from update-body)))
  (error 'clim3:dialog-does-not-settle))

(defun find-controls (dialog)
  (loop for entry being the hash-values of (entries dialog)
	do (setf (control entry) nil))
  (labels ((search-zone (zone)
	     (if (typep zone 'clim3:field)
		 (setf (control (find-dialog-entry dialog (id zone)))
		       (find-gadget (clim3:child zone)))
		 (clim3-ext:map-over-children #'search-zone zone))))
    (search-zone (body-wrap dialog))))

;;; Return the first zone in CONTROL, or CONTROL itself, that can have the
;;; focus and that satisfies PREDICATE, or NIL.  The gadget of an application
;;; can consist of several ones.
(defun find-focusable (predicate control)
  (labels ((search-zone (zone)
	     (cond ((not (typep zone 'clim3:focusable))
		    (clim3-ext:map-over-children #'search-zone zone))
		   ((funcall predicate zone)
		    (return-from find-focusable zone)))))
    (search-zone control)
    nil))

(defun focused-control-p (control)
  (find-focusable (lambda (zone)
		    (and (typep zone 'clim3-gadgets::focus-mixin)
			 (clim3-gadgets::focused-p zone)))
		  control))

(defun focused-entry (dialog)
  (find-if (lambda (entry)
	     (focused-control-p (control entry)))
	   (shown-entries dialog)))

;;; Evaluate the body again.  The user goes on in the same field, if it is
;;; still there.  What is wrong is found out for the fields that are new or
;;; have another type.
(defun refresh (dialog)
  (setf (refreshing-p dialog) t)
  (unwind-protect (refresh-body dialog)
    (setf (refreshing-p dialog) nil)))

;;; ENTRY is no longer shown.  Give the focus to the field that is the next one
;;; after it in BEFORE, the entries that were shown, or else to the last one
;;; before it.
(defun focus-neighbor (dialog entry before)
  (let ((rest (member entry before)))
    (or (loop for neighbor in (append (rest rest)
				      (reverse (ldiff before rest)))
	      thereis (and (not (null (control neighbor)))
			   (focus-control neighbor)))
	(leave-fields dialog))))

(defun refresh-body (dialog)
  (let ((focused (focused-entry dialog))
	(before (shown-entries dialog)))
    (update-body dialog)
    (find-controls dialog)
    (cond ((null focused)
	   nil)
	  ((null (control focused))
	   (focus-neighbor dialog focused before))
	  ((not (focused-control-p (control focused)))
	   (focus-control focused)))
    (loop for entry in (remove-if-not #'text-entry-p (shown-entries dialog))
	  for field = (control entry)
	  for reading = (reading field)
	  do (unless (and (not (null reading))
			  (eq (clim3-presentation::reading-type reading)
			      (field-type field)))
	       (if (clim3-gadgets::focused-p field)
		   (show-contents field)
		   (mark-field dialog entry))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Following what the user does.

;;; The request for the entire contents of the field that has the focus.  If
;;; none has it, nothing can be supplied, but this request still says that the
;;; dialog is what the user is busy with.
(defclass dialog-request (clim3:input-context)
  ((%dialog :initarg :dialog :reader dialog)
   (%field :initarg :field :reader field)))

(defun set-dialog-requests (dialog field part-requests &optional (notify-p t))
  (setf clim3-ext:*input-context*
	(append part-requests
		(list (make-instance 'dialog-request
			:dialog dialog :field field
			:type (if (null field)
				  (clim3:ptype nil)
				  (field-type field))
			:prompt (if (null field)
				    nil
				    (entry-prompt (entry field)))
			:tag nil))
		(outer-requests dialog)))
  (when notify-p
    (clim3-presentation::note-input-context (first clim3-ext:*input-context*))))

;;; The label of the field is the prompt.
(defmethod labeled-zone ((context dialog-request))
  (field context))

;;; Return true if the user is busy with DIALOG, and not with a menu or
;;; another question that something in it has led to.
(defun current-dialog-p (dialog)
  (let ((request (clim3-ext:current-request)))
    (and (open-p dialog)
	 (typep request 'dialog-request)
	 (eq (dialog request) dialog))))

(defmethod field-current-p ((dialog dialog) field)
  (declare (ignore field))
  (current-dialog-p dialog))

;;; A field in another window can still be edited.  Keep its own dialog
;;; up to date even if an exit from the inner one is not a normal return.
(defmethod follow-contents ((field dialog-field))
  (let* ((dialog (host field))
	 (*dialog* dialog))
    (cond ((current-dialog-p dialog)
	   (call-next-method))
	  ((and (open-p dialog) (shown-gadget-p field (entry field))
		(not (contains-elements-p field (entry-elements (entry field)))))
	   (forget-old-yank field)
	   (show-contents field)))))

;;; The object goes into the field, and the dialog goes on.
(defmethod clim3-presentation::supply-to
    ((context dialog-request) object label gesture)
  (declare (ignore gesture))
  (let ((field (field context)))
    (replace-text field 0 (length (clim3-gadgets:value field))
		  (object-fragment
		   object (or label (clim3:input-context-type context))
		   (clim3:input-context-type context)))
    (follow-contents field)
    (clim3-ext:focus-in-place field)
    t))

(defun parse-again (field &optional activated-p)
  (multiple-value-bind (elements indices caret) (contents field)
    (parse-field field elements indices caret activated-p)))

(defun show-current-status (dialog &optional activated-p)
  (let ((entry (focused-entry dialog)))
    (if (or (null entry) (not (text-entry-p entry)))
	(show-status dialog (complaint-status dialog))
	(show-contents (control entry) activated-p))))

;;; Return true if the gadget of ENTRY, or one inside it, has the focus after
;;; that.
(defun focus-control (entry)
  (find-focusable #'clim3:focus (control entry)))

;;; The user has left the field of ENTRY, so a text that is incomplete is
;;; wrong.  One that is missing is only wrong when the user wants to finish.
(defun mark-field (dialog entry)
  (when (text-entry-p entry)
    (parse-again (control entry)
		 (or (not (blank-entry-p entry))
		     (and (required-p entry) (finish-requested-p dialog))))))

;;; Say what is wanted in the field of ENTRY.
(defun hint-for-entry (entry)
  (let ((description (clim3-presentation:type-description (entry-type entry)))
	(prompt (string-right-trim ": " (or (entry-prompt entry) ""))))
    (if (string= prompt "")
	(sentence description)
	(format nil "~a: ~a" prompt description))))

(defun status-of-field (dialog entry reading candidates activated-p)
  (cond ((failure-shown-p reading activated-p)
	 (list :error (clim3:parse-error-message
		       (clim3-presentation::failure reading))))
	((not (null (complaints dialog)))
	 (list :error (first (first (complaints dialog)))))
	((not (null candidates))
	 (list :candidates candidates))
	((null (clim3-presentation::failure reading))
	 (list :hint "Return goes on."))
	(t
	 (list :hint (hint-for-entry entry)))))

(defmethod note-reading
    ((dialog dialog) field reading part-requests candidates activated-p)
  (let ((entry (entry field)))
    (when (take-contents entry field reading)
      ;; While the body is evaluated, the user does not change anything.
      (unless (or (refreshing-p dialog)
		  (not (member (id entry) (read-ids dialog) :test #'equal)))
	(refresh dialog))
      (check-again dialog))
    ;; Otherwise, the field has got another type, and it has been shown.
    (when (and (eq reading (reading field))
	       (clim3-gadgets::focused-p field))
      (when (current-dialog-p dialog)
	(set-dialog-requests dialog field part-requests))
      (show-status dialog
		   (status-of-field dialog entry reading candidates
				    activated-p)))))

(defun select-everything (field)
  (let ((buffer (clim3-gadgets::buffer field)))
    (clim3-gadgets::operate
     field
     (lambda ()
       (clim3-edit::put-mark buffer '(0 . 0))
       (clim3-gadgets::put-caret field (clim3-gadgets::text-end buffer))
       (setf (clim3-gadgets::selection-kind field) :extended)))))

;;; The other methods have to be called first, because one of
;;; them notes who has the focus.
(defmethod clim3:focus-gained :around ((field dialog-field))
  (call-next-method)
  (when (current-dialog-p (host field))
    (setf (last-entry (host field)) (entry field))
    (unless (or (touched-p (entry field))
		(string= "" (clim3-gadgets:value field)))
      (select-everything field))
    (show-contents field)))

(defmethod clim3:focus-lost :around ((field dialog-field))
  (call-next-method)
  (let ((dialog (host field))
	(entry (entry field)))
    (when (and (current-dialog-p dialog) (eq field (control entry)))
      (mark-field dialog entry)
      (leave-fields dialog))))

;;; No field has the focus any more.
(defun leave-fields (dialog)
  (when (current-dialog-p dialog)
    (set-dialog-requests dialog nil '())
    (show-status dialog (complaint-status dialog))))

(defun complaint-status (dialog)
  (if (null (complaints dialog))
      (list :hint "")
      (list :error (first (first (complaints dialog))))))

;;; The tab key goes to the next field if there is nothing to complete.
(defmethod handle-key-first ((field dialog-field) event)
  (if (equal (clim3:event-keystroke event) '(#\Tab))
      (let ((before (clim3-gadgets:value field)))
	(complete-input field)
	(string/= before (clim3-gadgets:value field)))
      (call-next-method)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Finishing.

;;; Return a list of elements (MESSAGE ID*).
(defun find-complaints (dialog)
  (if (null (check dialog))
      '()
      (let ((answer (let ((*evaluation* :check))
		      (funcall (check dialog)))))
	(if (stringp answer)
	    (list (list answer))
	    answer))))

;;; Once there was something to complain about, the user sees at once whether
;;; it has been repaired.
(defun check-again (dialog)
  (when (checking-p dialog)
    (setf (complaints dialog)
	  (if (some #'unfinished-p (shown-entries dialog))
	      '()
	      (find-complaints dialog)))))

;;; What a type admits can have changed without any event.
(defun read-everything (dialog)
  (let ((changed (remove-if-not #'read-entry (shown-entries dialog))))
    (when (intersection (mapcar #'id changed) (read-ids dialog) :test #'equal)
      (refresh dialog))))

(defun values-of-fields (dialog &optional finish)
  (loop for entry in (shown-entries dialog)
	for objects = (entry-objects entry)
	unless (null objects)
	  append (list (id entry)
		       (if (and finish (text-entry-p entry))
			   (funcall finish entry (first objects))
			   (first objects)))))

;;; Finish into the result, not into the entries: a later field can still
;;; turn out to be wrong, and then the dialog goes on with its old values.
(defun finished-values (dialog)
  (flet ((finish (entry object)
	   (handler-case (clim3:finish-object (entry-type entry) object)
	     (clim3:parse-error* (condition)
	       (show-failure entry condition)
	       (return-from finished-values (values '() nil))))))
    (values (values-of-fields dialog #'finish) t)))

(defun show-failure (entry condition)
  (let ((field (control entry)))
    (unless (null field)
      (focus-control entry)
      (multiple-value-bind (elements indices caret) (contents field)
	(show-reading field elements indices caret t condition)))))

(defun go-to-field (dialog entry)
  (focus-control entry)
  (if (text-entry-p entry)
      (show-current-status dialog (finish-requested-p dialog))
      (show-status dialog (list :hint (hint-for-entry entry)))))

;;; Go to the first field after the one of ENTRY, in order and around, that
;;; something has to be done to, and return NIL.  If ENTRY is NIL, start with
;;; the first one.  If there is no such field, and there are no complaints,
;;; leave the dialog.
(defun go-on (dialog entry)
  (read-everything dialog)
  (let* ((entries (shown-entries dialog))
	 (rest (rest (member entry entries)))
	 (next (find-if #'unfinished-p
			(append rest (ldiff entries rest)))))
    (cond ((not (null next))
	   (go-to-field dialog next))
	  (t
	   (setf (complaints dialog) (find-complaints dialog))
	   (if (null (complaints dialog))
	       (multiple-value-bind (values finished-p)
		   (finished-values dialog)
		 (when finished-p
		   (throw (tag dialog) (list values))))
	       (complain dialog))))
    nil))

(defun complain (dialog)
  (setf (checking-p dialog) t)
  (let ((entry (find-dialog-entry dialog
				  (second (first (complaints dialog))))))
    (unless (or (null entry) (null (control entry)))
      (focus-control entry))
    (show-current-status dialog)))

(defmethod field-activated ((dialog dialog) field)
  (when (current-dialog-p dialog)
    (let ((entry (entry field)))
      (when (or (and (not (required-p entry))
		     (clim3-presentation::blank-p (contents field)))
		(complete-reading
		 field (lambda (elements)
			 (clim3-presentation::read-contents
			  (field-type field) elements))
		 :finish-p nil))
	(follow-contents field)
	(go-on dialog entry)))))

;;; Finish the innermost dialog.  Return NIL if something is missing or wrong,
;;; and show the user what it is.  Otherwise this function does not return.
(defun clim3:finish-dialog ()
  (check-dialog 'clim3:finish-dialog)
  (check-effects-allowed 'clim3:finish-dialog)
  (let ((dialog *dialog*))
    (setf (finish-requested-p dialog) t)
    (loop for entry in (shown-entries dialog)
	  do (unless (focused-control-p (control entry))
	       (mark-field dialog entry)))
    (go-on dialog nil)))

(defun clim3:cancel-dialog ()
  (check-dialog 'clim3:cancel-dialog)
  (check-effects-allowed 'clim3:cancel-dialog)
  (throw (tag *dialog*) nil))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Running a dialog.

;;; Around a dialog that is not in a layer of its own.  It does with the keys
;;; that no zone in the dialog wants what a transient layer does.
(defclass dialog-frame (clim3:wrap)
  ((%dialog :initarg :dialog :reader dialog)))

(defmethod clim3-ext:slot-roles append ((zone dialog-frame))
  '((%dialog :invisible)))

;;; While something else is asked for, the keys are not for the dialog.
(defmethod clim3:handle-event
    ((frame dialog-frame) (event clim3:key-press-event))
  (let ((keystroke (clim3:event-keystroke event))
	(window (clim3-ext:root-zone frame)))
    (cond ((not (and (eq (dialog frame) *dialog*)
		     (current-dialog-p (dialog frame))))
	   nil)
	  ((clim3:event-matches-p event :abort)
	   (clim3:cancel-dialog))
	  ((equal keystroke '(#\Return))
	   (clim3:finish-dialog)
	   t)
	  ((equal keystroke '(#\Tab))
	   (clim3:focus-next window frame)
	   t)
	  ((equal keystroke '(#\Tab :shift))
	   (clim3:focus-previous window frame)
	   t)
	  (t
	   nil))))

(defparameter *dialog-width* 320)

(defun dialog-zone (dialog done cancel)
  (clim3:border
   14
   (column (body-wrap dialog)
	   (clim3:vbrick 8)
	   (clim3:hframe 0 *dialog-width* nil
			 (clim3:vbrick *status-height* (status-wrap dialog)))
	   (clim3:vbrick 8)
	   (clim3:vsnug
	    (choice-buttons
	     (list (cons done #'clim3:finish-dialog)
		   (cons cancel #'clim3:cancel-dialog))
	     (lambda (function)
	       (lambda (&optional gadget)
		 (declare (ignore gadget))
		 (when (and (eq dialog *dialog*) (current-dialog-p dialog))
		   (funcall function)))))))))

(defun focus-first-field (dialog initial-focus)
  (let ((entries (shown-entries dialog)))
    (loop for entry in (remove nil (cons (find initial-focus entries
					       :key #'id :test #'equal)
					 entries))
	    thereis (focus-control entry))))

(defun run-dialog (dialog initial-focus)
  (let ((clim3-ext:*input-context* (clim3-presentation::requests-for-inner-one))
	(clim3-presentation::*supply-source* nil))
    (setf (outer-requests dialog) clim3-ext:*input-context*)
    (unwind-protect
	 (progn
	   (setf (open-p dialog) t)
	   (set-dialog-requests dialog nil '())
	   (focus-first-field dialog initial-focus)
	   (clim3:event-loop clim3:*port*))
      (setf (open-p dialog) nil)
      (loop for entry in (shown-entries dialog)
	    do (when (text-entry-p entry)
		 (hide-picker (control entry))))
      (note-request-over (clim3-ext:root-zone (body-wrap dialog))
			 (outer-requests dialog)))))

;;; Give the focus to the field that had it before the dialog has moved.
(defun focus-again (dialog)
  (when (open-p dialog)
    (let ((entry (last-entry dialog)))
      (focus-first-field dialog (if (null entry) nil (id entry))))))

;;; A place can be much larger than the dialog, whose parts stay together.  It
;;; can also be smaller, whatever the dialog says: the size of a window is up to
;;; the user and the window manager.  A typein scrolls by itself.
(defun zone-for-place (place title zone)
  (let ((snug (clim3:hsnug
	       (clim3:vsnug (if (or (null title) (eq place :window))
				zone
				(titled-zone title zone))))))
    (case place
      (:edge
       (clim3:center snug))
      (:window
       (clim3-gadgets:framed
	(clim3-gadgets::overflow-scroll (clim3:center snug))
	:thickness 0
	:background (clim3-gadgets:foreground-color clim3-gadgets:*theme*)))
      (t
       (clim3-gadgets::overflow-scroll (clim3:top (clim3:left snug)))))))

(defun show-dialog (dialog place window title zone initial-focus)
  (let ((run (lambda ()
	       (run-dialog dialog initial-focus)
	       nil)))
    (if (eq place :modal)
	(call-with-modal-zone run zone
			      :window window
			      :title title
			      :on-return #'clim3:finish-dialog)
	(call-with-placed-dialog
	 run place
	 (make-instance 'dialog-frame
	   :child (zone-for-place place title zone)
	   :dialog dialog)
	 title
	 (lambda () (focus-again dialog))
	 (lambda () (throw (tag dialog) nil))))))

;;; On a non-local exit, restore the requests without calling the body,
;;; the parser or the check.  Only a reading of the same text counts.
(defun known-part-requests (field)
  (let ((reading (reading field)))
    (when (and reading (eq (clim3-presentation::reading-type reading) (field-type field)))
      (multiple-value-bind (elements indices caret) (contents field)
	(let ((known (clim3-presentation::elements reading)))
	  (when (and (= (length elements) (length known)) (every #'eql elements known))
	    (part-requests field (clim3-presentation::parts-at reading caret) indices t)))))))

;;; Even without an edit, the focus or the caret may have moved while
;;; the inner question was open.  Ask for what is there now.
(defun resume-dialog (dialog returned-p)
  (let* ((entry (focused-entry dialog))
	 (field (and entry (text-entry-p entry) (control entry))))
    (when field
      (setf (last-entry dialog) entry))
    (cond ((not returned-p)
	   (set-dialog-requests dialog field (and field (known-part-requests field)) nil))
	  ((null field) (leave-fields dialog))
	  (t (show-contents field)))))

;;; A parser can bind a request while the field is being read again.
(defvar *resuming-dialogs* '())

(defmethod clim3-presentation::resume-input-context ((request dialog-request) returned-p)
  (let ((dialog (dialog request)))
    (when (and (current-dialog-p dialog) (not (member dialog *resuming-dialogs*)))
      (let ((*resuming-dialogs* (cons dialog *resuming-dialogs*)))
	(resume-dialog dialog returned-p)))))

;;; Ask for the values of the fields that BODY describes.  Return a property
;;; list of the ids and the objects of those that have a value, in their
;;; order, and true.  Return NIL and NIL if the user cancels the dialog.
;;;
;;; CHECK is a function without parameters that is called when every field has
;;; a value, and before the dialog is left.  It returns NIL if the values go
;;; together, and otherwise a message, or a list of elements (MESSAGE ID*).
;;; INITIAL-FOCUS is the id of the field that has the focus first.  The dialog
;;; is shown on top of WINDOW, which is as for WITH-MODAL-ZONE.
;;;
;;; PLACE says where the dialog is: :MODAL, :EDGE for the bottom of the window,
;;; where it takes space, :WINDOW for a window of its own, or a zone of class
;;; DIALOG-PLACE.  WINDOW is only for the first one, which is also used when a
;;; modal zone keeps the place from getting any input, or when the zone is not
;;; in a window.  NIL and NIL are returned if the window of the dialog is
;;; closed, or if the zone goes away.
;;;
;;; An error in BODY, in CHECK, or in the parser of a type is signaled here
;;; the first time, before anything is shown, and later in the event loop, as
;;; one in any other function that is called for an event.  The dialog does
;;; not go on after that, because it would show a description that does not
;;; go with its values.  So it goes away together with the command, and the
;;; values are lost.
(defun clim3:accept-values
    (body &key title (place :modal) window check (done "Done")
	    (cancel "Cancel") initial-focus)
  (check-effects-allowed 'clim3:accept-values)
  (let ((outer *dialog*)
	(dialog (make-instance 'dialog :body body :check check))
	(answer nil)
	(returned-p nil))
    (unwind-protect
	 (let ((*dialog* dialog))
	   (update-body dialog)
	   (find-controls dialog)
	   (show-status dialog '(:hint ""))
	   (setf answer (catch (tag dialog)
			  (show-dialog dialog (usable-place place) window title
				       (dialog-zone dialog done cancel)
				       initial-focus))
		 returned-p t))
      (when (and outer (current-dialog-p outer))
	(when returned-p
	  (refresh outer))
	(resume-dialog outer returned-p)))
    (if (null answer)
	(values nil nil)
	(values (first answer) t))))

(defmacro clim3:accepting-values
    ((&rest options
      &key title place window check done cancel initial-focus)
     &body body)
  (declare (ignore title place window check done cancel initial-focus))
  `(clim3:accept-values (lambda () ,@body) ,@options))
