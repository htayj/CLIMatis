(cl:in-package #:clim3-application)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class TYPED-FIELD.
;;;
;;; A text field whose contents are a text for a presentation type.  The
;;; contents are parsed after every event that has changed them or moved the
;;; caret, and what is wrong with them is marked.
;;;
;;; If the field has a host, then the host is told what the contents mean.  It
;;; decides what can be supplied, what the user is told, and what the return
;;; key does.

(defclass clim3:typed-field (clim3-gadgets:text-field)
  ((%type :initarg :type :reader field-type)
   (%host :initarg :host :reader host)
   ;; As for ACCEPT.
   (%history :initarg :history :initform t :reader history)
   ;; A list of the object that the client wants, or NIL.
   (%given-objects :initarg :given-objects :accessor given-objects)
   ;; The same for the object that the client has most recently given or been
   ;; told, and for the one that the text stood for when the user had modified
   ;; it.
   (%told-objects :initform '() :accessor told-objects)
   (%known-objects :initform '() :accessor known-objects)
   ;; True if the user has modified the text since it was last parsed.
   (%modified-p :initform nil :accessor modified-p)
   ;; The contents and the position of the caret that the host knows about.
   (%known-elements :initform nil :accessor known-elements)
   (%known-caret :initform nil :accessor known-caret)
   ;; What the contents meant when they were parsed most recently, and the
   ;; second value of CONTENTS for them.
   (%reading :initform nil :accessor reading)
   (%indices :initform nil :accessor indices)
   ;; Either NIL, or a list of the entries of the history from which something
   ;; was yanked, the index of the entry, where its text starts and ends, and
   ;; the contents after that.
   (%yanked :initform nil :accessor yanked)
   ;; Either NIL, or a list of the entries, the index of the one that has
   ;; replaced the contents, what was there before, and the contents after that.
   (%recalled :initform nil :accessor recalled)
   ;; See the class PICKER.
   (%picker :initform nil :accessor picker))
  (:default-initargs
   :host nil :given-objects '()
   :edit-table clim3-gadgets:*text-field-table*))

(defmethod clim3-ext:slot-roles append ((zone clim3:typed-field))
  '((%host :invisible) (%given-objects :object) (%told-objects :derived)
    (%known-objects :derived) (%modified-p :derived) (%known-elements :derived)
    (%known-caret :derived) (%reading :derived) (%indices :derived)
    (%yanked :derived) (%recalled :derived) (%picker :derived)))

;;; This function is called when the contents of FIELD mean READING.
;;; PART-REQUESTS are the requests for the parts at the caret, innermost
;;; first, and CANDIDATES is what the token there can be completed to.
;;; ACTIVATED-P is true if the user has pressed the return key and something
;;; is wrong.
(defgeneric note-reading
    (host field reading part-requests candidates activated-p))

(defmethod note-reading
    ((host null) field reading part-requests candidates activated-p)
  (declare (ignore field reading part-requests candidates activated-p))
  nil)

;;; Return true if the user is being asked for the contents of FIELD right
;;; now, and not in the background of a menu or of another request.
(defgeneric field-current-p (host field))

(defmethod field-current-p ((host null) field)
  (declare (ignore field))
  t)

;;; This function is called when the user has pressed the return key.
(defgeneric field-activated (host field))

(defmethod field-activated ((host null) field)
  (let ((reading (complete-reading
		  field (lambda (elements)
			  (clim3-presentation::read-contents
			   (field-type field) elements)))))
    (unless (null reading)
      (follow-contents field)
      (clim3-gadgets::perform-with-value
       (clim3-gadgets::on-activate field) field
       (clim3-presentation::object reading)))))

(defmethod clim3-gadgets::activated ((field clim3:typed-field) value)
  (declare (ignore value))
  (field-activated (host field) field))

(defmethod clim3-gadgets::run-command
    ((field clim3:typed-field) (command (eql 'clim3-edit:activate)))
  (if (null (host field))
      (call-next-method)
      (clim3-edit:execute-command command (clim3-gadgets::buffer field))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; What the contents mean.

(defclass part-request (clim3:input-context)
  ((%field :initarg :field :reader field)
   ;; The indices in the text of what the object takes the place of.
   (%range :initarg :range :reader range)))

(defmethod clim3-ext:part-request-p ((context part-request))
  t)

(defun element-index (caret indices)
  (position-if (lambda (index) (>= index caret)) indices))

(defun contents (field)
  (multiple-value-bind (elements indices)
      (clim3-gadgets:text-elements field)
    (values elements indices
	    (element-index (clim3-gadgets:caret-index field)
			   indices))))

(defun part-prompt (type)
  (format nil "Choose ~a" (clim3-presentation:type-description type)))

;;; DESCRIBE-TYPE can be a client's method.  When restoring a request
;;; during an unwind, leave it to the first reader of the prompt.
(defclass restored-part-request (part-request) ())

(defmethod clim3:input-context-prompt ((request restored-part-request))
  (or (call-next-method)
      (setf (slot-value request 'clim3-presentation::%prompt)
	    (part-prompt (clim3:input-context-type request)))))

(defun part-requests (field parts indices &optional defer-p)
  (loop for (type start end) in parts
	collect (make-instance (if defer-p 'restored-part-request 'part-request)
		  :type type
		  :prompt (unless defer-p (part-prompt type))
		  :tag nil
		  :field field
		  :range (cons (aref indices start) (aref indices end)))))

;;; A text that is merely incomplete is not wrong until the user presses the
;;; return key.
(defun failure-shown-p (reading activated-p)
  (not (or (null (clim3-presentation::failure reading))
	   (and (not activated-p)
		(clim3-presentation::incomplete-p reading)))))

(defun wrong-range-of (reading indices)
  (multiple-value-bind (start end)
      (clim3-presentation::failure-bounds reading)
    (cons (aref indices start) (aref indices end))))

(defun annotation-text (prompt type default)
  (format nil "(~a~@[, default ~a~]) "
	  (or prompt (clim3-presentation:type-description type))
	  (clim3-presentation:default-text type default)))

(defun annotations-for (reading indices)
  (loop for (position prompt type default)
	  in (reverse (clim3-presentation::prompts reading))
	collect (list (aref indices position)
		      (annotation-text prompt type default))))

;;; Parse the contents, mark what is wrong, show the prompts of the parts, and
;;; return the reading.  FAILURE is what was wrong when a text that can be parsed
;;; was entered, or NIL.
(defun parse-field
    (field elements indices caret &optional activated-p failure)
  (let ((reading (clim3-presentation::read-contents
		  (field-type field) elements)))
    (unless (null failure)
      ;; The parser has gone on after what is wrong.
      (setf (clim3-presentation::failure reading) failure
	    (clim3-presentation::stop reading) 0))
    (setf (known-elements field) elements
	  (known-caret field) caret
	  (reading field) reading
	  (indices field) indices)
    (setf (clim3-gadgets:wrong-range field)
	  (if (failure-shown-p reading activated-p)
	      (wrong-range-of reading indices)
	      nil))
    (setf (clim3-gadgets:annotations field)
	  (annotations-for reading indices))
    reading))

;;; Show what the contents mean.  They are parsed once.  While the user is
;;; being asked for something else, they are read again after that.
(defun show-reading
    (field elements indices caret &optional activated-p failure)
  (let ((reading (parse-field field elements indices caret activated-p
			      failure)))
    (unless (field-current-p (host field) field)
      (setf (known-caret field) nil))
    (note-reading (host field) field reading
		  (part-requests
		   field (clim3-presentation::parts-at reading caret) indices)
		  (clim3-presentation::candidates-at reading caret)
		  activated-p)
    (follow-picker field)))

(defun objects-of (reading)
  (if (null (clim3-presentation::failure reading))
      (list (clim3-presentation::object reading))
      '()))

;;; Tell the client about the object that the user has typed, unless it is
;;; the one that was there before.
(defun report-object (field)
  (when (shiftf (modified-p field) nil)
    (let* ((objects (objects-of (reading field)))
	   (new-p (not (equal objects
			      (shiftf (known-objects field) objects))))
	   (on-change (clim3-gadgets::on-change field)))
      (unless (or (null objects) (not new-p) (null on-change))
	(setf (told-objects field) objects)
	(let ((clim3-gadgets::*told-control* field))
	  (clim3-gadgets::perform-with-value
	   on-change field (first objects)))))))

;;; The client is told about the object, and not about the text.
(defmethod clim3-gadgets::value-changed ((field clim3:typed-field) value)
  (declare (ignore value))
  (setf (modified-p field) t))

(defun show-contents (field &optional activated-p)
  (multiple-value-bind (elements indices caret) (contents field)
    (show-reading field elements indices caret activated-p)))

(defun up-to-date-p (field)
  (multiple-value-bind (elements indices caret) (contents field)
    (declare (ignore indices))
    (and (eql caret (known-caret field))
	 (= (length elements) (length (known-elements field)))
	 (every #'eql elements (known-elements field)))))

(defmethod follow-contents ((field clim3:typed-field))
  (when (field-current-p (host field) field)
    (unless (up-to-date-p field)
      (forget-old-yank field)
      (show-contents field))
    (report-object field)))

;;; All that the user can do to the field is an event for it.  This way,
;;; one of them never causes more than one call of the parser.
(defmethod clim3:handle-event :around ((field clim3:typed-field) event)
  (declare (ignore event))
  (multiple-value-prog1 (call-next-method)
    (follow-contents field)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Modifying the contents on behalf of the user, who can undo it.

;;; Put TEXT, which is a string or a fragment, in the place of what is
;;; between the indices START and END, and the caret after it.
(defun replace-text (field start end text)
  (let ((buffer (clim3-gadgets::buffer field)))
    (clim3-gadgets::operate
     field
     (lambda ()
       (clim3-edit:delete-region buffer (cons 0 start) (cons 0 end))
       (clim3-edit:insert buffer (cons 0 start) text)
       (clim3-gadgets::put-caret
	field (cons 0 (+ start (length (clim3-edit:text-string text)))))
       (setf (clim3-gadgets::selection-kind field) nil)))))

;;; Insert TEXT as above.  If it is at the end, and something else must
;;; follow, then insert a space as well.
(defun insert-part (field start end text)
  (replace-text field start end text)
  (when (= (clim3-gadgets:caret-index field)
	   (length (clim3-gadgets:value field)))
    (let ((elements (contents field)))
      (when (clim3-presentation::incomplete-p
	     (clim3-presentation::read-contents
	      (field-type field) (concatenate 'vector elements " ")))
	(clim3-edit:with-edit-step
	    ((clim3-gadgets::buffer field) :amend-p t)
	  (let ((end (clim3-gadgets:caret-index field)))
	    (replace-text field end end " ")))))))

(defun erase-input (field)
  (replace-text field 0 (length (clim3-gadgets:value field)) ""))

;;; Either the request or the label can make the entire object secret,
;;; even when the other would hide only some of the arguments.
(defun secret-answer-type (type object label)
  (let ((requested (clim3-presentation:secret-type type object))
	(supplied (when (and label (not (eq type label)))
		    (clim3-presentation:secret-type label object))))
    (cond ((and supplied (eq supplied label)) label)
	  (requested type)
	  (supplied label))))

(defun object-fragment (object label &optional expected)
  (let* ((label (clim3:ptype label))
	 (type (or (and expected (secret-answer-type expected object label)) label))
	 (string (substitute #\Space #\Newline
			     (clim3-presentation:display-text
			      type object (clim3-presentation:default-view)))))
    (when (string= string "")
      (setf string (clim3-presentation:type-description label)))
    (clim3-edit:make-fragment
     string
     (list (list 0 (length string) (clim3:buffer-object object label))))))

;;; An object for a part of the text goes into the text.  The user can have
;;; modified the text in one pane while something else was asked for in
;;; another one.  Then the parts are found again first.
(defmethod clim3-presentation::supply-to
    ((context part-request) object label gesture)
  (let ((field (field context)))
    (cond ((up-to-date-p field)
	   (destructuring-bind (start . end) (range context)
	     (insert-part field start end
			  (object-fragment
			   object
			   (or label (clim3:input-context-type context))
			   (clim3:input-context-type context))))
	   (follow-contents field)
	   (clim3-ext:focus-in-place field)
	   t)
	  (t
	   (follow-contents field)
	   (and (up-to-date-p field)
		(clim3:supply object label gesture))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Completion.

;;; Return what completes TYPED, and true if that is an entire token.
(defun completion-of (typed candidates)
  (multiple-value-bind (text only-p)
      (clim3:common-completion
       (clim3-presentation::candidate-completions candidates))
    (cond ((null text)
	   (values typed nil))
	  ((and (not only-p)
		(string/= typed "")
		(char= (char typed 0) #\")
		(or (string= text "") (char/= (char text 0) #\")))
	   ;; The user wants quotes.
	   (values (concatenate 'string "\"" text) nil))
	  (t
	   (values text only-p)))))

;;; Complete the token at the caret.  Return NIL if there is no text and
;;; nothing to complete.
(defun complete-input (field)
  (multiple-value-bind (elements indices caret) (contents field)
    (multiple-value-bind (candidates start)
	(clim3-presentation::candidates-at
	 (clim3-presentation::read-contents (field-type field) elements)
	 caret)
      (let* ((start (aref indices start))
	     (end (aref indices caret))
	     (typed (subseq (clim3-gadgets:value field) start end)))
	(multiple-value-bind (text only-p) (completion-of typed candidates)
	  (cond ((and only-p (string= text typed))
		 (insert-part field end end ""))
		(only-p
		 (insert-part field start end text))
		((string/= text typed)
		 (replace-text field start end text)))
	  (not (and (clim3-presentation::blank-p elements)
		    (string= text typed))))))))

;;; BEFORE and AFTER are how much text there was after a token that has been
;;; completed, or NIL if there was none, and how much there is after the next
;;; one.  If it does not get less, completing does not help, and a type could
;;; go on with it for ever.
(defun further-on-p (before after)
  (or (null before) (< after before)))

;;; Return the reading of the contents if they are right.  Otherwise, replace
;;; each token that is the beginning of a single name by that name, and try
;;; again, and when that does not help, show what is wrong and return NIL.  A
;;; text that is right is never completed, so a name can be the beginning of
;;; another one.  READ is called with the elements and returns a reading.  A
;;; text that is right can still turn out to be wrong when it is entered.
;;; A dialog defers finishing until the user has answered every question.
(defun complete-reading (field read &key (finish-p t))
  (loop
    with length-after = nil
    do (multiple-value-bind (elements indices caret) (contents field)
	 (let ((reading (funcall read elements)))
	   (when (null (clim3-presentation::failure reading))
	     (when (and finish-p (not (clim3-presentation::finish-reading reading)))
	       (show-reading field elements indices caret t
			     (clim3-presentation::failure reading))
	       (return nil))
	     (setf (reading field) reading
		   (indices field) indices)
	     (return reading))
	   (multiple-value-bind (text start end)
	       (clim3-presentation::unique-completion reading)
	     (unless (and (not (null text))
			  (further-on-p length-after
					(- (length elements) end)))
	       (show-reading field elements indices caret t)
	       (return nil))
	     (setf length-after (- (length elements) end))
	     (replace-text field (aref indices start) (aref indices end)
			   text))))))

(defun field-text (field)
  (clim3-edit:region-text (clim3-gadgets::buffer field)
			  '(0 . 0)
			  (cons 0 (length (clim3-gadgets:value field)))))

;;; The parser accepts a matching object in one step.  A secret inside
;;; it therefore has no range of its own.  Count the entire object instead.
(defun part-type (type start end object label elements)
  (if (and (= end (1+ start))
	   (typep (aref elements start) 'clim3:buffer-object))
      (or (clim3-presentation:secret-type type object)
	  (clim3-presentation:secret-type label object)
	  type)
      type))

;;; Return what has been typed.  COMPLETE-READING has returned a reading.
(defun typed-input (field)
  (let ((indices (indices field)))
    (make-instance 'clim3:typed-input
      :text (field-text field)
      :parts (loop for (type start end object label)
		     in (clim3-presentation::outermost-parts (reading field))
		   collect (list type (aref indices start) (aref indices end)
				 (if (typep object 'clim3:form-text)
				     (clim3:read-form-text object)
				     object)
				 label))
      :all-parts (loop with elements = (clim3-presentation::elements (reading field))
		       for (type start end object label)
			 in (clim3-presentation::parsed (reading field))
		       collect (list (part-type type start end object label elements)
				     (aref indices start) (aref indices end))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Keys.

;;; Every key goes through this function before the text field sees it.
;;; Return true if there is nothing left to do for it.
(defgeneric handle-key-first (field event))

(defmethod handle-key-first ((field clim3:typed-field) event)
  (cond ((equal (clim3:event-keystroke event) '(#\Tab))
	 (complete-input field))
	((clim3:event-matches-p event :picker)
	 (toggle-picker field)
	 t)
	((and (picker-shown-p field) (clim3:event-matches-p event :abort))
	 (dismiss-picker field)
	 t)
	(t
	 (handle-history-key field event))))

(defmethod clim3:handle-event
    ((field clim3:typed-field) (event clim3:key-press-event))
  (or (handle-key-first field event)
      (call-next-method)))

;;; If the word before the caret is wrong, and it is the beginning of a single
;;; name, replace it by that name.  A name with spaces is not completed, because
;;; the user may be about to type the rest of it.
(defun complete-before-space (field)
  (let ((reading (reading field))
	(indices (indices field)))
    (multiple-value-bind (text start end)
	(if (or (null reading)
		(null (clim3-presentation::failure reading))
		(not (null (clim3-gadgets::selection field))))
	    nil
	    (clim3-presentation::unique-completion reading))
      (when (and (not (null text))
		 (char/= #\" (char text 0))
		 (= (aref indices end) (clim3-gadgets:caret-index field))
		 (char/= #\" (char (clim3-gadgets:value field)
				   (aref indices start))))
	(replace-text field (aref indices start) (aref indices end) text)))))

(defmethod clim3:handle-event
    ((field clim3:typed-field) (event clim3:text-input-event))
  (when (and (string= (clim3:event-text event) " ")
	     (clim3:accepts-text-p field))
    (complete-before-space field))
  (call-next-method))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The object.

;;; Return a string that is read as OBJECT, or a fragment that contains OBJECT
;;; itself if there is no such string.
(defun text-for-object (object type)
  (when (clim3-presentation:secret-type type object)
    (return-from text-for-object (object-fragment object type)))
  (let* ((string (substitute #\Space #\Newline
			     (clim3:present-to-string object type)))
	 (reading (clim3-presentation::read-contents
		   type (coerce string 'simple-vector))))
    (if (equal (objects-of reading) (list object))
	string
	(object-fragment object type))))

(defmethod clim3-gadgets::make-control-buffer
    ((field clim3:typed-field) string)
  (if (null (given-objects field))
      (call-next-method)
      (clim3-edit:make-one-line-buffer
       (text-for-object (first (given-objects field)) (field-type field)))))

(defmethod initialize-instance :after ((field clim3:typed-field) &key)
  (let ((objects (given-objects field))
	(text (clim3-gadgets:value field)))
    (setf (told-objects field) objects
	  (known-objects field) objects)
    (setf (slot-value field 'clim3-gadgets::%value) text
	  (clim3-gadgets::known-value field) text)))

(defmethod (setf clim3-gadgets:value) :after
    (new-value (field clim3:typed-field))
  (declare (ignore new-value))
  (setf (known-objects field) '()))

;;; Replace everything in FIELD by TEXT, which is a string or a fragment.  The
;;; user can undo this, and the client is not told.
(defun put-text (field text)
  (let ((buffer (clim3-gadgets::buffer field)))
    (clim3-gadgets::drop-composition field)
    (clim3-edit:with-edit-step
	(buffer :amend-p (eq clim3-gadgets::*told-control* field))
      (clim3-edit:delete-region
       buffer '(0 . 0) (clim3-gadgets::text-end buffer))
      (clim3-edit:insert buffer '(0 . 0) text)
      (clim3-gadgets::move-caret field (clim3-gadgets::text-end buffer)))
    (clim3-edit:end-command-sequence buffer)
    (setf (clim3-gadgets::selection-kind field) nil)
    (clim3-gadgets::sync-lines field)
    (setf (clim3-gadgets::known-value field) (clim3-gadgets:value field))))

;;; The text of an object can also be the one of another object, so it is not
;;; enough to compare the texts.
(defun put-objects (field objects)
  (put-text field (if (null objects)
		      ""
		      (text-for-object (first objects) (field-type field))))
  (setf (told-objects field) objects
	(known-objects field) objects))

;;; Return the object that the contents of FIELD stand for, and true, or NIL
;;; and NIL if they are not right.
(defun clim3:typed-field-object (field)
  (check-type field clim3:typed-field)
  (let ((reading (clim3-presentation::read-contents
		  (field-type field) (contents field))))
    (if (and (null (clim3-presentation::failure reading))
	     (clim3-presentation::finish-reading reading))
	(values (clim3-presentation::object reading) t)
	(values nil nil))))

;;; The text only follows the client if it wants another object than the one
;;; that it knows about.  Many texts stand for the same object.  What is wrong
;;; is up to the field.
(defmethod clim3-ext:take-over ((old clim3:typed-field) new)
  (declare (ignore new))
  (setf (slot-value old 'clim3-gadgets::%value)
	(clim3-gadgets::known-value old))
  (setf (slot-value old 'clim3-gadgets::%wrong-range)
	(clim3-gadgets::marked-range old))
  (call-next-method)
  (when (null (host old))
    (let ((new-object-p (not (equal (given-objects old) (told-objects old))))
	  (reading (reading old)))
      (when new-object-p
	(put-objects old (given-objects old)))
      (unless (or (null reading)
		  (and (not new-object-p)
		       (eq (clim3-presentation::reading-type reading)
			   (field-type old))))
	(multiple-value-bind (elements indices caret) (contents old)
	  (parse-field old elements indices caret))))))

;;; An invalid value belongs in the diagnostic only if it can be shown.
(defun value-for-error (type value)
  (if (clim3-presentation:secret-type type value) "***" value))

;;; Return a text field for a member of TYPE.  ON-CHANGE is performed with the
;;; object when the user has modified the text and it stands for another
;;; object than before, or is right again.  ON-ACTIVATE is performed with the
;;; object when the user presses the return key and the text is right.
(defun clim3:typed-field (type &key (value nil value-p) prompt (columns 20)
				 (enabled-p t) on-change on-activate)
  (check-type columns (integer 1))
  (check-type prompt (or null string))
  (let ((type (clim3:ptype type)))
    (when value-p
      (unless (clim3:ptypep value type)
	(error "The object ~s is not ~a."
	       (value-for-error type value) (clim3-presentation:type-description type))))
    (make-instance 'clim3:typed-field
      :type type :given-objects (if value-p (list value) '())
      :prompt prompt :columns columns :enabled-p enabled-p
      :on-change on-change :on-activate on-activate)))
