(cl:in-package #:clim3-application)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class TYPED-FIELD.
;;;
;;; A text field whose contents are a text for a presentation type.  The
;;; contents are parsed after every event that has changed them or moved the
;;; caret, and the host is told what they mean.  The host decides what can be
;;; supplied, what the user is told, and what the return key does.

(defclass typed-field (clim3-gadgets:text-field)
  ((%type :initarg :type :reader field-type)
   (%host :initarg :host :reader host)
   ;; As for ACCEPT.
   (%history :initarg :history :initform t :reader history)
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
   (%recalled :initform nil :accessor recalled))
  (:default-initargs
   :edit-table clim3-gadgets:*text-field-table*
   :on-activate (lambda (field value)
		  (declare (ignore value))
		  (field-activated (host field) field))))

(defmethod clim3-ext:slot-roles append ((zone typed-field))
  '((%host :invisible) (%known-elements :derived) (%known-caret :derived)
    (%reading :derived) (%indices :derived) (%yanked :derived)
    (%recalled :derived)))

;;; This function is called when the contents of FIELD mean READING.
;;; PART-REQUESTS are the requests for the parts at the caret, innermost
;;; first, and CANDIDATES is what the token there can be completed to.
;;; ACTIVATED-P is true if the user has pressed the return key and something
;;; is wrong.
(defgeneric note-reading
    (host field reading part-requests candidates activated-p))

;;; Return true if the user is being asked for the contents of FIELD right
;;; now, and not in the background of a menu or of another request.
(defgeneric field-current-p (host field))

;;; This function is called when the user has pressed the return key.
(defgeneric field-activated (host field))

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

(defun part-requests (field parts indices)
  (loop for (type start end) in parts
	collect (make-instance 'part-request
		  :type type
		  :prompt (format nil "Choose ~a"
				  (clim3-presentation:type-description type))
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

;;; Show what the contents mean.  They are parsed once.
(defun show-reading (field elements indices caret &optional activated-p)
  (setf (known-elements field) elements
	(known-caret field) caret)
  (let ((reading (clim3-presentation::read-contents
		  (field-type field) elements)))
    (setf (reading field) reading
	  (indices field) indices)
    (setf (clim3-gadgets:wrong-range field)
	  (if (failure-shown-p reading activated-p)
	      (wrong-range-of reading indices)
	      nil))
    (note-reading (host field) field reading
		  (part-requests
		   field (clim3-presentation::parts-at reading caret) indices)
		  (clim3-presentation::candidates-at reading caret)
		  activated-p)))

(defun follow-contents (field)
  (when (field-current-p (host field) field)
    (multiple-value-bind (elements indices caret) (contents field)
      (unless (and (eql caret (known-caret field))
		   (= (length elements) (length (known-elements field)))
		   (every #'eql elements (known-elements field)))
	(forget-old-yank field)
	(show-reading field elements indices caret)))))

;;; All that the user can do to the field is an event for it.  This way,
;;; one of them never causes more than one call of the parser.
(defmethod clim3:handle-event :around ((field typed-field) event)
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

(defun object-fragment (object label)
  (let ((string (substitute #\Space #\Newline
			    (clim3:present-to-string object label))))
    (when (string= string "")
      (setf string (clim3-presentation:type-description label)))
    (clim3-edit:make-fragment
     string
     (list (list 0 (length string) (clim3:buffer-object object label))))))

;;; An object for a part of the text goes into the text.
(defmethod clim3-presentation::supply-to
    ((context part-request) object label gesture)
  (declare (ignore gesture))
  (let ((field (field context))
	(label (or label (clim3:input-context-type context))))
    (destructuring-bind (start . end) (range context)
      (insert-part field start end (object-fragment object label)))
    (follow-contents field)
    (clim3:focus field)
    t))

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

;;; Return the reading of the contents if they are right.  Otherwise, replace
;;; each token that is the beginning of a single name by that name, and try
;;; again, and when that does not help, show what is wrong and return NIL.  A
;;; text that is right is never completed, so a name can be the beginning of
;;; another one.  READ is called with the elements and returns a reading.
(defun complete-reading (field read)
  (loop
    (multiple-value-bind (elements indices caret) (contents field)
      (let ((reading (funcall read elements)))
	(when (null (clim3-presentation::failure reading))
	  (setf (reading field) reading
		(indices field) indices)
	  (return reading))
	(multiple-value-bind (text start end)
	    (clim3-presentation::unique-completion reading)
	  (when (null text)
	    (show-reading field elements indices caret t)
	    (return nil))
	  (replace-text field (aref indices start) (aref indices end)
			text))))))

(defun field-text (field)
  (clim3-edit:region-text (clim3-gadgets::buffer field)
			  '(0 . 0)
			  (cons 0 (length (clim3-gadgets:value field)))))

;;; Return what has been typed.  COMPLETE-READING has returned a reading.
(defun typed-input (field)
  (let ((indices (indices field)))
    (make-instance 'clim3:typed-input
      :text (field-text field)
      :parts (loop for (type start end object label)
		     in (clim3-presentation::outermost-parts (reading field))
		   collect (list type (aref indices start) (aref indices end)
				 object label))
      :all-parts (loop for (type start end)
			 in (clim3-presentation::parsed (reading field))
		       collect (list type (aref indices start)
				     (aref indices end))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Keys.

;;; Every key goes through this function before the text field sees it.
;;; Return true if there is nothing left to do for it.
(defgeneric handle-key-first (field event))

(defmethod handle-key-first ((field typed-field) event)
  (if (equal (clim3:event-keystroke event) '(#\Tab))
      (complete-input field)
      (handle-history-key field event)))

(defmethod clim3:handle-event
    ((field typed-field) (event clim3:key-press-event))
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
    ((field typed-field) (event clim3:text-input-event))
  (when (and (string= (clim3:event-text event) " ")
	     (clim3:accepts-text-p field))
    (complete-before-space field))
  (call-next-method))
