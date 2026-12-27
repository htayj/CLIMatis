(cl:in-package #:clim3-presentation)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function FINISH-OBJECT.
;;;
;;; This function is called once, when the user has entered a text, with what
;;; PARSE has returned for it.  A method can do what must not happen at every
;;; key, such as making new symbols.  It returns the object that the text
;;; stands for, or signals PARSE-ERROR*.  A method for a type with parts calls
;;; the function for each part.

(defgeneric clim3:finish-object (type object))

(defmethod clim3:finish-object (type object)
  (declare (ignore type))
  object)

(defmethod clim3:finish-object ((type clim3:or-type) object)
  (let ((member-type (find-if (lambda (type) (clim3:ptypep object type))
			      (clim3:types type))))
    (if (null member-type)
	object
	(clim3:finish-object member-type object))))

(defmethod clim3:finish-object ((type clim3:and-type) object)
  (clim3:finish-object (leading-type type) object))

(defmethod clim3:finish-object ((type clim3:satisfying-type) object)
  (clim3:finish-object (leading-type type) object))

(defmethod clim3:finish-object ((type clim3:sequence-type) object)
  (flet ((finish (element)
	   (clim3:finish-object (clim3:element-type type) element)))
    (let ((elements (map 'list #'finish object)))
      (cond ((every #'eql elements object) object)
	    ((listp object) elements)
	    (t (coerce elements 'vector))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Forms.
;;;
;;; The Lisp reader makes symbols, so it is not called while the user is
;;; typing.  The parser only looks for the end of the form, and returns an
;;; instance of FORM-TEXT.  FINISH-OBJECT reads it.

(define-standard-type (clim3:form clim3:form-type) () ())

(defmethod clim3:ptype-admits-p
    ((type clim3:form-type) (label clim3:presentation-type))
  (not (typep label 'clim3-ext:reserved-type)))

(defmethod clim3:describe-type ((type clim3:form-type) stream)
  (write-string "a Lisp form" stream))

(defclass clim3:form-text ()
  (;; A vector of characters and instances of BUFFER-OBJECT.
   (%elements :initarg :elements :reader elements)
   ;; Where the form starts in what the user has typed.
   (%start :initarg :start :reader start)
   ;; A list of the form, once it has been read, or NIL.
   (%read :initform '() :accessor form-read)))

;;; Each object in the text counts as one character.
(defun clim3:form-text-string (form-text)
  (map 'string (lambda (element)
		 (if (characterp element) element (code-char #xfffc)))
       (elements form-text)))

(defun clim3:form-text-objects (form-text)
  (loop for element across (elements form-text)
	unless (characterp element)
	  collect (buffered-object element)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Finding the end of a form, in standard syntax.

(defun form-delimiter-p (element)
  (or (not (characterp element))
      (whitespace-p element)
      (find element "()\"';`,")))

;;; The number of backquotes around the position, without the ones that a comma
;;; has undone.
(defvar *backquote-depth* 0)

;;; The user can supply any object for a part of a form.
(defun note-form-token (buffer start)
  (push (list start (clim3:buffer-position buffer)
	      (cons (list (clim3:ptype t) start) *parsing*))
	(tokens buffer)))

(defun fail-inside-form (buffer start)
  (let ((end (clim3:buffer-position buffer)))
    (when (or (= start end) (after-space-p buffer))
      (note-form-token buffer end)))
  (fail-at-end buffer start))

;;; Return the next element, which must be a character.
(defun next-character (buffer start)
  (when (at-end-p buffer)
    (fail-at-end buffer start))
  (let ((element (next-element buffer)))
    (unless (characterp element)
      (fail buffer start nil "An object can not be here."))
    element))

(defun skip-delimited (buffer start delimiter)
  (loop for character = (next-character buffer start)
	until (char= character delimiter)
	do (when (char= character #\\)
	     (next-character buffer start))))

(defun skip-block-comment (buffer start)
  (loop with depth = 1
	until (zerop depth)
	do (let ((character (next-character buffer start)))
	     (cond ((and (char= character #\|)
			 (eql (clim3:peek-element buffer) #\#))
		    (next-element buffer)
		    (decf depth))
		   ((and (char= character #\#)
			 (eql (clim3:peek-element buffer) #\|))
		    (next-element buffer)
		    (incf depth))))))

(defun skip-line-comment (buffer start)
  (loop until (or (at-end-p buffer)
		  (char= (next-character buffer start) #\Newline))))

(defun second-element (buffer)
  (let ((position (1+ (clim3:buffer-position buffer))))
    (if (< position (end buffer))
	(aref (elements buffer) position)
	nil)))

(defun skip-form-space (buffer)
  (loop
    (clim3:skip-whitespace buffer)
    (let ((start (clim3:buffer-position buffer)))
      (cond ((eql (clim3:peek-element buffer) #\;)
	     (skip-line-comment buffer start))
	    ((and (eql (clim3:peek-element buffer) #\#)
		  (eql (second-element buffer) #\|))
	     (next-element buffer)
	     (next-element buffer)
	     (skip-block-comment buffer start))
	    (t
	     (return))))))

(defun skip-atom (buffer start)
  (loop until (or (at-end-p buffer)
		  (form-delimiter-p (clim3:peek-element buffer)))
	do (case (next-element buffer)
	     (#\\ (next-character buffer start))
	     (#\| (skip-delimited buffer start #\|))))
  (setf (open-p buffer) (at-end-p buffer)))

(defun skip-list (buffer start)
  (loop
    (skip-form-space buffer)
    (let ((element (clim3:peek-element buffer)))
      (cond ((at-end-p buffer)
	     (fail-inside-form buffer start))
	    ((eql element #\))
	     (note-form-token buffer (clim3:buffer-position buffer))
	     (next-element buffer)
	     (return))
	    (t
	     (skip-form buffer))))))

;;; True inside a quoted form.  A list there does not call anything.
(defvar *quoted-p* nil)

;;; The position is after the parenthesis at START.
(defun skip-call (buffer start)
  (skip-form-space buffer)
  (let ((entry (list (1+ start) nil (clim3:buffer-position buffer))))
    (unless *quoted-p*
      (push entry (form-lists buffer)))
    (skip-list buffer start)
    (setf (second entry) (1- (clim3:buffer-position buffer)))))

;;; The position is after a # that starts at START.
(defun skip-dispatched (buffer start)
  (loop while (and (characterp (clim3:peek-element buffer))
		   (digit-char-p (clim3:peek-element buffer)))
	do (next-element buffer))
  (let ((character (next-character buffer start)))
    (case (char-downcase character)
      (#\( (skip-list buffer start))
      (#\\ (next-character buffer start)
       (skip-atom buffer start))
      ((#\' #\= #\. #\p #\c #\s #\a) (skip-form buffer))
      ((#\+ #\-)
       (skip-form buffer)
       (skip-form buffer))
      ((#\: #\* #\b #\o #\x #\r) (skip-atom buffer start))
      (#\# nil)
      (t (fail buffer start nil)))))

(defun skip-comma (buffer start)
  (unless (plusp *backquote-depth*)
    (fail buffer start nil "There is no backquote for this comma."))
  (when (member (clim3:peek-element buffer) '(#\@ #\.))
    (next-element buffer))
  (let ((*backquote-depth* (1- *backquote-depth*)))
    (skip-form buffer)))

;;; Move the position of BUFFER past one form.
(defun skip-form (buffer)
  (skip-form-space buffer)
  (let ((start (clim3:buffer-position buffer)))
    (when (at-end-p buffer)
      (fail-inside-form buffer start))
    (setf (open-p buffer) nil
	  (token-start buffer) start)
    (let ((element (clim3:peek-element buffer)))
      (if (and (characterp element) (not (form-delimiter-p element))
	       (char/= element #\#))
	  (skip-atom buffer start)
	  (case (next-element buffer)
	    (#\( (skip-call buffer start))
	    (#\) (fail buffer start nil "There is no form before this parenthesis."))
	    (#\" (skip-delimited buffer start #\"))
	    (#\' (let ((*quoted-p* t))
		   (skip-form buffer)))
	    (#\` (let ((*backquote-depth* (1+ *backquote-depth*)))
		   (skip-form buffer)))
	    (#\, (skip-comma buffer start))
	    (#\# (skip-dispatched buffer start)))))
    (note-form-token buffer start)))

(defmethod clim3:parse ((type clim3:form-type) buffer view)
  (declare (ignore view))
  (let ((*backquote-depth* 0)
	(*quoted-p* nil)
	(start (clim3:buffer-position buffer)))
    (skip-form buffer)
    (make-instance 'clim3:form-text
      :elements (subseq (elements buffer) start (clim3:buffer-position buffer))
      :start start)))

(defmethod clim3:unparse ((type clim3:form-type) object stream view)
  (declare (ignore view))
  (with-standard-syntax ()
    (let ((*print-circle* t))
      (prin1 object stream))))

(defmethod clim3:unparse
    ((type clim3:form-type) (object clim3:form-text) stream view)
  (loop for element across (elements object)
	do (if (characterp element)
	       (write-char element stream)
	       (clim3:unparse (label element) (buffered-object element)
			      stream view))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Reading a form.

;;; Return a form the value of which is OBJECT.  Most objects are such a form
;;; themselves, and that is also right inside a quoted list.
(defun form-for-object (object)
  (if (or (consp object)
	  (and (symbolp object) (not (constantp object))))
      `(quote ,object)
      object))

;;; Return a character that is not in STRING.
(defun unused-character (string)
  (loop for code from #xe000
	unless (find (code-char code) string)
	  return (code-char code)))

(defun form-error-message (condition)
  (typecase condition
    (end-of-file "The form is not complete.")
    (package-error "There is no such package, or no such symbol in it.")
    (t "This can not be read as a form.")))

;;; The reader has stopped at POSITION.  Return the start of the largest part
;;; that it has just read, or else of the last one that it has begun.
(defun form-token-start (form-text position)
  (let ((buffer (clim3:make-input-buffer (elements form-text)))
	(*parsing* '())
	(*backquote-depth* 0))
    (skip-form buffer)
    (or (loop for (start end) in (tokens buffer)
	      when (and (= end position) (< start end))
		minimize start)
	(loop for (start end) in (tokens buffer)
	      when (< start (min end position))
		maximize start))))

(defun signal-form-error (form-text position condition)
  (error 'clim3:parse-error*
	 :position (+ (start form-text)
		      (or (form-token-start form-text position) 0))
	 :message (form-error-message condition)
	 :expected-types (list (clim3:ptype 'clim3:form))))

;;; An object in the text evaluates to itself.
(defun read-elements (form-text)
  (let* ((elements (elements form-text))
	 (mark (unused-character (remove-if-not #'characterp elements)))
	 (objects (clim3:form-text-objects form-text))
	 (string (map 'string (lambda (element)
				(if (characterp element) element mark))
		      elements)))
    (with-standard-syntax ()
      (let ((*readtable* (if (null objects) *readtable* (copy-readtable))))
	(unless (null objects)
	  (set-macro-character mark
			       (lambda (stream character)
				 (declare (ignore stream character))
				 (form-for-object (pop objects)))))
	(with-input-from-string (stream string)
	  (handler-case (read stream)
	    ((or reader-error end-of-file package-error) (condition)
	      (signal-form-error form-text (file-position stream)
				 condition))))))))

;;; Return the form that FORM-TEXT stands for, which is the same one each time.
;;; Symbols that do not exist are made in the current package.
(defun clim3:read-form-text (form-text)
  (when (null (form-read form-text))
    (setf (form-read form-text) (list (read-elements form-text))))
  (first (form-read form-text)))

(defmethod clim3:finish-object ((type clim3:form-type) object)
  (if (typep object 'clim3:form-text)
      (clim3:read-form-text object)
      object))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The operator around the caret.

;;; Return the symbol that NAME stands for if it is the name of a function, a
;;; macro or a special operator, or NIL.  No symbol is made.
(defun find-operator (name)
  (let* ((first (position #\: name))
	 (last (position #\: name :from-end t))
	 (package (if (null first)
		      *package*
		      (find-package (string-upcase (subseq name 0 first))))))
    (unless (or (null package) (eql first 0) (find #\| name) (find #\\ name))
      (multiple-value-bind (symbol status)
	  (find-symbol (string-upcase (subseq name (if (null last) 0 (1+ last))))
		       package)
	(if (and (or (not (eql first last)) (null first) (eq status :external))
		 (fboundp symbol))
	    symbol
	    nil)))))

;;; Return the operator of the innermost list around CARET that has a known
;;; one, or NIL.
(defun operator-at (reading caret)
  (let ((elements (elements reading))
	(best-start -1)
	(best nil))
    (loop for (start end first) in (form-lists reading)
	  do (when (and (<= start caret)
			(or (null end) (<= caret end))
			(> start best-start))
	       (let ((operator (find-operator
				(coerce (subseq elements first
						(position-if #'form-delimiter-p
							     elements
							     :start first))
					'string))))
		 (unless (null operator)
		   (setf best-start start
			 best operator)))))
    best))
