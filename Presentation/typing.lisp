(cl:in-package #:clim3-presentation)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; What a text that the user is typing means.
;;;
;;; The contents of a text field are a vector of characters and instances
;;; of BUFFER-OBJECT.  They are parsed once, all of them, whenever they or
;;; the caret have changed.  The functions below then say what is wrong,
;;; what can be supplied at the caret, and how the token there can be
;;; completed.  Nothing is remembered from the time before the change.

(defclass reading ()
  ((%elements :initarg :elements :reader elements)
   (%type :initarg :type :reader reading-type)
   (%view :initarg :view :reader view)
   ;; The object that the contents stand for and its label, or the condition
   ;; that says what is wrong.
   (%object :initform nil :accessor object)
   (%label :initform nil :accessor label)
   (%condition :initform nil :accessor failure)
   ;; As in the input buffer.
   (%tokens :initform '() :accessor tokens)
   (%parsed :initform '() :accessor parsed)
   (%prompts :initform '() :accessor prompts)
   (%form-lists :initform '() :accessor form-lists)
   ;; Where the parser stopped.
   (%stop :initform 0 :accessor stop)))

(defun check-nothing-left (buffer)
  (clim3:skip-whitespace buffer)
  (unless (at-end-p buffer)
    (error 'clim3:parse-error*
	   :position (clim3:buffer-position buffer)
	   :message "Nothing more was expected.")))

(defun read-contents (type elements &optional (view (default-view)))
  (let* ((buffer (clim3:make-input-buffer elements))
	 (reading (make-instance 'reading
		    :elements (elements buffer) :type type :view view))
	 (*parsing* '()))
    (handler-case
	(multiple-value-bind (object label) (clim3:parse type buffer view)
	  (check-nothing-left buffer)
	  (setf (object reading) object
		(label reading) label))
      (clim3:parse-error* (condition)
	(setf (failure reading) condition)))
    (setf (tokens reading) (tokens buffer)
	  (parsed reading) (parsed buffer)
	  (prompts reading) (prompts buffer)
	  (form-lists reading) (form-lists buffer)
	  (stop reading) (clim3:buffer-position buffer))
    reading))

;;; The user has entered the text of READING, which is right.  Do what is only
;;; done then.  Return true unless something is wrong now.
(defun finish-reading (reading)
  (handler-case (setf (object reading)
		      (clim3:finish-object (reading-type reading)
					   (object reading)))
    (clim3:parse-error* (condition)
      (setf (failure reading) condition)))
  (null (failure reading)))

;;; READING is of a text that is right.  Return the parts of it that are not
;;; inside another part, in the order of the text.  They are as in the input
;;; buffer.
(defun outermost-parts (reading)
  (let ((parts '())
	(limit (length (elements reading))))
    (loop for part in (rest (parsed reading))
	  for (type start) = part
	  do (when (and (< start limit) (not (eq type *any-text-type*)))
	       (setf limit start)
	       (push part parts)))
    parts))

(defun blank-p (elements)
  (every #'whitespace-p elements))

;;; Return true if a longer text could be right.
(defun incomplete-p (reading)
  (typep (failure reading) 'clim3:input-incomplete))

;;; Return the start and the end of what is wrong.
(defun failure-bounds (reading)
  (let* ((start (clim3:parse-error-position (failure reading)))
	 (token (assoc start (tokens reading))))
    (values start
	    (cond ((null token) (length (elements reading)))
		  ((> (stop reading) start) (stop reading))
		  (t (second token))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The token at the caret.

(defun object-token-p (reading token)
  (typep (aref (elements reading) (first token)) 'clim3:buffer-object))

;;; Return the token that the caret is in or next to.  A word is preferred,
;;; then the place where a word is missing, and then an object, because an
;;; object is complete.
(defun token-around (reading caret)
  (let ((best nil)
	(best-rank 0))
    (loop for token in (tokens reading)
	  for (start end) = token
	  do (when (<= start caret end)
	       (let ((rank (cond ((= start end) 2)
				 ((object-token-p reading token) 1)
				 (t 3))))
		 (when (> rank best-rank)
		   (setf best token
			 best-rank rank)))))
    best))

(defun token-after (reading caret)
  (let ((best nil))
    (loop for token in (tokens reading)
	  do (when (and (> (first token) caret)
			(or (null best) (< (first token) (first best))))
	       (setf best token)))
    best))

;;; Return the token for the caret, and where a text that takes its place
;;; starts and ends.  If the caret is between two tokens, then that is the
;;; next one, and it stays where it is.  If the parser did not get to the
;;; caret, it is the wrong one.  Return NIL if nothing is expected at the
;;; caret.
(defun token-at-caret (reading caret)
  (let ((around (token-around reading caret))
	(after (token-after reading caret))
	(failure (failure reading)))
    (cond ((not (null around))
	   (values around (first around) (second around)))
	  ((not (null after))
	   (values after caret caret))
	  ((null failure)
	   nil)
	  (t
	   (let ((wrong (assoc (clim3:parse-error-position failure)
			       (tokens reading))))
	     (values wrong (first wrong) (second wrong)))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; What can be supplied at the caret.

;;; Return true if a text for TYPE is one for another type, so that a member
;;; of that other type is not a part of it.
(defun delegating-p (type)
  (typep type '(or clim3:or-type clim3:and-type clim3:satisfying-type
		clim3:universal-type)))

;;; TYPES is in the form of *PARSING*.  Return the ones that are for a part,
;;; innermost first.
(defun part-types (types)
  (loop for ((type start) (outer outer-start)) on types
	unless (or (null outer)
		   (eq type *any-text-type*)
		   (and (= start outer-start) (delegating-p outer)))
	  collect (list type start)))

;;; Return a list with an element (TYPE START END) for each part of the
;;; text that an object can take the place of, innermost first.  An object
;;; for the entire text is not among them.
(defun parts-at (reading caret)
  (multiple-value-bind (token start end) (token-at-caret reading caret)
    (loop for (type type-start) in (part-types (third token))
	  collect (list type (min start type-start) end))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Completing the token at the caret.

(defstruct (candidate (:constructor make-candidate (name object type)))
  name object type)

(defun completions-from (type buffer view start)
  (setf (clim3:buffer-position buffer) start)
  (values (clim3:completions type buffer view)))

;;; TYPE has no completions.  Return true if the type inside it has some.
(defun rejects-names-p (type buffer view start)
  (and (typep type '(or clim3:and-type clim3:satisfying-type))
       (not (null (completions-from (leading-type type) buffer view start)))))

;;; Return the candidates of the types whose text starts with a token, from
;;; the outside to the inside.  Once a type knows the names, the types
;;; inside it do not matter, except that only some of the alternatives of an
;;; OR-TYPE can know theirs.  When a type rejects all the names that the type
;;; inside it knows, then there are none.  SEEN is a hash table from the names
;;; so far to their objects.
(defun candidates-for-types (types buffer view seen)
  (let ((start (clim3:buffer-position buffer))
	(*token-known-p* t))
    (loop for type in types
	  for completions = (completions-from type buffer view start)
	  append (loop for (name . object) in completions
		       unless (member object (gethash name seen))
			 do (push object (gethash name seen))
			 and collect (make-candidate name object type))
	  until (if (null completions)
		    (rejects-names-p type buffer view start)
		    (not (typep type 'clim3:or-type))))))

(defun candidates-between (reading token start end)
  (let ((buffer (clim3:make-input-buffer (elements reading)
					 :start start :end end))
	(seen (make-hash-table :test #'equal))
	(done '()))
    (loop for (other-start nil types) in (tokens reading)
	  append (when (= other-start (first token))
		   (let ((new (loop for (type type-start) in types
				    when (and (= type-start other-start)
					      (not (member type done
							   :test #'eq)))
				      collect type)))
		     (setf done (append new done))
		     (candidates-for-types (reverse new) buffer
					   (view reading) seen))))))

;;; Return the candidates for the characters between the start of the token
;;; and the caret, and that start.
(defun candidates-at (reading caret)
  (multiple-value-bind (token start) (token-at-caret reading caret)
    (if (or (null token)
	    (> start caret)
	    (some (lambda (element) (typep element 'clim3:buffer-object))
		  (subseq (elements reading) start caret)))
	(values '() caret)
	(values (candidates-between reading token start caret) start))))

(defun candidate-completions (candidates)
  (loop for candidate in candidates
	collect (cons (candidate-name candidate)
		      (candidate-object candidate))))

;;; If the only thing wrong with a token is that it is the beginning of
;;; exactly one name, return the text of that name, and the start and the
;;; end of the token.  This is only for a text that is wrong, so a token
;;; that is right as it stands is never completed.
(defun unique-completion (reading)
  (let ((token (if (null (failure reading))
		   nil
		   (assoc (clim3:parse-error-position (failure reading))
			  (tokens reading)))))
    (if (null token)
	nil
	(destructuring-bind (start end types) token
	  (declare (ignore types))
	  (let ((candidates
		  (if (every #'characterp
			     (subseq (elements reading) start end))
		      (candidates-between reading token start end)
		      '())))
	    (if (and (< start end) (= (length candidates) 1))
		(values (with-output-to-string (stream)
			  (clim3:write-token
			   (candidate-name (first candidates)) stream))
			start end)
		nil))))))
