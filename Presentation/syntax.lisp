(cl:in-package #:clim3-presentation)

;;; This file defines the texts for the standard types.

;;; A method is found before one for a superclass of the type, so these
;;; two are for types that do not have a syntax of their own.  A text for
;;; an object of an unknown class can not be parsed.
(defmethod clim3:unparse
    ((type clim3:presentation-type) object stream view)
  (typecase object
    (clim3:presentation-type (clim3:describe-type object stream))
    ((or real character symbol pathname)
     (clim3:unparse (clim3:ptype-of object) object stream view))
    (string
     (let ((*always-quote-p* t))
       (clim3:write-token object stream)))
    (t
     (let ((*print-circle* t))
       (prin1 object stream)))))

(defparameter *any-text-type*
  (clim3:ptype 'or :types '(real character symbol string)))

(defmethod clim3:parse ((type clim3:presentation-type) buffer view)
  (nth-value 0 (clim3:parse *any-text-type* buffer view)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Numbers and symbols are written the way the printer writes them, no
;;; matter how the client has set up the printer and the reader.

(defvar *standard-readtable* (copy-readtable nil))

(defmacro with-standard-syntax (() &body body)
  `(let ((*readtable* *standard-readtable*)
	 (*read-base* 10)
	 (*read-eval* nil)
	 (*read-default-float-format* 'single-float)
	 (*print-base* 10)
	 (*print-radix* nil)
	 (*print-case* :downcase)
	 (*print-escape* t)
	 (*print-readably* nil)
	 (*print-pretty* nil))
     ,@body))

;;; Return true if TOKEN is the whole text of a number.
(defun numeral-p (token)
  (let ((position 0))
    (labels ((peek ()
	       (if (< position (length token)) (char token position) nil))
	     (skip (characters)
	       (when (and (peek) (find (peek) characters :test #'char-equal))
		 (incf position)))
	     (digits ()
	       (loop while (and (peek) (digit-char-p (peek)))
		     do (incf position)
		     count t))
	     (exponent ()
	       (or (not (skip "esfdl"))
		   (progn (skip "+-") (plusp (digits))))))
      (skip "+-")
      (let ((digits (digits)))
	(and (cond ((skip "/")
		    (and (plusp digits) (plusp (digits))))
		   ((skip ".")
		    (let ((decimals (digits)))
		      (and (plusp (+ digits decimals))
			   (or (null (peek))
			       (plusp decimals)
			       (plusp digits))
			   (exponent))))
		   (t
		    (and (plusp digits) (exponent))))
	     (= position (length token)))))))

;;; Return true if the text of some number starts with TOKEN.
(defun numeral-prefix-p (token)
  (some (lambda (rest) (numeral-p (concatenate 'string token rest)))
	'("" "1" "1.0")))

;;; Return NIL if there is no such number.
(defun read-numeral (token)
  (if (numeral-p token)
      (with-standard-syntax ()
	(handler-case (let ((number (read-from-string token)))
			(if (realp number) number nil))
	  (error () nil)))
      nil))

(defmethod clim3:parse ((type clim3:real-type) buffer view)
  (declare (ignore view))
  (let ((token (read-unquoted-text buffer)))
    (or (read-numeral token)
	(fail buffer (token-start buffer) (numeral-prefix-p token)))))

(defmethod clim3:unparse ((type clim3:real-type) object stream view)
  (declare (ignore view))
  (with-standard-syntax ()
    (prin1 object stream)))

(defmethod extendable-p ((type clim3:rational-type) object)
  (rationalp object))

;;; Another digit makes an integer larger, or smaller if it is negative.
(defmethod extendable-p ((type clim3:integer-type) object)
  (let ((low (clim3:low type))
	(high (clim3:high type)))
    (and (integerp object)
	 (or (zerop object)
	     (if (plusp object)
		 (or (null high) (<= object high))
		 (or (null low) (<= low object)))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Symbols.  A symbol that does not exist is not created.

;;; Return a list of the parts of TOKEN between the colons, with escape
;;; characters interpreted.
(defun split-symbol-token (token)
  (let ((parts '())
	(part (make-string-output-stream))
	(barred-p nil))
    (loop with position = 0
	  while (< position (length token))
	  do (let ((character (char token position)))
	       (incf position)
	       (cond ((char= character #\|)
		      (setf barred-p (not barred-p)))
		     ((and (char= character #\\) (< position (length token)))
		      (write-char (char token position) part)
		      (incf position))
		     ((and (char= character #\:) (not barred-p))
		      (push (get-output-stream-string part) parts))
		     (t
		      (write-char (if barred-p
				      character
				      (char-upcase character))
				  part)))))
    (nreverse (cons (get-output-stream-string part) parts))))

(defun find-package-for-token (parts)
  (cond ((null (rest parts)) *package*)
	((string= (first parts) "") (find-package '#:keyword))
	(t (find-package (first parts)))))

;;; Return the symbol, and true if there is one.
(defun find-symbol-for-token (token)
  (let ((parts (split-symbol-token token)))
    (if (or (numeral-p token)
	    (> (length parts) 3)
	    (and (= (length parts) 3) (string/= (second parts) "")))
	(values nil nil)
	(let ((package (find-package-for-token parts)))
	  (if (null package)
	      (values nil nil)
	      (multiple-value-bind (symbol status)
		  (find-symbol (first (last parts)) package)
		(values symbol (not (null status)))))))))

(defmethod clim3:parse ((type clim3:symbol-type) buffer view)
  (declare (ignore view))
  (multiple-value-bind (symbol found-p)
      (find-symbol-for-token (read-unquoted-text buffer))
    (if found-p
	symbol
	(fail buffer (token-start buffer)))))

(defmethod clim3:unparse ((type clim3:symbol-type) object stream view)
  (declare (ignore view))
  (with-standard-syntax ()
    (prin1 object stream)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Strings.
;;;
;;; Any token can be a string, so when there is a choice between a string
;;; and something else, the other types come first.

;;; While this is false, only a quoted token is a string.
(defvar *plain-strings-p* t)

(defun read-string-text (buffer)
  (multiple-value-bind (token quoted-p) (clim3:read-text-token buffer)
    (unless (or quoted-p *plain-strings-p*)
      (fail buffer (token-start buffer) nil))
    token))

(defmethod clim3:parse ((type clim3:string-type) buffer view)
  (declare (ignore view))
  (read-string-text buffer))

(defmethod clim3:unparse ((type clim3:string-type) object stream view)
  (declare (ignore view))
  (clim3:write-token object stream))

(defmethod clim3:parse ((type clim3:path-type) buffer view)
  (declare (ignore view))
  (let ((text (read-string-text buffer)))
    (handler-case (values (parse-namestring text))
      (error () (fail buffer (token-start buffer))))))

(defmethod clim3:unparse ((type clim3:path-type) object stream view)
  (declare (ignore view))
  (clim3:write-token (namestring object) stream))

;;; A character looks as it does in a program, for example #\a or
;;; #\Space, and a character on its own is enough if that is clear.
(defmethod clim3:parse ((type clim3:character-type) buffer view)
  (declare (ignore view))
  (let* ((token (read-unquoted-text buffer))
	 (length (length token)))
    (cond ((and (= length 1) (or *plain-strings-p* (string= token "#")))
	   (if *plain-strings-p*
	       (char token 0)
	       (fail buffer (token-start buffer))))
	  ((and (> length 2) (string= token "#\\" :end1 2))
	   (or (if (= length 3)
		   (char token 2)
		   (name-char (subseq token 2)))
	       (fail buffer (token-start buffer))))
	  (t
	   (fail buffer (token-start buffer) nil)))))

(defmethod clim3:unparse ((type clim3:character-type) object stream view)
  (declare (ignore view))
  (write-string "#\\" stream)
  (if (and (graphic-char-p object) (not (whitespace-p object)))
      (write-char object stream)
      (write-string (or (char-name object) (string object)) stream)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Names.

;;; Return a sentence that says why TOKEN, the word that the user has typed, is
;;; not the name of a member of TYPE right now, or NIL to say only what was
;;; expected.  Like PARSE, this function is called for every key, so a method
;;; must not have any effects.  It does not decide whether TOKEN is wrong.
(defgeneric clim3:describe-wrong-name (type token))

(defmethod clim3:describe-wrong-name (type token)
  (declare (ignore type token))
  nil)

;;; The innermost type that is being parsed is the one that has the names.
(defun wrong-name-message (token)
  (let ((type (first (first *parsing*))))
    (if (null type) nil (clim3:describe-wrong-name type token))))

;;; CANDIDATES is as for COMPLETE-NAMES.  Read a token and return the
;;; object that has it as its name.  A name with the same case is
;;; preferred.  READER is the function that reads the token.
(defun clim3:parse-name (candidates buffer &optional (reader #'clim3:read-text-token))
  (let* ((token (funcall reader buffer))
	 (entry (or (assoc token candidates :test #'string=)
		    (assoc token candidates :test #'string-equal))))
    (if (null entry)
	(fail buffer (token-start buffer)
	      (some (lambda (candidate) (prefix-p token (car candidate)))
		    candidates)
	      (wrong-name-message token))
	(cdr entry))))

(defun choice-names (type)
  (loop for choice in (clim3:choices type)
	collect (cons (choice-name type choice) choice)))

(defmethod clim3:parse ((type clim3:member-type) buffer view)
  (declare (ignore view))
  (clim3:parse-name (choice-names type) buffer))

(defmethod clim3:unparse ((type clim3:member-type) object stream view)
  (declare (ignore view))
  (clim3:write-token (choice-name type object) stream))

(defmethod clim3:completions ((type clim3:member-type) buffer view)
  (declare (ignore view))
  (clim3:complete-names (choice-names type) buffer))

;;; None of the names below needs quotes, so a quoted token is a string.
(defparameter *boolean-names* '(("yes" . t) ("no" . nil)))

(defmethod clim3:parse ((type clim3:boolean-type) buffer view)
  (declare (ignore view))
  (clim3:parse-name *boolean-names* buffer #'read-unquoted-text))

(defmethod clim3:unparse ((type clim3:boolean-type) object stream view)
  (declare (ignore view))
  (write-string (car (rassoc object *boolean-names*)) stream))

(defmethod clim3:completions ((type clim3:boolean-type) buffer view)
  (declare (ignore view))
  (clim3:complete-names *boolean-names* buffer))

(defparameter *null-names* '(("none" . nil)))

(defmethod clim3:parse ((type clim3:null-type) buffer view)
  (declare (ignore view))
  (clim3:parse-name *null-names* buffer #'read-unquoted-text))

(defmethod clim3:unparse ((type clim3:null-type) object stream view)
  (declare (ignore object view))
  (write-string "none" stream))

(defmethod clim3:completions ((type clim3:null-type) buffer view)
  (declare (ignore view))
  (clim3:complete-names *null-names* buffer))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Sequences are written between parentheses, with commas between the
;;; elements.  The user can leave out the parentheses.

(defun parse-elements (type buffer view)
  (let ((parenthesis-p (clim3:skip-character buffer #\()))
    (clim3:skip-whitespace buffer)
    (if (and parenthesis-p (clim3:skip-character buffer #\)))
	'()
	(loop collect (nth-value 0 (clim3:parse type buffer view))
	      do (when parenthesis-p
		   (clim3:skip-whitespace buffer))
	      while (or (clim3:skip-character buffer #\,)
			(cond ((not parenthesis-p) nil)
			      ((clim3:skip-character buffer #\)) nil)
			      ((at-end-p buffer)
			       (fail-at-end buffer (end buffer)))
			      (t
			       (fail buffer (clim3:buffer-position buffer)
				     nil))))))))

(defun unparse-elements (type elements stream view)
  (write-char #\( stream)
  (let ((first-p t))
    (map nil
	 (lambda (element)
	   (unless first-p
	     (write-string ", " stream))
	   (setf first-p nil)
	   (clim3:unparse type element stream view))
	 elements))
  (write-char #\) stream))

(defmethod clim3:parse ((type clim3:sequence-type) buffer view)
  (parse-elements (clim3:element-type type) buffer view))

(defmethod clim3:unparse ((type clim3:sequence-type) object stream view)
  (unparse-elements (clim3:element-type type) object stream view))

(defmethod clim3:parse ((type clim3:subset-type) buffer view)
  (parse-elements (clim3:element-type type) buffer view))

(defmethod clim3:unparse ((type clim3:subset-type) object stream view)
  (unparse-elements (clim3:element-type type) object stream view))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Combinations.
;;;
;;; The first type that accepts the text is the one that counts.  If
;;; none does, then the error is the one of the type that got furthest,
;;; and an incomplete text is preferred.

(defun further-error (error1 error2)
  (flet ((rank (condition)
	   (+ (* 2 (clim3:parse-error-position condition))
	      (if (typep condition 'clim3:input-incomplete) 1 0))))
    (cond ((null error1) error2)
	  ((typep error1 'clim3:input-incomplete)
	   (if (and (typep error2 'clim3:input-incomplete)
		    (> (rank error2) (rank error1)))
	       error2
	       error1))
	  ((typep error2 'clim3:input-incomplete) error2)
	  ((> (rank error2) (rank error1)) error2)
	  (t error1))))

(defmethod clim3:parse ((type clim3:or-type) buffer view)
  (let ((start (clim3:buffer-position buffer))
	(failure nil))
    (dolist (plain-strings-p (if *plain-strings-p* '(nil t) '(nil)))
      (dolist (type (clim3:types type))
	(setf (clim3:buffer-position buffer) start)
	(handler-case
	    (let ((*plain-strings-p* plain-strings-p))
	      (return-from clim3:parse (clim3:parse type buffer view)))
	  (clim3:parse-error* (condition)
	    (setf failure (further-error failure condition))))))
    (if (null failure)
	(fail buffer start)
	(error failure))))

(defmethod clim3:unparse ((type clim3:or-type) object stream view)
  (let ((inner-type (find-if (lambda (type) (clim3:ptypep object type))
			     (clim3:types type)))
	(*always-quote-p* t))
    (if (null inner-type)
	(call-next-method)
	(clim3:unparse inner-type object stream view))))

(defmethod clim3:completions ((type clim3:or-type) buffer view)
  (let ((start (clim3:buffer-position buffer))
	(token-start (end buffer))
	(completions '()))
    (dolist (type (clim3:types type))
      (setf (clim3:buffer-position buffer) start)
      (multiple-value-bind (new position) (clim3:completions type buffer view)
	(unless (null new)
	  (setf token-start position)
	  (setf completions (append completions new)))))
    (values (remove-duplicates completions :key #'car :test #'string=
					   :from-end t)
	    token-start)))

(macrolet ((define-restricted-type (class)
	     `(progn
		(defmethod clim3:parse ((type ,class) buffer view)
		  (clim3:parse (leading-type type) buffer view))
		(defmethod clim3:unparse ((type ,class) object stream view)
		  (clim3:unparse (leading-type type) object stream view))
		(defmethod extendable-p ((type ,class) object)
		  (or (clim3:ptypep object (leading-type type))
		      (extendable-p (leading-type type) object)))
		(defmethod clim3:completions ((type ,class) buffer view)
		  (multiple-value-bind (completions start)
		      (clim3:completions (leading-type type) buffer view)
		    (values (remove-if-not (lambda (completion)
					     (clim3:ptypep (cdr completion)
							   type))
					   completions)
			    start))))))
  (define-restricted-type clim3:and-type)
  (define-restricted-type clim3:satisfying-type))
