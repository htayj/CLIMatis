(cl:in-package #:clim3-presentation)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Input buffers.
;;;
;;; An input buffer holds characters, and objects that the user has
;;; supplied by other means than typing.  It is never modified, except
;;; for the position up to which it has been parsed.  When the user edits
;;; the text, everything is parsed again from the beginning, so the
;;; result depends on the text alone and not on how it came about.

(defclass clim3:buffer-object ()
  ((%object :initarg :object :reader buffered-object)
   (%label :initarg :label :reader label)))

(defun clim3:buffer-object (object &optional (label (clim3:ptype-of object)))
  (make-instance 'clim3:buffer-object
    :object object :label (clim3:ptype label)))

(defclass clim3:input-buffer ()
  ((%elements :initarg :elements :reader elements)
   (%end :initarg :end :reader end)
   (%position :initarg :position :accessor clim3:buffer-position)
   ;; True if the last thing that has been parsed is a token that goes up
   ;; to the end, so that it might only be the beginning of one.
   (%open-p :initform nil :accessor open-p)
   ;; Where the last token starts, and the types that were being parsed
   ;; then, in the same form as in *PARSING*.
   (%token-start :initform nil :accessor token-start)
   (%token-types :initform '() :accessor token-types)
   ;; A list of (START END TYPES) for each token that has been read, the
   ;; most recent one first.  A method that tries several possibilities
   ;; reads the same token several times.
   (%tokens :initform '() :accessor tokens)
   ;; A list of (TYPE START END OBJECT LABEL) for each text that PARSE has
   ;; accepted, the most recent one first.  A type comes before the ones of
   ;; its parts.  What was accepted on behalf of a possibility that has been
   ;; given up is not there.
   (%parsed :initform '() :accessor parsed)
   ;; A list of (POSITION PROMPT TYPE DEFAULT) for each part that the user is
   ;; to see a prompt for, the last one first.  See PARSE-PART.
   (%prompts :initform '() :accessor prompts)
   ;; A list of (START END OPERATOR) for each list in a form, the last one
   ;; first.  The numbers are positions: after the parenthesis, of the closing
   ;; one or NIL if there is none, and of the first element.
   (%form-lists :initform '() :accessor form-lists)))

;;; ELEMENTS is a string, or a sequence of characters and instances of
;;; BUFFER-OBJECT.
(defun clim3:make-input-buffer (elements &key (start 0) end)
  (let ((elements (coerce elements 'vector)))
    (make-instance 'clim3:input-buffer
      :elements elements :position start :end (or end (length elements)))))

;;; A method that has tried one possibility goes back to try another one.
(defun forget-parsed-after (buffer position)
  (loop until (or (null (parsed buffer))
		  (<= (third (first (parsed buffer))) position))
	do (pop (parsed buffer)))
  (loop until (or (null (prompts buffer))
		  (<= (first (first (prompts buffer))) position))
	do (pop (prompts buffer))))

(defmethod (setf clim3:buffer-position) :after
    (position (buffer clim3:input-buffer))
  (forget-parsed-after buffer position))

(defun at-end-p (buffer)
  (>= (clim3:buffer-position buffer) (end buffer)))

;;; Return the element at the position of BUFFER, or NIL if there is
;;; none.
(defun clim3:peek-element (buffer)
  (if (at-end-p buffer)
      nil
      (aref (elements buffer) (clim3:buffer-position buffer))))

(defun next-element (buffer)
  (prog1 (clim3:peek-element buffer)
    (incf (clim3:buffer-position buffer))))

(defun whitespace-p (element)
  (member element '(#\Space #\Tab #\Newline #\Return #\Page #\Linefeed)))

(defun delimiter-p (element)
  (or (whitespace-p element)
      (member element '(#\, #\( #\)))))

(defun clim3:skip-whitespace (buffer)
  (loop while (whitespace-p (clim3:peek-element buffer))
	do (next-element buffer)
	   (setf (open-p buffer) nil)))

;;; Consume the character CHARACTER if it comes next.
(defun clim3:skip-character (buffer character)
  (when (eql (clim3:peek-element buffer) character)
    (next-element buffer)
    (setf (open-p buffer) nil)
    t))

;;; Return true if something other than whitespace and the end of a
;;; surrounding text comes next.
(defun more-tokens-p (buffer)
  (clim3:skip-whitespace buffer)
  (not (or (at-end-p buffer)
	   (member (clim3:peek-element buffer) '(#\, #\))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Errors.

;;; The types that are being parsed, innermost first.  Each element is a
;;; list of a type and the position where its text starts.
(defvar *parsing* '())

;;; The text at POSITION is not what a member of EXPECTED-TYPE looks
;;; like.  EXPECTED-TYPES are all the types that were being parsed,
;;; innermost first.  MESSAGE is a sentence for the user, or NIL.
(define-condition clim3:parse-error* (error)
  ((%position :initarg :position :reader clim3:parse-error-position)
   (%expected-types :initarg :expected-types
		    :initform '()
		    :reader clim3:expected-types)
   (%message :initarg :message :initform nil :reader message))
  (:report (lambda (condition stream)
	     (format stream "At position ~d: ~a"
		     (clim3:parse-error-position condition)
		     (clim3:parse-error-message condition)))))

;;; Return a sentence that does not mention the position, because an
;;; application can show the user where it is.
(defun clim3:parse-error-message (condition)
  (or (message condition)
      (let ((type (type-description (clim3:expected-type condition))))
	(format nil "~a was expected."
		(string-upcase type :end (min 1 (length type)))))))

(defun clim3:expected-type (condition)
  (clim3:ptype (first (append (clim3:expected-types condition) '(t)))))

;;; The buffer ends too early, so that a longer text could be right.
(define-condition clim3:input-incomplete (clim3:parse-error*) ())

;;; Signal that the text at POSITION is wrong.  If what has been parsed
;;; goes up to the end of the buffer and EXTENDABLE-P is true, then the
;;; text is merely incomplete.
(defun fail (buffer position &optional (extendable-p t) message)
  (error (if (and extendable-p (at-end-p buffer) (open-p buffer))
	     'clim3:input-incomplete
	     'clim3:parse-error*)
	 :position position
	 :message message
	 :expected-types (mapcar #'first *parsing*)))

;;; For a method on PARSE.  The text at POSITION, which is the start of the
;;; last token unless it is given, is wrong.  If a longer token could be
;;; right, EXTENDABLE-P should be true.
(defun clim3:signal-parse-error
    (buffer &key message (extendable-p t)
	      (position (or (token-start buffer)
			    (clim3:buffer-position buffer))))
  (check-type message (or null string))
  (fail buffer position extendable-p message))

(defun fail-at-end (buffer position)
  (setf (open-p buffer) t)
  (fail buffer position))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Tokens.
;;;
;;; A token ends before whitespace, a comma, or a parenthesis, unless
;;; that character is between vertical bars or comes after a backslash.
;;; These special characters are part of the token.  If a token starts
;;; with a double quote, then it ends with the next one, and what is
;;; between them, without the backslashes, is the token.

(defun read-quoted-token (buffer start)
  (next-element buffer)
  (with-output-to-string (token)
    (loop (when (at-end-p buffer)
	    (fail-at-end buffer start))
	  (let ((element (next-element buffer)))
	    (cond ((eql element #\")
		   (return))
		  ((and (eql element #\\) (at-end-p buffer))
		   (fail-at-end buffer start))
		  ((eql element #\\)
		   (setf element (next-element buffer))))
	    (unless (characterp element)
	      (fail buffer start))
	    (write-char element token)))))

(defun read-plain-token (buffer start)
  (let* ((barred-p nil)
	 (token
	   (with-output-to-string (token)
	     (loop for element = (clim3:peek-element buffer)
		   while (and (characterp element)
			      (or barred-p (not (delimiter-p element))))
		   do (write-char (next-element buffer) token)
		      (case element
			(#\| (setf barred-p (not barred-p)))
			(#\\ (when (at-end-p buffer)
			       (fail-at-end buffer start))
			 (unless (characterp (clim3:peek-element buffer))
			   (fail buffer start))
			 (write-char (next-element buffer) token)))))))
    (setf (open-p buffer) (at-end-p buffer))
    (when (or barred-p (string= token ""))
      (fail buffer start))
    token))

;;; Skip whitespace, and return the token that comes next as a string.
;;; The second value is true if it was quoted.  If an object comes next,
;;; return the instance of BUFFER-OBJECT.  If nothing comes next, signal
;;; INPUT-INCOMPLETE.
(defun clim3:read-token (buffer)
  (clim3:skip-whitespace buffer)
  (let* ((start (clim3:buffer-position buffer))
	 (element (clim3:peek-element buffer)))
    (setf (token-start buffer) start
	  (token-types buffer) *parsing*
	  (open-p buffer) nil)
    ;; A token that is wrong counts as well.
    (unwind-protect
	 (cond ((null element)
		(fail-at-end buffer start))
	       ((not (characterp element))
		(next-element buffer))
	       ((eql element #\")
		(values (read-quoted-token buffer start) t))
	       (t
		(values (read-plain-token buffer start) nil)))
      (push (list start (clim3:buffer-position buffer) *parsing*)
	    (tokens buffer)))))

(defun after-space-p (buffer)
  (let ((position (clim3:buffer-position buffer)))
    (and (plusp position)
	 (whitespace-p (aref (elements buffer) (1- position))))))

;;; If a part starts with another part, the user sees the prompt of the outer
;;; one.
(defun note-prompt (buffer prompt type default)
  (let ((position (clim3:buffer-position buffer)))
    (unless (eql position (first (first (prompts buffer))))
      (push (list position prompt type default) (prompts buffer)))))

;;; For a method on PARSE.  At the end of the text, a member of TYPE can
;;; follow, but the text is right without it.  The user can supply an object
;;; for it, and its name is completed.  A space must have been typed.
(defun clim3:expect-part (buffer type &key prompt default)
  (clim3:skip-whitespace buffer)
  (let ((position (clim3:buffer-position buffer)))
    (when (and (at-end-p buffer) (after-space-p buffer))
      (note-prompt buffer prompt (clim3:ptype type) default)
      (push (list position position
		  (cons (list (clim3:ptype type) position) *parsing*))
	    (tokens buffer))))
  nil)

;;; For a method on PARSE, instead of calling it for a part.  In addition, the
;;; user sees PROMPT, a string, in front of the part, or the description of TYPE
;;; if it is NIL.  DEFAULT is a list of the object that is used if the part is
;;; left out, or NIL.  It is shown while there is nothing.
(defun clim3:parse-part (type buffer view &key prompt default)
  (let ((type (clim3:ptype type)))
    (clim3:skip-whitespace buffer)
    (when (or (not (at-end-p buffer)) (after-space-p buffer))
      (note-prompt buffer prompt type (if (at-end-p buffer) default '())))
    (clim3:parse type buffer view)))

;;; For a method on PARSE.  Signal that a member of TYPE must come next, in
;;; front of whatever is there.
(defun clim3:signal-missing-part (buffer type)
  (clim3:skip-whitespace buffer)
  (let* ((position (clim3:buffer-position buffer))
	 (*parsing* (cons (list (clim3:ptype type) position) *parsing*)))
    (push (list position position *parsing*) (tokens buffer))
    (fail buffer position nil)))

;;; Like READ-TOKEN, but signal an error if an object comes next.
(defun clim3:read-text-token (buffer)
  (multiple-value-bind (token quoted-p) (clim3:read-token buffer)
    (unless (stringp token)
      (fail buffer (token-start buffer)))
    (values token quoted-p)))

;;; Return a token for which quotes make a difference.
(defun read-unquoted-text (buffer)
  (multiple-value-bind (token quoted-p) (clim3:read-text-token buffer)
    (when quoted-p
      (fail buffer (token-start buffer)))
    token))

;;; While this is true, every string is written with quotes.
(defvar *always-quote-p* nil)

(defun needs-quotes-p (string)
  (some (lambda (character)
	  (or (delimiter-p character) (find character "\"|\\")))
	string))

;;; Write a double quote and STRING, but not the double quote at the end.
(defun write-open-token (string stream)
  (write-char #\" stream)
  (loop for character across string
	do (when (find character "\"\\")
	     (write-char #\\ stream))
	   (write-char character stream)))

;;; Write STRING so that READ-TOKEN returns it.
(defun clim3:write-token (string stream)
  (cond ((or *always-quote-p* (string= string "") (needs-quotes-p string))
	 (write-open-token string stream)
	 (write-char #\" stream))
	(t
	 (write-string string stream))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function UNPARSE.
;;;
;;; Write a text that stands for OBJECT, a member of TYPE, to STREAM.
;;; PARSE must turn the text into the same object, unless there is no
;;; text for which it does that.
;;;
;;; A method for a class of application objects takes precedence over one
;;; for a type.

(defgeneric clim3:unparse (type object stream view)
  (:argument-precedence-order object type stream view))

;;; Return the current view, or NIL if APPLICATION does not have any.
(defgeneric clim3:current-view (application))

(defmethod clim3:current-view (application)
  (declare (ignore application))
  nil)

(defun current-application ()
  (if (boundp 'clim3:*application*)
      (symbol-value 'clim3:*application*)
      nil))

(defun default-view ()
  (clim3:current-view (current-application)))

(defun clim3:present-to-string
    (object &optional (type (clim3:ptype-of object)) (view (default-view)))
  (with-output-to-string (stream)
    (clim3:unparse (clim3:ptype type) object stream view)))

;;; A generated label, unlike the text that UNPARSE writes, does not have
;;; to be readable as OBJECT.  The second value says whether a secret
;;; prevents making a presentation of the text.
(defgeneric display-text (type object view))

(defmethod display-text (type object view)
  (let ((secret (secret-type type object)))
    (values (if secret "***" (clim3:present-to-string object type view)) secret)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function PARSE.
;;;
;;; Return the member of TYPE that the text at the position of BUFFER
;;; stands for, and optionally its label, and move the position past the
;;; text.  A method calls READ-TOKEN for a part that is a token, and
;;; PARSE for a part that is a member of some type.
;;;
;;; An object in the buffer that matches TYPE is returned without calling
;;; the method.  What a method returns is checked, so it does not have to
;;; look at the parameters of TYPE.

(defgeneric clim3:parse (type buffer view))

;;; Return true if a text that starts with the one for OBJECT, which is
;;; not a member of TYPE, can stand for a member.
(defgeneric extendable-p (type object))

(defmethod extendable-p (type object)
  (declare (ignore type object))
  t)

(defun note-parsed (buffer type start object label)
  (push (list type start (clim3:buffer-position buffer) object label)
	(parsed buffer))
  (values object label))

(defmethod clim3:parse :around
    ((type clim3:presentation-type) buffer view)
  (declare (ignore view))
  (clim3:skip-whitespace buffer)
  (let* ((start (clim3:buffer-position buffer))
	 (*parsing* (cons (list type start) *parsing*))
	 (element (clim3:peek-element buffer)))
    (if (and (typep element 'clim3:buffer-object)
	     (clim3-ext:type-matches-p
	      type (buffered-object element) (label element)))
	(let ((element (clim3:read-token buffer)))
	  (note-parsed buffer type start
		       (buffered-object element) (label element)))
	(multiple-value-bind (object label) (call-next-method)
	  (unless (clim3:ptypep object type)
	    (fail buffer start (extendable-p type object)))
	  (note-parsed buffer type start object (or label type))))))

(defun clim3:accept-from-string
    (type string &key (start 0) end (view (default-view)))
  (let* ((buffer (clim3:make-input-buffer string :start start :end end))
	 (*parsing* '())
	 (type (clim3:ptype type))
	 (object (clim3:parse type buffer view)))
    (values (clim3:finish-object type object) (clim3:buffer-position buffer))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function COMPLETIONS.
;;;
;;; The end of BUFFER can be in the middle of a token.  Return a list of
;;; what starts like that and makes sense there.  Each element is a cons of
;;; a name and the object that it stands for.  WRITE-TOKEN writes the text
;;; of a name, which can have quotes.  The second value is the position
;;; where the token starts.

(defgeneric clim3:completions (type buffer view))

;;; Find the token at the end by parsing the text, and return its type
;;; and its position.  If the text of several types starts there, the
;;; outermost one counts, but not TYPE itself.  Return NIL if there is no
;;; such type.
(defun type-at-end (type buffer view)
  (let ((*parsing* '()))
    (handler-case (clim3:parse type buffer view)
      (clim3:parse-error* () nil)))
  (let* ((start (token-start buffer))
	 (entry (find start (butlast (token-types buffer))
		      :key #'second :test #'eql :from-end t)))
    (if (and (open-p buffer) (at-end-p buffer) (not (null entry)))
	(values (first entry) start)
	nil)))

;;; While this is true, BUFFER starts with the token, and the types whose
;;; text starts there are known.  This method does not look for them then.
(defvar *token-known-p* nil)

(defmethod clim3:completions ((type clim3:presentation-type) buffer view)
  (multiple-value-bind (inner-type start)
      (if *token-known-p* nil (type-at-end type buffer view))
    (cond ((null inner-type)
	   (values '() (end buffer)))
	  (t
	   (setf (clim3:buffer-position buffer) start)
	   (clim3:completions inner-type buffer view)))))

;;; Return what the characters after a double quote stand for if the
;;; token is not finished, or NIL if it is.
(defun unfinished-text (characters)
  (with-output-to-string (text)
    (loop with position = 0
	  while (< position (length characters))
	  do (let ((character (elt characters position)))
	       (case character
		 (#\" (return-from unfinished-text nil))
		 (#\\ (incf position)))
	       (when (< position (length characters))
		 (write-char (elt characters position) text))
	       (incf position)))))

;;; Return the text of the token at the end of BUFFER, without a quote,
;;; and the position where it starts.  Return NIL if there is more than
;;; a token.
(defun partial-token (buffer)
  (clim3:skip-whitespace buffer)
  (let* ((start (clim3:buffer-position buffer))
	 (rest (subseq (elements buffer) start (end buffer)))
	 (quoted-p (and (plusp (length rest)) (eql (aref rest 0) #\"))))
    (values (cond ((notevery #'characterp rest) nil)
		  (quoted-p (unfinished-text (subseq rest 1)))
		  ((some #'delimiter-p rest) nil)
		  (t (coerce rest 'string)))
	    start)))

(defun prefix-p (prefix string)
  (let ((mismatch (mismatch prefix string :test #'char-equal)))
    (or (null mismatch) (= mismatch (length prefix)))))

;;; Return the elements of CANDIDATES that are possible at the end of
;;; BUFFER.  Each candidate is a cons of a name and an object.
(defun clim3:complete-names (candidates buffer)
  (multiple-value-bind (text start) (partial-token buffer)
    (values (if (null text)
		'()
		(loop for (name . object) in candidates
		      when (prefix-p text name)
			collect (cons name object)))
	    start)))

(defun common-prefix-length (string1 string2)
  (or (mismatch string1 string2 :test #'char-equal)
      (length string1)))

;;; COMPLETIONS is a list like the one that the function of that name
;;; returns.  Return the text that all of them have in common, which can take
;;; the place of the token at the end, or NIL if there are none.  The second
;;; value is true if it is the entire text of the only one.
(defun clim3:common-completion (completions)
  (if (null completions)
      (values nil nil)
      (let* ((names (mapcar #'car completions))
	     (name (first names))
	     (prefix (subseq name 0
			     (loop for other in names
				   minimize (common-prefix-length name other))))
	     (only-p (null (rest names))))
	(values (with-output-to-string (stream)
		  (cond (only-p (clim3:write-token name stream))
			((needs-quotes-p prefix)
			 (write-open-token prefix stream))
			(t (write-string prefix stream))))
		only-p))))
