(cl:in-package #:clim3-application)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The history of what the user has answered.
;;;
;;; An application remembers the texts of the answers to its requests.
;;; Each kind of answer has a list of its own, and its key is a symbol.  The
;;; parts of a text are remembered as well, so an argument of one command
;;; can be used again for another one.
;;;
;;; An entry is a string, or a fragment if there are objects in it.  The user
;;; puts it into a field, where it is parsed like any other text.  It may no
;;; longer be right.

(defparameter clim3:*input-history-length* 30)

;;; Return the key of the history that a request for TYPE uses.  By default,
;;; the parameters of TYPE do not matter.  A method can return NIL for a type
;;; such as that of passwords.  Then neither a text for TYPE is remembered,
;;; nor any text that contains one.
(defgeneric clim3:history-key (type))

(defmethod clim3:history-key ((type clim3:presentation-type))
  (let ((class-name (class-name (class-of type))))
    (loop for name being the hash-keys of clim3-presentation::*class-names*
	    using (hash-value other)
	  when (eq other class-name)
	    return name
	  finally (return class-name))))

(defmethod clim3:history-key ((type clim3:class-type))
  (class-name (clim3-presentation::lisp-class type)))

(defmethod clim3:history-key ((type clim3:and-type))
  (clim3:history-key (clim3-presentation::leading-type type)))

(defmethod clim3:history-key ((type clim3:satisfying-type))
  (clim3:history-key (clim3-presentation::leading-type type)))

;;; Return a list of entries, the most recent one first.
(defun clim3:input-history (application key)
  (if (typep application 'clim3:application)
      (values (gethash key (histories application)))
      '()))

(defun (setf clim3:input-history) (entries application key)
  (check-type application clim3:application)
  (setf (gethash key (histories application))
	(if (> (length entries) clim3:*input-history-length*)
	    (subseq entries 0 clim3:*input-history-length*)
	    entries))
  entries)

;;; The entries keep the objects in them alive.
(defun clim3:clear-input-history
    (application &optional (key nil key-supplied-p))
  (check-type application clim3:application)
  (if key-supplied-p
      (remhash key (histories application))
      (clrhash (histories application)))
  nil)

(defun same-text-p (text1 text2)
  (and (string= (clim3-edit:text-string text1)
		(clim3-edit:text-string text2))
       (let ((extents1 (clim3-edit:text-extents text1))
	     (extents2 (clim3-edit:text-extents text2)))
	 (and (= (length extents1) (length extents2))
	      (every (lambda (extent1 extent2)
		       (and (equal (butlast extent1) (butlast extent2))
			    (eql (clim3-presentation::buffered-object
				  (third extent1))
				 (clim3-presentation::buffered-object
				  (third extent2)))))
		     extents1 extents2)))))

(defun remember-text (application key text)
  (let ((entries (clim3:input-history application key)))
    (unless (or (string= "" (clim3-edit:text-string text))
		(and (not (null entries))
		     (same-text-p text (first entries))))
      (setf (clim3:input-history application key) (cons text entries)))))

;;; Return what is between the indices START and END of TEXT.
(defun part-of-text (text start end)
  (clim3-edit:make-fragment
   (subseq (clim3-edit:text-string text) start end)
   (loop for (extent-start extent-end object)
	   in (clim3-edit:text-extents text)
	 when (<= start extent-start extent-end end)
	   collect (list (- extent-start start) (- extent-end start) object))))

(defun trimmed-text (text)
  (let* ((string (clim3-edit:text-string text))
	 (start (position-if-not #'clim3-presentation::whitespace-p string))
	 (end (position-if-not #'clim3-presentation::whitespace-p string
			       :from-end t)))
    (if (null start)
	""
	(part-of-text text start (1+ end)))))

;;; HISTORY is T for the history of TYPE, NIL for none, or the key of another
;;; one.
(defun key-for (type history)
  (let ((key (clim3:history-key type)))
    (if (or (null key) (eq history t)) key history)))

(defun secret-type-p (type)
  (null (clim3:history-key type)))

(defun remember-typed-input (application key input)
  (let ((text (clim3:typed-input-text input))
	(secrets (remove-if-not #'secret-type-p
				(clim3-presentation::all-parts input)
				:key #'first)))
    (loop for (type start end) in (clim3:typed-input-parts input)
	  do (unless (loop for (nil secret-start secret-end) in secrets
			     thereis (<= start secret-start secret-end end))
	       (remember-text application (clim3:history-key type)
			      (part-of-text text start end))))
    (when (null secrets)
      (remember-text application key (trimmed-text text)))))

;;; TEXT is the one of an object that was supplied as a member of TYPE.  What
;;; it consists of is only known after it has been parsed.  If that fails, the
;;; types that were expected count.
(defun secret-text-p (type text)
  (let ((reading (clim3-presentation::read-contents
		  type (clim3-edit:text-string text))))
    (or (some #'secret-type-p
	      (mapcar #'first (clim3-presentation::parsed reading)))
	(loop for (nil nil types) in (clim3-presentation::tokens reading)
		thereis (some #'secret-type-p (mapcar #'first types))))))

(defmethod clim3-ext:note-answer
    ((application clim3:application) type prompt object label gesture history)
  (declare (ignore prompt))
  (let ((key (key-for type history)))
    (cond ((null key)
	   nil)
	  ((typep gesture 'clim3:typed-input)
	   (remember-typed-input application key gesture))
	  (t
	   ;; An object without a text can be an answer, but it is no entry.
	   (let ((text (handler-case (object-fragment object label)
			 (error () nil))))
	     (unless (or (null text) (secret-text-p type text))
	       (remember-text application key text)))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Using the history in a field.

(defun field-entries (field)
  (let ((key (key-for (field-type field) (history field))))
    (if (null key)
	'()
	(clim3:input-history (clim3-presentation:current-application) key))))

(defun contains-elements-p (field elements)
  (let ((now (contents field)))
    (and (= (length now) (length elements))
	 (every #'eql now elements))))

;;; Return the entries for the innermost part at the caret that has any, and
;;; the start and the end of the text that they can take the place of.  An
;;; empty field asks for the whole.
(defun entries-at-caret (field)
  (when (null (history field))
    (return-from entries-at-caret nil))
  (multiple-value-bind (elements indices caret) (contents field)
    (let ((parts (if (clim3-presentation::blank-p elements)
		     '()
		     (clim3-presentation::parts-at (reading field) caret))))
      (if (null parts)
	  (values (field-entries field)
		  0 (length (clim3-gadgets:value field)))
	  (loop for (type start end) in parts
		for entries = (clim3:input-history
			       (clim3-presentation:current-application)
			       (clim3:history-key type))
		unless (null entries)
		  return (values entries
				 (aref indices start) (aref indices end)))))))

(defun insert-entry (field entries index start end)
  (insert-part field start end (nth index entries))
  (setf (yanked field)
	(list entries index start
	      (clim3-gadgets:caret-index field) (contents field)))
  t)

;;; Return NIL if there is nothing to yank.
(defun yank-from-history (field)
  (multiple-value-bind (entries start end) (entries-at-caret field)
    (if (null entries)
	nil
	(insert-entry field entries 0 start end))))

;;; This function is called when the contents or the caret have changed.
(defun forget-old-yank (field)
  (unless (null (yanked field))
    (destructuring-bind (end elements) (cdddr (yanked field))
      (unless (and (= end (clim3-gadgets:caret-index field))
		   (contains-elements-p field elements))
	(setf (yanked field) nil)))))

;;; Replace what was yanked by the entry before it.  Return NIL if the user
;;; has done something else since then.
(defun yank-earlier-entry (field)
  (forget-old-yank field)
  (if (null (yanked field))
      nil
      (destructuring-bind (entries index start end elements) (yanked field)
	(declare (ignore elements))
	(insert-entry field entries (mod (1+ index) (length entries))
		      start end))))

;;; Replace the contents by the entry that is COUNT places before the one
;;; that is there.  What the user was typing comes after the most recent one.
;;; Return NIL if there is no history.
(defun recall-entry (field count)
  (destructuring-bind (entries index typed elements)
      (or (recalled field)
	  (list '() -1 "" '()))
    (when (or (null entries) (not (contains-elements-p field elements)))
      (setf entries (field-entries field)
	    index -1
	    typed (field-text field)))
    (let ((new-index (max -1 (min (+ index count) (1- (length entries))))))
      (unless (= new-index index)
	(replace-text field 0 (length (clim3-gadgets:value field))
		      (if (minusp new-index)
			  typed
			  (nth new-index entries)))
	(setf (recalled field)
	      (list entries new-index typed (contents field)))))
    (not (null entries))))

(defun handle-history-key (field event)
  (let ((keystroke (clim3:event-keystroke event)))
    (cond ((clim3:event-matches-p event :yank-from-history)
	   (yank-from-history field))
	  ((equal keystroke '(:up))
	   (recall-entry field 1))
	  ((equal keystroke '(:down))
	   (recall-entry field -1))
	  ((eq 'clim3-edit:yank-pop
	       (clim3-edit:find-edit-command
		(clim3-gadgets::edit-table field) keystroke))
	   (yank-earlier-entry field)))))
