(cl:in-package #:clim3-edit)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Condition EDIT-EVENT.
;;;
;;; A command signals this condition, by means of SIGNAL, when it can
;;; not do what it is supposed to do, or when it needs the program that
;;; uses the buffer to do something.  The name of the event is a
;;; keyword symbol.

(define-condition edit-event ()
  ((%name :initarg :name :reader event-name)
   (%buffer :initarg :buffer :reader event-buffer))
  (:report (lambda (condition stream)
	     (format stream "The event ~s happened in the buffer ~s."
		     (event-name condition) (event-buffer condition)))))

(defun signal-edit-event (buffer name)
  (signal 'edit-event :name name :buffer buffer)
  nil)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Defining commands.

(defvar *edit-commands* (make-hash-table :test #'eq))

(defun call-as-command (function buffer)
  (setf (previous-command-kind buffer) (command-kind buffer)
	(command-kind buffer) nil)
  (catch 'refused
    (call-as-step (lambda ()
		    (unwind-protect (funcall function)
		      (setf (kind (open-step buffer)) (command-kind buffer))))
		  buffer))
  nil)

;;; Make the next command one that does not continue what the previous
;;; ones have done.  A program calls this function when it has moved the
;;; point for some other reason than a command.
(defun end-command-sequence (buffer)
  (setf (command-kind buffer) nil)
  nil)

;;; Define the function NAME, and make it possible to bind keystrokes
;;; to it.  The second parameter is the number of times to repeat the
;;; command, and its default value is 1.  One command must not call
;;; another one, because each call is taken for one that the user made.
(defmacro define-edit-command (name (buffer count) &body body)
  `(progn
     (defun ,name (,buffer &optional (,count 1))
       (declare (ignorable ,count))
       (call-as-command (lambda () ,@body) ,buffer))
     (setf (gethash ',name *edit-commands*) t)
     ',name))

(defun execute-command (name buffer &optional (count 1))
  (unless (gethash name *edit-commands*)
    (error "~s is not the name of an edit command." name))
  (funcall name buffer count))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Finding positions.

;;; A character and the combining characters after it count as one, so that no
;;; command leaves the point between them.

;;; Return the position after the character at POSITION, or NIL if
;;; POSITION is at the end of the buffer.
(defun next-position (buffer position)
  (cond ((< (column position) (length (buffer-line buffer (line position))))
	 (cons (line position)
	       (clim3-characters:next-boundary
		(buffer-line buffer (line position)) (column position))))
	((< (1+ (line position)) (line-count buffer))
	 (cons (1+ (line position)) 0))
	(t
	 nil)))

(defun previous-position (buffer position)
  (cond ((plusp (column position))
	 (cons (line position)
	       (clim3-characters:previous-boundary
		(buffer-line buffer (line position)) (column position))))
	((plusp (line position))
	 (let ((line (1- (line position))))
	   (cons line (length (buffer-line buffer line)))))
	(t
	 nil)))

(defun character-at (buffer position)
  (let ((line (buffer-line buffer (line position))))
    (if (= (column position) (length line))
	#\Newline
	(char line (column position)))))

;;; Return the position that is COUNT characters after POSITION, or
;;; before it if COUNT is negative.  The second value is true if there
;;; are not that many characters.
(defun position-after-characters (buffer position count)
  (loop with step = (if (minusp count) #'previous-position #'next-position)
	repeat (abs count)
	for next = (funcall step buffer position)
	do (when (null next)
	     (return (values position t)))
	   (setf position next)
	finally (return (values position nil))))

(defun position-after-word (buffer position)
  (flet ((skip (word-p)
	   (loop for next = (next-position buffer position)
		 until (or (null next)
			   (not (eq word-p
				    (not (null (alphanumericp
						(character-at buffer position)))))))
		 do (setf position next))))
    (skip nil)
    (skip t)
    position))

(defun position-before-word (buffer position)
  (flet ((skip (word-p)
	   (loop for previous = (previous-position buffer position)
		 until (or (null previous)
			   (not (eq word-p
				    (not (null (alphanumericp
						(character-at buffer previous)))))))
		 do (setf position previous))))
    (skip nil)
    (skip t)
    position))

(defun position-after-words (buffer position count)
  (loop with step = (if (minusp count)
			#'position-before-word
			#'position-after-word)
	repeat (abs count)
	do (setf position (funcall step buffer position))
	finally (return position)))

;;; Return the positions of the start and the end of the word that
;;; contains POSITION as two values.  If there is no word, then there are
;;; spaces, or a single other character.  A word that ends at POSITION
;;; only counts if POSITION is at the end of the line.
(defun word-bounds (buffer position)
  (let* ((line (line position))
	 (string (buffer-line buffer line))
	 (index (min (column position) (1- (length string)))))
    (if (minusp index)
	(values (cons line 0) (cons line 0))
	(let* ((index (if (clim3-characters:boundary-p string index)
			  index
			  (clim3-characters:previous-boundary string index)))
	       (char (char string index))
	       (same-p (cond ((alphanumericp char)
			      (lambda (char)
				(or (alphanumericp char)
				    (clim3-characters:combining-p char))))
			     ((whitespace-p char) #'whitespace-p)
			     (t nil))))
	  (if (null same-p)
	      (values (cons line index)
		      (cons line (clim3-characters:next-boundary string index)))
	      (values (cons line
			    (let ((before (position-if-not
					   same-p string
					   :end index :from-end t)))
			      (if (null before)
				  0
				  (clim3-characters:next-boundary
				   string before))))
		      (cons line (or (position-if-not same-p string
						      :start index)
				     (length string)))))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Motion.

(defun move-point (buffer position)
  (move-mark buffer (point buffer) position))

(defun move-by-characters (buffer count)
  (multiple-value-bind (position limit-p)
      (position-after-characters buffer (copy-position (point buffer)) count)
    (move-point buffer position)
    (when limit-p
      (signal-edit-event buffer (if (minusp count)
				    :beginning-of-buffer
				    :end-of-buffer)))))

(define-edit-command forward-char (buffer count)
  (move-by-characters buffer count))

(define-edit-command backward-char (buffer count)
  (move-by-characters buffer (- count)))

(define-edit-command forward-word (buffer count)
  (move-point buffer (position-after-words buffer (point buffer) count)))

(define-edit-command backward-word (buffer count)
  (move-point buffer (position-after-words buffer (point buffer) (- count))))

(define-edit-command beginning-of-line (buffer count)
  (move-point buffer (cons (line (point buffer)) 0)))

(define-edit-command end-of-line (buffer count)
  (let ((line (line (point buffer))))
    (move-point buffer (cons line (length (buffer-line buffer line))))))

(define-edit-command beginning-of-buffer (buffer count)
  (move-point buffer '(0 . 0)))

(define-edit-command end-of-buffer (buffer count)
  (move-point buffer (end-position buffer)))

(defun nearest-boundary (string column)
  (cond ((>= column (length string)) (length string))
	((clim3-characters:boundary-p string column) column)
	(t (clim3-characters:previous-boundary string column))))

(defun move-by-lines (buffer count)
  (let* ((point (point buffer))
	 (target (+ (line point) count))
	 (line (max 0 (min target (1- (line-count buffer))))))
    (unless (eq (previous-command-kind buffer) :vertical)
      (setf (goal-column buffer) (column point)))
    (setf (command-kind buffer) :vertical)
    (move-point buffer
		(cons line (nearest-boundary (buffer-line buffer line)
					     (goal-column buffer))))
    (unless (= line target)
      (signal-edit-event buffer (if (minusp target)
				    :beginning-of-buffer
				    :end-of-buffer)))))

(define-edit-command next-line (buffer count)
  (move-by-lines buffer count))

(define-edit-command previous-line (buffer count)
  (move-by-lines buffer (- count)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The mark.

(defun put-mark (buffer position)
  (if (null (mark buffer))
      (setf (mark buffer)
	    (make-mark buffer (line position) (column position) :sticky :left))
      (move-mark buffer (mark buffer) position)))

(define-edit-command set-mark (buffer count)
  (put-mark buffer (point buffer)))

(define-edit-command exchange-point-and-mark (buffer count)
  (if (null (mark buffer))
      (signal-edit-event buffer :no-mark)
      (let ((position (copy-position (point buffer))))
	(move-point buffer (mark buffer))
	(put-mark buffer position))))

(define-edit-command select-all (buffer count)
  (put-mark buffer '(0 . 0))
  (move-point buffer (end-position buffer)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Killing and yanking.

;;; The strings and fragments that were killed in any buffer, the most
;;; recent one first.
(defvar *kill-ring* '())

(defparameter *kill-ring-length* 60)

(defun add-kill (text)
  (setf *kill-ring* (cons text *kill-ring*))
  (when (> (length *kill-ring*) *kill-ring-length*)
    (setf *kill-ring* (subseq *kill-ring* 0 *kill-ring-length*))))

;;; Delete the text between the point and POSITION, and put it in the
;;; kill ring.  The text that is killed by several commands in a row
;;; becomes a single element.
(defun kill-to (buffer position)
  (let ((empty-p (position= position (point buffer))))
    (unless empty-p (check-writable buffer))
    (setf (command-kind buffer) :kill)
    (unless empty-p
      (let ((text (region-text buffer (point buffer) position)))
	(if (and (eq (previous-command-kind buffer) :kill) *kill-ring*)
	    (setf *kill-ring*
		  (cons (if (position< position (point buffer))
			    (join-texts text (first *kill-ring*))
			    (join-texts (first *kill-ring*) text))
			(rest *kill-ring*)))
	    (add-kill text)))
      (delete-region buffer (point buffer) position))))

(defun delete-characters (buffer count)
  (setf (command-kind buffer) :delete)
  (multiple-value-bind (position limit-p)
      (position-after-characters buffer (copy-position (point buffer)) count)
    (delete-region buffer (point buffer) position)
    (when limit-p
      (signal-edit-event buffer (if (minusp count)
				    :beginning-of-buffer
				    :end-of-buffer)))))

(define-edit-command delete-char (buffer count)
  (delete-characters buffer count))

(define-edit-command delete-backward-char (buffer count)
  (delete-characters buffer (- count)))

(define-edit-command kill-word (buffer count)
  (kill-to buffer (position-after-words buffer (point buffer) count)))

(define-edit-command backward-kill-word (buffer count)
  (kill-to buffer (position-after-words buffer (point buffer) (- count))))

;;; Kill the rest of the line, or the newline if there is nothing else.
(define-edit-command kill-line (buffer count)
  (loop with position = (copy-position (point buffer))
	repeat count
	for end = (cons (line position)
			(length (buffer-line buffer (line position))))
	do (setf position
		 (if (position= position end)
		     (or (next-position buffer position) position)
		     end))
	finally (if (position= position (point buffer))
		    (signal-edit-event buffer :end-of-buffer)
		    (kill-to buffer position))))

;;; Kill what is before the point on its line.
(define-edit-command backward-kill-line (buffer count)
  (if (zerop (column (point buffer)))
      (signal-edit-event buffer :beginning-of-line)
      (kill-to buffer (cons (line (point buffer)) 0))))

(define-edit-command kill-region (buffer count)
  (if (null (mark buffer))
      (signal-edit-event buffer :no-mark)
      (kill-to buffer (copy-position (mark buffer)))))

(define-edit-command copy-region (buffer count)
  (cond ((null (mark buffer))
	 (signal-edit-event buffer :no-mark))
	((position= (mark buffer) (point buffer))
	 nil)
	(t
	 (add-kill (region-text buffer (point buffer) (mark buffer))))))

(defun yank-element (buffer index count)
  (unless (null (yank-start buffer))
    (delete-mark buffer (yank-start buffer)))
  (setf (yank-start buffer)
	(make-mark buffer (line (point buffer)) (column (point buffer))
		   :sticky :left)
	(yank-index buffer) index
	(command-kind buffer) :yank)
  (loop with text = (nth index *kill-ring*)
	repeat count
	do (insert buffer (point buffer) text)))

(define-edit-command yank (buffer count)
  (if (null *kill-ring*)
      (signal-edit-event buffer :nothing-to-yank)
      (yank-element buffer 0 count)))

;;; Replace what the previous command has yanked by the element of the kill
;;; ring that is COUNT places further on.  The first one follows the last one.
(define-edit-command yank-pop (buffer count)
  (cond ((or (null *kill-ring*)
	     (not (eq (previous-command-kind buffer) :yank)))
	 (signal-edit-event buffer :nothing-to-yank))
	(t
	 (delete-region buffer (yank-start buffer) (point buffer))
	 (yank-element buffer
		       (mod (+ (yank-index buffer) count)
			    (length *kill-ring*))
		       1))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Inserting.

;;; The keystroke that made EXECUTE-KEYSTROKE execute a command.
(defvar *keystroke* '())

(define-edit-command self-insert (buffer count)
  (let ((character (first *keystroke*)))
    (when (characterp character)
      (setf (command-kind buffer) :insert)
      (insert buffer (point buffer)
	      (make-string (max 0 count) :initial-element character)))))

;;; Insert STRING, which the user has typed, like SELF-INSERT does.
(defun type-string (buffer string)
  (call-as-command (lambda ()
		     (setf (command-kind buffer) :insert)
		     (insert buffer (point buffer) string))
		   buffer))

(define-edit-command newline (buffer count)
  (insert buffer (point buffer)
	  (make-string (max 0 count) :initial-element #\Newline)))

;;; Exchange the characters on each side of the point, or the two
;;; characters before the point if it is at the end of a line, and move
;;; the point after them.
(define-edit-command transpose-chars (buffer count)
  (let* ((point (point buffer))
	 (line (line point))
	 (string (buffer-line buffer line))
	 (end (if (= (column point) (length string))
		  (length string)
		  (clim3-characters:next-boundary string (column point))))
	 (middle (clim3-characters:previous-boundary string end)))
    (if (or (zerop middle) (zerop (column point)))
	(signal-edit-event buffer :nothing-to-transpose)
	(let* ((start (clim3-characters:previous-boundary string middle))
	       (first (subseq string start middle))
	       (second (subseq string middle end)))
	  (unless (string= first second)
	    (delete-region buffer (cons line start) (cons line end))
	    (insert buffer (cons line start)
		    (concatenate 'string second first)))
	  (move-point buffer (cons line end))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Undoing.

(define-edit-command undo (buffer count)
  (loop repeat count
	do (when (null (undo-steps buffer))
	     (signal-edit-event buffer :nothing-to-undo)
	     (return))
	   (undo-step buffer)))

(define-edit-command redo (buffer count)
  (loop repeat count
	do (when (null (redo-steps buffer))
	     (signal-edit-event buffer :nothing-to-redo)
	     (return))
	   (redo-step buffer)))

;;; Do nothing other than telling the program that the user is done.
(define-edit-command activate (buffer count)
  (signal-edit-event buffer :activate))
