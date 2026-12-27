(cl:in-package #:clim3-edit)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Finding expressions.
;;;
;;; An expression is an atom, a string, a list, or one of these after a sign
;;; such as a quote, in the standard syntax of Lisp.  An object in the text is
;;; an expression, whatever its text is.  The text need not be right: a list
;;; or a string that does not end goes up to the end of the buffer.
;;;
;;; Whether a character is inside a string or a comment depends on everything
;;; before it, so the buffer is scanned from the beginning.

;;; LIST-P is true for a list, which can be empty, and for the entire text.
(defstruct (expression
	    (:constructor make-expression (start end &optional parts list-p)))
  start end parts list-p)

(defun atom-end-p (char)
  (or (whitespace-p char) (find char "()\"';`,")))

;;; LIMIT is the start of the next object or the end of the buffer.  Even
;;; an escape or an unfinished string must not consume part of an object.
(defun delimited-end (string start delimiter limit)
  (loop with index = start
	while (< index limit)
	do (let ((char (char string index)))
	     (cond ((char= char delimiter) (return (1+ index)))
		   ((char= char #\\) (incf index 2))
		   (t (incf index))))
	finally (return limit)))

(defun atom-end (string start limit)
  (loop with index = start
	while (and (< index limit) (not (atom-end-p (char string index))))
	do (setf index
		 (case (char string index)
		   (#\\ (+ index 2))
		   (#\| (delimited-end string (1+ index) #\| limit))
		   (t (1+ index))))
	finally (return (min index limit))))

(defun starts-at-p (prefix string index limit)
  (let ((mismatch (mismatch prefix string :start2 index :end2 limit)))
    (or (null mismatch) (= mismatch (length prefix)))))

(defun block-comment-end (string start limit)
  (loop with depth = 1
	with index = (+ start 2)
	until (or (zerop depth) (>= index limit))
	do (cond ((starts-at-p "|#" string index limit)
		  (decf depth)
		  (incf index 2))
		 ((starts-at-p "#|" string index limit)
		  (incf depth)
		  (incf index 2))
		 (t
		  (incf index)))
	finally (return index)))

;;; Return the index after spaces and comments.
(defun space-end (string start limit)
  (loop with index = start
	while (< index limit)
	do (cond ((whitespace-p (char string index))
		  (incf index))
		 ((char= (char string index) #\;)
		  (setf index (or (position #\Newline string :start index :end limit)
				  limit)))
		 ((starts-at-p "#|" string index limit)
		  (setf index (block-comment-end string index limit)))
		 (t
		  (return index)))
	finally (return index)))

;;; Return the end of the sign at START that belongs to the expression after
;;; it, or NIL if there is none.
(defun sign-end (string start limit)
  (cond ((starts-at-p ",@" string start limit) (+ start 2))
	((find (char string start) "'`,") (1+ start))
	((char/= (char string start) #\#) nil)
	(t
	 (let ((index (position-if-not #'digit-char-p string
				       :start (1+ start) :end limit)))
	   (if (and (not (null index))
		    (find (char string index) "'=.pcsaPCSA(\""))
	       (if (find (char string index) "(\"") index (1+ index))
	       nil)))))

;;; OBJECTS is the remaining list of (START END) pairs, in text order.
(defun expression-at (string start objects)
  (let* ((limit (or (caar objects) (length string)))
	 (char (char string start))
	 (sign-end (and (< start limit) (sign-end string start limit))))
    (cond ((= start limit)
	   (make-expression start (cadar objects)))
	  ((not (null sign-end))
	   (let ((next (space-end string sign-end limit)))
	     (if (or (>= next (length string))
		     (and (< next limit) (char= (char string next) #\))))
		 (make-expression start sign-end)
		 (let ((part (expression-at string next objects)))
		   (make-expression start (expression-end part) (list part))))))
	  ((char= char #\()
	   (multiple-value-bind (parts end)
	       (expressions-from string (1+ start) objects t)
	     (make-expression start end parts t)))
	  ((char= char #\")
	   (make-expression start (delimited-end string (1+ start) #\" limit)))
	  ((starts-at-p "#\\" string start limit)
	   ;; The first character of a character name is taken literally.
	   (make-expression start (atom-end string (min (+ start 3) limit) limit)))
	  (t
	   (make-expression start (atom-end string start limit))))))

;;; Return a list of the expressions from START to the end of the list that
;;; they are in, and that end.  If INSIDE-P is false, they are not in a list,
;;; and a parenthesis without a partner does not count.
(defun expressions-from (string start objects inside-p)
  (loop with parts = '()
	for remaining = (loop while (and objects (< (caar objects) start))
			      do (pop objects)
			      finally (return objects))
	for limit = (or (caar remaining) (length string))
	for index = (space-end string start limit)
	do (cond ((>= index (length string))
		  (return (values (nreverse parts) (length string))))
		 ((and (< index limit) (char= (char string index) #\)))
		  (when inside-p
		    (return (values (nreverse parts) (1+ index))))
		  (setf start (1+ index)))
		 (t
		  (push (expression-at string index remaining) parts)
		  (setf start (expression-end (first parts)))))))

(defun buffer-expression (buffer)
  (let ((string (buffer-string buffer)))
    (make-expression
     -1 (1+ (length string))
     (expressions-from string 0
		       (loop for (start end) in (buffer-extents buffer)
			     collect (list (position-index buffer start)
					   (position-index buffer end)))
		       nil)
     t)))

;;; Return the innermost part of EXPRESSION that INDEX is inside of.
(defun expression-around (expression index)
  (let ((part (find-if (lambda (part)
			 (< (expression-start part) index (expression-end part)))
		       (expression-parts expression))))
    (if (null part)
	expression
	(expression-around part index))))

;;; Siblings in the direction of motion, nearest first.  Inside an atom
;;; the next step takes us to its boundary, where the enclosing expression
;;; must be found again.
(defun neighboring-expressions (whole index backward-p)
  (let* ((around (expression-around whole index))
	 (parts (expression-parts around)))
    (cond ((and (null parts) (not (expression-list-p around)))
	   (list around))
	  (backward-p
	   (loop with before = '()
		 for part in parts while (<= (expression-end part) index)
		 do (push part before)
		 finally (return before)))
	  (t
	   (member-if (lambda (part) (<= index (expression-start part))) parts)))))

(defun neighbor-bounds (whole index backward-p)
  (let ((part (first (neighboring-expressions whole index backward-p))))
    (when part
      (values (expression-start part) (expression-end part)))))

;;; Return the position that is COUNT expressions after the point, or before it
;;; if COUNT is negative.  The second value is true if there are not that many.
(defun position-after-expressions (buffer count)
  (loop with whole = (buffer-expression buffer)
	with index = (position-index buffer (point buffer))
	with backward-p = (minusp count)
	with parts = '()
	repeat (abs count)
	do (when (null parts)
	     (setf parts (neighboring-expressions whole index backward-p))
	     (when (null parts)
	       (return (values (index-position buffer index) t))))
	   (let ((part (pop parts)))
	     (setf index (if backward-p (expression-start part) (expression-end part))))
	finally (return (values (index-position buffer index) nil))))

(defun call-with-expression-position (function buffer count)
  (multiple-value-bind (position limit-p)
      (position-after-expressions buffer count)
    (funcall function buffer position)
    (when limit-p
      (signal-edit-event buffer :no-expression))))

(define-edit-command forward-expression (buffer count)
  (call-with-expression-position #'move-point buffer count))

(define-edit-command backward-expression (buffer count)
  (call-with-expression-position #'move-point buffer (- count)))

(define-edit-command kill-expression (buffer count)
  (call-with-expression-position #'kill-to buffer count))

(define-edit-command backward-kill-expression (buffer count)
  (call-with-expression-position #'kill-to buffer (- count)))

;;; Exchange the text from START1 to END1 with the one from START2 to END2,
;;; which comes later, and move the point after both.  The arguments are
;;; indices.  Objects stay objects.
(defun exchange-texts (buffer start1 end1 start2 end2)
  (flet ((text (start end)
	   (region-text buffer (index-position buffer start)
			(index-position buffer end))))
    (let ((exchanged (join-texts (join-texts (text start2 end2)
					     (text end1 start2))
				 (text start1 end1)))
	  (start (index-position buffer start1)))
      (delete-region buffer start (index-position buffer end2))
      (insert buffer start exchanged)
      (move-point buffer (index-position buffer end2)))))

;;; Exchange the expression before the point, or around it if that is an atom,
;;; with the one after it.
(define-edit-command transpose-expressions (buffer count)
  (let ((whole (buffer-expression buffer))
	(index (position-index buffer (point buffer))))
    (multiple-value-bind (start1 end1) (neighbor-bounds whole index t)
      (multiple-value-bind (start2 end2)
	  (if (null start1) nil (neighbor-bounds whole (max index end1) nil))
	(if (null start2)
	    (signal-edit-event buffer :nothing-to-transpose)
	    (exchange-texts buffer start1 end1 start2 end2))))))
