(cl:in-package #:clim3-edit)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The case of words, and exchanging them.  The text of an object is never
;;; modified, and an object is moved as a whole.

;;; Return a list with the indices of the start and the end of each object.
(defun object-bounds (buffer)
  (loop for (start end) in (buffer-extents buffer)
	collect (cons (position-index buffer start)
		      (position-index buffer end))))

;;; Replace each character from START to END that is not in an object by what
;;; FUNCTION returns for it.
(defun map-into-region (function buffer start end)
  (let ((objects (object-bounds buffer))
	(string (buffer-string buffer)))
    (loop for index from start below end
	  for old = (char string index)
	  for new = (funcall function old)
	  do (unless (or (char= old new)
			 (find-if (lambda (bounds)
				    (<= (car bounds) index (1- (cdr bounds))))
				  objects))
	       (delete-region buffer (index-position buffer index)
			      (index-position buffer (1+ index)))
	       (insert buffer (index-position buffer index) (string new))))))

;;; An intervening mark can follow the replacement of one character
;;; differently from the replacement of the whole region.
(defun change-marked-words (buffer count make-function)
  (loop repeat count
	do (let ((start (position-index buffer (point buffer)))
		 (end (position-index
		       buffer (position-after-word
			       buffer (copy-position (point buffer))))))
	     (map-into-region (funcall make-function) buffer start end)
	     (move-point buffer (index-position buffer end)))))

;;; Read each word and its preceding separators just once.  The case of
;;; a character affects neither the length nor the boundaries of a word.
(defun change-unmarked-words (buffer count make-function)
  (let* ((start (copy-position (point buffer)))
	 (end start)
	 (changed-p nil)
	 (replacement
	   (with-output-to-string (stream)
	     (loop repeat count
		   for next = (position-after-word buffer end)
		   until (position= next end)
		   do (let ((function (funcall make-function)))
			(loop for old across (region-string buffer end next)
			      for new = (funcall function old)
			      do (unless (char= old new) (setf changed-p t))
				 (write-char new stream)))
		      (setf end next)))))
    (when changed-p
      (delete-region buffer start end)
      (insert buffer start replacement))
    (move-point buffer end)))

;;; MAKE-FUNCTION is called for each word, and returns the function for its
;;; characters.  The ends of objects are marks too.
(defun change-words (buffer count make-function)
  (if (or *read-only-p* (rest (marks buffer)))
      (change-marked-words buffer count make-function)
      (change-unmarked-words buffer count make-function)))

(define-edit-command upcase-word (buffer count)
  (change-words buffer count (constantly #'char-upcase)))

(define-edit-command downcase-word (buffer count)
  (change-words buffer count (constantly #'char-downcase)))

(defun capitalizer ()
  (let ((inside-p nil))
    (lambda (char)
      (cond ((not (alphanumericp char)) char)
	    (inside-p (char-downcase char))
	    (t (setf inside-p t) (char-upcase char))))))

(define-edit-command capitalize-word (buffer count)
  (change-words buffer count #'capitalizer))

;;; Return the bounds of the word that ends at END, or NIL if there is none.  If
;;; a part of it is in an object, then they contain that object.
(defun whole-word-bounds (buffer start end)
  (if (find-if #'alphanumericp (buffer-string buffer) :start start :end end)
      (loop for (object-start . object-end) in (object-bounds buffer)
	    do (when (and (< object-start end) (< start object-end))
		 (setf start (min start object-start)
		       end (max end object-end)))
	    finally (return (values start end)))
      nil))

(defun word-before (buffer index)
  (let ((start (position-before-word buffer (index-position buffer index))))
    (whole-word-bounds buffer (position-index buffer start)
		       (position-index
			buffer (position-after-word buffer start)))))

(defun word-after (buffer index)
  (let ((end (position-after-word buffer (index-position buffer index))))
    (whole-word-bounds buffer
		       (position-index buffer (position-before-word buffer end))
		       (position-index buffer end))))

;;; Exchange the word before the point, or around it, with the one after it.
(define-edit-command transpose-words (buffer count)
  (let ((index (position-index buffer (point buffer))))
    (multiple-value-bind (start1 end1) (word-before buffer index)
      (multiple-value-bind (start2 end2)
	  (if (null start1) nil (word-after buffer (max index end1)))
	(if (or (null start2) (< start2 end1))
	    (signal-edit-event buffer :nothing-to-transpose)
	    (exchange-texts buffer start1 end1 start2 end2))))))
