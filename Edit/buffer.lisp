(cl:in-package #:clim3-edit)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Positions and marks.
;;;
;;; A position is either a mark, or a CONS of a line number and a
;;; column number.  A mark belongs to a buffer, and it stays between
;;; the same characters when the buffer is modified elsewhere.  When
;;; characters are inserted where the mark is, a right-sticky mark ends
;;; up after them, and a left-sticky mark before them.

(defclass mark ()
  ((%line :initarg :line :accessor mark-line)
   (%column :initarg :column :accessor mark-column)
   (%sticky :initarg :sticky :reader sticky)))

(defmethod print-object ((object mark) stream)
  (print-unreadable-object (object stream :type t)
    (format stream "~d ~d ~s"
	    (mark-line object) (mark-column object) (sticky object))))

(defgeneric line (position)
  (:method ((position mark)) (mark-line position))
  (:method ((position cons)) (car position)))

(defgeneric column (position)
  (:method ((position mark)) (mark-column position))
  (:method ((position cons)) (cdr position)))

(defun copy-position (position)
  (cons (line position) (column position)))

(defun position< (position1 position2)
  (or (< (line position1) (line position2))
      (and (= (line position1) (line position2))
	   (< (column position1) (column position2)))))

(defun position= (position1 position2)
  (and (= (line position1) (line position2))
       (= (column position1) (column position2))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Buffers.

(defclass buffer ()
  (;; True if the buffer always has exactly one line.
   (%one-line-p :initarg :one-line-p :initform nil :reader one-line-p)
   ;; An adjustable vector of strings without newlines.  There is
   ;; always at least one.  A string is never modified, so two versions
   ;; of a line can be compared using EQ.
   (%lines :initform (make-array 1 :adjustable t :fill-pointer t
				   :initial-element "")
	   :reader lines)
   (%marks :initform '() :accessor marks)
   ;; The instances of EXTENT that count, in no particular order.
   (%extents :initform '() :accessor extents)
   (%point :accessor point)
   ;; The other end of the region, or NIL if it has not been set.
   (%mark :initform nil :accessor mark)
   ;; Either NIL, or a list (START OLD-END NEW-END) meaning that the
   ;; lines from START to OLD-END have been replaced by the lines from
   ;; START to NEW-END.
   (%changes :initform nil :accessor changes)
   ;; What kind of command was executed last.  Either :KILL, :YANK,
   ;; :VERTICAL, :INSERT, :DELETE, or NIL.
   (%command-kind :initform nil :accessor command-kind)
   (%previous-command-kind :initform nil :accessor previous-command-kind)
   ;; The column that a sequence of vertical motions tries to reach.
   (%goal-column :initform 0 :accessor goal-column)
   ;; A mark where the text that was yanked last starts, and the index of
   ;; that text in the kill ring.
   (%yank-start :initform nil :accessor yank-start)
   (%yank-index :initform 0 :accessor yank-index)
   ;; The step that modifications belong to right now, or NIL.
   (%open-step :initform nil :accessor open-step)
   ;; The steps that can be undone and the ones that can be redone, the
   ;; next one first.
   (%undo-steps :initform '() :accessor undo-steps)
   (%undo-count :initform 0 :accessor undo-count)
   (%redo-steps :initform '() :accessor redo-steps)))

;;; See CALL-AS-STEP.
(defmacro with-edit-step ((buffer &key amend-p) &body body)
  `(call-as-step (lambda () ,@body) ,buffer :amend-p ,amend-p))

(defun check-position (buffer position)
  (unless (and (< -1 (line position) (line-count buffer))
	       (<= 0 (column position)
		   (length (buffer-line buffer (line position)))))
    (error "Line ~d, column ~d is not in the buffer ~s."
	   (line position) (column position) buffer)))

(defun make-mark (buffer line column &key (sticky :right))
  (check-type sticky (member :left :right))
  (check-position buffer (cons line column))
  (let ((mark (make-instance 'mark :line line :column column :sticky sticky)))
    (push mark (marks buffer))
    mark))

;;; Stop MARK from following the modifications of BUFFER.
(defun delete-mark (buffer mark)
  (setf (marks buffer) (remove mark (marks buffer) :test #'eq))
  nil)

(defun move-mark (buffer mark position)
  (check-position buffer position)
  (setf (mark-line mark) (line position)
	(mark-column mark) (column position))
  mark)

(defmethod initialize-instance :after ((buffer buffer) &key)
  (setf (point buffer) (make-mark buffer 0 0)))

;;; Return a new buffer that contains STRING, with the point at the
;;; end.
(defun make-buffer (&optional (string ""))
  (fill-new-buffer (make-instance 'buffer) string))

;;; Return a new buffer that always has a single line.  Whatever is
;;; inserted into it is first changed by the function ONE-LINE.
(defun make-one-line-buffer (&optional (string ""))
  (fill-new-buffer (make-instance 'buffer :one-line-p t) string))

(defun fill-new-buffer (buffer string)
  (insert buffer (point buffer) string)
  (setf (changes buffer) nil)
  (forget-history buffer)
  buffer)

(defun line-count (buffer)
  (length (lines buffer)))

(defun buffer-line (buffer line)
  (aref (lines buffer) line))

(defun end-position (buffer)
  (let ((line (1- (line-count buffer))))
    (cons line (length (buffer-line buffer line)))))

;;; Return the positions of the start and the end of the region as two
;;; values, or NIL if the mark has not been set.
(defun region (buffer)
  (let ((point (point buffer))
	(mark (mark buffer)))
    (cond ((null mark)
	   nil)
	  ((position< mark point)
	   (values (copy-position mark) (copy-position point)))
	  (t
	   (values (copy-position point) (copy-position mark))))))

(defun order-positions (position1 position2)
  (if (position< position2 position1)
      (values (copy-position position2) (copy-position position1))
      (values (copy-position position1) (copy-position position2))))

;;; Return the text between two positions, which can be in any order.
(defun region-string (buffer position1 position2)
  (check-position buffer position1)
  (check-position buffer position2)
  (multiple-value-bind (start end) (order-positions position1 position2)
    (flet ((line-start (line)
	     (if (= line (line start)) (column start) 0))
	   (line-end (line)
	     (if (= line (line end))
		 (column end)
		 (length (buffer-line buffer line)))))
      (loop with result = (make-string
			   (+ (- (line end) (line start))
			      (loop for line from (line start) to (line end)
				    sum (- (line-end line) (line-start line))))
			   :initial-element #\Newline)
	    with position = 0
	    for line from (line start) to (line end)
	    do (replace result (buffer-line buffer line)
			:start1 position
			:start2 (line-start line) :end2 (line-end line))
	       (incf position (1+ (- (line-end line) (line-start line))))
	    finally (return result)))))

(defun buffer-string (buffer)
  (region-string buffer '(0 . 0) (end-position buffer)))

(defun (setf buffer-string) (string buffer)
  (with-edit-step (buffer)
    (delete-region buffer '(0 . 0) (end-position buffer))
    (insert buffer '(0 . 0) string)
    (move-mark buffer (point buffer) (end-position buffer)))
  string)

;;; Convert between a position and the number of characters before it in
;;; the string that BUFFER contains.
(defun position-index (buffer position)
  (check-position buffer position)
  (+ (column position)
     (loop for line from 0 below (line position)
	   sum (1+ (length (buffer-line buffer line))))))

(defun index-position (buffer index)
  (loop for line from 0 below (line-count buffer)
	for length = (length (buffer-line buffer line))
	do (when (<= 0 index length)
	     (return (cons line index)))
	   (decf index (1+ length))
	finally (error "The buffer ~s does not have that many characters."
		       buffer)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Changes.

;;; Record that the lines from START to END were replaced by COUNT
;;; lines.  The numbers are those of the lines before this
;;; replacement, but after the ones that were recorded earlier.
(defun note-change (buffer start end count)
  (destructuring-bind (old-start old-end new-end)
      (or (changes buffer) (list start end end))
    (let ((covered (max new-end end)))
      (setf (changes buffer)
	    (list (min old-start start)
		  (+ old-end (- covered new-end))
		  (+ covered (- count (- end start))))))))

;;; Return true if something was modified since the previous call to
;;; TAKE-CHANGES.
(defun changed-p (buffer)
  (not (null (changes buffer))))

;;; Return three values START, OLD-END, and NEW-END, meaning that since
;;; the previous call to this function, the lines from START inclusive
;;; to OLD-END exclusive were replaced by the lines from START to
;;; NEW-END, and that the other lines are the same as before.  Return
;;; NIL if nothing has changed.
(defun take-changes (buffer)
  (let ((changes (changes buffer)))
    (setf (changes buffer) nil)
    (if (null changes)
	nil
	(values-list changes))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Refusing modifications.

;;; While this is true, a command that tries to modify a buffer signals
;;; the event :READ-ONLY and does nothing more.  It must only be bound
;;; around the execution of commands.
(defvar *read-only-p* nil)

(defun check-writable (buffer)
  (when *read-only-p*
    (signal-edit-event buffer :read-only)
    (throw 'refused nil)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The history.
;;;
;;; A step is what the user undoes at once.  It consists of the
;;; modifications that one command makes, or that are made during
;;; CALL-AS-STEP.  A modification outside of any step is a step of its
;;; own.  Consecutive commands that type a word belong to one step, and
;;; so do consecutive commands that delete characters.

;;; At START, the string REMOVED was replaced by the string INSERTED.
;;; ENDED is a list of the extents that this put an end to, and BEGUN one of
;;; those that came with the new string.  They are in the form that
;;; EXTENT-DESCRIPTION returns, with the positions before and after the
;;; modification, respectively.
(defstruct (modification (:constructor make-modification
			     (start removed inserted ended begun)))
  start removed inserted ended begun)

(defclass edit-step ()
  (;; The most recent modification first.
   (%modifications :initform '() :accessor modifications)
   ;; What the point was before the step, and what it was afterwards.
   (%before :initarg :before :reader before)
   (%after :accessor after)
   ;; The kind of the command that was executed.
   (%kind :initform nil :accessor kind)))

;;; When there are twice as many steps as this, only the most recent ones
;;; are kept, and there are this many of them.
(defparameter *history-length* 1000)

;;; This is false while a step is undone or redone.
(defvar *recording-p* t)

(defun forget-history (buffer)
  (setf (undo-steps buffer) '()
	(undo-count buffer) 0
	(redo-steps buffer) '())
  nil)

(defun note-modification (buffer start removed inserted ended begun)
  (when *recording-p*
    ;; REMOVED is a fresh string, but the caller can reuse INSERTED.
    (push (make-modification start removed
			     (if (zerop (length inserted)) "" (copy-seq inserted))
			     ended begun)
	  (modifications (open-step buffer)))))

(defun whitespace-p (char)
  (member char '(#\Space #\Tab #\Newline)))

;;; Return true if STEP, which consists of typing, starts a new word
;;; after what was typed in PREVIOUS.
(defun new-word-p (step previous)
  (let ((old (modification-inserted (first (modifications previous))))
	(new (modification-inserted (first (last (modifications step))))))
    (and (plusp (length old))
	 (plusp (length new))
	 (whitespace-p (char old (1- (length old))))
	 (not (whitespace-p (char new 0))))))

(defun continues-p (buffer step)
  (let ((previous (first (undo-steps buffer)))
	(kind (kind step)))
    (and (member kind '(:insert :delete))
	 (eq (previous-command-kind buffer) kind)
	 (not (null previous))
	 (eq (kind previous) kind)
	 (null (redo-steps buffer))
	 (not (and (eq kind :insert) (new-word-p step previous))))))

(defun push-step (buffer step)
  (push step (undo-steps buffer))
  (when (> (incf (undo-count buffer)) (* 2 *history-length*))
    (setf (undo-steps buffer)
	  (subseq (undo-steps buffer) 0 *history-length*))
    (setf (undo-count buffer) *history-length*)))

(defun close-step (buffer step amend-p)
  (unless (null (modifications step))
    (let ((previous (first (undo-steps buffer))))
      (cond ((if amend-p
		 (not (null previous))
		 (continues-p buffer step))
	     (setf (modifications previous)
		   (append (modifications step) (modifications previous)))
	     (setf (after previous) (copy-position (point buffer))))
	    (t
	     (setf (after step) (copy-position (point buffer)))
	     (push-step buffer step))))
    (setf (redo-steps buffer) '())))

;;; Call FUNCTION, and make the modifications of BUFFER that it makes a
;;; single step.  If there already is a step that is not finished, they
;;; belong to that one.  If AMEND-P is true, they belong to the most
;;; recent step.
(defun call-as-step (function buffer &key amend-p)
  (if (not (null (open-step buffer)))
      (funcall function)
      (let ((step (make-instance 'edit-step
		    :before (copy-position (point buffer)))))
	(setf (open-step buffer) step)
	(unwind-protect (funcall function)
	  (setf (open-step buffer) nil)
	  (close-step buffer step amend-p)))))

(defun position-after-string (start string)
  (let ((newline (position #\Newline string :from-end t)))
    (if (null newline)
	(cons (line start) (+ (column start) (length string)))
	(cons (+ (line start) (count #\Newline string))
	      (- (length string) newline 1)))))

;;; The extents that OLD came with end because it is deleted.
(defun exchange-strings (buffer start old new)
  (delete-region buffer start (position-after-string start old))
  (insert buffer start new))

;;; The caller has made sure that there is a step.
(defun undo-step (buffer)
  (check-writable buffer)
  (let ((step (pop (undo-steps buffer)))
	(*recording-p* nil))
    (decf (undo-count buffer))
    (loop for modification in (modifications step)
	  do (exchange-strings buffer
			       (modification-start modification)
			       (modification-inserted modification)
			       (modification-removed modification))
	     (add-extents buffer (modification-ended modification)))
    (move-mark buffer (point buffer) (before step))
    (push step (redo-steps buffer))))

(defun redo-step (buffer)
  (check-writable buffer)
  (let ((step (pop (redo-steps buffer)))
	(*recording-p* nil))
    (loop for modification in (reverse (modifications step))
	  do (exchange-strings buffer
			       (modification-start modification)
			       (modification-removed modification)
			       (modification-inserted modification))
	     (add-extents buffer (modification-begun modification)))
    (move-mark buffer (point buffer) (after step))
    (push-step buffer step)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Extents.
;;;
;;; An extent is a part of the text that stands for an object.  It is not
;;; empty, and it moves with its characters.  It ends when one of them is
;;; deleted or when something is inserted between them, and it is there
;;; again when that is undone.  Two extents never overlap.

(defclass extent ()
  ((%start :initarg :start :reader extent-start)
   (%end :initarg :end :reader extent-end)
   (%object :initarg :object :reader extent-object)))

;;; Return a list of the positions of the start and the end of EXTENT, and
;;; of its object.
(defun extent-description (extent)
  (list (copy-position (extent-start extent))
	(copy-position (extent-end extent))
	(extent-object extent)))

(defun add-extents (buffer descriptions)
  (loop for (start end object) in descriptions
	do (push (make-instance 'extent
		   :start (make-mark buffer (line start) (column start)
				     :sticky :right)
		   :end (make-mark buffer (line end) (column end)
				   :sticky :left)
		   :object object)
		 (extents buffer))))

;;; End the extents for which PREDICATE returns true, and return their
;;; descriptions.
(defun end-extents-if (predicate buffer)
  (let ((ended (remove-if-not predicate (extents buffer))))
    (loop for extent in ended
	  collect (extent-description extent)
	  do (delete-mark buffer (extent-start extent))
	     (delete-mark buffer (extent-end extent))
	     (setf (extents buffer)
		   (remove extent (extents buffer) :test #'eq)))))

;;; Return a list with an element (START END OBJECT) for each extent, in the
;;; order of the text.
(defun buffer-extents (buffer)
  (sort (mapcar #'extent-description (extents buffer))
	#'position< :key #'first))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Fragments.
;;;
;;; A fragment is a string together with extents, for text that is not in
;;; a buffer.  Whatever inserts a string into a buffer accepts one as well.
;;; PRINC writes the string.

(defclass fragment ()
  ((%string :initarg :string :reader fragment-string)
   ;; Like the value of BUFFER-EXTENTS, but with indices.
   (%extents :initarg :extents :reader fragment-extents)))

;;; Return STRING itself if there are no extents.
(defun make-fragment (string extents)
  (if (null extents)
      string
      (make-instance 'fragment :string string :extents extents)))

(defmethod print-object ((object fragment) stream)
  (if *print-escape*
      (print-unreadable-object (object stream :type t)
	(prin1 (fragment-string object) stream))
      (write-string (fragment-string object) stream)))

(defun text-string (text)
  (if (stringp text) text (fragment-string text)))

(defun text-extents (text)
  (if (stringp text) '() (fragment-extents text)))

(defun move-extents (extents distance)
  (loop for (start end object) in extents
	collect (list (+ start distance) (+ end distance) object)))

(defun join-texts (text1 text2)
  (make-fragment
   (concatenate 'string (text-string text1) (text-string text2))
   (append (text-extents text1)
	   (move-extents (text-extents text2)
			 (length (text-string text1))))))

;;; Return the text between two positions, which can be in any order, with
;;; the extents that are entirely there.  It is a string if there are none.
(defun region-text (buffer position1 position2)
  (multiple-value-bind (start end) (order-positions position1 position2)
    (let ((origin (position-index buffer start)))
      (make-fragment
       (region-string buffer start end)
       (loop for (extent-start extent-end object) in (buffer-extents buffer)
	     unless (or (position< extent-start start)
			(position< end extent-end))
	       collect (list (- (position-index buffer extent-start) origin)
			     (- (position-index buffer extent-end) origin)
			     object))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Modifying the text.

;;; Replace the lines from START to END by the elements of the list
;;; NEW-LINES.
(defun replace-lines (buffer start end new-lines)
  (let* ((lines (lines buffer))
	 (old-count (length lines))
	 (count (length new-lines))
	 (new-count (+ old-count (- count (- end start)))))
    (when (> new-count old-count)
      (when (> new-count (array-dimension lines 0))
	(adjust-array lines (max new-count (* 2 old-count))
		      :initial-element ""))
      (setf (fill-pointer lines) new-count))
    (unless (= new-count old-count)
      (replace lines lines :start1 (+ start count) :start2 end
			   :end2 old-count))
    (when (< new-count old-count)
      ;; Do not keep the strings that are not in the buffer any more.
      (fill lines "" :start new-count)
      (setf (fill-pointer lines) new-count))
    (replace lines new-lines :start1 start)
    (note-change buffer start end count)))

(defun split-lines (string)
  (loop with start = 0
	for end = (position #\Newline string :start start)
	collect (subseq string start end)
	until (null end)
	do (setf start (1+ end))))

(defun line-prefix (buffer position)
  (subseq (buffer-line buffer (line position)) 0 (column position)))

(defun line-suffix (buffer position)
  (subseq (buffer-line buffer (line position)) (column position)))

;;; Return STRING without any newline.  Those at either end are dropped,
;;; and the ones in between are replaced by a space, which is a single
;;; one if there are several newlines in a row.
(defun one-line (string)
  (if (null (position #\Newline string))
      string
      (format nil "~{~a~^ ~}"
	      (remove "" (split-lines string) :test #'string=))))

;;; An extent keeps what is left of its text.
(defun one-line-text (text)
  (let ((string (text-string text)))
    (flet ((new-index (index)
	     ;; That of a character that is not a newline.
	     (1- (length (one-line (subseq string 0 (1+ index)))))))
      (make-fragment
       (one-line string)
       (loop for (start end object) in (text-extents text)
	     for first = (position #\Newline string :start start :end end
						    :test #'char/=)
	     for last = (position #\Newline string :start start :end end
						   :test #'char/= :from-end t)
	     unless (null first)
	       collect (list (new-index first) (1+ (new-index last))
			     object))))))

;;; Insert TEXT, which is a string or a fragment, at POSITION.
(defun insert (buffer position text)
  (check-position buffer position)
  (when (one-line-p buffer)
    (setf text (one-line-text text)))
  (unless (zerop (length (text-string text)))
    (check-writable buffer)
    (with-edit-step (buffer)
      (insert-characters buffer position text)))
  nil)

(defun insert-characters (buffer position text)
  (let* ((position (copy-position position))
	 (string (text-string text))
	 (begun (loop for (start end object) in (text-extents text)
		      collect (list (position-after-string
				     position (subseq string 0 start))
				    (position-after-string
				     position (subseq string 0 end))
				    object)))
	 (ended (end-extents-if
		 (lambda (extent)
		   (and (position< (extent-start extent) position)
			(position< position (extent-end extent))))
		 buffer))
	 (new-lines (split-lines string))
	 (added (1- (length new-lines)))
	 (end-column (+ (if (zerop added) (column position) 0)
			(length (first (last new-lines)))))
	 (prefix (line-prefix buffer position))
	 (suffix (line-suffix buffer position)))
    (note-modification buffer position "" string ended begun)
    (setf (first new-lines)
	  (concatenate 'string prefix (first new-lines)))
    (setf (first (last new-lines))
	  (concatenate 'string (first (last new-lines)) suffix))
    (replace-lines buffer (line position) (1+ (line position)) new-lines)
    (loop for mark in (marks buffer)
	  do (when (or (position< position mark)
		       (and (position= position mark)
			    (eq (sticky mark) :right)))
	       (when (= (mark-line mark) (line position))
		 (incf (mark-column mark) (- end-column (column position))))
	       (incf (mark-line mark) added)))
    (add-extents buffer begun)))

;;; Delete the text between two positions, which can be in any order.
(defun delete-region (buffer position1 position2)
  (check-position buffer position1)
  (check-position buffer position2)
  (multiple-value-bind (start end) (order-positions position1 position2)
    (unless (position= start end)
      (check-writable buffer)
      (with-edit-step (buffer)
	(delete-characters-between buffer start end))))
  nil)

(defun delete-characters-between (buffer start end)
  (note-modification buffer start (region-string buffer start end) ""
		     (end-extents-if
		      (lambda (extent)
			(and (position< (extent-start extent) end)
			     (position< start (extent-end extent))))
		      buffer)
		     '())
  (replace-lines buffer (line start) (1+ (line end))
		 (list (concatenate 'string
				    (line-prefix buffer start)
				    (line-suffix buffer end))))
  (loop for mark in (marks buffer)
	do (cond ((not (position< start mark))
		  nil)
		 ((position< mark end)
		  (move-mark buffer mark start))
		 (t
		  (when (= (mark-line mark) (line end))
		    (incf (mark-column mark)
			  (- (column start) (column end))))
		  (decf (mark-line mark) (- (line end) (line start)))))))
