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
  (;; An adjustable vector of strings without newlines.  There is
   ;; always at least one.  A string is never modified, so two versions
   ;; of a line can be compared using EQ.
   (%lines :initform (make-array 1 :adjustable t :fill-pointer t
				   :initial-element "")
	   :reader lines)
   (%marks :initform '() :accessor marks)
   (%point :accessor point)
   ;; The other end of the region, or NIL if it has not been set.
   (%mark :initform nil :accessor mark)
   ;; Either NIL, or a list (START OLD-END NEW-END) meaning that the
   ;; lines from START to OLD-END have been replaced by the lines from
   ;; START to NEW-END.
   (%changes :initform nil :accessor changes)
   ;; What kind of command was executed last.  Either :KILL,
   ;; :VERTICAL, or NIL.
   (%command-kind :initform nil :accessor command-kind)
   (%previous-command-kind :initform nil :accessor previous-command-kind)
   ;; The column that a sequence of vertical motions tries to reach.
   (%goal-column :initform 0 :accessor goal-column)))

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
  (let ((buffer (make-instance 'buffer)))
    (insert buffer (point buffer) string)
    (setf (changes buffer) nil)
    buffer))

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
    (with-output-to-string (stream)
      (loop for line from (line start) to (line end)
	    do (unless (= line (line start))
		 (terpri stream))
	       (write-string (buffer-line buffer line) stream
			     :start (if (= line (line start)) (column start) 0)
			     :end (if (= line (line end)) (column end) nil))))))

(defun buffer-string (buffer)
  (region-string buffer '(0 . 0) (end-position buffer)))

(defun (setf buffer-string) (string buffer)
  (delete-region buffer '(0 . 0) (end-position buffer))
  (insert buffer '(0 . 0) string)
  (move-mark buffer (point buffer) (end-position buffer))
  string)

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

;;; Insert STRING at POSITION.
(defun insert (buffer position string)
  (check-position buffer position)
  (unless (zerop (length string))
    (let* ((position (copy-position position))
	   (new-lines (split-lines string))
	   (added (1- (length new-lines)))
	   (end-column (+ (if (zerop added) (column position) 0)
			  (length (first (last new-lines)))))
	   (prefix (line-prefix buffer position))
	   (suffix (line-suffix buffer position)))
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
		 (incf (mark-line mark) added)))))
  nil)

;;; Delete the text between two positions, which can be in any order.
(defun delete-region (buffer position1 position2)
  (check-position buffer position1)
  (check-position buffer position2)
  (multiple-value-bind (start end) (order-positions position1 position2)
    (unless (position= start end)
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
		      (decf (mark-line mark) (- (line end) (line start))))))))
  nil)
