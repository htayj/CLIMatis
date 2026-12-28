(cl:in-package #:clim3-bidi)

;;; Line-local arrays use offsets from START.  Public logical indices
;;; are absolute; visual positions count from zero at the left.
(defstruct (line (:copier nil))
  start end levels order positions)

(defun adjusted-levels (paragraph start end)
  ;; L1 uses the original classes.  X9 entries neither interrupt a run of
  ;; whitespace nor acquire a level when it is reset.
  (let ((levels (subseq (paragraph-levels paragraph) start end))
	(classes (paragraph-classes paragraph))
	(base (paragraph-level paragraph))
	(reset-p t))
    (loop for i downfrom (1- end) to start
	  for offset = (- i start)
	  when (aref levels offset)
	    do (case (aref classes i)
		 ((:b :s) (setf reset-p t))
		 ((:ws :lri :rli :fsi :pdi))
		 (otherwise (setf reset-p nil)))
	       (when reset-p (setf (aref levels offset) base)))
    levels))

(defun reverse-span (vector start end)
  (loop for i from start for j downfrom (1- end) while (< i j)
	do (rotatef (aref vector i) (aref vector j))))

;;; L2.  Keep the levels in logical order and reverse only indices.
(defun visual-order (levels)
  (let ((order (make-array (count-if #'identity levels)))
	(high 0) (low 127) (count 0))
    (loop for level across levels for i from 0
	  when level
	    do (setf (aref order count) i
		     high (max high level))
	       (when (oddp level) (setf low (min low level)))
	       (incf count))
    (loop for threshold downfrom high to low
	  do (loop with start = nil for i from 0 to count
		   do (cond ((and (< i count)
				  (>= (aref levels (aref order i)) threshold))
			     (unless start (setf start i)))
			    (start
			     (reverse-span order start i)
			     (setf start nil)))))
    order))

(defun resolve-line (paragraph &key (start 0) (end (paragraph-length paragraph)))
  "Apply L1 and L2 to [START,END) without changing PARAGRAPH.  X9 entries
have no visual position.  Isolate controls still have one, not necessarily
any width.  Positions are code points, not glyphs or screen coordinates."
  (unless (<= 0 start end (paragraph-length paragraph))
    (error "Invalid line range [~D,~D) in a paragraph of length ~D."
	   start end (paragraph-length paragraph)))
  (if (null (paragraph-levels paragraph))
      (make-line :start start :end end)
      (let* ((levels (adjusted-levels paragraph start end))
	     (order (visual-order levels))
	     (positions (make-array (- end start) :initial-element nil)))
	(loop for offset across order for i from 0
	      do (setf (aref positions offset) i))
	(make-line :start start :end end :levels levels :order order :positions positions))))

(defun level-at (object index)
  "Resolved level at logical INDEX in a paragraph or line, or NIL for X9."
  (etypecase object
    (paragraph
     (assert (<= 0 index (1- (paragraph-length object))))
     (if (paragraph-levels object) (aref (paragraph-levels object) index) 0))
    (line
     (assert (<= (line-start object) index (1- (line-end object))))
     (if (line-levels object) (aref (line-levels object) (- index (line-start object))) 0))))

(defun visual-length (line)
  (if (line-order line) (length (line-order line)) (- (line-end line) (line-start line))))

(defun visual-position (line index)
  "Visual position of logical character INDEX, or NIL for an X9 entry."
  (assert (<= (line-start line) index (1- (line-end line))))
  (let ((offset (- index (line-start line))))
    (if (line-positions line) (aref (line-positions line) offset) offset)))

(defun logical-index (line position)
  "Logical index of the character at visual POSITION."
  (assert (<= 0 position (1- (visual-length line))))
  (+ (line-start line) (if (line-order line) (aref (line-order line) position) position)))

(defun caret-edges (line index)
  "Return the two visual gaps for logical gap INDEX: after the preceding
character and before the following one. Skip X9 entries. At an end, use
the only available edge twice."
  (assert (<= (line-start line) index (line-end line)))
  (let ((after (loop for i downfrom (1- index) to (line-start line)
		     for x = (visual-position line i)
		     when x return (if (evenp (level-at line i)) (1+ x) x)))
	(before (loop for i from index below (line-end line)
		      for x = (visual-position line i)
		      when x return (if (evenp (level-at line i)) x (1+ x)))))
    (values (or after before 0) (or before after 0))))

(defun logical-edges (line position)
  "Return the logical gaps touching visual gap POSITION, from the character
on the left and on the right respectively. At an end repeat the available
edge. With no visible characters return the line bounds."
  (assert (<= 0 position (visual-length line)))
  (let ((left (when (plusp position)
		(let ((i (logical-index line (1- position))))
		  (if (evenp (level-at line i)) (1+ i) i))))
	(right (when (< position (visual-length line))
		 (let ((i (logical-index line position)))
		   (if (evenp (level-at line i)) i (1+ i))))))
    (values (or left right (line-start line)) (or right left (line-end line)))))

(defun map-runs (function line)
  "Call FUNCTION with logical START, exclusive END, LEVEL and visual start
of each contiguous run, from left to right. Odd runs read from END-1 down
to START. A removed character always breaks a run."
  (if (null (line-order line))
      (when (< (line-start line) (line-end line))
	(funcall function (line-start line) (line-end line) 0 0))
      (loop with x = 0 while (< x (visual-length line))
	    do (let* ((first (logical-index line x))
		      (level (level-at line first))
		      (step (if (oddp level) -1 1))
		      (last first) (start x))
		 (incf x)
		 (loop for next = (when (< x (visual-length line)) (logical-index line x))
		       while (and next (= next (+ last step)) (= (level-at line next) level))
		       do (setf last next) (incf x))
		 (funcall function (min first last) (1+ (max first last)) level start))))
  nil)

(defun mirrored-character (char level)
  "The L4 substitute for CHAR, or CHAR itself. The second value indicates
whether the glyph needs mirroring, even if Unicode has no substitute."
  (if (and (oddp level) (clim3-characters:mirrored-p char))
      (values (or (clim3-characters:bidi-mirroring-glyph char) char) t)
      (values char nil)))

(defun map-visual-characters (function string line &key combine-marks)
  "Call FUNCTION with the logical index, L4 substitute and level of each
character in visual order. With COMBINE-MARKS apply L3 as well."
  (let ((count (visual-length line)) (x 0))
    (flet ((emit (position)
	     (let* ((i (logical-index line position)) (level (level-at line i)))
	       (funcall function i (mirrored-character (char string i) level) level))))
      (loop while (< x count)
	    do (let ((first x) (level (level-at line (logical-index line x))))
		 (when (and combine-marks (oddp level))
		   (loop while (and (< (1+ x) count)
				    (= level (level-at line (logical-index line (1+ x))))
				    (eq (clim3-characters:bidi-class
					 (char string (logical-index line x))) :nsm))
			 do (incf x)))
		 (loop for p downfrom x to first do (emit p))
		 (incf x))))))

(defun visual-string (string line &key combine-marks)
  "Return STRING's characters in LINE's visual order with L4 substitutions.
When COMBINE-MARKS is true apply L3 for renderers expecting marks after
their base. This does not shape text or change the L2 index maps."
  (let ((result (make-string (visual-length line))) (x 0))
    (map-visual-characters (lambda (i char level)
			     (declare (ignore i level))
			     (setf (char result x) char)
			     (incf x))
			   string line :combine-marks combine-marks)
    result))
