(cl:in-package #:clim3-outline)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The Compact Font Format, versions 1 and 2.
;;;
;;; An outline is a program for a small machine with a stack.  See Adobe
;;; Technical Notes 5176 and 5177, and the chapter about CFF2 in the
;;; specification of OpenType.

;;; A sequence of objects in the file.  DATA is where the octets of the
;;; objects are, less one.
(defstruct (index-table (:copier nil) (:conc-name table-))
  (count 0) (offsets 0) (offset-size 1) (data 0) (end 0))

(defun read-index (position count-size)
  (let ((count (unsigned (read-octets position count-size) 0 count-size)))
    (if (zerop count)
	(make-index-table :end (+ position count-size))
	(let* ((size (unsigned (read-octets (+ position count-size) 1) 0 1))
	       (offsets (+ position count-size 1)))
	  (unless (<= 1 size 4)
	    (bad-font "an index is damaged"))
	  (let* ((data (+ offsets (* size (1+ count)) -1))
		 (length (unsigned (read-octets (+ offsets (* size count)) size)
				   0 size)))
	    (make-index-table :count count :offsets offsets :offset-size size
			      :data data :end (+ data length)))))))

;;; Return the octets of an element of an index.
(defun index-element (index i)
  (unless (< -1 i (table-count index))
    (bad-font "an index has no element ~d" i))
  (let* ((size (table-offset-size index))
	 (offsets (read-octets (+ (table-offsets index) (* i size)) (* 2 size)))
	 (start (unsigned offsets 0 size))
	 (end (unsigned offsets size size)))
    (unless (<= 1 start end)
      (bad-font "an index is damaged"))
    (read-octets (+ (table-data index) start) (- end start))))

;;; Return an alist from operators to lists of operands.  An operator with
;;; two octets is 256 plus the second one.
(defun parse-dictionary (octets)
  (let ((position 0)
	(operands '())
	(result '()))
    (flet ((next (count)
	     (prog1 (signed octets position count)
	       (incf position count))))
      (loop while (< position (length octets))
	    do (let ((octet (unsigned octets position 1)))
		 (incf position)
		 (cond ((= octet 12)
			(push (cons (+ 256 (logand 255 (next 1)))
				    (reverse operands))
			      result)
			(setf operands '()))
		       ((<= octet 27)
			(push (cons octet (reverse operands)) result)
			(setf operands '()))
		       ((= octet 28) (push (next 2) operands))
		       ((= octet 29) (push (next 4) operands))
		       ((= octet 30)
			;; No real number matters here.
			(loop for octet = (logand 255 (next 1))
			      until (or (= (ldb (byte 4 0) octet) 15)
					(= (ldb (byte 4 4) octet) 15)))
			(push 0 operands))
		       ((<= 32 octet 246) (push (- octet 139) operands))
		       ((<= 247 octet 250)
			(push (+ (* 256 (- octet 247)) (logand 255 (next 1)) 108)
			      operands))
		       ((<= 251 octet 254)
			(push (- (* -256 (- octet 251)) (logand 255 (next 1)) 108)
			      operands))
		       (t (bad-font "a dictionary is damaged"))))))
    result))

(defun operand (dictionary operator &optional default)
  (let ((entry (assoc operator dictionary)))
    (cond ((null entry) default)
	  ((integerp (first (last (rest entry)))) (first (last (rest entry))))
	  (t (bad-font "a dictionary is damaged")))))

(defclass cff-outlines ()
  ((%version :initarg :version :reader version)
   (%programs :initarg :programs :reader programs)
   (%global-subroutines :initarg :global-subroutines
			:reader global-subroutines)
   ;; Either NIL, or the octets of the table that maps a glyph to an
   ;; element of PRIVATES.
   (%selector :initarg :selector :reader selector)
   ;; For each font dictionary, a list of an index, or NIL, and the number
   ;; of the initial subtable of the variation store.
   (%privates :initarg :privates :reader privates)
   (%scalars :initarg :scalars :reader scalars)))

(defun read-private (start dictionary)
  (let ((entry (rest (assoc 18 dictionary))))
    (if (null entry)
	(list nil 0)
	(destructuring-bind (size offset) entry
	  (let* ((private (parse-dictionary
			   (read-octets (+ start offset) size)))
		 (subroutines (operand private 19)))
	    (list (if (null subroutines) nil (+ start offset subroutines))
		  (operand private 22 0)))))))

;;; The table with the name CFF or CFF2 is at START.  POSITION is what
;;; NORMALIZED-POSITION returned.
(defun read-cff-outlines (start size position)
  (let* ((header (read-octets start 5))
	 (version (aref header 0))
	 (count-size (ecase version (1 2) (2 4)))
	 (top-start (+ start (aref header 2)))
	 (top nil)
	 (globals nil))
    (if (= version 1)
	(let* ((names (read-index top-start 2))
	       (tops (read-index (table-end names) 2))
	       (strings (read-index (table-end tops) 2)))
	  (setf top (parse-dictionary (index-element tops 0))
		globals (read-index (table-end strings) 2)))
	(let ((length (unsigned header 3)))
	  (setf top (parse-dictionary (read-octets top-start length))
		globals (read-index (+ top-start length) 4))))
    (let ((programs (operand top 17))
	  (fonts (operand top 292))
	  (selector (operand top 293))
	  (store (operand top 24)))
      (when (null programs)
	(bad-font "it has no outlines"))
      (let ((privates
	      (if (null fonts)
		  (list (read-private start top))
		  (let ((index (read-index (+ start fonts) count-size)))
		    (when (> (table-count index) 256)
		      (bad-font "it has too many dictionaries"))
		    (loop for i from 0 below (table-count index)
			  collect (read-private
				   start
				   (parse-dictionary (index-element index i))))))))
	(make-instance 'cff-outlines
	  :version version
	  :programs (read-index (+ start programs) count-size)
	  :global-subroutines globals
	  :selector (if (or (null selector) (null fonts))
			nil
			(read-octets (+ start selector)
				     (max 0 (min (- size selector)
						 *maximum-table-size*
						 (selector-size
						  (+ start selector)
						  (+ start programs)
						  count-size)))))
	  :privates (coerce (loop for (subroutines initial) in privates
				  collect (list (if (null subroutines)
						    nil
						    (read-index subroutines
								count-size))
						initial))
			    'vector)
	  :scalars (if (null store)
		       nil
		       (region-scalars
			(read-octets (+ start store 2)
				     (unsigned (read-octets (+ start store) 2) 0))
			position)))))))

(defun selector-size (position programs count-size)
  (let ((format (unsigned (read-octets position 1) 0 1)))
    (ecase format
      (0 (1+ (table-count (read-index programs count-size))))
      (3 (+ 5 (* 3 (unsigned (read-octets (1+ position) 2) 0))))
      (4 (+ 9 (* 6 (unsigned (read-octets (1+ position) 4) 0 4)))))))

(defun font-dictionary-number (selector glyph)
  (if (null selector)
      0
      (flet ((find-range (count first entry glyph-size number-size)
	       ;; Find the last range that does not start after GLYPH.
	       (let ((low 0) (high count))
		 (loop while (< (1+ low) high)
		       do (let ((middle (floor (+ low high) 2)))
			    (if (<= (unsigned selector (+ first (* middle entry))
					      glyph-size)
				    glyph)
				(setf low middle)
				(setf high middle))))
		 (unsigned selector (+ first (* low entry) glyph-size)
			   number-size))))
	(ecase (unsigned selector 0 1)
	  (0 (unsigned selector (1+ glyph) 1))
	  (3 (find-range (unsigned selector 1) 3 3 2 1))
	  (4 (find-range (unsigned selector 1 4) 5 6 4 2))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Running a program.

(defparameter *maximum-stack* 513)

;;; The specification permits 10 levels.
(defparameter *maximum-call-depth* 10)

(defparameter *maximum-steps* 100000)

;;; A program calls few subroutines, but often the same ones.
(defun make-subroutine-finder (index)
  (let ((known (make-hash-table))
	(bias (cond ((null index) 0)
		    ((< (table-count index) 1240) 107)
		    ((< (table-count index) 33900) 1131)
		    (t 32768))))
    (lambda (number)
      (when (null index)
	(bad-font "there are no subroutines"))
      (let ((i (+ bias number)))
	(or (gethash i known)
	    (setf (gethash i known) (index-element index i)))))))

(defmethod read-outline ((outlines cff-outlines) glyph sink)
  (let* ((number (font-dictionary-number (selector outlines) glyph))
	 (privates (privates outlines)))
    (unless (< number (length privates))
      (bad-font "there is no font dictionary ~d" number))
    (destructuring-bind (subroutines initial) (aref privates number)
      (run-program (index-element (programs outlines) glyph)
		   (make-subroutine-finder subroutines)
		   (make-subroutine-finder (global-subroutines outlines))
		   (= (version outlines) 2)
		   (scalars outlines) initial sink))))

(defun run-program (program local global variable-p scalars subtable sink)
  (let ((stack (make-array *maximum-stack* :fill-pointer 0))
	(hint-count 0)
	(steps 0)
	(x 0) (y 0))
    (labels
	((put (number)
	   (unless (vector-push number stack)
	     (bad-font "the stack is full")))
	 (take ()
	   (when (zerop (length stack))
	     (bad-font "the stack is empty"))
	   (vector-pop stack))
	 (take-integer ()
	   (let ((number (take)))
	     (if (integerp number) number (bad-font "~a is not an integer" number))))
	 (clear ()
	   (setf (fill-pointer stack) 0))
	 ;; Return all numbers, which must be at least COUNT.
	 (operands (count)
	   (when (< (length stack) count)
	     (bad-font "an operator lacks operands"))
	   (prog1 (coerce stack 'list)
	     (clear)))
	 (move (dx dy)
	   (move-to sink (incf x dx) (incf y dy)))
	 (line (dx dy)
	   (line-to sink (incf x dx) (incf y dy)))
	 (curve (dx1 dy1 dx2 dy2 dx3 dy3)
	   (let* ((x1 (+ x dx1)) (y1 (+ y dy1))
		  (x2 (+ x1 dx2)) (y2 (+ y1 dy2)))
	     (setf x (+ x2 dx3)
		   y (+ y2 dy3))
	     (curve-to sink x1 y1 x2 y2 x y)))
	 (note-hints ()
	   (incf hint-count (floor (length stack) 2))
	   (clear))
	 (lines (operands)
	   (loop for (dx dy) on operands by #'cddr
		 do (line dx (or dy 0))))
	 (curves (operands)
	   (loop while (nthcdr 5 operands)
		 do (curve (pop operands) (pop operands) (pop operands)
			   (pop operands) (pop operands) (pop operands)))
	   operands)
	 ;; Lines that are alternately horizontal and vertical.
	 (alternating-lines (operands horizontal-p)
	   (dolist (distance operands)
	     (if horizontal-p (line distance 0) (line 0 distance))
	     (setf horizontal-p (not horizontal-p))))
	 ;; Curves that start and end horizontally and vertically in turn.
	 (alternating-curves (operands horizontal-p)
	   (loop while (nthcdr 3 operands)
		 do (destructuring-bind (a b c d &optional e &rest more) operands
		      (let ((last (if (and e (null more)) e 0)))
			(if horizontal-p
			    (curve a 0 b c last d)
			    (curve 0 a b c d last))))
		    (setf operands (nthcdr 4 operands)
			  horizontal-p (not horizontal-p))))
	 ;; Curves that start and end in the same direction.
	 (parallel-curves (operands horizontal-p)
	   (let ((offset (if (oddp (length operands)) (pop operands) 0)))
	     (loop while (nthcdr 3 operands)
		   do (let ((a (pop operands)) (b (pop operands))
			    (c (pop operands)) (d (pop operands)))
			(if horizontal-p
			    (curve a offset b c d 0)
			    (curve offset a b c 0 d))
			(setf offset 0)))))
	 (flex (operator)
	   (ecase operator
	     (34 (destructuring-bind (a b c d e f g &rest rest) (operands 7)
		   (declare (ignore rest))
		   (curve a 0 b c d 0)
		   (curve e 0 f (- c) g 0)))
	     (35 (curves (subseq (operands 13) 0 12)))
	     (36 (destructuring-bind (a b c d e f g h i &rest rest) (operands 9)
		   (declare (ignore rest))
		   (curve a b c d e 0)
		   (curve f 0 g h i (- (+ b d h)))))
	     (37 (destructuring-bind (a b c d e f g h i j k &rest rest)
		     (operands 11)
		   (declare (ignore rest))
		   (let ((dx (+ a c e g i)) (dy (+ b d f h j)))
		     (curve a b c d e f)
		     (if (> (abs dx) (abs dy))
			 (curve g h i j k (- dy))
			 (curve g h i j (- dx) k)))))))
	 ;; The numbers that vary are followed by those to add to them.
	 (blend ()
	   (when (or (null scalars) (not (< -1 subtable (length scalars))))
	     (bad-font "there is no variation store"))
	   (let* ((count (take-integer))
		  (factors (aref scalars subtable))
		  (region-count (length factors))
		  (start (- (length stack) (* count (1+ region-count)))))
	     (unless (and (<= 0 count) (<= 0 start))
	       (bad-font "an operator lacks operands"))
	     (loop for i from start below (+ start count)
		   for deltas from (+ start count) by region-count
		   do (loop for factor in factors
			    for j from deltas
			    do (incf (aref stack i) (* factor (aref stack j)))))
	     (setf (fill-pointer stack) (+ start count))))
	 ;; Return true if the whole program is finished.
	 (run (program depth)
	   (when (> depth *maximum-call-depth*)
	     (bad-font "subroutines are nested too deeply"))
	   (loop with position = 0
		 while (< position (length program))
		 do (when (> (incf steps) *maximum-steps*)
		      (bad-font "a glyph is too complicated"))
		    (let ((octet (unsigned program position 1)))
		      (incf position)
		      (flet ((next (count)
			       (prog1 (signed program position count)
				 (incf position count))))
			(cond
			  ((= octet 28) (put (next 2)))
			  ((<= 32 octet 246) (put (- octet 139)))
			  ((<= 247 octet 250)
			   (put (+ (* 256 (- octet 247))
				   (logand 255 (next 1)) 108)))
			  ((<= 251 octet 254)
			   (put (- (* -256 (- octet 251))
				   (logand 255 (next 1)) 108)))
			  ((= octet 255) (put (/ (next 4) 65536d0)))
			  (t
			   (case octet
			     ((1 3 18 23) (note-hints))
			     ((19 20)
			      (note-hints)
			      (incf position (ceiling hint-count 8)))
			     ;; What comes before the last operands of the
			     ;; first operator is the width.
			     (21 ;; mallet:suppress needless-let* -- the order matters
				 (let* ((dy (take)) (dx (take)))
				   (move dx dy)
				   (clear)))
			     (22 (move (take) 0) (clear))
			     (4 (move 0 (take)) (clear))
			     (5 (lines (operands 2)))
			     (6 (alternating-lines (operands 1) t))
			     (7 (alternating-lines (operands 1) nil))
			     (8 (curves (operands 6)))
			     (24 (lines (curves (operands 8))))
			     (25 (let* ((operands (operands 8))
					(count (- (length operands) 6)))
				   (lines (subseq operands 0 count))
				   (curves (nthcdr count operands))))
			     (26 (parallel-curves (operands 4) nil))
			     (27 (parallel-curves (operands 4) t))
			     (30 (alternating-curves (operands 4) nil))
			     (31 (alternating-curves (operands 4) t))
			     (10 (when (run (funcall local (take-integer))
					    (1+ depth))
				   (return t)))
			     (29 (when (run (funcall global (take-integer))
					    (1+ depth))
				   (return t)))
			     (11 (return nil))
			     (14 (return t))
			     (12 (let ((operator (logand 255 (next 1))))
				   (unless (<= 34 operator 37)
				     (bad-font "it uses the operator 12 ~d"
					       operator))
				   (flex operator)))
			     (t
			      (cond ((and variable-p (= octet 15))
				     (setf subtable (take-integer)))
				    ((and variable-p (= octet 16))
				     (blend))
				    (t
				     (bad-font "it uses the operator ~d"
					       octet)))))))))
		 finally (return nil))))
      (run program 0))))
