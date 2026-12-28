(cl:in-package #:clim3-bidi)

;;; Unicode Bidirectional Algorithm, UAX #9.  Indices are always into the
;;; original string, even after removing the formatting characters of X9.

(defun simple-ltr-p (string &key multiple-paragraphs-p)
  "True if this paragraph needs no reordering, level changes or removals
in automatic or left-to-right mode. MULTIPLE-PARAGRAPHS-P permits embedded
paragraph separators. No allocation, even for non-ASCII."
  (loop for i below (length string)
	for char = (char string i)
	always (or (<= 32 (char-code char) 126)
		   (case (clim3-characters:bidi-class char)
		     (:l (/= (char-code char) #x200e)) ; Left-to-right mark.
		     ((:en :es :et :cs :nsm :s :ws :on) t)
		     (:b (or multiple-paragraphs-p (= i (1- (length string)))))))))

(defun isolate-p (type)
  (member type '(:lri :rli :fsi)))

;;; BD9.  An unmatched initiator extends to the end of the paragraph.
(defun matching-pdis (classes)
  (let* ((length (length classes))
	 (matches (make-array length :initial-element length))
	 (stack '()))
    (loop for i below length
	  for class = (aref classes i)
	  do (cond ((isolate-p class) (push i stack))
		   ((and (eq class :pdi) stack)
		    (setf (aref matches (pop stack)) i))))
    matches))

;;; P2, P3 and X5c.  Each isolate skips its children, so even nested FSIs
;;; together take only one pass over the text.
(defun first-direction (classes matches start end)
  (loop with i = start
	for class = (when (< i end) (aref classes i))
	while (< i end)
	do (case class
	     (:l (return 0))
	     ((:r :al) (return 1))
	     (otherwise
	      (when (isolate-p class) (setf i (aref matches i)))
	      (incf i)))
	finally (return 0)))

(defun next-level (class level classes matches i)
  (let ((parity (case class
		  ((:rle :rlo :rli) 1)
		  (:fsi (first-direction classes matches (1+ i) (aref matches i)))
		  (otherwise 0))))
    (+ level (if (= parity (mod level 2)) 2 1))))

;;; X1-X9.  Only valid entries go on the stack.  A PDF cannot pop an
;;; isolate or make an overflowed isolate's contents affect its parent.
(defun explicit-levels (classes matches base)
  (let ((levels (make-array (length classes) :initial-element nil))
	(types (copy-seq classes))
	(stack '()) (level base) (override nil)
	(isolates 0) (extra-isolates 0) (extra-embeddings 0))
    (labels ((enter (class i isolate-p)
	       (let ((next (next-level class level classes matches i)))
		 (cond ((and (<= next 125) (zerop extra-isolates)
			     (zerop extra-embeddings))
			(push (list level override isolate-p) stack)
			(when isolate-p (incf isolates))
			(setf level next
			      override (case class (:lro :l) (:rlo :r))))
		       (isolate-p (incf extra-isolates))
		       ((zerop extra-isolates) (incf extra-embeddings)))))
	     (leave ()
	       (let ((entry (pop stack)))
		 (setf level (first entry) override (second entry))
		 (third entry)))
	     (assign (i)
	       (setf (aref levels i) level)
	       (when override (setf (aref types i) override))))
      (loop for class across classes for i from 0
	    do (case class
		 ((:lre :rle :lro :rlo) (enter class i nil))
		 ((:lri :rli :fsi) (assign i) (enter class i t))
		 (:pdi
		  (cond ((plusp extra-isolates) (decf extra-isolates))
			((plusp isolates)
			 (setf extra-embeddings 0)
			 (loop until (leave))
			 (decf isolates)))
		  (assign i))
		 (:pdf
		  (when (zerop extra-isolates)
		    (cond ((plusp extra-embeddings) (decf extra-embeddings))
			  ((and stack (not (third (first stack)))) (leave)))))
		 (:b (setf (aref levels i) base))
		 (:bn)
		 (otherwise (assign i)))))
    (values levels types)))

(defun direction (level)
  (if (evenp level) :l :r))

;;; BD13, X10.  Follow an isolate initiator at the end of a level run
;;; straight to its matching PDI.  The levels used to find SOS and EOS
;;; are the explicit levels, never the result of I1 and I2.
(defun map-sequences (function classes matches levels base)
  (let* ((length (length classes))
	 (seen (make-array length :element-type 'bit :initial-element 0))
	 (indices (make-array length :fill-pointer 0))
	 (before base))
    (loop for start below length for level = (aref levels start)
	  when level
	    do (when (zerop (bit seen start))
		 (setf (fill-pointer indices) 0)
		 (loop with i = start
		       for next = (position-if #'identity levels :start (1+ i))
		       for isolate-p = (isolate-p (aref classes i))
		       do (vector-push i indices)
			  (setf (bit seen i) 1)
			  (cond ((and next (= level (aref levels next)))
				 (setf i next))
				((and isolate-p (< (aref matches i) length))
				 (setf i (aref matches i)))
				(t
				 (let ((after (if (and next (not isolate-p))
						  (aref levels next) base)))
				   (funcall function indices level
					    (direction (max before level))
					    (direction (max after level))))
				 (return)))))
	       (setf before level))))
