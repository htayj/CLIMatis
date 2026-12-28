(cl:in-package #:clim3-text)

;;; Keyboard motion needs the boundaries of one logical row, not the text
;;; of a transcript or the labels that its application supplies for copying.
(defstruct (output-unit (:constructor output-unit (start end kind fence-p)))
  start end kind fence-p)

(defun output-unit-kind-of (char atomic-p)
  (cond (atomic-p :object)
	((char= char #\Newline) :newline)
	((alphanumericp char) :word)
	((member char '(#\Space #\Tab)) :space)
	(t :other)))

(defun output-units (output row)
  (let ((units (make-array 16 :adjustable t :fill-pointer 0))
	(last nil) (fence-p nil))
    (map-output-slice
     (lambda (string from to place atomic-p)
       (loop for i from from below to
	     for char = (char string i)
	     for end = (funcall place (1+ i))
	     do (if (and last (not fence-p) (not atomic-p)
			 (not (member (output-unit-kind last) '(:object :newline)))
			 (clim3-characters:combining-p char))
		    (setf (output-unit-end last) end)
		    (progn
		      (setf last (output-unit (funcall place i) end
					       (output-unit-kind-of char atomic-p) fence-p)
			    fence-p nil)
		      (vector-push-extend last units)))))
     output (output-place row 0)
     (output-place row (row-end-index row) :after-p (closed-output-row-p output row))
     :labels-p nil :fence (lambda () (setf fence-p t)))
    units))

(defun adjacent-output-row (output row direction)
  (when (typep output 'clim3:transcript)
    (let ((rank (+ (output-rank output row) direction)))
      (when (< -1 rank (clim3:zone-count output))
	(clim3:find-zone output rank)))))

;;; Use the same runs as MAP-OUTPUT-SLICE.  A flowing presentation is
;;; text, but a stop or an embedded zone needs the fences of OUTPUT-UNITS.
(defun motion-text (row)
  (when (typep row 'row)
    (unless (cached-motion-text row)
      (let ((items (text-items row)))
	(setf (cached-motion-text row)
	      (cond ((not (every (lambda (item) (typep item 'run)) items)) :mixed)
		    ((= 1 (length items)) (chars (aref items 0)))
		    (t (string-of-runs items))))))
    (let ((text (cached-motion-text row)))
      (unless (eq text :mixed) text))))

;;; As in OUTPUT-UNITS, a combining character never joins a newline.
(defun unit-start (text end)
  (let ((start (clim3-characters:previous-boundary text end)))
    (if (and (< (1+ start) end) (char= (char text start) #\Newline))
	(1+ start)
	start)))

;;; The newline that ends a transcript row is not in TEXT.  Count its
;;; far side as one more index while walking in either direction.
(defun map-text-motion (function output row text place forward-p)
  (let* ((size (length text))
	 (limit (if (closed-output-row-p output row) (1+ size) size))
	 (index (cond ((not (eq row (output-place-row place))) (if forward-p 0 limit))
		      ((output-place-after-p place) limit)
		      (t (output-place-index place)))))
    (loop while (if forward-p (< index limit) (plusp index))
	  for end = (if forward-p (1+ index) index)
	  for start = (if (> end size) size (unit-start text end))
	  for char = (if (= start size) #\Newline (char text start))
	  do (setf index (cond ((not forward-p) start)
			       ((char= char #\Newline) (1+ start))
			       (t (clim3-characters:next-boundary text index))))
	     (funcall function (output-place row (min size index) :after-p (> index size))
		      (output-unit-kind-of char nil) nil))))

(defun map-mixed-motion (function output row place direction)
  (let ((units (output-units output row)) (forward-p (plusp direction)))
    (loop for i = (if forward-p 0 (1- (length units))) then (+ i direction)
	  while (< -1 i (length units))
	  for unit = (aref units i)
	  for next = (if forward-p (output-unit-end unit) (output-unit-start unit))
	  when (or (not (eq row (output-place-row place)))
		   (if forward-p (output-place< place next) (output-place< next place)))
	    do (funcall function next (output-unit-kind unit)
			(if forward-p (output-unit-fence-p unit)
			    (and (< (1+ i) (length units))
				 (output-unit-fence-p (aref units (1+ i)))))))))

;;; Return the next gap in DIRECTION.  A word movement first crosses
;;; separators, then the word, like the word commands of the editor.
(defun move-output-place (output place direction &optional word-p)
  (let ((in-word-p nil) (result place))
    (flet ((visit (next kind fence-p)
	     (cond ((not word-p) (return-from move-output-place next))
		   ((and in-word-p fence-p) (return-from move-output-place result))
		   ((eq kind :word) (setf in-word-p t))
		   (in-word-p (return-from move-output-place result)))
	     (setf result next)))
      (loop for row = (output-place-row place) then (adjacent-output-row output row direction)
	    while row
	    for text = (motion-text row)
	    do (if text
		   (map-text-motion #'visit output row text place (plusp direction))
		   (map-mixed-motion #'visit output row place direction))
	    finally (return result)))))

(defun output-unit-bounds (output place kind)
  (let* ((units (output-units output (output-place-row place)))
	 (count (length units)))
    (when (zerop count) (return-from output-unit-bounds (values place place)))
    (let* ((index (min (1- count)
		       (first-index (lambda (i)
				      (output-place< place (output-unit-end (aref units i))))
				    count)))
	   (what (output-unit-kind (aref units index)))
	   (start index) (end index))
      (flet ((at (i) (output-unit-kind (aref units i))))
	(case kind
	  (:line
	   (loop while (and (plusp start) (not (eq :newline (at (1- start))))) do (decf start))
	   (loop while (and (< (1+ end) count) (not (eq :newline (at end)))) do (incf end)))
	  (:word
	   (when (member what '(:word :space))
	     (loop while (and (plusp start) (not (output-unit-fence-p (aref units start)))
			      (eq what (at (1- start)))) do (decf start))
	     (loop while (and (< (1+ end) count) (not (output-unit-fence-p (aref units (1+ end))))
			      (eq what (at (1+ end)))) do (incf end))))))
      (values (output-unit-start (aref units start)) (output-unit-end (aref units end))))))
