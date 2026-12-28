(cl:in-package #:clim3-text)

;;; What is next to the text of such a zone is not copied, so it is not marked
;;; either.
(defun deep-content-p (item)
  (let ((content (clim3-ext:output-content item)))
    (not (or (null content) (eq content item)
	     (eq (clim3-ext:parent content) item)))))

;;; The intersection of a logical interval with a visual line can have
;;; several components.  Merge adjoining cells, not the two endpoints.
(defun map-visual-bands (line a b tail-p band partial)
  (let ((lo (output-place-index a)) (hi (output-place-index b)))
    (map-cell-bands
     line
     (lambda (cell)
       (let* ((start (visual-cell-start cell))
	      (from (and (= lo start) (output-place-inner a)))
	      (to (and (= hi start) (output-place-inner b))))
	 (if (or from to)
	     (values nil from to)
	     (and (< lo hi) (< lo (visual-cell-end cell)) (< start hi)))))
     (lambda (owner left right)
       (declare (ignore owner))
       (funcall band left right))
     partial)
    ;; The newline belongs at the outer edge, not inside the last run.
    (when tail-p
      (let* ((layout (line-visual line)) (cells (visual-layout-cells layout))
	     (delta (* 4 clim3-ext:*scale*)))
	(cond ((zerop (length cells)) (funcall band 0 delta))
	      ((visual-layout-rtl-p layout)
	       (let ((edge (visual-cell-left (aref cells 0))))
		 (funcall band (- edge delta) edge)))
	      (t
	       (let ((edge (visual-cell-right (aref cells (1- (length cells))))))
		 (funcall band edge (+ edge delta)))))))))

;;; A soft break can skip spaces.  After a hard break the next line
;;; starts immediately after the newline, even if it starts with blanks.
;;; The closing newline of a transcript row has its own place instead.
(defun selected-line-tail-p (row line next a b)
  (if next
      (let ((start (line-start next)))
	(and (< (line-end line) start)
	     (< (output-place-index a) start)
	     (<= start (output-place-index b))
	     (after-newline-p row start)))
      (output-place-after-p b)))

;;; Call FUNCTION for each selected band that meets [TOP,BOTTOM).  A
;;; partially selected child owns its bands instead of the outer line.
(defun map-output-bands (function output start end top bottom &optional cache)
  (when (output-place< end start) (rotatef start end))
  (labels ((band (x y right height)
	     (when (and (< y bottom) (< top (+ y height)) (< x right))
	       (funcall function x y (- right x) height)))
	   (inside (item x y a b)
	     (let ((content (clim3-ext:output-content item)))
	       (when content
		 (multiple-value-bind (hpos vpos scale) (content-position item content)
		   (incf x hpos)
		   (incf y vpos)
		   (setf a (or a (output-start content)) b (or b (output-end content)))
		   (cond ((= scale 1) (walk content x y a b))
			 ((and a b)
			  (map-output-bands
			   (lambda (left top width height)
			     (funcall function (+ x (* scale left)) (+ y (* scale top))
				      (* scale width) (* scale height)))
			   content a b (/ (- top y) scale) (/ (- bottom y) scale) cache)))))))
	   (visual (row line x y a b tail-p)
	     (let* ((edges (output-edges-at row (if line (line-vpos line) 0) cache))
		    (indices (output-edges-indices edges))
		    (lefts (output-edges-lefts edges))
		    (rights (output-edges-rights edges))
		    (height (output-edges-height edges))
		    (v (+ y (output-edges-top edges)))
		    (count (length indices)))
	       (when (output-edges-visual-line edges)
		 (return-from visual
		   (map-visual-bands
		    line a b tail-p
		    (lambda (left right)
		      (band (+ x (/ (+ (line-hpos line) left) clim3-ext:*scale*)) v
			    (+ x (/ (+ (line-hpos line) right) clim3-ext:*scale*)) height))
		    (lambda (item from to)
		      (inside item (+ x (clim3:hpos item)) (+ y (clim3:vpos item)) from to)))))
	       (flet ((edge (place)
			(first-index (lambda (i) (>= (aref indices i) (output-place-index place)))
				     count))
		      (partial (i from to)
			(let ((item (aref (output-edges-objects edges) i)))
			  (inside item (+ x (clim3:hpos item)) (+ y (clim3:vpos item)) from to))))
		 (let* ((i (edge a)) (j (edge b))
			(from (and (< i count) (= (aref indices i) (output-place-index a))
				   (output-place-inner a)))
			(to (and (< j count) (= (aref indices j) (output-place-index b))
				 (output-place-inner b))))
		   (when from (partial i from (and (= i j) to)))
		   (when (and to (not (and from (= i j)))) (partial j nil to))
		   (when from (incf i))
		   (when (< i j)
		     (band (+ x (/ (aref lefts i) clim3-ext:*scale*)) v
			   (+ x (/ (aref rights (1- j)) clim3-ext:*scale*)) height)))
		 (when tail-p
		   (let ((end (+ x (output-gap-x row line edges (length indices)))))
		     (band end v (+ end 4) height))))))
	   (one-row (row x y a b)
	     (unless (output-place-after-p a)
	       (typecase row
		 (clim3:paragraph
		  (let* ((lines (current-lines row))
			 (count (length lines))
			 (first (max 0 (1- (first-index
					   (lambda (i) (> (+ y (line-vpos (aref lines i))) top))
					   count)))))
		    (loop for i from first below count for line = (aref lines i)
			  while (< (+ y (line-vpos line)) bottom)
			  do (visual row line x y a b
				     (selected-line-tail-p
				      row line (when (< (1+ i) count) (aref lines (1+ i))) a b)))))
		 (row (visual row nil x y a b (output-place-after-p b)))
		 (t (let ((item (placed-block-item row)))
		      (if (or (output-place-inner a) (output-place-inner b)
			      (and (< (output-place-index a) (output-place-index b))
				   (deep-content-p item)))
			  (inside item (+ x (if (eq item row) 0 (clim3:hpos item))) y
				  (output-place-inner a) (output-place-inner b))
			  (when (< (output-place-index a) (output-place-index b))
			    (band x y (+ x (clim3:width row)) (clim3:height row)))))))))
	   (walk (doc x y a b)
	     (when (and a b (< y bottom) (< top (+ y (clim3:height doc))))
	       (if (typep doc 'clim3:transcript)
		   (multiple-value-bind (first offset rank) (output-row-at doc (max 0 (- top y)))
		     (when first
		       (let ((lo (output-rank doc (output-place-row a)))
			     (hi (output-rank doc (output-place-row b)))
			     (v (+ y offset)))
			 (block rows
			   (map-output-rows
			    (lambda (row i)
			      (when (>= v bottom) (return-from rows))
			      (when (>= i lo)
				(one-row row x v (if (= i lo) a (output-place row 0))
					 (if (= i hi) b (output-place row (row-end-index row)
								    :after-p t))))
			      (incf v (clim3:height row)))
			    doc rank (1+ hi))))))
		   (one-row doc x y a b)))))
    (clim3-ext:with-scale-of (output) (walk output 0 0 start end))))
