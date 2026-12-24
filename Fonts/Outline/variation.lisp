(cl:in-package #:clim3-outline)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Variable fonts.
;;;
;;; Such a font has axes, for example for the weight.  Its outlines are
;;; those for the default position on every axis, together with numbers to
;;; add to them, each of which belongs to a region of positions.

;;; Return a list of the position on each axis, between -1 and 1, for a font
;;; with the weight WEIGHT.  FVAR and AVAR are tables or NIL.
(defun normalized-position (fvar avar weight)
  (if (null fvar)
      '()
      (let* ((start (unsigned fvar 4))
	     (count (unsigned fvar 8))
	     (size (unsigned fvar 10)))
	(let ((result
		(loop for i from 0 below count
		      for axis = (+ start (* i size))
		      for (low default high)
			= (loop for offset in '(4 8 12)
				collect (/ (signed fvar (+ axis offset) 4)
					   65536))
		      collect (if (= (unsigned fvar axis 4) #x77676874)
				  (let ((value (max low (min high weight))))
				    (cond ((< low value default)
					   (/ (- value default) (- default low)))
					  ((< default value high)
					   (/ (- value default) (- high default)))
					  ((= value default) 0)
					  ((<= value low) -1)
					  (t 1)))
				  0))))
	  (if (null avar) result (adjusted-position avar result))))))

(defun adjusted-position (avar values)
  (let ((position 8))
    (flet ((next-fraction ()
	     (prog1 (/ (signed avar position) 16384)
	       (incf position 2))))
      (loop for value in values
	    for i from 0 below (unsigned avar 6)
	    for count = (unsigned avar position)
	    collect (progn
		      (incf position 2)
		      (loop with result = value
			    with found-p = nil
			    repeat count
			    for old-from = nil then from
			    for old-to = nil then to
			    for from = (next-fraction)
			    for to = (next-fraction)
			    do (when (and (not found-p) (<= value from))
				 (setf found-p t
				       result
				       (cond ((= value from) to)
					     ((or (null old-from)
						  (<= from old-from))
					      value)
					     (t (+ old-to
						   (* (- to old-to)
						      (/ (- value old-from)
							 (- from old-from))))))))
			    finally (return (max -1 (min 1 result)))))))))

;;; STORE is an item variation store.  Return a vector that has, for each of
;;; its subtables, a list of what the numbers of each region are multiplied
;;; with.
(defun region-scalars (store position)
  (let* ((regions (unsigned store 2 4))
	 (axis-count (unsigned store regions))
	 (region-count (unsigned store (+ regions 2)))
	 (scalars (make-array region-count))
	 (count (unsigned store 6))
	 (total 0))
    (unless (= axis-count (length position))
      (bad-font "its axes are not known"))
    (loop for region from 0 below region-count
	  for start from (+ regions 4) by (* 6 axis-count)
	  do (setf (aref scalars region)
		   (loop with result = 1
			 for value in position
			 for i from start by 6
			 do (setf result
				  (* result
				     (axis-scalar value
						  (signed store i)
						  (signed store (+ i 2))
						  (signed store (+ i 4)))))
			 finally (return (coerce result 'double-float)))))
    (coerce (loop for i from 0 below count
		  for data = (unsigned store (+ 8 (* 4 i)) 4)
		  for used = (unsigned store (+ data 4))
		  do (when (> (incf total used) 65536)
		       (bad-font "it has too many regions"))
		  collect (loop repeat used
				for j from (+ data 6) by 2
				for region = (unsigned store j)
				do (unless (< region region-count)
				     (bad-font "a region does not exist"))
				collect (aref scalars region)))
	    'vector)))

(defun axis-scalar (value start peak end)
  (let ((start (/ start 16384)) (peak (/ peak 16384)) (end (/ end 16384)))
    (cond ((or (zerop peak) (= value peak)
	       (not (<= start peak end))
	       (and (minusp start) (plusp end)))
	   1)
	  ((or (<= value start) (>= value end)) 0)
	  ((< value peak) (/ (- value start) (- peak start)))
	  (t (/ (- end value) (- end peak))))))
