(in-package #:clim3-sprawl)

(defclass sprawl ()
  ((%min-size :initform 0 :initarg :min-size :reader min-size)
   (%size :initform 0 :initarg :size :reader size)
   (%max-size :initform nil :initarg :max-size :reader max-size)))

(defmethod print-object ((object sprawl) stream)
  (print-unreadable-object (object stream :type t :identity t)
    (format stream
	    "min-size: ~a size: ~a max-size: ~a"
	    (min-size object) (size object) (max-size object))))

(defun sprawl (min-size size max-size)
  (check-type min-size (integer 0))
  (check-type size (integer 0))
  (check-type max-size (or null (integer 0)))
  (assert (<= min-size size))
  (assert (or (null max-size) (<= size max-size)))
  (make-instance 'sprawl :min-size min-size :size size :max-size max-size))

(defun hugep (sprawl)
  (null (max-size sprawl)))

(defun combine-in-series (sprawls)
  (make-instance 'sprawl
     :min-size (reduce #'+ sprawls :key #'min-size)
     :size (reduce #'+ sprawls :key #'size)
     :max-size (if (some #'hugep sprawls)
		   nil
		   (reduce #'+ sprawls :key #'max-size))))

(defun combine-in-parallel (sprawls)
  ;; Nothing constrains the size of the combination of no sprawls.
  (when (null sprawls)
    (return-from combine-in-parallel (sprawl 0 0 nil)))
  (let ((min-size (reduce #'max sprawls :key #'min-size))
	(size (round (reduce #'+ sprawls :key #'size) (length sprawls)))
	(max-size (if (every #'hugep sprawls)
		      nil
		      (reduce #'min (remove-if #'hugep sprawls)
			      :key #'max-size))))
    (cond ((null max-size)
	   (make-instance 'sprawl
			  :min-size min-size
			  :size (max min-size size)
			  :max-size nil))
	  ;; When the sprawls contradict each other, nothing is made
	  ;; smaller than it can be, so something is stretched.
	  ((<= max-size min-size)
	   (make-instance 'sprawl
			  :min-size min-size
			  :size min-size
			  :max-size min-size))
	  (t
	   (make-instance 'sprawl
			  :min-size min-size
			  :size (max min-size (min max-size size))
			  :max-size max-size)))))

;;; Return a sprawl that is large enough for every one of SPRAWLS.  It is
;;; for zones that all get the size of the largest one, or that do not
;;; have to get the same size.  In contrast to COMBINE-IN-PARALLEL, no
;;; zone is ever compressed because some other zone is smaller.
(defun combine-by-maximum (sprawls)
  (if (null sprawls)
      (sprawl 0 0 nil)
      (make-instance 'sprawl
	:min-size (reduce #'max sprawls :key #'min-size)
	:size (reduce #'max sprawls :key #'size)
	:max-size (if (some #'hugep sprawls)
		      nil
		      (reduce #'max sprawls :key #'max-size)))))

;;; Take a list of non-negative rational numbers the sum of which is
;;; the integer SIZE, and return a list of integers with the same sum.
;;; Each number is rounded either down or up.  An integer is left
;;; alone, so when each number is between two integers, then so is the
;;; corresponding element of the result.
(defun round-preserving-sum (numbers size)
  (let* ((entries (loop for number in numbers
			collect (multiple-value-list (floor number))))
	 (missing (- size (reduce #'+ entries :key #'first))))
    ;; The numbers with the largest fractional part are rounded up.
    ;; There are always enough numbers with a fractional part.
    (loop for entry in (stable-sort (copy-list entries) #'> :key #'second)
	  repeat missing
	  do (incf (first entry)))
    (mapcar #'first entries)))

;;; Assign sizes to SPRAWLS so that the sum is SIZE, which must be
;;; between the sum of the sizes given by the function LOW and the sum
;;; of the sizes given by the function HIGH.  Each sprawl is assigned
;;; the same proportion of the distance between the two.
(defun sizes-in-series-between (sprawls size low high)
  (let* ((low-sum (reduce #'+ sprawls :key low))
	 (high-sum (reduce #'+ sprawls :key high))
	 (factor (/ (- size low-sum) (- high-sum low-sum))))
    (round-preserving-sum
     (loop for sprawl in sprawls
	   for low-size = (funcall low sprawl)
	   for high-size = (funcall high sprawl)
	   collect (+ low-size (* factor (- high-size low-size))))
     size)))

;;; When the size that we are given is smaller than the combined
;;; minimum sizes, we need to assign sizes that are smaller than the
;;; min size of each sprawl.  Each one gets the same proportion of its
;;; min size.
(defun sizes-in-series-less-than-min (sprawls size)
  (sizes-in-series-between sprawls size (constantly 0) #'min-size))

(defun sizes-in-series-less-than-preferred (sprawls size)
  (sizes-in-series-between sprawls size #'min-size #'size))

(defun sizes-in-series-preferred-and-stretch (sprawls size)
  (let* ((tagged (loop for sprawl in sprawls
		       collect (list (size sprawl) sprawl)))
	 (huge (remove-if-not #'hugep tagged :key #'cadr))
	 (assigned-size (reduce #'+ sprawls :key #'size)))
    (multiple-value-bind (quotient remainder)
	(floor (- size assigned-size) (length huge))
      (loop for entry in huge
	    do (incf (car entry) quotient))
      (loop for entry in huge
	    repeat remainder
	    do (incf (car entry))))
    (mapcar #'car tagged)))

(defun sizes-in-series-less-than-max (sprawls size)
  (sizes-in-series-between sprawls size #'size #'max-size))

;;; When the size that we are given is greater than the combined
;;; maximum sizes, we need to assign sizes that are greater than the
;;; max size of each sprawl.  Each one gets the same multiple of its
;;; max size.
(defun sizes-in-series-greater-than-max (sprawls size)
  (sizes-in-series-between sprawls size (constantly 0) #'max-size))

;;; When every sprawl has a maximum size of zero, there are no
;;; proportions to respect, so we divide the size evenly.
(defun sizes-in-series-evenly (sprawls size)
  (if (null sprawls)
      '()
      (multiple-value-bind (quotient remainder)
	  (floor size (length sprawls))
	(loop for nil in sprawls
	      for i from 0
	      collect (if (< i remainder) (1+ quotient) quotient)))))

(defun sizes-in-series (sprawls size)
  (let ((combination (combine-in-series sprawls)))
    (cond ((= size (size combination))
	   (mapcar #'size sprawls))
	  ((= size (min-size combination))
	   (mapcar #'min-size sprawls))
	  ((< size (min-size combination))
	   (sizes-in-series-less-than-min sprawls size))
	  ((< size (size combination))
	   (sizes-in-series-less-than-preferred sprawls size))
	  ((null (max-size combination))
	   (sizes-in-series-preferred-and-stretch sprawls size))
	  ((< size (max-size combination))
	   (sizes-in-series-less-than-max sprawls size))
	  ((= size (max-size combination))
	   (mapcar #'max-size sprawls))
	  ((zerop (max-size combination))
	   (sizes-in-series-evenly sprawls size))
	  (t
	   (sizes-in-series-greater-than-max sprawls size)))))
