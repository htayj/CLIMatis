(cl:in-package #:clim3-image-files)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; PBM, PGM, and PPM.
;;;
;;; The second character of the file is a digit.  The files with the
;;; digits 1, 2, and 3 contain decimal numbers, and those with the digits
;;; 4, 5, and 6 are binary.  In each group, the files are black and white,
;;; gray, and colored, in this order.

(defun whitespace-p (octet)
  (member octet '(9 10 11 12 13 32)))

(defun read-pnm (octets)
  (let* ((kind (- (aref octets 1) 48))
	 (position 2)
	 (binary-p (> kind 3))
	 (bitmap-p (member kind '(1 4)))
	 (channels (if (member kind '(3 6)) 3 1)))
    (labels ((next ()
	       (prog1 (big-endian octets position 1)
		 (incf position)))
	     (skip-space ()
	       (loop for octet = (big-endian octets position 1)
		     do (cond ((whitespace-p octet)
			       (incf position))
			      ((= octet 35)
			       (loop until (member (next) '(10 13))))
			      (t (return)))))
	     (digit ()
	       (and (< position (length octets))
		    (<= 48 (aref octets position) 57)
		    (- (next) 48)))
	     (decimal (&optional dimension-p)
	       (skip-space)
	       (loop with limit = (if dimension-p clim3-ext:*maximum-image-size* 65535)
		     with result = (or (digit) (malformed "A number is missing."))
		     do (when (> result limit)
			  (if dimension-p
			      (malformed "An image dimension exceeds the limit of ~d pixels." limit)
			      (malformed "A number is too large.")))
			(let ((digit (digit)))
			  (when (null digit) (return result))
			  (setf result (+ (* 10 result) digit))))))
      (let* ((width (decimal t))
	     (height (decimal t))
	     (largest (if bitmap-p 1 (decimal)))
	     (sample-size (if (> largest 255) 2 1))
	     (pixels (progn (check-size width height)
			    (make-pixels width height))))
	(when (zerop largest)
	  (malformed "The largest value of a sample is 0."))
	(when binary-p
	  (unless (whitespace-p (next))
	    (malformed "There is no space after the header.")))
	(labels ((sample ()
		   (let ((value (cond ((not binary-p) (decimal))
				      (t (prog1 (big-endian octets position
							    sample-size)
					   (incf position sample-size))))))
		     (when (> value largest)
		       (malformed "A sample is too large."))
		     (round (* 255 value) largest)))
		 (bitmap-sample (column)
		   (cond (binary-p
			  (multiple-value-bind (offset bit) (floor column 8)
			    (ldb (byte 1 (- 7 bit))
				 (big-endian octets (+ position offset) 1))))
			 (t
			  (skip-space)
			  (case (next)
			    (48 0)
			    (49 1)
			    (t (malformed "A pixel is neither 0 nor 1.")))))))
	  (dotimes (row height)
	    (dotimes (column width)
	      (setf (aref pixels row column)
		    (cond (bitmap-p
			   (if (= 1 (bitmap-sample column)) #xff000000 #xffffffff))
			  ((= channels 1)
			   (let ((gray (sample))) (argb gray gray gray)))
			  (t
			   ;; mallet:suppress needless-let* -- the order matters
			   (let* ((red (sample)) (green (sample)))
			     (argb red green (sample)))))))
	    (when (= kind 4)
	      (incf position (ceiling width 8)))))
	pixels))))

(clim3-ext:register-image-reader
 "PNM"
 (lambda (octets)
   (and (> (length octets) 2)
	(= 80 (aref octets 0))
	(<= 49 (aref octets 1) 54)
	(or (whitespace-p (aref octets 2)) (= 35 (aref octets 2)))))
 'read-pnm)
