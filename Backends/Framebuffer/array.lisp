(cl:in-package #:clim3-framebuffer)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Pixel arrays of windows that change their size.
;;;
;;; An array with two dimensions is a header with the dimensions, and a
;;; vector with the elements.  While the user drags the edge of a window, a
;;; new array for each size would keep the garbage collector busy, so an
;;; array with a new size gets a new header and the vector of the old one,
;;; which can be longer than necessary.

(deftype pixel-vector () '(simple-array (unsigned-byte 32) (*)))

(defun make-pixels (height width)
  (make-array (list height width) :element-type '(unsigned-byte 32)))

;;; Give a header that MAKE-ARRAY has made other dimensions and another
;;; vector.  MAKE-ARRAY does the same with a new header.
(defun set-header (array vector height width)
  (setf (sb-kernel:%array-data array) vector
	(sb-kernel:%array-fill-pointer array) (* height width)
	(sb-kernel:%array-available-elements array) (* height width))
  (sb-kernel:%set-array-dimension array 0 height)
  (sb-kernel:%set-array-dimension array 1 width)
  array)

;;; Return an array the elements of which are the first ones of VECTOR.
(defun array-on-vector (vector height width)
  (assert (<= (* height width) (length vector)))
  (set-header (make-pixels 0 0) vector height width))

;;; Return true if ARRAY-ON-VECTOR returns what any other function takes for
;;; an array that MAKE-ARRAY has returned.
(defun headers-work-p ()
  (handler-case
      (let* ((vector (make-array 12 :element-type '(unsigned-byte 32)))
	     (array (progn
		      (dotimes (index 12)
			(setf (aref vector index) index))
		      (array-on-vector vector 2 3))))
	(declare (notinline aref typep array-total-size array-dimensions))
	(flet ((outside-p (row column)
		 (handler-case (progn (aref array row column) nil)
		   (error () t))))
	  (and (typep array '(simple-array (unsigned-byte 32) (* *)))
	       (not (typep array '(simple-array (unsigned-byte 32) (*))))
	       (equal (array-dimensions array) '(2 3))
	       (= (array-total-size array) 6)
	       (eq (sb-ext:array-storage-vector array) vector)
	       (loop for row below 2
		     always (loop for column below 3
				  always (= (aref array row column)
					    (+ (* 3 row) column))))
	       (outside-p 2 0)
	       (outside-p 0 3)
	       (equalp array (make-array '(2 3) :element-type '(unsigned-byte 32)
						:initial-contents '((0 1 2) (3 4 5))))
	       (progn (setf (aref array 1 2) 77)
		      (= (aref vector 5) 77)))))
    (error ()
      nil)))

(defparameter *headers-work-p* (headers-work-p))

;;; How much longer than necessary a new vector is, once a window has
;;; changed its size, and how much longer one can be that is used again.
(defparameter *spare-factor* 5/4)
(defparameter *maximum-spare-factor* 2)

;;; Copy the pixels that two arrays have in common from FROM to TO, which can
;;; be the same vector.  Then no pixel is overwritten before it is copied.
(defun copy-common-pixels (to from to-width from-width height)
  (declare (type pixel-vector to from)
	   (type (unsigned-byte 31) to-width from-width height))
  (let ((width (min to-width from-width)))
    (flet ((copy (row)
	     (let ((start (* row from-width)))
	       (replace to from :start1 (* row to-width)
				:start2 start :end2 (+ start width)))))
      (cond ((and (eq to from) (= to-width from-width))
	     nil)
	    ((> to-width from-width)
	     (loop for row from (1- height) downto 0
		   do (copy row)))
	    (t
	     (dotimes (row height)
	       (copy row)))))))

;;; Return an array with the dimensions HEIGHT and WIDTH.  If KEEP-P is true,
;;; then the pixels that it has in common with ARRAY are the same; the others
;;; can be anything.  ARRAY has no elements afterwards if its vector is used
;;; again, so that nobody can take it for something that is still valid.
(defun resized-pixels (array height width keep-p)
  (destructuring-bind (old-height old-width) (array-dimensions array)
    (let* ((old-vector (sb-ext:array-storage-vector array))
	   (size (* height width))
	   (again-p (and *headers-work-p*
			 (<= size (length old-vector)
			     (* *maximum-spare-factor* size))))
	   (result (cond (again-p
			  (array-on-vector old-vector height width))
			 ((and *headers-work-p* (plusp (length old-vector)))
			  (array-on-vector
			   (make-array (ceiling (* *spare-factor* size))
				       :element-type '(unsigned-byte 32))
			   height width))
			 (t
			  (make-pixels height width)))))
      (when keep-p
	(copy-common-pixels (sb-ext:array-storage-vector result) old-vector
			    width old-width (min height old-height)))
      (when again-p
	(set-header array (make-array 0 :element-type '(unsigned-byte 32)) 0 0))
      result)))
