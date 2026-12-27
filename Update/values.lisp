(cl:in-package #:clim3-update)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function SAME-VALUE-P.
;;;
;;; Return true if it makes no visible difference which one of two values
;;; a slot of a zone has.  The values are not EQL.  The answer can be
;;; false for values that are the same after all.  Then the zone is
;;; painted again, which only takes time.

(defgeneric clim3-ext:same-value-p (value1 value2))

(declaim (inline same-p))
(defun same-p (value1 value2)
  (or (eql value1 value2)
      (clim3-ext:same-value-p value1 value2)))

(defmethod clim3-ext:same-value-p (value1 value2)
  (declare (ignore value1 value2))
  nil)

(defmethod clim3-ext:same-value-p ((value1 string) (value2 string))
  (string= value1 value2))

;;; A list can be any object of the application, even a circular one, so
;;; only this many conses are looked at.
(defparameter *cons-limit* 1000)

(defmethod clim3-ext:same-value-p ((value1 cons) (value2 cons))
  (let ((count 0))
    (labels ((same-element-p (a b)
	       (cond ((and (consp a) (consp b))
		      (loop while (and (consp a) (consp b))
			    do (when (or (> (incf count) *cons-limit*)
					 (not (same-element-p (pop a) (pop b))))
				 (return-from same-element-p nil)))
		      (same-element-p a b))
		     ((or (consp a) (consp b))
		      nil)
		     (t
		      (same-p a b)))))
      (same-element-p value1 value2))))

(defun same-pixels-p (pixels1 pixels2)
  (declare (type clim3-color:image-array pixels1 pixels2)
	   (optimize speed))
  (loop for index of-type fixnum from 0 below (array-total-size pixels1)
	always (= (row-major-aref pixels1 index)
		  (row-major-aref pixels2 index))))

(defmethod clim3-ext:same-value-p ((value1 array) (value2 array))
  (and (equal (array-dimensions value1) (array-dimensions value2))
       (or (not (vectorp value1)) (= (length value1) (length value2)))
       (if (and (typep value1 'clim3-color:image-array)
		(typep value2 'clim3-color:image-array))
	   (same-pixels-p value1 value2)
	   (loop for index from 0 below (array-total-size value1)
		 for element1 = (row-major-aref value1 index)
		 for element2 = (row-major-aref value2 index)
		 always (or (eql element1 element2)
			    (and (stringp element1) (stringp element2)
				 (string= element1 element2)))))))

(defmethod clim3-ext:same-value-p ((value1 clim3:color) (value2 clim3:color))
  (and (= (clim3:red value1) (clim3:red value2))
       (= (clim3:green value1) (clim3:green value2))
       (= (clim3:blue value1) (clim3:blue value2))))

(defmethod clim3-ext:same-value-p ((value1 clim3:ink) (value2 clim3:ink))
  (every #'same-p
	 (clim3-color:ink-appearance value1)
	 (clim3-color:ink-appearance value2)))

(defmethod clim3-ext:same-value-p ((value1 clim3:path) (value2 clim3:path))
  (equal (clim3-ext:path-segments value1) (clim3-ext:path-segments value2)))

(defmethod clim3-ext:same-value-p
    ((value1 clim3:line-style) (value2 clim3:line-style))
  (equal (clim3-ext:line-style-components value1)
	 (clim3-ext:line-style-components value2)))

(defun same-sprawl-p (sprawl1 sprawl2)
  (or (eq sprawl1 sprawl2)
      (and (not (null sprawl1))
	   (not (null sprawl2))
	   (eql (clim3-sprawl:min-size sprawl1) (clim3-sprawl:min-size sprawl2))
	   (eql (clim3-sprawl:size sprawl1) (clim3-sprawl:size sprawl2))
	   (eql (clim3-sprawl:max-size sprawl1)
		(clim3-sprawl:max-size sprawl2)))))
