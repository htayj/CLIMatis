(cl:in-package #:clim3-image-files)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Reading image files.
;;;
;;; A file is read into a vector of octets.  The format is recognized by
;;; looking at the octets, and not at the name of the file.
;;;
;;; The files are not trusted.  A reader examines the structure of a file
;;; and the size of the image before a library decodes it, so that a file
;;; can not cause more memory to be allocated than an image of the
;;; largest permitted size needs.

(deftype octets () '(simple-array (unsigned-byte 8) (*)))

;;; Largest number of pixels, which is enough for 7680 by 4320.
(defparameter clim3-ext:*maximum-image-size* (expt 2 25))

;;; Largest number of octets in a file.
(defparameter *maximum-file-size* (expt 2 28))

(define-condition clim3:image-file-error (error)
  ((%source :initarg :source :reader clim3-ext:image-source)
   (%cause :initarg :cause :reader clim3-ext:cause))
  (:report (lambda (condition stream)
	     (format stream "The image in ~s can not be read: ~a"
		     (clim3-ext:image-source condition)
		     (clim3-ext:cause condition)))))

(defun malformed (control &rest arguments)
  (error "~?" control arguments))

(defun check-size (width height)
  (when (or (zerop width) (zerop height))
    (malformed "The image has no pixels."))
  (when (> (* width height) clim3-ext:*maximum-image-size*)
    (malformed "The size, ~d by ~d pixels, is greater than the limit of ~d ~
		pixels."
	       width height clim3-ext:*maximum-image-size*)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Readers.

;;; Each element is a list of the name of a format, a function that
;;; returns true if a vector of octets has that format, and a function
;;; that converts the octets to a two-dimensional array of pixels of the
;;; type (UNSIGNED-BYTE 32).
(defvar *readers* '())

;;; The reader registered last is asked first.
(defun clim3-ext:register-image-reader (name recognizer reader)
  (setf *readers*
	(cons (list name recognizer reader)
	      (remove name *readers* :key #'first :test #'equal)))
  name)

(defun starts-with-p (octets prefix)
  (let ((position (mismatch prefix octets)))
    (or (null position) (= position (length prefix)))))

(defun read-octets (stream)
  (let ((chunks '())
	(size 0))
    (loop
      (let* ((chunk (make-array 65536 :element-type '(unsigned-byte 8)))
	     (count (read-sequence chunk stream)))
	(push (subseq chunk 0 count) chunks)
	(when (> (incf size count) *maximum-file-size*)
	  (malformed "The file has more than ~d octets." *maximum-file-size*))
	(when (< count (length chunk))
	  (return))))
    (let ((result (make-array size :element-type '(unsigned-byte 8)))
	  (position 0))
      (dolist (chunk (nreverse chunks) result)
	(replace result chunk :start1 position)
	(incf position (length chunk))))))

(defun decode-octets (octets)
  (let ((entry (find-if (lambda (entry) (funcall (second entry) octets))
			*readers*)))
    (when (null entry)
      (malformed "The format is none of ~{~a~^, ~}."
		 (mapcar #'first *readers*)))
    (handler-bind ((warning #'muffle-warning))
      (clim3-color:ensure-image-array (funcall (third entry) octets)))))

;;; Return the image in the file or the binary input stream SOURCE as an
;;; array of the kind that the function IMAGE accepts.
(defun clim3:read-image (source)
  (flet ((read-from (stream)
	   (handler-case (decode-octets (read-octets stream))
	     ((or error storage-condition) (condition)
	       (error 'clim3:image-file-error
		      :source source :cause condition)))))
    (if (streamp source)
	(read-from source)
	(with-open-file (stream source :element-type '(unsigned-byte 8))
	  (read-from stream)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Decoding.

;;; Return the unsigned integer with COUNT octets at POSITION, the most
;;; significant octet first.
(defun big-endian (octets position count)
  (when (> (+ position count) (length octets))
    (malformed "The file is truncated."))
  (loop with result = 0
	for i from position below (+ position count)
	do (setf result (logior (ash result 8) (aref octets i)))
	finally (return result)))

(declaim (inline argb))
(defun argb (red green blue &optional (alpha 255))
  (declare (type (unsigned-byte 8) red green blue alpha))
  (logior (ash alpha 24) (ash red 16) (ash green 8) blue))

(defun make-pixels (width height)
  (make-array (list height width) :element-type '(unsigned-byte 32)
				  :initial-element 0))
