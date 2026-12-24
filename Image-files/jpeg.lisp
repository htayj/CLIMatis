(cl:in-package #:clim3-image-files)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; JPEG.
;;;
;;; The library decodes baseline files but not progressive ones.

(defparameter *maximum-scan-count* 4)

;;; Check that there is one frame with an acceptable size, and that the
;;; segments are inside the file.
(defun check-jpeg (octets)
  (let ((position 2)
	(frame-p nil)
	(scan-count 0)
	(scan-p nil))
    (flet ((marker ()
	     ;; Go to the next marker and return it.  In the data of a
	     ;; scan, 0 after 255 stands for 255, and restart markers
	     ;; do not end the data.
	     (unless (or scan-p (= 255 (big-endian octets position 1)))
	       (malformed "There is no marker after a segment."))
	     (loop
	       (let ((start (position 255 octets :start position)))
		 (when (or (null start) (>= (1+ start) (length octets)))
		   (malformed "The file is truncated."))
		 (let ((code (aref octets (1+ start))))
		   (setf position (if (= code 255) (1+ start) (+ start 2)))
		   (unless (or (member code '(0 1 255)) (<= #xd0 code #xd7))
		     (return code)))))))
      (loop for code = (marker)
	    until (= code #xd9)
	    do (let ((length (big-endian octets position 2)))
		 (when (or (< length 2) (> (+ position length) (length octets)))
		   (malformed "A segment is not inside the file."))
		 (setf scan-p (= code #xda))
		 (case code
		   (#xda
		    (unless frame-p
		      (malformed "The pixels precede the size."))
		    (when (> (incf scan-count) *maximum-scan-count*)
		      (malformed "There are too many scans.")))
		   (#xc0
		    (when frame-p
		      (malformed "There are several frames."))
		    (setf frame-p t)
		    (check-size (big-endian octets (+ position 5) 2)
				(big-endian octets (+ position 3) 2))
		    (unless (and (= 8 (big-endian octets (+ position 2) 1))
				 (member (big-endian octets (+ position 7) 1)
					 '(1 3 4)))
		      (malformed "This kind of samples is not supported.")))
		   ((#xc1 #xc2 #xc3 #xc5 #xc6 #xc7
		     #xc9 #xca #xcb #xcd #xce #xcf)
		    (malformed "Only baseline JPEG files are supported.")))
		 (incf position length)))
      (when (zerop scan-count)
	(malformed "There are no pixels.")))))

(defun read-jpeg (octets)
  (check-jpeg octets)
  (multiple-value-bind (buffer height width channels)
      (flexi-streams:with-input-from-sequence (stream octets)
	(jpeg:decode-stream stream))
    (declare (type octets buffer))
    (when (= channels 4)
      (setf buffer (jpeg:convert-cmyk-to-rgb buffer height width)
	    channels 3))
    (let ((pixels (make-pixels width height)))
      (dotimes (i (* width height) pixels)
	(let ((position (* i channels)))
	  (setf (row-major-aref pixels i)
		(if (= channels 1)
		    (let ((gray (aref buffer position)))
		      (argb gray gray gray))
		    (argb (aref buffer (+ position 2))
			  (aref buffer (+ position 1))
			  (aref buffer position)))))))))

(clim3-ext:register-image-reader
 "JPEG" (lambda (octets) (starts-with-p octets #(255 216 255))) 'read-jpeg)
