(cl:in-package #:clim3-pdf)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The syntax of PDF.
;;;
;;; A file is a sequence of numbered objects, followed by a table of
;;; their positions.  The objects are kept until the document is
;;; complete.

(deftype octets () '(simple-array (unsigned-byte 8) (*)))

;;; Element I contains the octets of the object with the number I + 1, or
;;; NIL if it is not known yet.
(defun make-objects ()
  (make-array 16 :adjustable t :fill-pointer 0))

(defun string-octets (string)
  (map 'octets #'char-code string))

;;; Return the number of a new object.  Its contents can be supplied later
;;; by calling DEFINE-OBJECT.
(defun allocate-object (objects)
  (vector-push-extend nil objects)
  (length objects))

(defun define-object (objects number control &rest arguments)
  (setf (aref objects (1- number))
	(string-octets (apply #'format nil control arguments)))
  number)

(defun add-object (objects control &rest arguments)
  (apply #'define-object
	 objects (allocate-object objects) control arguments))

;;; What the zlib format has for no data at all.  Salza2 compresses 32768
;;; zeros instead.
(defparameter *compressed-nothing*
  (coerce #(#x78 #x9c #x03 #x00 #x00 #x00 #x00 #x01) 'octets))

(defun compress (octets)
  (if (zerop (length octets))
      *compressed-nothing*
      (coerce (salza2:compress-data octets 'salza2:zlib-compressor) 'octets)))

;;; Add a stream, the data of which are COMPRESSED.  The other arguments
;;; give the entries of its dictionary, without the length.
(defun add-compressed-stream (objects compressed control &rest arguments)
  (let ((number (allocate-object objects)))
    (setf (aref objects (1- number))
	  (concatenate 'octets
		       (string-octets
			(format nil "<< ~? /Filter /FlateDecode /Length ~d >>~
				     ~%stream~%"
				control arguments (length compressed)))
		       compressed
		       (string-octets (format nil "~%endstream"))))
    number))

(defun add-stream (objects octets control &rest arguments)
  (apply #'add-compressed-stream objects (compress octets) control arguments))

;;; PDF has no exponents.
(defun decimal (number &optional (places 4))
  (let* ((factor (expt 10 places))
	 (scaled (round (* factor (rational number)))))
    (multiple-value-bind (whole rest) (floor (abs scaled) factor)
      (format nil "~:[~;-~]~d~:[.~a~;~]"
	      (minusp scaled) whole (zerop rest)
	      (string-right-trim "0" (format nil "~v,'0d" places rest))))))

;;; An error in the scale is multiplied by the width of the entire page.
(defun matrix-decimals (matrix)
  (flet ((entry (number)
	   (if (zerop number)
	       "0"
	       (loop for places from 10
		     for value = (abs (rational number)) then (* 10 value)
		     when (>= value 1) return (decimal number places)))))
    (format nil "~{~a~^ ~}" (mapcar #'entry matrix))))

;;; The same with 10 digits, for the unit of a font.
(defun exact-decimal (number)
  (format nil "0.~10,'0d" (round (* (expt 10 10) number))))

(defun decimals (numbers)
  (format nil "~{~a~^ ~}" (mapcar #'decimal numbers)))

;;; Return a string object with any characters.
(defun text-string (string)
  (format nil "<FEFF~{~4,'0x~}>" (utf-16 string)))

(defun utf-16 (string)
  (loop for character across string
	for code = (char-code character)
	if (< code #x10000)
	  collect code
	else
	  collect (+ #xd800 (ash (- code #x10000) -10))
	  and collect (+ #xdc00 (ldb (byte 10 0) code))))

;;; Write the file that consists of OBJECTS.
(defun write-objects (objects catalog information stream)
  (let ((position 0)
	(positions '()))
    (flet ((put (octets)
	     (incf position (length octets))
	     (write-sequence octets stream)))
      ;; The characters after the version say that the file is binary.
      (put (string-octets
	    (format nil "%PDF-1.4~%%~{~c~}~%"
		    (mapcar #'code-char '(226 227 207 211)))))
      (loop for object across objects
	    for number from 1
	    do (push position positions)
	       (put (string-octets (format nil "~d 0 obj~%" number)))
	       (put object)
	       (put (string-octets (format nil "~%endobj~%"))))
      (let ((table position)
	    (size (1+ (length objects))))
	;; Each line of the table has 20 characters.
	(put (string-octets
	      (format nil "xref~%0 ~d~%0000000000 65535 f ~%~
			   ~{~10,'0d 00000 n ~%~}"
		      size (reverse positions))))
	(put (string-octets
	      (format nil "trailer~%<< /Size ~d /Root ~d 0 R /Info ~d 0 R >>~%~
			   startxref~%~d~%%%EOF~%"
		      size catalog information table)))))))
