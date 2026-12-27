(cl:in-package #:clim3-outline)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Reading font files that others have made.
;;;
;;; Nothing in a file is trusted.  Every access is checked against the
;;; limits of what is read, every loop is limited by the size of something
;;; that has been read or by a constant, and whatever is wrong with a file
;;; signals an ERROR.  See OPEN-FONT and GLYPH-OUTLINE, which handle it.
;;;
;;; A font keeps its small tables.  Outlines are read when they are needed,
;;; and the file is only open meanwhile, because a font for Chinese has
;;; tens of megabytes of them, and an open file would not survive in a
;;; saved image.

(deftype octets () '(simple-array (unsigned-byte 8) (*)))

(define-condition bad-font (error)
  ((%message :initarg :message :reader message))
  (:report (lambda (condition stream)
	     (format stream "The font can not be used: ~a." (message condition)))))

(defun bad-font (control &rest arguments)
  (error 'bad-font :message (apply #'format nil control arguments)))

;;; No table that is read as a whole is larger than this.
(defparameter *maximum-table-size* (expt 2 24))

;;; The file that is being read, and its size.
(defvar *stream*)

(defvar *size*)

(defvar *open-pathname* nil)

;;; If the file is open already, use it.
(defun call-with-font-file (function pathname)
  (if (and *open-pathname* (equal *open-pathname* pathname))
      (funcall function)
      (with-open-file (*stream* pathname :element-type '(unsigned-byte 8))
	(let ((*size* (file-length *stream*))
	      (*open-pathname* pathname))
	  (funcall function)))))

(defmacro with-font-file ((pathname) &body body)
  `(call-with-font-file (lambda () ,@body) ,pathname))

(defun read-octets (position count)
  (unless (and (<= 0 position) (<= 0 count *maximum-table-size*)
	       (<= (+ position count) *size*))
    (bad-font "it does not have ~d octets at ~d" count position))
  (let ((octets (make-array count :element-type '(unsigned-byte 8))))
    (file-position *stream* position)
    (unless (= count (read-sequence octets *stream*))
      (bad-font "it has become shorter"))
    octets))

;;; Return the unsigned number that COUNT octets at POSITION represent.
(declaim (inline unsigned signed))
(defun unsigned (octets position &optional (count 2))
  (declare (type octets octets) (type (integer 1 4) count))
  (unless (and (typep position 'fixnum)
	       (<= 0 position (- (length octets) count)))
    (bad-font "a table is too short"))
  (loop with result of-type (unsigned-byte 32) = 0
	repeat count
	for i of-type fixnum from position
	do (setf result (logior (ldb (byte 32 0) (ash result 8))
				(aref octets i)))
	finally (return result)))

(defun signed (octets position &optional (count 2))
  (let ((value (unsigned octets position count)))
    (if (logbitp (1- (* 8 count)) value)
	(- value (ash 1 (* 8 count)))
	value)))

;;; Return a list of the position and the size of each table, with its name
;;; as the key, of the font with the number INDEX in the file.
(defun read-table-directory (index)
  (let ((start 0))
    (let* ((collection-p (= (unsigned (read-octets 0 4) 0 4) #x74746366))
	   (count (if collection-p (unsigned (read-octets 8 4) 0 4) 1)))
      (unless (and (integerp index) (< -1 index count))
	(bad-font "there is no font ~s in it" index))
      (when collection-p
	(setf start (unsigned (read-octets (+ 12 (* 4 index)) 4) 0 4))))
    (let ((type (unsigned (read-octets start 4) 0 4))
	  (count (unsigned (read-octets (+ start 4) 2) 0)))
      (unless (member type '(#x00010000 #x74727565 #x4f54544f))
	(bad-font "it is neither TrueType nor OpenType"))
      (loop with directory = (read-octets (+ start 12) (* 16 count))
	    for i from 0 below count
	    for entry = (* 16 i)
	    collect (list (map 'string #'code-char
			       (subseq directory entry (+ entry 4)))
			  (unsigned directory (+ entry 8) 4)
			  (unsigned directory (+ entry 12) 4))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Outlines.
;;;
;;; An outline is a list of contours.  A contour is a list of numbers and of
;;; segments: (X Y SEGMENT...), where a segment is either (X Y), for a
;;; straight line to that point, or (X1 Y1 X2 Y2 X Y), for a cubic curve.
;;; Contours are closed.  The unit is that of the font, and Y grows upward.

;;; A glyph can not have more segments than this.
(defparameter *maximum-segments* 4000)

(defgeneric read-outline (outlines glyph sink))

(defstruct (sink (:copier nil))
  (contours '() :type list)
  ;; The contour that is not finished, in reverse, or NIL.
  (current nil :type list)
  (x 0d0 :type double-float)
  (y 0d0 :type double-float)
  (segments 0 :type fixnum)
  ;; No coordinate is farther away from the origin than this.
  (limit 0 :type real))

(defun note-point (sink x y)
  (unless (and (<= (abs x) (sink-limit sink)) (<= (abs y) (sink-limit sink)))
    (bad-font "a point is too far away"))
  (setf (sink-x sink) (coerce x 'double-float)
	(sink-y sink) (coerce y 'double-float)))

(defun note-segment (sink)
  (when (> (incf (sink-segments sink)) *maximum-segments*)
    (bad-font "a glyph is too complicated"))
  (when (null (sink-current sink))
    (setf (sink-current sink) (list (sink-y sink) (sink-x sink)))))

(defun finish-contour (sink)
  (when (cddr (sink-current sink))
    (push (reverse (sink-current sink)) (sink-contours sink)))
  (setf (sink-current sink) nil))

(defun move-to (sink x y)
  (finish-contour sink)
  (note-point sink x y))

(defun line-to (sink x y)
  (note-segment sink)
  (note-point sink x y)
  (push (list (sink-x sink) (sink-y sink)) (sink-current sink)))

(defun curve-to (sink x1 y1 x2 y2 x y)
  (note-segment sink)
  (note-point sink x1 y1)
  (let ((cx1 (sink-x sink)) (cy1 (sink-y sink)))
    (note-point sink x2 y2)
    (let ((cx2 (sink-x sink)) (cy2 (sink-y sink)))
      (note-point sink x y)
      (push (list cx1 cy1 cx2 cy2 (sink-x sink) (sink-y sink))
	    (sink-current sink)))))

(defun quadratic-to (sink x1 y1 x y)
  (let ((x0 (sink-x sink)) (y0 (sink-y sink)))
    (flet ((between (a b) (+ a (* 2/3 (- b a)))))
      (curve-to sink
		(between x0 x1) (between y0 y1) (between x x1) (between y y1)
		x y))))

(defun sink-result (sink)
  (finish-contour sink)
  (reverse (sink-contours sink)))
