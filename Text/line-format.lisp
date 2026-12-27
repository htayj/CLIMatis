(cl:in-package #:clim3-text)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class LINE-FORMAT.
;;;
;;; A line format says where the lines of some output are, and whether they
;;; are broken.  Nobody modifies it.  NIL means the same as a format without
;;; margins that leaves the breaking to the sink.

;;; Margins, widths and stops can not be larger, so that all places on a line
;;; can be computed with fixnums and stored in 32 bits.
(deftype distance () '(unsigned-byte 24))

(defclass line-format ()
  ((%left :initarg :left :reader clim3-ext:line-format-left)
   (%right :initarg :right :reader clim3-ext:line-format-right)
   (%wrap :initarg :wrap :reader clim3-ext:line-format-wrap)
   (%width :initarg :width :reader clim3-ext:line-format-width)))

;;; LEFT and RIGHT are the widths of the margins in units.  If WRAP is true,
;;; then the lines are broken so that they fit between the margins, and so
;;; that they are not wider than WIDTH, unless it is NIL.
(defun clim3-ext:make-line-format (&key (left 0) (right 0) wrap width)
  (check-type left distance)
  (check-type right distance)
  (check-type width (or null distance))
  (make-instance 'line-format
    :left left :right right :wrap wrap :width width))

(defun left-margin (format)
  (if (null format) 0 (clim3-ext:line-format-left format)))

(defun right-margin (format)
  (if (null format) 0 (clim3-ext:line-format-right format)))

(defun margins (format)
  (+ (left-margin format) (right-margin format)))

(defun wrapping-format-p (format)
  (and (not (null format))
       (not (null (clim3-ext:line-format-wrap format)))))

(defun wrap-width (format)
  (if (null format) nil (clim3-ext:line-format-width format)))

(defun same-line-format-p (format1 format2)
  (and (= (left-margin format1) (left-margin format2))
       (= (right-margin format1) (right-margin format2))
       (eq (wrapping-format-p format1) (wrapping-format-p format2))
       (eql (wrap-width format1) (wrap-width format2))))

;;; Filled output has this much space, with the margins, in a sink that does
;;; not have a width of its own.
(defparameter clim3:*fill-width* 600)

;;; Return the format for a row of a sink that has the format FORMAT.  WRAP-P
;;; is true if the sink breaks its lines anyway.
(defun row-format (format wrap-p)
  (if (or wrap-p
	  (not (wrapping-format-p format))
	  (not (null (wrap-width format))))
      format
      (clim3-ext:make-line-format :left (left-margin format)
				  :right (right-margin format)
				  :wrap t
				  :width (max 0 (- clim3:*fill-width*
						   (margins format))))))
