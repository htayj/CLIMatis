(cl:in-package #:clim3-text)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class LINE-FORMAT.
;;;
;;; A line format says where the lines of some output are.  Nobody modifies
;;; it.  NIL means the same as a format without margins.

(defclass line-format ()
  ((%left :initarg :left :reader clim3-ext:line-format-left)
   (%right :initarg :right :reader clim3-ext:line-format-right)))

;;; LEFT and RIGHT are the widths of the margins in units.
(defun clim3-ext:make-line-format (&key (left 0) (right 0))
  (check-type left (integer 0))
  (check-type right (integer 0))
  (make-instance 'line-format :left left :right right))

(defun left-margin (format)
  (if (null format) 0 (clim3-ext:line-format-left format)))

(defun right-margin (format)
  (if (null format) 0 (clim3-ext:line-format-right format)))

(defun margins (format)
  (+ (left-margin format) (right-margin format)))

(defun same-line-format-p (format1 format2)
  (and (= (left-margin format1) (left-margin format2))
       (= (right-margin format1) (right-margin format2))))
