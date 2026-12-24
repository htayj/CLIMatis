(cl:in-package #:clim3-demo)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Colors and text styles.

(defparameter *ink* (clim3:make-color 0.1 0.1 0.2))

(defparameter *paper* (clim3:make-color 0.96 0.96 0.98))

(defparameter *accent* (clim3:make-color 0.25 0.3 0.6))

(defparameter *warning-color* (clim3:make-color 0.7 0.1 0.1))

(defparameter *label-style* (clim3:text-style :free :sans :roman 12))

(defparameter *heading-style* (clim3:text-style :free :sans :bold 15))

(defparameter *title-style* (clim3:text-style :free :sans :bold 20))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Zones that take on the natural size of their child in one
;;; dimension, no matter how elastic the child is.

(defun fixed-sprawl (sprawl)
  (let ((size (clim3-sprawl:size sprawl)))
    (clim3-sprawl:sprawl size size size)))

(defclass hsnug (clim3:wrap) ())

(defmethod clim3-ext:compute-hsprawl :after ((zone hsnug))
  (setf (clim3-ext:hsprawl zone) (fixed-sprawl (clim3:hsprawl zone))))

(defun hsnug (zone)
  (make-instance 'hsnug :children zone))

(defclass vsnug (clim3:wrap) ())

(defmethod clim3-ext:compute-vsprawl :after ((zone vsnug))
  (setf (clim3-ext:vsprawl zone) (fixed-sprawl (clim3:vsprawl zone))))

(defun vsnug (zone)
  (make-instance 'vsnug :children zone))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Widgets.

;;; Return a zone that shows STRING and that is exactly as large as
;;; the text.
(defun label (string &optional (style *label-style*) (color *ink*))
  (clim3-text:text string style color))

;;; Return a zone that shows STRING at its left edge, and that can be
;;; made wider but not higher.
(defun heading (string)
  (vsnug (clim3:left (label string *heading-style* *accent*))))

;;; Return a zone that shows ZONE on top of an opaque background.
(defun panel (zone &optional (color *paper*))
  (let ((background (clim3:opaque color)))
    (setf (clim3:depth background) 1000)
    (clim3:pile* zone background)))

;;; Return a button that is at least as large as its text.
(defun command-button (string action)
  (clim3-gadgets:button (label string) action))

;;; Return a row of ZONES with space between them.  Each zone has its
;;; natural size, and any space that remains is to the right.
(defun toolbar (&rest zones)
  (vsnug
   (clim3:hbox
    (append (loop for zone in zones
		  collect (hsnug (clim3:left zone))
		  collect (clim3:hbrick 8))
	    (list (clim3:sponge))))))
