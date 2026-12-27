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
;;; Widgets.

;;; Return a zone that shows STRING and that is exactly as large as
;;; the text.
(defun label (string &optional (style *label-style*) (color *ink*))
  (clim3-text:text string style color))

;;; Return a zone that shows STRING at its left edge, and that can be
;;; made wider but not higher.
(defun heading (string)
  (clim3:vsnug (clim3:left (label string *heading-style* *accent*))))

;;; Return a zone that shows ZONE on top of an opaque background.
(defun panel (zone &optional (color *paper*))
  (clim3-gadgets:framed zone :thickness 0 :background color))

;;; Return a button that is at least as large as its text.
(defun command-button (string action)
  (clim3-gadgets:button (label string) action))

;;; Return a row of ZONES with space between them.  Each zone has its
;;; natural size, and any space that remains is to the right.
(defun toolbar (&rest zones)
  (clim3:vsnug
   (clim3:hbox
    (append (loop for zone in zones
		  collect (clim3:hsnug (clim3:left zone))
		  collect (clim3:hbrick 8))
	    (list (clim3:sponge))))))

;;; Return a zone that shows ZONE with a width of at most WIDTH pixels, in
;;; the middle of what is there.  If WIDTH is NIL, there is no limit.
(defun limit-width (width zone)
  (if (null width)
      zone
      (clim3:hbox* (clim3:sponge)
		   (clim3:hframe 0 width width zone)
		   (clim3:sponge))))
