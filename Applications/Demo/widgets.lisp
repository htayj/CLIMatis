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

;;; A button that is dimmed while its action would do nothing in the demo
;;; that is running.
(defclass command-button (clim3-gadgets:button) ())

(defmethod clim3-gadgets:active-p ((gadget command-button))
  (and (call-next-method)
       (action-useful-p (current-demo) (clim3:action gadget))))

;;; The demo for which zones are being made, or NIL.
(defvar *demo-in-preparation* nil)

(defparameter *key-names*
  '((:left . "Left") (:right . "Right") (:home . "Home") (:end . "End")
    (#\Space . "Space")))

(defparameter *hint-color* (clim3:make-color 0.4 0.4 0.6))

;;; Return the name of a key that does the same as ACTION, or NIL if there
;;; is none, or if STRING, the text of the button, says it already.
(defun key-hint (action string)
  (let* ((demo *demo-in-preparation*)
	 (key (if (null demo)
		  nil
		  (first (loop for (keystroke other) in (keystrokes demo)
			       when (and (equal other action)
					 (null (rest keystroke)))
				 return keystroke))))
	 (name (cdr (assoc key *key-names*))))
    (cond ((or (null key) (< (length string) 2)) nil)
	  ((not (null name))
	   (if (search name string :test #'char-equal) nil name))
	  ((and (characterp key) (graphic-char-p key)) (string key))
	  (t nil))))

;;; Return a button that is at least as large as its text.  CONTENT is a
;;; string, or a zone.  A key for the same action is shown beside it, and
;;; that can be given as KEY.
(defun command-button (content action
		       &key (key (if (stringp content)
				     (key-hint action content)
				     nil)))
  (let ((label (if (stringp content) (label content) content)))
    (make-instance 'command-button
      :label (if (null key)
		 label
		 (clim3:hbox* label
			      (clim3:hbrick 8)
			      (label key *label-style* *hint-color*)))
      :action action)))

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
