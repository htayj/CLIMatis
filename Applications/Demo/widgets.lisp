(cl:in-package #:clim3-demo)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Literal inks and styles for the drawing, printing and typography samples.
;;; Chrome uses role names, not these constants.

(defparameter *ink* (clim3:make-color 0.1 0.1 0.2))

(defparameter *paper* (clim3:make-color 0.96 0.96 0.98))

(defparameter *accent* (clim3:make-color 0.25 0.3 0.6))

(defparameter *label-style* (clim3:text-style :free :sans :roman 12))

(defparameter *heading-style* (clim3:text-style :free :sans :bold 15))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Widgets.

;;; Return a zone that shows STRING and that is exactly as large as
;;; the text. Samples can still give an explicit text style and/or ink.
(defun label (string &optional (style 'clim3:ordinary-text) color)
  (if (symbolp style)
      (clim3-text:text string nil color :rendition style)
      (clim3-text:text string style color)))

;;; Return a zone that shows STRING at its left edge, and that can be
;;; made wider but not higher.
(defun heading (string)
  (clim3:vsnug (clim3:left (label string 'clim3:subheading))))

;;; Return a zone that shows ZONE on top of an opaque background.
(defun panel (zone &optional color)
  (clim3-gadgets:framed zone :thickness 0
			:background (or color (clim3-gadgets:themed-background))))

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
  (let ((label (if (stringp content) (label content 'clim3:button-label) content)))
    (make-instance 'command-button
      :label (if (null key)
		 label
		 (clim3:hbox* label
			      (clim3:hbrick 8)
			      (label key 'clim3:informational-message)))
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
;;; the middle of what is there.
(defun limit-width (width zone)
  (clim3:hbox* (clim3:sponge)
	       (clim3:hframe 0 width width zone)
	       (clim3:sponge)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; A page that needs a certain height.  In a lower window it can be
;;; scrolled, and a scrollbar is beside it.  In a higher one it is as high
;;; as the window, and there is no scrollbar.

(defclass page-view (clim3:vscroll) ())

(defmethod clim3-ext:impose-child-layouts ((zone page-view))
  (let ((child (clim3:children zone)) (height (clim3:height zone)))
    (clim3-ext:ensure-hsprawl-valid child)
    (clim3-ext:ensure-vsprawl-valid child)
    (let ((child-height (max height
			     (clim3-sprawl:size (clim3:vsprawl child)))))
      (clim3-ext:impose-size child (clim3:width zone) child-height)
      (setf (clim3-ext:hpos child) 0)
      (setf (clim3-ext:vpos child)
	    (max (- height child-height) (min 0 (clim3:vpos child)))))))

(defclass page (clim3:pile)
  ((%needed-height :initarg :needed-height :reader needed-height)
   (%page-view :initarg :page-view :reader page-view)
   (%page-bar :initarg :page-bar :reader page-bar)))

(defmethod clim3-ext:compute-hsprawl ((zone page))
  (clim3-ext:ensure-hsprawl-valid (page-view zone))
  (setf (clim3-ext:hsprawl zone) (clim3:hsprawl (page-view zone))))

(defun page-vsprawl (page)
  (clim3-sprawl:sprawl 0 (needed-height page) nil))

(defmethod clim3-ext:compute-vsprawl ((zone page))
  (setf (clim3-ext:vsprawl zone) (page-vsprawl zone)))

(defmethod clim3-ext:compute-vsprawl-for-width ((zone page) width)
  (declare (ignore width))
  (page-vsprawl zone))

(defmethod clim3-ext:impose-child-layouts ((zone page))
  (let ((view (page-view zone))
	(bar (page-bar zone))
	(height (clim3:height zone)))
    (dolist (child (list view bar))
      (clim3-ext:ensure-hsprawl-valid child)
      (clim3-ext:ensure-vsprawl-valid child)
      (setf (clim3-ext:vpos child) 0))
    (let* ((bar-width (if (< height (needed-height zone))
			  (clim3-sprawl:size (clim3:hsprawl bar))
			  0))
	   (view-width (max 0 (- (clim3:width zone) bar-width))))
      (setf (clim3-ext:hpos view) 0)
      (clim3-ext:impose-size view view-width height)
      (setf (clim3-ext:hpos bar) view-width)
      (clim3-ext:impose-size bar bar-width height))))

(clim3-ext:declare-changes-noted '(page page-view))

;;; Return a zone that shows ZONE, which needs the height HEIGHT.
(defun make-page (height zone)
  (let* ((view (make-instance 'page-view
		 :children (clim3:vframe height height nil zone)))
	 (bar (clim3-gadgets:vscrollbar view)))
    (make-instance 'page
      :needed-height height :page-view view :page-bar bar
      :children (list view bar))))
