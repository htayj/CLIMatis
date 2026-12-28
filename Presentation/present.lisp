(cl:in-package #:clim3-presentation)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class STANDARD-PRESENTATION.
;;;
;;; A presentation that shows a color behind its content while it is
;;; highlighted.

(defclass clim3:standard-presentation (clim3:pile clim3:presentation)
  ((%background :initform (clim3:wrap) :reader background)))

(defmethod initialize-instance :after
    ((zone clim3:standard-presentation) &key content)
  (let ((background (background zone)))
    (setf (clim3:depth background) 100)
    (setf (clim3:children zone)
	  (if (null content)
	      (list background)
	      (list content background)))))

(defmethod clim3-ext:slot-roles append ((zone clim3:standard-presentation))
  '((%background :derived)))

(defmethod clim3:highlight ((zone clim3:standard-presentation))
  (setf (clim3:children (background zone))
	(clim3:opaque clim3:*presentation-highlight-color*)))

(defmethod clim3:unhighlight ((zone clim3:standard-presentation))
  (setf (clim3:children (background zone)) '()))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Function PRESENT.

;;; Return a new zone that shows OBJECT as a member of TYPE.  A method for
;;; a class of application objects takes precedence over one for a type.
(defgeneric clim3:presentation-content (type object view)
  (:argument-precedence-order object type view))

(defmethod clim3:presentation-content (type object view)
  (clim3-text:text (display-text type object view)
		   clim3:*default-text-style*
		   clim3:*presentation-text-color*))

;;; Return a new presentation of OBJECT.  If STREAM is not NIL, then it is
;;; inserted at the cursor of that stream, and it consists of the text of
;;; the object in the style and the color of the stream.
(defun clim3:present
    (object &key (type (clim3:ptype-of object)) (view (default-view)) stream wrap)
  (let ((type (clim3:ptype type)))
    (if (null stream)
	(make-instance 'clim3:standard-presentation
	  :gem object :type type
	  :content (clim3:presentation-content type object view))
	(multiple-value-bind (text secret) (display-text type object view)
	  (if secret
	      (write-string text stream)
	      (clim3-ext:call-with-output-as-presentation
	       stream object type
	       (lambda () (write-string text stream)) :wrap wrap))))))
