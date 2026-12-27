(cl:in-package #:clim3-presentation)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class PRESENTED-LINE.
;;;
;;; A presentation that is a line of text itself, so that it is only one
;;; zone.  It shows a color behind the text while it is highlighted.

(defclass clim3-ext:presented-line (clim3-text:line clim3:presentation)
  ((%highlighted-p :initform nil :accessor highlighted-p)))

(defmethod clim3-ext:slot-roles append ((zone clim3-ext:presented-line))
  '((%highlighted-p :derived)))

(defmethod clim3:highlight ((zone clim3-ext:presented-line))
  (setf (highlighted-p zone) t)
  (clim3-ext:note-changed zone))

(defmethod clim3:unhighlight ((zone clim3-ext:presented-line))
  (setf (highlighted-p zone) nil)
  (clim3-ext:note-changed zone))

(defmethod clim3-ext:appearance ((zone clim3-ext:presented-line))
  (cons (if (highlighted-p zone)
	    clim3:*presentation-highlight-color*
	    nil)
	(call-next-method)))

(defmethod clim3-ext:looks-the-same-anywhere-p
    ((zone clim3-ext:presented-line))
  :clipped)

(defmethod clim3-ext:paint ((zone clim3-ext:presented-line))
  (when (highlighted-p zone)
    (clim3:paint-rectangle clim3:*presentation-highlight-color*))
  (call-next-method))

(clim3-ext:declare-changes-noted
 '(clim3-ext:presented-line)
 :variables '(clim3:*presentation-highlight-color*)
 :any-function-p t)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Macro WITH-OUTPUT-AS-PRESENTATION.

;;; Call THUNK, and insert what it writes to STREAM at the cursor as one
;;; presentation of OBJECT with the label TYPE.  Return the presentation.
;;; Nothing is inserted if control is transferred out of this function.
(defun clim3-ext:call-with-output-as-presentation (stream object type thunk)
  (let* ((type (clim3:ptype (or type (clim3:ptype-of object))))
	 (zone (clim3-text::collect-output
		stream thunk
		:line-class 'clim3-ext:presented-line
		:line-initargs (list :gem object :type type))))
    (clim3:with-output-as-zone
	(stream (if (typep zone 'clim3-ext:presented-line)
		    zone
		    (make-instance 'clim3:standard-presentation
		      :gem object :type type :content zone))))))

;;; The output of BODY becomes a presentation of OBJECT.  In a paragraph it
;;; is never broken, and it counts as one character.
(defmacro clim3:with-output-as-presentation
    ((stream object &key type) &body body)
  `(clim3-ext:call-with-output-as-presentation
    ,stream ,object ,type (lambda () ,@body)))
