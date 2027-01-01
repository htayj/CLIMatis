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

;;; The paragraph paints the text of this child among its own runs.  The
;;; rectangle around the bands can also contain unrelated text.
(defclass flowing-presentation (clim3-ext:presented-line clim3-text::inline-line) ())

(defmethod clim3:inside-p ((zone flowing-presentation))
  (if (clim3-text::inline-p zone)
      (lambda (hpos vpos)
	(let ((x (+ hpos (clim3:hpos zone)))
	      (y (+ vpos (clim3:vpos zone))))
	  (loop for (left top width height) in (clim3-text::bands zone)
		thereis (and (<= left x) (< x (+ left width))
			     (<= top y) (< y (+ top height))))))
      (call-next-method)))

(defmethod clim3-text::inline-feedback ((zone flowing-presentation))
  (when (highlighted-p zone) (highlight-appearance)))

(defmethod clim3-text::feedback-ink ((zone clim3-ext:presented-line))
  (or (and (highlighted-p zone) (highlight-foreground)) (call-next-method)))

(defun note-highlight (zone)
  (clim3-zone::mark-look-changed
   (if (clim3-text::inline-p zone) (clim3-ext:parent zone) zone)))

;;; A presentation of output that needs more than a line of text.
(defclass presented-block (clim3:standard-presentation) ())

(defmethod clim3:highlight ((zone clim3-ext:presented-line))
  (setf (highlighted-p zone) t)
  (note-highlight zone))

(defmethod clim3:unhighlight ((zone clim3-ext:presented-line))
  (setf (highlighted-p zone) nil)
  (note-highlight zone))

(defmethod clim3-ext:appearance ((zone clim3-ext:presented-line))
  (append (when (highlighted-p zone) (highlight-appearance)) (call-next-method)))

(defmethod clim3-ext:changes-noted-p ((zone clim3-ext:presented-line))
  (and (call-next-method)
       (or (not (highlighted-p zone))
           (every #'clim3-ext:object-noted-p (clim3-text::rendition-inks (highlight-value))))))

(defmethod clim3-ext:looks-the-same-anywhere-p
    ((zone clim3-ext:presented-line))
  :clipped)

(defmethod clim3-text::paint-feedback ((zone clim3-ext:presented-line))
  (when (highlighted-p zone)
    (if (clim3-text::inline-p zone)
        (loop for (x y width height) in (clim3-text::bands zone)
              do (clim3:with-area (x y width height) (paint-highlight width height)))
        (paint-highlight (clim3:width zone) (clim3:height zone)))))

(defmethod clim3-ext:paint ((zone clim3-ext:presented-line))
  (call-next-method))

(defmethod clim3-ext:paint ((zone flowing-presentation))
  (unless (clim3-text::inline-p zone) (call-next-method)))

(defmethod clim3-ext:appearance ((zone flowing-presentation))
  (unless (clim3-text::inline-p zone) (call-next-method)))

(clim3-ext:declare-changes-noted
 '(clim3-ext:presented-line flowing-presentation)
 :variables '(clim3:*presentation-highlight-color*)
 :any-function-p t)

;;; The text of a presentation counts like other text.
(defmethod clim3-text::columns-of ((zone clim3-ext:presented-line))
  (clim3-text::column zone))

(defmethod clim3-text::release-contents ((zone clim3-ext:presented-line))
  (clim3-text::remove-zones zone))

(defmethod clim3-ext:output-content ((zone presented-block))
  (find (background zone) (clim3:children zone) :test-not #'eq))

(defmethod clim3-text::release-contents ((zone presented-block))
  (clim3-text::remove-zones (clim3-ext:output-content zone)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Macro WITH-OUTPUT-AS-PRESENTATION.

;;; Call THUNK, and insert what it writes to STREAM at the cursor as one
;;; presentation of OBJECT with the label TYPE.  Return the presentation.
;;; Nothing is inserted if control is transferred out of this function.
(defun clim3-ext:call-with-output-as-presentation (stream object type thunk &key wrap)
  (let* ((type (clim3:ptype type))
	 (zone (clim3-text::collect-output
		stream thunk
		:line-class (if wrap 'flowing-presentation 'clim3-ext:presented-line)
		:line-initargs (list :gem object :type type))))
    (clim3:with-output-as-zone
	(stream (if (typep zone 'clim3-ext:presented-line)
		    zone
		    (make-instance 'presented-block
		      :gem object :type type :content zone))))))

;;; The output of BODY becomes a presentation of OBJECT.  With WRAP, a line
;;; of text can break in a paragraph.  On deletion, the zones in the output
;;; leave it, so that they can be used again.
(defmacro clim3:with-output-as-presentation
    ((stream object &key (type nil type-p) wrap) &body body)
  (let ((object-variable (gensym)))
    `(let ((,object-variable ,object))
       (clim3-ext:call-with-output-as-presentation
	,stream ,object-variable
	,(if type-p type `(clim3:ptype-of ,object-variable))
	(lambda () ,@body) :wrap ,wrap))))
