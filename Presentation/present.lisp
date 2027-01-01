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

;;; Resolve feedback separately from the retained runs. A large font or a
;;; baseline offset requested on a highlight must never move its target.
(defun highlight-value ()
  (let ((spec (clim3:find-rendition 'clim3:presentation-highlight)))
    (clim3-ext:effective-rendition
     spec nil nil
     (unless (or (clim3-ext:rendition-specified-p spec :background-ink)
                 (clim3:rendition-outline spec) (clim3:rendition-inverse-video spec))
       clim3:*presentation-highlight-color*))))

(defun highlight-foreground ()
  (let ((spec (clim3:find-rendition 'clim3:presentation-highlight)))
    (when (or (clim3:rendition-foreground-ink spec) (clim3:rendition-inverse-video spec))
      (clim3:rendition-foreground-ink (highlight-value)))))

(defun highlight-appearance ()
  (mapcar #'clim3-color:ink-appearance (clim3-text::rendition-inks (highlight-value))))

(defun paint-highlight (width height)
  (let* ((value (highlight-value)) (ink (clim3:rendition-foreground-ink value))
         (under (clim3:rendition-underline value)))
    (clim3-text::fill-band 0 0 width height (clim3:rendition-background-ink value))
    (clim3-text::paint-outline (clim3:rendition-outline value) ink width height)
    (clim3-text::paint-rule (clim3:rendition-overline value) ink 0 0 width)
    (clim3-text::paint-rule under ink 0 (- height (clim3-text::mark-extent under)) width)
    (clim3-text::paint-rule (clim3:rendition-strike-through value) ink 0 (floor height 2) width)))

(defclass highlight-surface (clim3:standard-zone clim3-ext:atomic-mixin)
  ()
  (:default-initargs :hsprawl (clim3-sprawl:sprawl 0 0 nil)
                     :vsprawl (clim3-sprawl:sprawl 0 0 nil)))

(defmethod clim3-ext:appearance ((zone highlight-surface))
  (cons (clim3::rendition-environment) (highlight-appearance)))

(defmethod clim3-ext:paint ((zone highlight-surface))
  (paint-highlight (clim3:width zone) (clim3:height zone)))

(defmethod clim3-text::feedback-ink ((zone clim3:standard-presentation))
  (or (and (clim3:children (background zone)) (highlight-foreground))
      (call-next-method)))

(defun note-highlight-ink (zone)
  (when (highlight-foreground)
    (labels ((note (child)
               (clim3-zone::mark-look-changed child)
               (clim3-ext:map-over-children #'note child)))
      (note zone))))

(defmethod clim3:highlight ((zone clim3:standard-presentation))
  (setf (clim3:children (background zone)) (make-instance 'highlight-surface))
  (note-highlight-ink zone))

(defmethod clim3:unhighlight ((zone clim3:standard-presentation))
  (setf (clim3:children (background zone)) nil)
  (note-highlight-ink zone))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Function PRESENT.

;;; Return a new zone that shows OBJECT as a member of TYPE.  A method for
;;; a class of application objects takes precedence over one for a type.
(defgeneric clim3:presentation-content (type object view)
  (:argument-precedence-order object type view))

(defmethod clim3:presentation-content (type object view)
  (clim3-text:text (display-text type object view) nil
                   (unless (eq clim3:*presentation-text-color* *default-presentation-text-color*)
                     clim3:*presentation-text-color*)))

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
