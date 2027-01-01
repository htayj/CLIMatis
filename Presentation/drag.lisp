(cl:in-package #:clim3-presentation)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Dragging a presentation onto another one.
;;;
;;; A press that a drag translator is applicable for only does something when
;;; the button is released, or when the pointer has moved.  In the first case
;;; it is a click, and it does what it would have done without the drag
;;; translator.  In the second case, a zone that shows the object follows the
;;; pointer, and the presentation that would accept the object is highlighted.
;;;
;;; The zone is in a layer, so nothing else reacts to the pointer meanwhile.
;;; Everything is asked for again when the button is released, because the
;;; zones and the requests can have changed by then.

(defclass drag ()
  ((%gem :initarg :gem :reader clim3:gem)
   (%label :initarg :label :reader label)
   ;; The zone that is dragged.
   (%source :initarg :source :reader source)
   ;; A private destination must not turn into an ordinary request if the
   ;; source is removed or updated between press and release.
   (%private-requests :initarg :private-requests :initform nil :reader private-requests)
   ;; The press that has started the drag.
   (%event :initarg :event :reader event)
   ;; The root of the hierarchy that contains the source.
   (%root :initarg :root :reader root)
   ;; The layer that the source was in when the button was pressed, or NIL.
   (%source-layer :initarg :source-layer :reader source-layer)
   ;; Where the button was pressed.
   (%start :initarg :start :reader start)
   ;; True when the pointer has moved far enough.
   (%started-p :initform nil :accessor started-p)
   ;; The layer of the feedback and the floating zone in it, or NIL.
   (%layer :initform nil :accessor layer)
   (%floating :initform nil :accessor floating)
   ;; The presentation that is highlighted because it accepts the object, or
   ;; NIL.
   (%target :initform nil :accessor target)))

(defclass drag-layer (clim3-ext:layer)
  ((%drag :initarg :drag :reader drag)
   (%paper :initform (clim3:opaque nil) :reader drag-paper)
   (%frame :initform (clim3:opaque nil) :reader drag-frame)
   (%ink :initform (unless (eq clim3:*presentation-text-color* *default-presentation-text-color*)
                     clim3:*presentation-text-color*)
         :reader drag-ink)))

;;; A switch while dragging must not re-run the translator's feedback function.
(defmethod clim3-ext:refresh-rendition ((layer drag-layer))
  (setf (clim3:ink (drag-paper layer))
        (or (clim3:rendition-background-ink (clim3:find-rendition 'clim3:application-background))
            clim3:+white+)
        (clim3:ink (drag-frame layer))
        (or (drag-ink layer)
            (clim3:rendition-foreground-ink (clim3-ext:effective-rendition 'clim3:ordinary-text)))))

;;; Suspending the focus would dismiss the very picker being dragged in.
(defmethod clim3-layout::suspends-focus-p ((layer drag-layer))
  nil)

(defmethod clim3:cursor ((zone drag-layer))
  (if (null (target (drag zone))) :not-allowed :move))

;;; The distance that the pointer has to move.
(defparameter *drag-threshold* 4)

;;; Return a new zone that shows what is dragged.  Its frame tells it from
;;; what is behind it, which can have any color.
(defun make-feedback (layer translator)
  (let* ((drag (drag layer))
         (gem (clim3:gem drag))
         (content (if (feedback translator)
                      (funcall (feedback translator) gem)
                      (clim3:presentation-content (label drag) gem (default-view)))))
    (clim3-ext:refresh-rendition layer)
    (flet ((on-color (zone background)
             (setf (clim3:depth background) (1+ (clim3:depth zone)))
             (clim3:pile* zone background)))
      (on-color (clim3:border 1 (on-color content (drag-paper layer)))
                (drag-frame layer)))))

(defun requests-for-drag (drag)
  (let ((requests (requests-for-zone (source drag))))
    (when (or (null (private-requests drag)) (eq requests (private-requests drag)))
      requests)))

;;; Return the drag translators that the press is good for, best one first,
;;; as in the value of APPLICABLE-TRANSLATORS.
(defun drags-for-press (drag)
  (remove-if-not #'drag-p
		 (applicable-to (clim3:gem drag) (label drag)
				(requests-for-drag drag) (event drag))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; What accepts the object.

(defun enclosing-layer (zone)
  (loop for ancestor = zone then (clim3-ext:parent ancestor)
	while (clim3:zone-p ancestor)
	do (when (typep ancestor 'clim3-ext:layer)
	     (return ancestor))))

;;; Something that was dragged from a layer stays in that layer, also when
;;; the source is deleted meanwhile.  Nothing accepts it when the layer is
;;; gone.
(defun drag-container (drag)
  (let ((root (root drag))
	(layer (source-layer drag)))
    (cond ((not (typep root 'clim3:window))
	   (or layer root))
	  ((null layer)
	   (clim3:child root))
	  ((member layer (clim3-ext:layers root))
	   layer)
	  (t
	   nil))))

;;; Return the presentations at a position relative to the root, innermost one
;;; first, without the source.
(defun presentations-at (drag hpos vpos)
  (let ((container (drag-container drag))
	(presentations '()))
    (unless (null container)
      (multiple-value-bind (hpos vpos)
	  (if (eq container (root drag))
	      (values hpos vpos)
	      (values (- hpos (clim3:hpos container))
		      (- vpos (clim3:vpos container))))
	(clim3-ext:map-over-zones-at-position
	 (lambda (zone hpos vpos)
	   (declare (ignore hpos vpos))
	   (when (and (typep zone 'clim3:presentation)
		      (not (eq zone (source drag))))
	     (push zone presentations)))
	 container hpos vpos)))
    presentations))

;;; Return the presentation that a drop at a position is for, the translator,
;;; the request, and the object and the label to supply, or NIL.  An inner
;;; request comes first, then an inner presentation, and then the better
;;; translator.
(defun find-drop (drag hpos vpos)
  (let ((presentations (presentations-at drag hpos vpos))
	(drags (drags-for-press drag)))
    (dolist (context (requests-for-drag drag))
      (dolist (presentation presentations)
	(loop for (translator . its-context) in drags
	      do (when (eq its-context context)
		   (let ((result (translate-drop translator (clim3:gem drag)
						 presentation context)))
		     (unless (null result)
		       (return-from find-drop
			 (values presentation translator context
				 (first result) (second result)))))))))
    nil))

(defun change-target (drag presentation)
  (let ((old (target drag)))
    (unless (eq old presentation)
      (setf (target drag) nil)
      (unless (null old)
	(clim3-ext:with-scale-of (old)
	  (clim3:unhighlight old)))
      (unless (null presentation)
	(clim3-ext:with-scale-of (presentation)
	  (clim3:highlight presentation))
	(setf (target drag) presentation)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The course of a drag.

;;; The feedback is below the pointer, so that the user sees what is there.
(defun feedback-anchor (hpos vpos)
  (list (+ hpos 8) vpos 1 16))

(defun follow-drag (drag hpos vpos)
  (unless (null (floating drag))
    (clim3-ext:move-floating (floating drag) (feedback-anchor hpos vpos)))
  (let ((drop (multiple-value-list (find-drop drag hpos vpos))))
    (destructuring-bind (presentation &optional translator context object label)
	drop
      (unless (null (layer drag))
	(change-target drag presentation))
      (note-drop-text (document-drop (clim3:gem drag) (label drag)
				     presentation translator context
				     object label)))))

(defun finish-drag (drag hpos vpos)
  (change-target drag nil)
  (note-drop-text nil)
  (unless (null (layer drag))
    (clim3-ext:remove-layer (root drag) (shiftf (layer drag) nil)))
  (unless (null hpos)
    (multiple-value-bind (presentation translator context object label)
	(find-drop drag hpos vpos)
      (cond ((null presentation)
	     nil)
	    ((action-p translator)
	     (let ((*supply-source* (supply-source (source drag))))
	       (funcall (translator-function translator)
			(clim3:gem drag) (clim3:gem presentation))))
	    (t
	     (supply-to context object label
			(event-gesture (event drag) translator)))))))

;;; The client code that makes the feedback can take the pointer away, for
;;; instance by closing the window.  Then the drag is over.
(defun pointer-kept-p (drag)
  (eq (clim3:captured-zone (clim3-ext:client (root drag))) (source drag)))

;;; The root can only have a layer if it is a window.  Otherwise there is
;;; nothing that follows the pointer, and the port still highlights what the
;;; pointer is on, so the drag does not.
(defun start-dragging (drag hpos vpos)
  (let ((drags (drags-for-press drag))
	(root (root drag)))
    (setf (started-p drag) t)
    (unless (null drags)
      (when (typep root 'clim3:window)
	(let* ((layer (make-instance 'drag-layer :drag drag))
	       (feedback (make-feedback layer (car (first drags)))))
	  (unless (pointer-kept-p drag)
	    (return-from start-dragging))
	  (setf (floating drag)
		(clim3-ext:float-zone layer feedback
				      :anchor (feedback-anchor hpos vpos)))
	  (clim3-ext:add-layer root layer)
	  (setf (layer drag) layer)))
      (let ((zone (or (layer drag) (source drag)))
	    (port (clim3-ext:client root)))
	(clim3:track-pointer zone
	  :relative-to root
	  :motion (lambda (hpos vpos) (follow-drag drag hpos vpos))
	  :end (lambda (hpos vpos) (finish-drag drag hpos vpos)))
	;; What is behind the layer is not highlighted by the port any more.
	;; Zones are told about that, and they can end the drag.
	(clim3-ext:refresh-pointer port)
	(when (eq (clim3:captured-zone port) zone)
	  (follow-drag drag hpos vpos))))))

(defun far-enough-p (drag hpos vpos)
  (destructuring-bind (start-hpos . start-vpos) (start drag)
    (or (> (abs (- hpos start-hpos)) *drag-threshold*)
	(> (abs (- vpos start-vpos)) *drag-threshold*))))

(defun click-on-source (drag)
  (perform-best (remove-if #'drag-p
			   (applicable-to (clim3:gem drag) (label drag)
					  (requests-for-drag drag) (event drag)))
		(source drag) (event drag)))

;;; EVENT is a press on PRESENTATION.  Wait for what comes next.
(defun prepare-drag (presentation event)
  (let ((root (clim3-ext:root-zone presentation))
	(requests (requests-for-zone presentation)))
    (multiple-value-bind (hpos vpos) (clim3:event-position event root)
      (let ((drag (make-instance 'drag
		    :gem (clim3:gem presentation)
		    :label (clim3:presentation-label presentation)
		    :source presentation :event event
		    :private-requests (unless (eq requests clim3-ext:*input-context*)
					requests)
		    :source-layer (enclosing-layer presentation)
		    :root root :start (cons hpos vpos))))
	(clim3:track-pointer presentation
	  :relative-to root
	  :motion (lambda (hpos vpos)
		    (when (far-enough-p drag hpos vpos)
		      (start-dragging drag hpos vpos)))
	  ;; This is also called when the layer captures the pointer.
	  :end (lambda (hpos vpos)
		 (cond ((or (null hpos) (started-p drag))
			nil)
		       ((far-enough-p drag hpos vpos)
			(finish-drag drag hpos vpos))
		       (t
			(click-on-source drag)))))))))
