(cl:in-package #:clim3-application)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Which window to use.

(defun connected-window-p (zone)
  (and (typep zone 'clim3:window)
       (not (null clim3:*port*))
       (eq (clim3-ext:parent zone) clim3:*port*)))

;;; Return the layer that gets all input, or NIL if there is none.
(defun input-layer ()
  (if (null clim3:*port*)
      nil
      (first (clim3-ext:layers clim3:*port*))))

;;; Return the window of APPLICATION to use when the client does not say
;;; which one, or NIL if there is none.  While LAYER gets all input, it is
;;; the window with that layer.  Otherwise, it is the one that has the
;;; keyboard, or else the one that the pointer is in, or the main window.
(defun current-window (application &optional (layer (input-layer)))
  (let* ((port clim3:*port*)
	 (pointer-window (if (null port) nil (clim3-ext:pointer-window port)))
	 (windows (remove-if-not #'connected-window-p
				 (if (and (typep application
						 'clim3:standard-application)
					  (not (null (windows application))))
				     (windows application)
				     (list pointer-window)))))
    (cond ((not (null layer))
	   (clim3-ext:parent layer))
	  ((find-if (lambda (window) (clim3-ext:window-focused-p port window))
		    windows))
	  ((find pointer-window windows :test #'eq))
	  (t
	   (first (last windows))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class TYPEOUT.
;;;
;;; A typeout shows output on top of a window, from the top edge down, and
;;; it is as high as the output.  It takes no space in the window, and it
;;; goes away with the next input:
;;;
;;;   - The press of a key does what it always does.  Only the space bar and
;;;     the gesture :ABORT do nothing else.
;;;   - The press of a button outside the typeout does what it always does,
;;;     too, and so does one on something in the output.  Anywhere else in
;;;     the typeout, it does nothing else.
;;;
;;; Keys that scroll the output, and the wheel, leave it there.  When there
;;; is more to see, the space bar scrolls.
;;;
;;; While an object is asked for, the output is there to help the user
;;; answer, so it stays until that is over, unless the user presses a button
;;; where there is nothing in it.  Then it goes away if there has been any
;;; input for it, if the object was asked for in the same window, or if there
;;; was no output before the object was asked for.
;;;
;;; The text of the output can be marked with the pointer.  A drag that marks
;;; something is no reason for the output to go away, and neither is the key
;;; that copies what is marked.

(defclass typeout (listed-pane clim3-gadgets:transient-zone)
  (;; NIL if it shows something else.
   (%transcript :initform nil :accessor transcript)
   ;; True if it goes away as soon as the user has let go of what is in it.
   ;; If it is :MARKING, then it stays if something is marked by then.
   (%spent-p :initform nil :accessor spent-p)
   ;; True if it goes away as soon as no object is asked for.
   (%due-p :initform nil :accessor due-p)
   ;; Either NIL, or what the output is there for as long as BEING-ASKED-P is
   ;; true for it.
   (%asker :initform nil :initarg :asker :accessor asker)))

;;; Return true if the user is typing for ASKER right now.
(defgeneric being-asked-p (asker))

(defmethod being-asked-p ((asker null))
  nil)

;;; It is never shown again, so the zones in the output can be used again.
(defun hide-typeout (typeout)
  (clim3-gadgets:hide-edge-zone typeout)
  (unless (null (transcript typeout))
    (clim3-ext:clear-sink (transcript typeout))))

(defmethod clim3-gadgets:note-window-closed ((typeout typeout) port)
  (declare (ignore port))
  (hide-typeout typeout))

(defun shown-p (typeout)
  (not (null (clim3-ext:parent typeout))))

(defun shown-typeouts (port)
  (remove-if-not (lambda (pane) (typep pane 'typeout)) (listed-panes port)))

(defparameter *typeout-margin* 8)

;;; This never has the focus, because the next key is not for the output, and
;;; what has the focus must still have it when the output has gone away.
(defclass typeout-output (clim3-gadgets::output-surface) ())

(defmethod clim3:accepts-focus-p ((surface typeout-output))
  nil)

(defun output-surface-of (typeout)
  (clim3-ext:parent (transcript typeout)))

;;; BELOW is a zone to show below the text, or NIL.  With an ANCHOR, which is a
;;; zone in WINDOW, the typeout does not cover that.
(defun show-typeout (window &key below anchor asker)
  (let* ((transcript (clim3:transcript
		      :style (clim3-gadgets:gadget-text-style
			      clim3-gadgets:*theme*)
		      :color (clim3-gadgets:gadget-text-color
			      clim3-gadgets:*theme*)
		      :wrap t))
	 (output (clim3-gadgets::make-output-surface transcript
						     'typeout-output))
	 (typeout (clim3-gadgets:show-edge-zone
		   window
		   (clim3:border *typeout-margin*
				 (edge-column
				  (if (null below)
				      output
				      (clim3:vbox* output below))
				  :anchored-p (not (null anchor))))
		   (if (null anchor) :top :clear)
		   'typeout
		   :anchor anchor)))
    (setf (transcript typeout) transcript)
    (setf (due-p typeout) (object-asked-for-p))
    (setf (asker typeout) asker)
    typeout))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Going away.

(defun zone-inside-p (zone container)
  (loop for ancestor = zone then (clim3-ext:parent ancestor)
	while (clim3:zone-p ancestor)
	  thereis (eq ancestor container)))

;;; What is in the output can still be needed after the press, for instance
;;; when it is dragged.
(defun hide-spent-typeout (typeout port)
  (let ((captured (clim3:captured-zone port)))
    (cond ((or (null (spent-p typeout))
	       (and (not (null captured)) (zone-inside-p captured typeout)))
	   nil)
	  ((and (eq (spent-p typeout) :marking) (output-text-marked-p typeout))
	   (setf (spent-p typeout) nil))
	  (t
	   (hide-typeout typeout)))))

(defun output-text-marked-p (typeout)
  (and (shown-p typeout)
       (clim3-gadgets::output-marked-p (output-surface-of typeout))))

(defun marking-p (typeout)
  (clim3-gadgets::output-drag-p
   (clim3-gadgets::output-tracking (output-surface-of typeout))))

(defun hide-typeout-later (typeout &optional (reason t))
  (let ((port (clim3-ext:client typeout)))
    (setf (spent-p typeout) reason)
    (clim3-ext:post-event
     port (list :call nil (lambda () (hide-spent-typeout typeout port))))))

(defun argument-context-p (context)
  (not (or (clim3-ext:part-request-p context)
	   (typep (clim3:input-context-type context) 'clim3:command-type))))

;;; Return true if the user is being asked for something else than an action.
(defun object-asked-for-p ()
  (let ((request (clim3-ext:current-request)))
    (and (not (null request)) (argument-context-p request))))

;;; Return true if the user is being asked for something else than an action,
;;; or is typing into something in the output.
(defun input-expected-p (typeout)
  (let ((focused (clim3:focused-zone (clim3-ext:root-zone typeout))))
    (or (object-asked-for-p)
	(being-asked-p (asker typeout))
	(and (not (null focused)) (zone-inside-p focused typeout)))))

;;; This function is called for input that would make the output go away if
;;; there were no input expected.
(defun note-input (typeout)
  (when (object-asked-for-p)
    (setf (due-p typeout) t)))

(defun output-viewport (typeout)
  (clim3-gadgets:viewport (clim3-gadgets::scroll-of typeout)))

;;; Return true if there was something to scroll.
(defun scroll-output (typeout keystroke)
  (let* ((viewport (output-viewport typeout))
	 (position (clim3-ext:scroll-position viewport :vertical))
	 (limit (clim3-ext:scroll-limit viewport :vertical)))
    (flet ((scroll (unit count)
	     (clim3:scroll-by-units viewport :vertical unit count)))
      (cond ((not (plusp limit))
	     nil)
	    ((equal keystroke '(:page-up)) (scroll :page -1) t)
	    ((equal keystroke '(:page-down)) (scroll :page 1) t)
	    ((input-expected-p typeout) nil)
	    ((equal keystroke '(:up)) (scroll :line -1) t)
	    ((equal keystroke '(:down)) (scroll :line 1) t)
	    ((equal keystroke '(:home)) (clim3:scroll-to viewport nil 0) t)
	    ((equal keystroke '(:end)) (clim3:scroll-to viewport nil limit) t)
	    ((and (equal keystroke '(#\Space)) (< position limit))
	     (scroll :page 1)
	     t)))))

;;; Return true if there is no more to KEYSTROKE than that the output goes
;;; away.
(defun hide-for-keystroke (typeout keystroke abort-p)
  (cond ((scroll-output typeout keystroke)
	 t)
	((input-expected-p typeout)
	 (note-input typeout)
	 nil)
	(t
	 (hide-typeout typeout)
	 (or abort-p (equal keystroke '(#\Space))))))

;;; Return true if EVENT is the key that copies what is marked in the output.
(defun copies-output-p (typeout event)
  (and (clim3:event-matches-p event :copy) (output-text-marked-p typeout)))

;;; A key that is held down has often been pressed before the output was
;;; there.
(defmethod clim3-ext:preview-event
    ((typeout typeout) (event clim3:key-press-event))
  (let ((keystroke (clim3:event-keystroke event)))
    (cond ((or (null keystroke) (copies-output-p typeout event))
	   nil)
	  ((and (clim3:event-repeat-p event) (not (input-expected-p typeout)))
	   (scroll-output typeout keystroke)
	   t)
	  (t
	   (hide-for-keystroke typeout keystroke
			       (clim3:event-matches-p event :abort))))))

(defmethod clim3-ext:preview-event
    ((typeout typeout) (event clim3:text-input-event))
  (let ((keystroke (if (string= (clim3:event-text event) " ")
		       '(#\Space)
		       '())))
    (cond ((and (clim3:event-repeat-p event) (not (input-expected-p typeout)))
	   (scroll-output typeout keystroke)
	   t)
	  (t
	   (hide-for-keystroke typeout keystroke nil)))))

(defmethod clim3-ext:preview-event
    ((typeout typeout) (event clim3:button-press-event))
  (let ((floating (clim3-ext:floating-at-p (clim3-ext:parent typeout) event)))
    (cond ((input-expected-p typeout)
	   (when (or (null floating)
		     (and (eq floating typeout) (in-output-p typeout event)))
	     (note-input typeout)))
	  ((null floating)
	   (hide-typeout typeout))
	  ((and (eq floating typeout) (in-output-p typeout event))
	   (hide-typeout-later typeout)))
    nil))

;;; The strips above and below the output scroll it.
(defun in-output-p (typeout event)
  (let ((viewport (output-viewport typeout)))
    (< -1
       (nth-value 1 (clim3:event-position event viewport))
       (clim3:height viewport))))

(defmethod clim3-ext:preview-event
    ((typeout typeout) (event clim3:button-release-event))
  (cond ((marking-p typeout) (hide-typeout-later typeout :marking))
	((spent-p typeout) (hide-typeout-later typeout)))
  nil)

(defmethod clim3-ext:accepts-press-p ((typeout typeout) event)
  (declare (ignore event))
  t)

(defmethod clim3:handle-event
    ((typeout typeout) (event clim3:button-press-event))
  (hide-typeout typeout)
  t)

;;; This function is called when what was asked for in WINDOW has been
;;; answered or given up.
(defun note-request-over (window &optional (outer (rest clim3-ext:*input-context*)))
  (unless (null clim3:*port*)
    (let ((over-p (and (notany #'argument-context-p outer)
		       (loop for (application . requests) in *requests-behind-modal-zones*
			     never (and (eq application (current-application))
					(some #'argument-context-p requests))))))
      (loop for typeout in (shown-typeouts clim3:*port*)
	    do (when (eq (clim3-ext:root-zone typeout) window)
		 (setf (due-p typeout) t))
	       (when (and over-p (due-p typeout))
		 (hide-typeout typeout))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class TYPEOUT-SINK.
;;;
;;; This is the sink of the stream that WITH-TYPEOUT makes.  There is no
;;; typeout before there is any output.  When there is more output after the
;;; user has dismissed the typeout, there is a new one.

(defclass typeout-sink ()
  ((%window :initarg :window :reader sink-window)
   ;; The typeout that got the most recent output, or NIL.
   (%typeout :initform nil :accessor typeout)
   ;; The typeouts that were not there before.
   (%own-typeouts :initform '() :accessor own-typeouts)
   ;; This is here because a typeout only exists when there is output.
   (%line-format :initform nil :accessor clim3-ext:sink-line-format)))

(defun usable-typeout-p (typeout window)
  (and (shown-p typeout)
       (not (spent-p typeout))
       (eq (clim3-ext:root-zone typeout) window)))

(defun ensure-typeout (sink)
  (let ((window (sink-window sink))
	(typeout (typeout sink)))
    (cond ((and (not (null typeout)) (usable-typeout-p typeout window))
	   typeout)
	  (t
	   (setf (typeout sink)
		 (or (find-if (lambda (typeout)
				(usable-typeout-p typeout window))
			      (shown-typeouts clim3:*port*))
		     (let ((new (show-typeout window)))
		       (push new (own-typeouts sink))
		       new)))))))

;;; Return the transcript for the next output.  Nobody sees the output for a
;;; window that has been closed.
(defun output-transcript (sink)
  (let ((transcript (if (connected-window-p (sink-window sink))
			(transcript (ensure-typeout sink))
			(clim3:transcript))))
    (setf (clim3-ext:sink-line-format transcript)
	  (clim3-ext:sink-line-format sink))
    transcript))

;;; Return the transcript that has the output so far, or NIL.
(defun current-transcript (sink)
  (let ((typeout (typeout sink)))
    (if (or (null typeout) (not (usable-typeout-p typeout (sink-window sink))))
	nil
	(transcript typeout))))

(defmethod clim3-ext:sink-defaults ((sink typeout-sink))
  (values (clim3:merge-text-styles
	   (clim3-gadgets:gadget-text-style clim3-gadgets:*theme*))
	  (clim3-gadgets:gadget-text-color clim3-gadgets:*theme*)))

(defmethod clim3-ext:append-text
    ((sink typeout-sink) string start end style color)
  (when (< start end)
    (clim3-ext:append-text (output-transcript sink)
			   string start end style color)))

(defmethod clim3-ext:append-zone ((sink typeout-sink) zone)
  (clim3-ext:append-zone (output-transcript sink) zone))

(defmethod clim3-ext:append-block ((sink typeout-sink) zone)
  (clim3-ext:append-block (output-transcript sink) zone))

(defmethod clim3-ext:append-tab ((sink typeout-sink) position)
  (clim3-ext:append-tab (output-transcript sink) position))

(defmethod clim3-ext:end-line ((sink typeout-sink))
  (clim3-ext:end-line (output-transcript sink)))

(defmethod clim3-ext:sink-column ((sink typeout-sink))
  (let ((transcript (current-transcript sink)))
    (if (null transcript)
	0
	(clim3-ext:sink-column transcript))))

(defmethod clim3-ext:sink-start-line-p ((sink typeout-sink))
  (let ((transcript (current-transcript sink)))
    (or (null transcript)
	(clim3-ext:sink-start-line-p transcript))))

(defmethod clim3-ext:clear-sink ((sink typeout-sink))
  (let ((typeout (typeout sink)))
    (unless (null typeout)
      (hide-typeout typeout))))

(defun call-with-typeout (thunk &key window)
  (let ((window (if (null window)
		    (current-window
		     (if (boundp 'clim3:*application*)
			 clim3:*application*
			 nil))
		    (clim3-ext:root-zone window)))
	(completed-p nil))
    (unless (connected-window-p window)
      (error "Nothing can be shown on top of ~s, which is not an instance of ~
	      CLIM3:WINDOW that is connected to the current port."
	     window))
    (let ((sink (make-instance 'typeout-sink :window window)))
      (unwind-protect
	   (multiple-value-prog1
	       (funcall thunk (clim3:make-text-output-stream sink))
	     (setf completed-p t))
	(unless completed-p
	  (mapc #'hide-typeout
		(remove-if-not #'shown-p (own-typeouts sink))))))))

;;; Execute BODY with STREAM bound to a stream that shows its output on top
;;; of WINDOW, and return what BODY returns.  The output stays there until
;;; the next input of the user.  See the class TYPEOUT.
;;;
;;; If control is transferred out of BODY, the output goes away at once,
;;; except for what has been added to the output of somebody else.  That
;;; stays, together with the rest.
;;;
;;; WINDOW is a window or any zone in it.  By default, it is the one that
;;; the user is typing in.
(defmacro clim3:with-typeout ((stream &key window) &body body)
  `(call-with-typeout (lambda (,stream) ,@body) :window ,window))
