(cl:in-package #:clim3-presentation)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; What the pointer is on.

(defclass pointer-state ()
  (;; The zone that is highlighted, or NIL.
   (%pointed-zone :initform nil :accessor pointed-zone)
   ;; The gestures that are left for that zone, or for the blank area.
   ;; See PRESS-GESTURES.
   (%gestures :initform (clim3-ext:press-gestures) :accessor gestures)
   ;; While something is dragged, a string that says what a drop would do.
   (%drop-text :initform nil :accessor drop-text)
   ;; What the documentation was computed from, and the documentation that
   ;; the application has been told about.
   (%key :initform '() :accessor key)
   (%entries :initform '() :accessor entries)
   (%shown-prompt :initform nil :accessor shown-prompt)
   ;; True if that documentation is about keys and not about buttons.
   (%shown-keys-p :initform nil :accessor shown-keys-p)
   ;; Weak pointers to the zones that show the documentation, and how many
   ;; there can be before somebody looks which ones are still needed.
   (%panes :initform '() :accessor panes)
   (%pane-limit :initform 16 :accessor pane-limit)))

;;; The state when there is no port.
(defvar *state-without-port* nil)

(defun state-of-port (port)
  (if (null port)
      (or *state-without-port*
	  (setf *state-without-port* (make-instance 'pointer-state)))
      (or (clim3-port:pointer-state port)
	  (setf (clim3-port:pointer-state port)
		(make-instance 'pointer-state)))))

(defun pointer-state ()
  (state-of-port clim3:*port*))

;;; Return the presentation that a gesture is for right now, or NIL if
;;; there is none.
(defun current-presentation (state)
  (let ((zone (pointed-zone state)))
    (cond ((null zone) *blank-area*)
	  ((typep zone 'clim3:presentation) zone)
	  (t nil))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The documentation.

;;; The documentation is a line of text, so a large object is abbreviated.
;;; FUNCTION is called with a stream that it writes the text of the object to.
(defun write-abbreviated (function stream)
  (let* ((*print-length* 5)
	 (*print-level* 3)
	 (*print-lines* 1)
	 (string (with-output-to-string (text) (funcall function text))))
    (write-string (substitute #\Space #\Newline
			      (if (> (length string) 60)
				  (concatenate
				   'string (subseq string 0 57) "...")
				  string))
		  stream)))

(defun document-object (object label stream)
  (write-abbreviated
   (lambda (text)
     (write-string (display-text label object (default-view)) text))
   stream))

(defun document-translator (translator presentation context)
  (let ((documentation (translator-documentation translator))
	(gem (clim3:gem presentation)))
    (cond ((stringp documentation)
	   documentation)
	  ((not (null documentation))
	   (with-output-to-string (stream)
	     (funcall documentation gem stream)))
	  ((action-p translator)
	   (default-choice-name (clim3:translator-name translator)))
	  ((typep translator 'clim3:drag-translator)
	   (with-output-to-string (stream)
	     (write-string "Drag " stream)
	     (document-object gem (clim3:presentation-label presentation)
			      stream)))
	  (t
	   (apply #'document-result
		  (translate translator gem
			     (clim3:presentation-label presentation)
			     context))))))

;;; Write what to say about supplying OBJECT, which has the presentation
;;; type LABEL.  A command says what it does.
(defgeneric document-supply (label object stream))

(defmethod document-supply (label object stream)
  (write-string "Use " stream)
  (document-object object label stream))

(defun document-result (object label)
  (with-output-to-string (stream)
    (document-supply label object stream)))

;;; Return what to say about dropping GEM onto PRESENTATION, which can be NIL.
;;; The other arguments are the values of FIND-DROP.
(defun document-drop (gem gem-label
		      presentation translator context object label)
  (declare (ignore context))
  (if (null presentation)
      (with-output-to-string (stream)
	(write-string "Nothing accepts " stream)
	(document-object gem gem-label stream)
	(write-string " here" stream))
      (let ((documentation (drop-documentation translator)))
	(cond ((stringp documentation)
	       documentation)
	      ((not (null documentation))
	       (with-output-to-string (stream)
		 (funcall documentation
			  gem (clim3:gem presentation) stream)))
	      ((action-p translator)
	       (default-choice-name (clim3:translator-name translator)))
	      (t
	       (document-result object label))))))

;;; Return a list with an element (NAME TRANSLATOR . CONTEXT) for each
;;; gesture in GESTURES that does something, where the translator is the
;;; one that is used when the user makes the gesture.  The name T stands
;;; for the remaining gestures if there is a translator for any gesture.
(defun best-by-gesture (applicable gestures)
  (loop for name in (remove-duplicates
		     (loop for (translator) in applicable
			   collect (clim3:translator-gesture translator))
		     :from-end t)
	for event = (cdr (assoc name gestures :test #'eq))
	for best = (cond ((not (null event))
			  (find-if (lambda (translator)
				     (translator-matches-p translator event))
				   applicable :key #'car))
			 ((eq name t)
			  (find t applicable
				:key (lambda (entry)
				       (clim3:translator-gesture
					(car entry)))
				:test #'eq))
			 (t nil))
	unless (null best)
	  collect (cons name best)))

;;; Return the ways in which one of GESTURES does something.
(defun applicable-now (presentation gestures)
  (if (or (null presentation) (null gestures))
      '()
      (clim3:applicable-translators
       presentation (requests-for-zone presentation))))

;;; Pressing a button can be the start of a click and that of a drag.  Return
;;; the best translator of the other kind for the same press, or NIL.
(defun other-kind (entry applicable gestures)
  (destructuring-bind (name . best) entry
    (let ((event (cdr (assoc name gestures :test #'eq))))
      (if (null event)
	  nil
	  (find-if (lambda (other)
		     (and (not (eq (drag-p other) (drag-p best)))
			  (translator-matches-p (car other) event)))
		   applicable)))))

(defun compute-entries (presentation applicable gestures)
  (loop with note = (nth-value 1 (clim3-input::reserved-gestures presentation))
	for entry in (best-by-gesture applicable gestures)
	for first-p = t then nil
	for (name . best) = entry
	for other = (other-kind entry applicable gestures)
	collect (list name
		      (format nil "~{~a~^; ~}~@[; ~a~]"
			      (loop for (translator . context)
				      in (cons best (if (null other)
							'()
							(list other)))
				    collect (document-translator
					     translator presentation context))
			      (and first-p note))
		      (car best))))

(defun compute-documentation (presentation applicable gestures
			      &optional drop-text)
  (cond ((not (null drop-text))
	 drop-text)
	((compute-entries presentation applicable gestures))
	(t
	 (clim3:current-prompt))))

;;; Return the prompt of the innermost request, which is a string or NIL.
(defun clim3:current-prompt ()
  (if (null clim3-ext:*input-context*)
      nil
      (clim3:input-context-prompt (first clim3-ext:*input-context*))))

;;; Return a list with an element (GESTURE STRING TRANSLATOR) for each
;;; gesture that does something to the highlighted presentation, or to the
;;; blank area if none is highlighted.  If there is no such gesture,
;;; return the prompt of the innermost request, which is a string or NIL.
;;; While a presentation is dragged, return a string about the drop.
(defun clim3:pointer-documentation ()
  (let* ((state (pointer-state))
	 (presentation (current-presentation state))
	 (gestures (gestures state)))
    (compute-documentation presentation
			   (applicable-now presentation gestures)
			   gestures (drop-text state))))

;;; Return a list of elements (GESTURE . EVENT) for the gestures that the
;;; documentation is about.  The events are presses of buttons, or of keys if
;;; the presentation is the target of the keys.
(defun clim3-ext:documented-gestures ()
  (gestures (pointer-state)))

(defun keys-p (gestures)
  (typep (cdr (first gestures)) 'clim3:key-event))

;;; This function is called when what POINTER-DOCUMENTATION or
;;; CURRENT-PROMPT returns is no longer the same.  It can modify the zones.
(defgeneric clim3:note-pointer-documentation (application view entries))

(defmethod clim3:note-pointer-documentation (application view entries)
  (declare (ignore application view entries))
  nil)

;;; This function is called when the requests of APPLICATION, or of one that
;;; is around it, are no longer the same.  It can modify the zones.
(defgeneric note-requests (application))

(defmethod note-requests (application)
  (declare (ignore application))
  nil)

;;; This function is called whenever the zones are displayed, and when there
;;; is a new request.  ENTRIES is what POINTER-DOCUMENTATION returns.  It can
;;; modify the zones, but only if something has changed.
(defgeneric note-display (application entries))

(defmethod note-display (application entries)
  (declare (ignore application entries))
  nil)

;;; The arguments are lists that UPDATE-DOCUMENTATION has made.
(defun same-requests-p (key old-key)
  (and (eq (first key) (first old-key))
       (eq (third key) (third old-key))
       (eq (fourth key) (fourth old-key))))

;;; The key can keep both the current application and those around it.
;;; When one exits, compute the documentation anew on the next display.
;;; Keep the pointer and the list of panes of any remaining windows.
(defun forget-documentation (port)
  (let ((state (clim3-port:pointer-state port)))
    (unless (null state)
      (setf (key state) '()
	    (entries state) '()
	    (shown-prompt state) nil
	    (shown-keys-p state) nil))))

;;; Tell the application if the documentation has changed.  This function
;;; is called whenever the zones are displayed, so it only computes the
;;; texts if the reason for them has changed.
(defun update-documentation (state)
  (when (boundp 'clim3:*application*)
    (let* ((application (symbol-value 'clim3:*application*))
	   (view (clim3:current-view application))
	   (presentation (current-presentation state))
	   (gestures (gestures state))
	   (applicable (applicable-now presentation gestures))
	   (key (list* application view (first clim3-ext:*input-context*)
		       *other-requests* (drop-text state) presentation
		       (if (null presentation) nil (clim3:gem presentation))
		       (length gestures)
		       (append (mapcar #'car gestures)
			       (loop for (translator . context) in applicable
				     collect translator
				     collect context)))))
      (unless (and (= (length key) (length (key state)))
		   (every #'eql key (key state)))
	(let ((entries (compute-documentation
			presentation applicable gestures (drop-text state)))
	      (prompt (clim3:current-prompt))
	      (keys-p (keys-p gestures))
	      (same-view-p (and (eq application (first (key state)))
				(eq view (second (key state)))))
	      (same-requests-p (and (not (null (key state)))
				    (same-requests-p key (key state)))))
	  (setf (key state) key)
	  (unless (and same-view-p
		       (equal entries (entries state))
		       (equal prompt (shown-prompt state))
		       (eq keys-p (shown-keys-p state)))
	    (setf (entries state) entries)
	    (setf (shown-prompt state) prompt)
	    (setf (shown-keys-p state) keys-p)
	    (clim3:note-pointer-documentation application view entries))
	  (unless same-requests-p
	    (note-requests application))))
      (note-display application (entries state)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; When to compute the documentation.

;;; The port calls this function for each window.  The pointer is in at
;;; most one of them, and that is the one that counts.  When it is in
;;; none, we wait until the zone is unhighlighted.
(defmethod clim3-ext:note-sensitive-zone :after (zones zone gestures)
  (let ((state (pointer-state)))
    ;; Without a port, nobody would tell us that the zone is gone.
    (unless (or (null zones) (null clim3:*port*))
      (setf (pointed-zone state) zone)
      (setf (gestures state) gestures))
    (when (or (not (null zones)) (null (pointed-zone state)))
      (update-documentation state))))

;;; TEXT is NIL when nothing is dragged any more.
(defun note-drop-text (text)
  (let ((state (pointer-state)))
    (unless (equal text (drop-text state))
      (setf (drop-text state) text)
      (update-documentation state))))

(defun forget-pointed-zone (state)
  (setf (pointed-zone state) nil)
  (setf (gestures state) (clim3-ext:press-gestures)))

(defmethod clim3:unhighlight :after (zone)
  (let ((state (pointer-state)))
    (when (eq zone (pointed-zone state))
      (forget-pointed-zone state)
      (update-documentation state))))

(defun in-window-p (zone)
  (typep (clim3-ext:parent (clim3-ext:root-zone zone)) 'clim3:port))

;;; The prompt must be there when the display is updated for the first
;;; time after a request has been made.
(defmethod note-input-context ((context clim3:input-context))
  (let* ((state (pointer-state))
	 (zone (pointed-zone state)))
    (unless (or (null zone) (in-window-p zone))
      (forget-pointed-zone state))
    (update-documentation state)))
