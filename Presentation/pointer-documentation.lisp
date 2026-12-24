(cl:in-package #:clim3-presentation)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; What the pointer is on.

(defclass pointer-state ()
  (;; The presentation that is highlighted, or NIL.
   (%live :initform nil :accessor live-presentation)
   ;; What the documentation was computed from, and the documentation that
   ;; the application has been told about.
   (%key :initform '() :accessor key)
   (%entries :initform '() :accessor entries)))

;;; The state for each port.
(defvar *pointer-states*
  (make-hash-table :test #'eq #+sbcl :weakness #+sbcl :key
			      #+sbcl :synchronized #+sbcl t))

(defun pointer-state ()
  (or (gethash clim3:*port* *pointer-states*)
      (setf (gethash clim3:*port* *pointer-states*)
	    (make-instance 'pointer-state))))

;;; Return the presentation that a gesture is for right now.
(defun current-presentation (state)
  (or (live-presentation state) *blank-area*))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The documentation.

;;; The documentation is a line of text, so a large object is abbreviated.
(defun document-object (object label stream)
  (let ((*print-length* 5)
	(*print-level* 3)
	(*print-lines* 1))
    (let ((string (clim3:present-to-string object label)))
      (write-string (substitute #\Space #\Newline
				(if (> (length string) 60)
				    (concatenate
				     'string (subseq string 0 57) "...")
				    string))
		    stream))))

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
	  (t
	   (destructuring-bind (object label)
	       (translate translator gem
			  (clim3:presentation-label presentation) context)
	     (with-output-to-string (stream)
	       (document-object object label stream)))))))

;;; Return the best element of APPLICABLE for each gesture.  A translator
;;; for any gesture counts for each one, and is also listed on its own.
(defun best-by-gesture (applicable)
  (loop for gesture in (remove-duplicates
			(loop for (translator) in applicable
			      collect (clim3:translator-gesture translator))
			:from-end t)
	collect (cons gesture
		      (find-if (lambda (translator)
				 (if (eq gesture t)
				     (eq (clim3:translator-gesture translator)
					 t)
				     (translator-matches-p
				      translator gesture)))
			       applicable :key #'car))))

(defun compute-entries (presentation applicable)
  (loop for (gesture translator . context) in (best-by-gesture applicable)
	collect (list gesture
		      (document-translator translator presentation context)
		      translator)))

(defun compute-documentation (presentation applicable)
  (cond ((not (null applicable))
	 (compute-entries presentation applicable))
	((null clim3-ext:*input-context*)
	 '())
	(t
	 (clim3:input-context-prompt (first clim3-ext:*input-context*)))))

;;; Return a list with an element (GESTURE STRING TRANSLATOR) for each
;;; gesture that does something to the highlighted presentation, or to the
;;; blank area if none is highlighted.  If there is no such gesture,
;;; return the prompt of the innermost request, which is a string or NIL.
(defun clim3:pointer-documentation ()
  (let ((presentation (current-presentation (pointer-state))))
    (compute-documentation presentation
			   (clim3:applicable-translators
			    presentation clim3-ext:*input-context*))))

;;; This function is called when what POINTER-DOCUMENTATION returns is
;;; no longer the same.  It can modify the zones.
(defgeneric clim3:note-pointer-documentation (application view entries))

(defmethod clim3:note-pointer-documentation (application view entries)
  (declare (ignore application view entries))
  nil)

;;; Tell the application if the documentation has changed.  This function
;;; is called whenever the zones are displayed, so it only computes the
;;; texts if the reason for them has changed.
(defun update-documentation (state)
  (when (boundp 'clim3:*application*)
    (let* ((application (symbol-value 'clim3:*application*))
	   (view (clim3:current-view application))
	   (presentation (current-presentation state))
	   (applicable (clim3:applicable-translators
			presentation clim3-ext:*input-context*))
	   (key (list* application view (first clim3-ext:*input-context*)
		       presentation (clim3:gem presentation)
		       (loop for (translator . context) in applicable
			     collect translator
			     collect context))))
      (unless (and (= (length key) (length (key state)))
		   (every #'eql key (key state)))
	(let ((entries (compute-documentation presentation applicable))
	      (same-view-p (and (eq application (first (key state)))
				(eq view (second (key state))))))
	  (setf (key state) key)
	  (unless (and same-view-p (equal entries (entries state)))
	    (setf (entries state) entries)
	    (clim3:note-pointer-documentation application view entries)))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; When to compute the documentation.

;;; The port calls this function for each window.  That there is no
;;; sensitive zone in one window does not mean that there is none in
;;; another one, so in that case we wait until the presentation is
;;; unhighlighted.
(defmethod clim3-ext:note-sensitive-zone :after (zone)
  (let ((state (pointer-state)))
    (cond ((typep zone 'clim3:presentation)
	   (setf (live-presentation state) zone)
	   (update-documentation state))
	  ((not (null zone))
	   (setf (live-presentation state) nil)
	   (update-documentation state))
	  ((null (live-presentation state))
	   (update-documentation state)))))

(defmethod clim3:unhighlight :after ((zone clim3:presentation))
  (let ((state (pointer-state)))
    (when (eq zone (live-presentation state))
      (setf (live-presentation state) nil)
      (update-documentation state))))

(defun in-window-p (zone)
  (typep (clim3-ext:parent (clim3-ext:root-zone zone)) 'clim3:port))

;;; The prompt must be there when the display is updated for the first
;;; time after a request has been made.
(defmethod note-input-context ((context clim3:input-context))
  (let* ((state (pointer-state))
	 (live (live-presentation state)))
    (unless (or (null live) (in-window-p live))
      (setf (live-presentation state) nil))
    (update-documentation state)))
