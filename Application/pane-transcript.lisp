(cl:in-package #:clim3-application)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The transcript of an INTERACTOR-PANE.
;;;
;;; A pane can show what has been asked for, the answers, and the output of
;;; the commands, above the prompt.  What stands for an object in it is a
;;; presentation, so the user can click on an old answer to give it again.
;;; The text can be marked and copied.

;;; The height of a line for the natural height of the transcript.  By
;;; default that is also the largest height, to leave room for other panes.
(defparameter *transcript-line-height* 18)

(defun make-pane-transcript (limit)
  (clim3:transcript :style (clim3-gadgets:gadget-text-style
			    clim3-gadgets:*theme*)
		    :color (clim3-gadgets:gadget-text-color
			    clim3-gadgets:*theme*)
		    :wrap t
		    :limit limit))

(defun make-transcript-scroller (transcript)
  (clim3-gadgets::make-scroller
   (clim3:following-vscroll (clim3:selectable-output transcript))))

;;; The text starts where the one in the field does.
(defun transcript-area (scroller)
  (clim3:hbox* (clim3:hbrick *line-margin*) scroller))

;;; The frame of the transcript is always there, so that an update that adds or
;;; removes the transcript does not touch the field.
(defun show-transcript (pane)
  (let ((lines (transcript-lines pane))
	(frame (transcript-frame pane)))
    (cond ((null lines)
	   (unless (null (clim3:children frame))
	     (setf (clim3:children (clim3:children frame)) '())
	     (setf (clim3:children frame) nil))
	   (setf (clim3:vsprawl frame) (clim3-sprawl:sprawl 0 0 0)))
	  (t
	   (when (null (transcript pane))
	     (let ((transcript (make-pane-transcript (transcript-limit pane))))
	       (setf (transcript pane) transcript)
	       (setf (transcript-stream pane)
		     (clim3:make-text-output-stream transcript))
	       (setf (transcript-scroller pane)
		     (make-transcript-scroller transcript))))
	   (when (null (clim3:children frame))
	     (setf (clim3:children frame)
		   (transcript-area (transcript-scroller pane))))
	   (let ((height (* lines *transcript-line-height*)))
	     (setf (clim3:vsprawl frame)
		   (clim3-sprawl:sprawl *transcript-line-height* height
					(if (grow-transcript-p pane)
					    nil
					    height))))))))

;;; Return the pane with a transcript that belongs to APPLICATION, or NIL.  If
;;; there are several, it is the one where something was asked for last.  It
;;; does not matter whether the user can type there now.
(defun pane-with-transcript (application)
  (let ((windows (if (typep application 'clim3:standard-application)
		     (windows application)
		     '()))
	(best nil))
    (dolist (pane (if (null clim3:*port*) '() (listed-panes clim3:*port*)))
      (when (and (typep pane 'clim3:interactor-pane)
		 (not (taken-p pane application))
		 (not (null (transcript-lines pane)))
		 (or (null windows)
		     (member (clim3-ext:root-zone pane) windows :test #'eq))
		 (or (null best) (> (last-use pane) (last-use best))))
	(setf best pane)))
    best))

(defmethod clim3:interactor-stream ((application clim3:application))
  (let ((pane (pane-with-transcript application)))
    (if (null pane)
	nil
	(transcript-stream pane))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Writing the answers.
;;;
;;; What has been typed for a secret type is not written, and neither is
;;; anything that contains it a presentation.

(defparameter *secret-text* "***")

(defun write-prompt (stream prompt)
  (let ((end (if (string= prompt "") #\Space (char prompt (1- (length prompt))))))
    (clim3:with-text-color
	(stream (clim3-gadgets:prompt-color clim3-gadgets:*theme*))
      (format stream "~a~:[~;:~] "
	      prompt (or (alphanumericp end) (find end ")]"))))))

;;; Return the elements of ALL-PARTS that are secret.
(defun secret-ranges (all-parts)
  (loop for (type start end) in all-parts
	when (and (secret-type-p type) (< start end))
	  collect (list start end)))

;;; PARTS is as in TYPED-INPUT, and SECRETS is a list of elements (START END).
(defun write-parts (stream string parts secrets)
  (let ((position 0)
	(pieces (append
		 secrets
		 (loop for (type start end object label) in parts
		       unless (or (= start end)
				  (loop for (secret-start secret-end) in secrets
					  thereis (and (< secret-start end)
						       (< start secret-end))))
			 collect (list start end object (or label type))))))
    ;; Of the pieces that start at the same place, the longest one counts.
    (loop for (start end . presented)
	    in (stable-sort (sort pieces #'> :key #'second)
			 #'< :key #'first)
	  do (when (>= start position)
	       (write-string string stream :start position :end start)
	       (if (null presented)
		   (write-string *secret-text* stream)
		   (destructuring-bind (object label) presented
		     (clim3:with-output-as-presentation
			 (stream object :type label)
		       (write-string string stream :start start :end end))))
	       (setf position end)))
    (write-string string stream :start position)))

;;; Return NIL if there is no text for OBJECT.
(defun text-of-answer (object label)
  (handler-case (clim3-edit:text-string (object-fragment object label))
    (error () nil)))

;;; Write the text of an answer that has not been typed, but which contains a
;;; secret.
(defun write-secret-text (stream type string)
  (let ((reading (clim3-command::read-supplied-text type string)))
    (if (null (clim3-presentation::failure reading))
	(write-parts stream string '()
		     (secret-ranges
		      (loop for (type start end)
			      in (clim3-presentation::parsed reading)
			    collect (list type start end))))
	(write-string *secret-text* stream))))

(defun write-object (stream type object label)
  (let* ((label (or label type))
	 (secret (secret-answer-type type object label))
	 (string (text-of-answer object (or secret label))))
    (cond (secret
	   (write-string (or string *secret-text*) stream))
	  ((and (not (null string)) (secret-text-p type string))
	   (write-secret-text stream type string))
	  (t
	   (clim3:with-output-as-presentation (stream object :type label)
	     (write-string (or string
			       (clim3-presentation:type-description label))
			   stream))))))

;;; An answer that has no parts, such as an integer, stands for the object
;;; itself.
(defun write-typed-input (stream input type object label)
  (let* ((text (trimmed-text (clim3:typed-input-text input)))
	 (string (clim3-edit:text-string text))
	 (parts (clim3:typed-input-parts input))
	 (secrets (secret-ranges (clim3-presentation::all-parts input))))
    (if (and (null parts) (null secrets))
	(write-parts stream string
		     (list (list type 0 (length string) object label)) '())
	(write-parts stream (clim3-edit:text-string
			     (clim3:typed-input-text input))
		     parts secrets))))

(defun write-answer (stream prompt type object label gesture)
  (fresh-line stream)
  (write-prompt stream prompt)
  (if (typep gesture 'clim3:typed-input)
      (write-typed-input stream gesture type object label)
      (write-object stream type object label))
  (terpri stream))

(defmethod clim3-ext:note-answer :after
    ((application clim3:application) type prompt object label gesture history)
  (declare (ignore history))
  (let ((pane (pane-with-transcript application)))
    (unless (null pane)
      (write-answer (transcript-stream pane) (or prompt (command-prompt pane))
		    type object label gesture))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Keys.

;;; Return true if KEYSTROKE is for the transcript of PANE.
(defun scroll-transcript (pane keystroke)
  (let ((count (cond ((member keystroke '((:page-up) (#\v :meta)) :test #'equal)
		      -1)
		     ((equal keystroke '(:page-down)) 1)
		     (t nil))))
    (cond ((or (null count) (null pane) (null (transcript-lines pane)))
	   nil)
	  (t
	   (clim3:scroll-by-units
	    (clim3-gadgets:viewport (transcript-scroller pane))
	    :vertical :page count)
	   t))))
