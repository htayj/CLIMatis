(cl:in-package #:clim3-application)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The place for the prompt in a window.
;;;
;;; The user sees the prompt of a request once in a window.  If there is a
;;; field for the answer, or a line at the bottom edge, the prompt is there.
;;; Otherwise a PROMPT-PANE shows it, or else a POINTER-DOCUMENTATION-PANE in
;;; front of what the buttons do.  Of several such panes, it is the first
;;; one in the window.
;;;
;;; Nobody tells us when a pane goes away, so the place is found out
;;; whenever the zones are displayed.

;;; The default methods are for a question without a prompt of its own, for
;;; which nobody has to find another place.

;;; Return true if CONTEXT is the request of QUESTION.
(defgeneric asks-for-p (question context))

(defmethod asks-for-p ((question question) context)
  (declare (ignore context))
  nil)

(defmethod asks-for-p ((session session) context)
  (request-of-p session context))

(defmethod asks-for-p ((question pointing-question) request)
  (eq (context question) request))

;;; Return the zone that shows the prompt of QUESTION, or NIL.
(defgeneric prompt-zone-of (question))

(defmethod prompt-zone-of ((question question))
  nil)

(defmethod prompt-zone-of ((session session))
  (let ((pane (pane session)))
    (if (or (null pane) (not (eq (session pane) session)))
	nil
	pane)))

(defmethod prompt-zone-of ((question pointing-question))
  (typein question))

;;; Return a zone that has the prompt of CONTEXT beside it although there is
;;; no question for it, or NIL.
(defgeneric labeled-zone (context))

(defmethod labeled-zone (context)
  (declare (ignore context))
  nil)

;;; Return true if there is a field or a line in WINDOW with the prompt of
;;; CONTEXT.
(defun prompt-with-question-p (window context)
  (flet ((here-p (zone)
	   (and (not (null zone))
		(eq (clim3-ext:root-zone zone) window))))
    (or (here-p (labeled-zone context))
	(loop for question in *questions*
		thereis (and (asks-for-p question context)
			     (here-p (prompt-zone-of question)))))))

;;; Return a number if PANE can show the prompt of APPLICATION, and NIL
;;; otherwise.  The pane with the smallest number does.
(defgeneric prompt-rank (pane application))

(defmethod prompt-rank (pane application)
  (declare (ignore pane application))
  nil)

(defmethod prompt-rank ((pane clim3:prompt-pane) application)
  (if (and (eq (application-of pane) application)
	   (not (null (prompt-text (clim3-presentation:requests-of application)
				   (command-loop-p pane)))))
      0
      nil))

(defmethod prompt-rank ((pane clim3:pointer-documentation-pane) application)
  (declare (ignore application))
  1)

(defun path-to (zone)
  (loop with path = '()
	for ancestor = zone then (clim3-ext:parent ancestor)
	while (clim3:zone-p ancestor)
	do (push ancestor path)
	finally (return path)))

;;; Return true if ZONE1 comes before ZONE2, which is in the same window.
(defun before-p (zone1 zone2)
  (loop for parent = nil then child1
	for child1 in (path-to zone1)
	for child2 in (path-to zone2)
	do (unless (eq child1 child2)
	     (clim3-ext:map-over-children
	      (lambda (child)
		(cond ((eq child child1) (return t))
		      ((eq child child2) (return nil))))
	      parent))))

;;; Return the pane in WINDOW that shows the prompt of APPLICATION if there
;;; is no question with it, or NIL.
(defun pane-for-prompt (window application)
  (let ((best nil) (best-rank nil))
    (loop for pane in (listed-panes clim3:*port*)
	  for rank = (if (eq (clim3-ext:root-zone pane) window)
			 (prompt-rank pane application)
			 nil)
	  do (when (and (not (null rank))
			(or (null best)
			    (< rank best-rank)
			    (and (= rank best-rank) (before-p pane best))))
	       (setf best pane best-rank rank)))
    best))

;;; Return true if PANE is what shows the prompt of APPLICATION in its
;;; window.
(defun place-for-prompt-p (pane application)
  (let ((context (find-if-not #'clim3-ext:part-request-p
			      (clim3-presentation:requests-of application)))
	(window (clim3-ext:root-zone pane)))
    (and (not (null context))
	 (not (prompt-with-question-p window context))
	 (eq pane (pane-for-prompt window application)))))

;;; Return true if QUESTION must get another place although its window is
;;; still there.  This function is called whenever the zones are displayed,
;;; and PLACE-IF-LOST after that if it is true.  Then it must be false, even
;;; if there is no place, or the question must be over.
(defgeneric misplaced-p (question))

(defmethod misplaced-p ((question question))
  nil)

(defmethod misplaced-p ((session session))
  (let ((pane (pane session)))
    (not (or (null pane) (in-window-of-p pane clim3:*port*)))))

(defmethod misplaced-p ((question pointing-question))
  (and (connected-window-p (prompt-window question))
       (not (prompt-placed-p question))))

;;; Have all panes show what they have to show now.  ENTRIES is what
;;; POINTER-DOCUMENTATION returns.
(defun follow-panes (entries)
  (loop for pane in (listed-panes clim3:*port*)
	do (follow-state pane entries))
  (when (loop for question in *questions*
		thereis (and (eq (port question) clim3:*port*)
			     (misplaced-p question)))
    (place-lost-questions-later clim3:*port*)))

(defmethod clim3-presentation:note-display :after (application entries)
  (declare (ignore application))
  (unless (null clim3:*port*)
    (follow-panes entries)))
