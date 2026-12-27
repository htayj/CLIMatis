(cl:in-package #:clim3-application)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; A pane that shows what its application asks for.
;;;
;;; The pane is kept up to date while it is in a window.  What it shows is
;;; found out from the requests that there are at that time, so it does not
;;; matter how one of them has gone away.

(defclass clim3:prompt-pane (listed-pane clim3:wrap)
  ((%application :initform clim3:*application* :reader application-of)
   ;; What to show when nothing is asked for.
   (%default :initform "" :initarg :default :accessor default-text)
   ;; True if the prompt of the command loop is shown, too.
   (%command-loop-p :initform nil :initarg :command-loop-p
		    :reader command-loop-p)
   (%shown-text :initform nil :accessor shown-text)))

(defmethod clim3-ext:slot-roles append ((zone clim3:prompt-pane))
  '((%application :derived) (%shown-text :derived)))

;;; Return the prompt for REQUESTS, or NIL.  A single request for a command
;;; is the one of the command loop.
(defun prompt-text (requests command-loop-p)
  (let ((requests (remove-if #'clim3-ext:part-request-p requests)))
    (if (or (null requests)
	    (and (not command-loop-p)
		 (null (rest requests))
		 (typep (clim3:input-context-type (first requests))
			'clim3:command-type)))
	nil
	(clim3:input-context-prompt (first requests)))))

(defun follow-requests (pane)
  (let ((text (or (if (null (listing-port pane))
		      nil
		      (prompt-text (clim3-presentation:requests-of
				    (application-of pane))
				   (command-loop-p pane)))
		  (default-text pane))))
    (unless (equal text (shown-text pane))
      (setf (shown-text pane) text)
      (setf (clim3:child pane)
	    (text-line-zone (clim3-gadgets:text text))))))

(defmethod initialize-instance :after ((pane clim3:prompt-pane) &key)
  (check-type (default-text pane) string)
  (follow-requests pane))

(defmethod (setf clim3-ext:client) :after
    ((new-client clim3:port) (pane clim3:prompt-pane))
  (follow-requests pane))

(defmethod clim3-presentation:note-requests :after (application)
  (declare (ignore application))
  (loop for pane in (listed-panes clim3:*port*)
	do (when (typep pane 'clim3:prompt-pane)
	     (follow-requests pane))))

;;; Return a pane that shows the prompt of the innermost request of the
;;; current application, or DEFAULT if there is none.
(defun clim3:prompt-pane (&key (default "") command-loop-p)
  (make-instance 'clim3:prompt-pane
    :default default :command-loop-p command-loop-p))

;;; An update leaves the text alone, because it follows the requests.
(defmethod clim3-ext:own-children-p ((zone clim3:prompt-pane))
  t)

(defmethod clim3-ext:take-over ((old clim3:prompt-pane) new)
  (declare (ignore new))
  (follow-requests old))

(clim3-ext:declare-changes-noted '(clim3:prompt-pane))
