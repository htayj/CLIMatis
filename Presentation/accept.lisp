(cl:in-package #:clim3-presentation)

;;; DEFAULT, a list of one object or NIL, is still available to Return
;;; when there is no text to show.
(defun default-text (type default &optional (view (default-view)))
  (when default
    (let ((object (first default)))
      (unless (secret-type type object)
	(let ((label (if (clim3:ptypep object type)
			 type
			 (clim3:ptype-of object))))
	  (unless (and (not (eq label type)) (secret-type label object))
	    (clim3:present-to-string object label view)))))))

(defun default-prompt (type default view)
  (format nil "Choose ~a~@[ [~a]~]"
	  (type-description type) (default-text type default view)))

;;; What the user has typed to answer a request takes the place of the
;;; gesture, which is one of the values of WITH-INPUT-CONTEXT.
(defclass clim3:typed-input ()
  (;; A string, or a fragment if there are objects in the text.
   (%text :initarg :text :reader clim3:typed-input-text)
   ;; A list with an element (TYPE START END OBJECT LABEL) for each part of
   ;; the text that is not inside another part, in the order of the text.
   ;; START and END are indices in the text.
   (%parts :initarg :parts :reader clim3:typed-input-parts)
   ;; A list with an element (TYPE START END) for each part, also for those
   ;; inside another one, and for the entire text.
   (%all-parts :initarg :all-parts :reader all-parts)))

;;; This function is called once for each answer that ACCEPT or
;;; ACQUIRE-ACTION returns, just before that.  GESTURE is an instance of
;;; TYPED-INPUT if the answer was typed.  APPLICATION is NIL if there is
;;; none, and PROMPT is NIL for an action.  HISTORY is as for ACCEPT.  The
;;; method for APPLICATION remembers the answer, so any other one should be an
;;; :AFTER method.
(defgeneric clim3-ext:note-answer
    (application type prompt object label gesture history))

(defmethod clim3-ext:note-answer
    (application type prompt object label gesture history)
  (declare (ignore application type prompt object label gesture history))
  nil)

;;; Ask the user for a member of TYPE for which PREDICATE returns true,
;;; and wait until there is one.  Return the object and its label.  The
;;; requests that are already there can still be answered, and then this
;;; function does not return.
;;;
;;; PROMPT is a string.  If DEFAULT is given, the user can choose it by
;;; pressing the return key.
;;;
;;; HISTORY says where the answer is remembered, and what the user can yank:
;;; T for the history that all requests for TYPE share, NIL for none, or a
;;; symbol that is the key of another one.
(defun clim3:accept (type &key prompt (default nil default-p) predicate
			    (view (default-view)) (history t))
  (check-type history symbol)
  (let* ((type (if (null predicate)
		   (clim3:ptype type)
		   (clim3:ptype 'clim3:satisfying :type type :predicate predicate)))
	 (default (if default-p (list default) '()))
	 (prompt (or prompt (default-prompt type default view))))
    ;; An object that is thrown to the tag :ACCEPT has not been checked.
    (loop (multiple-value-bind (object label gesture)
	      (clim3-ext:call-with-input-context
	       (lambda () (clim3-ext:await-answer))
	       type :prompt prompt :default default :history history)
	    (when (or (clim3:ptypep object type)
		      (and default-p (eql object (first default))))
	      (clim3-ext:note-answer (current-application) type prompt
				     object label gesture history)
	      (return (values object label)))))))
