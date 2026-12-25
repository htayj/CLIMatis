(cl:in-package #:clim3-presentation)

(defun default-prompt (type default view)
  (format nil "Choose ~a~@[ [~a]~]"
	  (type-description type)
	  (if (null default)
	      nil
	      (let ((object (first default)))
		(clim3:present-to-string
		 object
		 (if (clim3:ptypep object type)
		     type
		     (clim3:ptype-of object))
		 view)))))

;;; Ask the user for a member of TYPE for which PREDICATE returns true,
;;; and wait until there is one.  Return the object and its label.  The
;;; requests that are already there can still be answered, and then this
;;; function does not return.
;;;
;;; PROMPT is a string.  If DEFAULT is given, the user can choose it by
;;; pressing the return key.
(defun clim3:accept (type &key prompt (default nil default-p) predicate
			    (view (default-view)))
  (let* ((type (if (null predicate)
		   (clim3:ptype type)
		   (clim3:ptype 'clim3:satisfying :type type :predicate predicate)))
	 (default (if default-p (list default) '()))
	 (prompt (or prompt (default-prompt type default view))))
    ;; An object that is thrown to the tag :ACCEPT has not been checked.
    (loop (multiple-value-bind (object label)
	      (clim3-ext:call-with-input-context
	       (lambda () (clim3:event-loop clim3:*port*))
	       type :prompt prompt :default default)
	    (when (or (clim3:ptypep object type)
		      (and default-p (eql object (first default))))
	      (return (values object label)))))))
