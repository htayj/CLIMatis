(cl:in-package #:clim3-command)

;;; Write the text of VALUE as a presentation of it, if STREAM can have one.
(defun write-value (value stream)
  (let ((type (clim3:ptype 'clim3:form)))
    (flet ((write-text ()
	     (write-string (clim3:present-to-string value type) stream)))
      (if (typep stream 'clim3-text::text-output-stream)
	  (clim3:with-output-as-presentation (stream value :wrap t)
	    (write-text))
	  (write-text)))))

;;; When this command is in the command table, the user can type a form in
;;; place of a command.
(clim3:define-command clim3:evaluate-form ((form clim3:form :prompt "form"))
  ;; mallet:suppress no-eval -- this is what the user asks for
  (let ((values (multiple-value-list (eval form))))
    (fresh-line)
    (dolist (value values)
      (write-value value *standard-output*)
      (terpri))))

;;; A name that is no variable is most likely a command with a typing error.
(defun check-variable (form-text form)
  (when (and (typep form-text 'clim3:form-text)
	     (symbolp form)
	     (not (boundp form))
	     (not (nth-value 1 (macroexpand-1 form))))
    (let ((end (length (clim3:form-text-string form-text))))
      (error 'clim3:parse-error*
	     :position (+ (clim3-presentation::start form-text)
			  (or (clim3-presentation::form-token-start form-text end)
			      0))
	     :message "There is no command and no variable with this name."
	     :expected-types (list (clim3:ptype 'clim3:command))))))

(defmethod clim3:finish-object :around ((type clim3:command-type) object)
  (let ((action (call-next-method)))
    (when (eq (action-command-name object) 'clim3:evaluate-form)
      (check-variable (first (action-arguments object))
		      (first (action-arguments action))))
    action))
