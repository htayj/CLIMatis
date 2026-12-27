(cl:in-package #:clim3-command)

;;; Write the text of VALUE as a presentation of it, if STREAM can have one.
(defun write-value (value stream)
  (let ((type (clim3:ptype 'clim3:form)))
    (flet ((write-text ()
	     (write-string (clim3:present-to-string value type) stream)))
      (if (typep stream 'clim3-text::text-output-stream)
	  (clim3:with-output-as-presentation (stream value)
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
