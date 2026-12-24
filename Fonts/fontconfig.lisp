(cl:in-package #:clim3-fonts)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Asking Fontconfig.
;;;
;;; The programs of Fontconfig are used, so that CLIM3 also works without
;;; it.  The display waits for the answer, so there is a limit for the time
;;; that this takes.  After a program has failed to answer in time, none is
;;; started any more.

(defparameter *fontconfig-seconds* 1)

;;; The programs do not write more characters than this.
(defparameter *maximum-answer* (expt 2 25))

(defvar *fontconfig-works-p* t)

;;; The time when the answer is needed, or NIL if the limit is for each program.
(defvar *answer-time* nil)

(defun internal-seconds (seconds)
  (round (* seconds internal-time-units-per-second)))

(defun call-with-fontconfig-time-limit (function)
  (let ((*answer-time* (+ (get-internal-real-time)
			  (internal-seconds *fontconfig-seconds*))))
    (funcall function)))

;;; Make the time limit one for all programs together that are started by
;;; BODY.
(defmacro with-fontconfig-time-limit (&body body)
  `(call-with-fontconfig-time-limit (lambda () ,@body)))

;;; Return everything that can be read from STREAM before END.
(defun read-answer (stream end)
  (with-output-to-string (result)
    (loop with buffer = (make-string 65536)
	  with total = 0
	  for left = (- end (get-internal-real-time))
	  for count = (if (plusp left)
			  (sb-sys:with-deadline
			      (:seconds (/ left internal-time-units-per-second))
			    (read-sequence buffer stream))
			  (error "There was no answer in time."))
	  do (write-string buffer result :end count)
	     (when (> (incf total count) *maximum-answer*)
	       (error "The answer is too long."))
	  until (< count (length buffer)))))

;;; Return the lines that PROGRAM writes, or the empty list if there is no such
;;; program or something else is wrong.
(defun fontconfig-lines (program &rest arguments)
  (let ((process nil)
	(end (or *answer-time*
		 (+ (get-internal-real-time)
		    (internal-seconds *fontconfig-seconds*)))))
    (if (not *fontconfig-works-p*)
	'()
	(handler-case
	    (unwind-protect
		 (progn
		   (setf process
			 (sb-ext:run-program
			  program arguments
			  :search t :wait nil :input nil :error nil
			  :output :stream
			  :external-format '(:utf-8 :replacement #\?)))
		   (remove "" (uiop:split-string
			       (read-answer (sb-ext:process-output process) end)
			       :separator '(#\Newline))
			   :test #'string=))
	      (unless (null process)
		(when (sb-ext:process-alive-p process)
		  (ignore-errors (sb-ext:process-kill process 9)))
		(close (sb-ext:process-output process) :abort t)))
	  (serious-condition ()
	    (setf *fontconfig-works-p* nil)
	    '())))))
