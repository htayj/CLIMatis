(cl:in-package #:clim3-command)

(defgeneric clim3:submit-keystroke (key-processor keystroke))

;;; This function is called when SEQUENCE, a list of keystrokes, does
;;; not stand for anything.
(defgeneric clim3:unbound-keystrokes (application sequence))

(defmethod clim3:unbound-keystrokes (application sequence)
  (declare (ignore application sequence))
  nil)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class STANDARD-KEY-PROCESSOR.
;;;
;;; While an action is being acquired, sequences of keystrokes are
;;; looked up in the command table in effect.  While an argument is
;;; being acquired, only the abort keystroke has any effect, and the
;;; return key if there is a default.

(defclass clim3:standard-key-processor ()
  ((%abort-keystroke :initform '(#\Esc) :initarg :abort-keystroke
		     :reader abort-keystroke)
   ;; The keystrokes of a sequence that is not complete.
   (%prefix :initform '() :accessor prefix)
   ;; The value of *ACQUISITION* when the prefix was entered.
   (%acquisition :initform nil :accessor acquisition)))

(defun pending-prefix (key-processor)
  (if (eq (acquisition key-processor) *acquisition*)
      (prefix key-processor)
      '()))

(defun submit-command-keystroke (key-processor keystroke)
  (let* ((pending (pending-prefix key-processor))
	 (sequence (append pending (list keystroke)))
	 (result (if (typep clim3-ext:*command-table* 'clim3:command-table)
		     (clim3:lookup-keystrokes
		      clim3-ext:*command-table* sequence)
		     nil)))
    (setf (prefix key-processor) (if (eq result :prefix) sequence '())
	  (acquisition key-processor) *acquisition*)
    (cond ((eq result :prefix)
	   nil)
	  ((not (null result))
	   (when (clim3:active-command-p (action-command-name result))
	     (clim3:supply result 'clim3:command)))
	  ((and (not (null pending))
		(equal keystroke (abort-keystroke key-processor)))
	   nil)
	  ((boundp 'clim3:*application*)
	   (clim3:unbound-keystrokes clim3:*application* sequence)))))

;;; Return true if the innermost request is one for an action.
(defun acquiring-action-p ()
  (or (null clim3-ext:*input-context*)
      (typep (clim3:input-context-type (first clim3-ext:*input-context*))
	     'clim3:command-type)))

(defmethod clim3:submit-keystroke
    ((key-processor clim3:standard-key-processor) keystroke)
  (cond ((null keystroke)
	 ;; A key that does not give any keystroke, such as shift.
	 nil)
	((acquiring-action-p)
	 (submit-command-keystroke key-processor keystroke))
	(t
	 (setf (prefix key-processor) '())
	 (cond ((equal keystroke (abort-keystroke key-processor))
		(clim3:abort))
	       ((equal keystroke '(#\Return))
		(clim3-ext:supply-default))))))
