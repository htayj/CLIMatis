(cl:in-package #:clim3-command)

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

;;; Return what the command table in effect has for SEQUENCE.
(defun meaning-of-keystrokes (sequence)
  (if (typep clim3-ext:*command-table* 'clim3:command-table)
      (clim3:lookup-keystrokes clim3-ext:*command-table* sequence)
      nil))

;;; Return true if KEYSTROKE shows hints because it means nothing else.  A
;;; key of a command is not free while an argument is acquired either, so
;;; that it never means something else.
(defun show-hints-if-free (keystroke)
  (and (clim3:event-matches-p
	(make-instance 'clim3:key-press-event :keystroke keystroke)
	:hints-if-free)
       (null (meaning-of-keystrokes (list keystroke)))
       (clim3-ext:show-hints clim3:*port*)))

(defun submit-command-keystroke (key-processor keystroke)
  (let* ((pending (pending-prefix key-processor))
	 (sequence (append pending (list keystroke)))
	 (result (meaning-of-keystrokes sequence)))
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
	  ((and (null pending) (show-hints-if-free keystroke))
	   nil)
	  ((boundp 'clim3:*application*)
	   (clim3:unbound-keystrokes clim3:*application* sequence)))))

;;; Return true if the innermost request is one for an action.
(defun acquiring-action-p ()
  (let ((context (clim3-ext:current-request)))
    (or (null context)
	(typep (clim3:input-context-type context) 'clim3:command-type))))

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
		(clim3-ext:supply-default))
	       (t
		(show-hints-if-free keystroke))))))
