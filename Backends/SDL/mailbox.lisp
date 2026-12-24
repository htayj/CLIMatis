(cl:in-package #:clim3-sdl)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; A mailbox carries events from the driver thread to the thread that
;;; runs the event loop of a port.
;;;
;;; An event is a list.  Its first element is a keyword that names the
;;; kind of event and its second element is the zone entry of the
;;; window that the event is for.  An event of the kind :CALL is a
;;; function that some thread wants to have called.  It is not for any
;;; window, so its second element is NIL.  Every other event is input.
;;;
;;; Some kinds of input make every earlier event of the same kind for
;;; the same window irrelevant.  When such an event arrives and the
;;; most recent input in the mailbox is of that kind and for that
;;; window, the older event is dropped.  That way, a thread that does
;;; not keep up with the pointer only ever lags behind by one position,
;;; no matter how many functions are posted meanwhile.  The new event
;;; is always the last one in the mailbox, so it does not overtake any
;;; function.  No other event is ever dropped, and the order of the
;;; events is never altered.

(defparameter *replaceable-kinds* '(:motion :resize))

(defun input-p (event)
  (not (eq (first event) :call)))

(defstruct (mailbox (:constructor %make-mailbox))
  (lock (bt:make-lock "CLIM3 SDL mailbox"))
  (condition (bt:make-condition-variable :name "CLIM3 SDL mailbox"))
  ;; The events are in a list of which we also keep the last CONS.  An
  ;; event that has been dropped is replaced by NIL.  The last element
  ;; is never NIL.
  (events '())
  (last nil)
  ;; The CONS of the most recent input, or NIL if there is no input.
  (last-input nil)
  ;; The number of events, without the ones that have been dropped.
  (count 0))

(defun make-mailbox ()
  (%make-mailbox))

(defun replaces-p (new old)
  (and (member (first new) *replaceable-kinds* :test #'eq)
       (eq (first new) (first old))
       (eq (second new) (second old))))

(defun append-event (mailbox event)
  (let ((cell (list event)))
    (if (null (mailbox-last mailbox))
	(setf (mailbox-events mailbox) cell)
	(setf (cdr (mailbox-last mailbox)) cell))
    (setf (mailbox-last mailbox) cell)
    (incf (mailbox-count mailbox))
    (when (input-p event)
      (setf (mailbox-last-input mailbox) cell))))

(defun mailbox-push (mailbox event)
  (bt:with-lock-held ((mailbox-lock mailbox))
    (let ((cell (mailbox-last-input mailbox)))
      (cond ((or (null cell) (not (replaces-p event (car cell))))
	     (append-event mailbox event))
	    ((eq cell (mailbox-last mailbox))
	     (setf (car cell) event))
	    (t
	     (setf (car cell) nil)
	     (decf (mailbox-count mailbox))
	     (append-event mailbox event))))
    (bt:condition-notify (mailbox-condition mailbox)))
  event)

;;; The caller holds the lock, and there is at least one event.
(defun pop-event (mailbox)
  (loop
    (let* ((cell (mailbox-events mailbox))
	   (event (car cell)))
      (setf (mailbox-events mailbox) (cdr cell))
      (when (null (cdr cell))
	(setf (mailbox-last mailbox) nil))
      (when (eq cell (mailbox-last-input mailbox))
	(setf (mailbox-last-input mailbox) nil))
      (unless (null event)
	(decf (mailbox-count mailbox))
	(return event)))))

;;; Remove the oldest event from MAILBOX and return it.  If the
;;; mailbox is empty and TIMEOUT is NIL, return NIL at once.
;;; Otherwise wait for an event for at most TIMEOUT seconds, and
;;; return NIL if none arrives.
(defun mailbox-pop (mailbox &key timeout)
  (bt:with-lock-held ((mailbox-lock mailbox))
    (when (and (null (mailbox-events mailbox)) (not (null timeout)))
      (let ((deadline (+ (get-internal-real-time)
			 (* timeout internal-time-units-per-second))))
	(loop while (null (mailbox-events mailbox))
	      do (let ((remaining (/ (- deadline (get-internal-real-time))
				     internal-time-units-per-second)))
		   (when (<= remaining 0)
		     (return))
		   (bt:condition-wait (mailbox-condition mailbox)
				      (mailbox-lock mailbox)
				      :timeout remaining)))))
    (if (null (mailbox-events mailbox))
	nil
	(pop-event mailbox))))
