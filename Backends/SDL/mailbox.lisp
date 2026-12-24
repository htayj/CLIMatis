(cl:in-package #:clim3-sdl)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; A mailbox carries events from the driver thread to the thread that
;;; runs the event loop of a port.
;;;
;;; An event is a list.  Its first element is a keyword that names the
;;; kind of event and its second element is the zone entry of the
;;; window that the event is for.
;;;
;;; Some kinds of events make every earlier event of the same kind for
;;; the same window irrelevant.  When such an event arrives and the
;;; most recent event in the mailbox is of that kind and for that
;;; window, the new event replaces it.  That way, a thread that does
;;; not keep up with the pointer only ever lags behind by one position.
;;; No other event is ever dropped, and the order of the events is
;;; never altered.

(defparameter *replaceable-kinds* '(:motion :resize))

(defstruct (mailbox (:constructor %make-mailbox))
  (lock (bt:make-lock "CLIM3 SDL mailbox"))
  (condition (bt:make-condition-variable :name "CLIM3 SDL mailbox"))
  ;; The events are in a list of which we also keep the last CONS.
  (events '())
  (last nil)
  (count 0))

(defun make-mailbox ()
  (%make-mailbox))

(defun replaces-p (new old)
  (and (member (first new) *replaceable-kinds* :test #'eq)
       (eq (first new) (first old))
       (eq (second new) (second old))))

(defun mailbox-push (mailbox event)
  (bt:with-lock-held ((mailbox-lock mailbox))
    (let ((last (mailbox-last mailbox)))
      (cond ((null last)
	     (let ((cell (list event)))
	       (setf (mailbox-events mailbox) cell
		     (mailbox-last mailbox) cell
		     (mailbox-count mailbox) 1)))
	    ((replaces-p event (car last))
	     (setf (car last) event))
	    (t
	     (let ((cell (list event)))
	       (setf (cdr last) cell
		     (mailbox-last mailbox) cell)
	       (incf (mailbox-count mailbox))))))
    (bt:condition-notify (mailbox-condition mailbox)))
  event)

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
	(let ((event (pop (mailbox-events mailbox))))
	  (when (null (mailbox-events mailbox))
	    (setf (mailbox-last mailbox) nil))
	  (decf (mailbox-count mailbox))
	  event))))
