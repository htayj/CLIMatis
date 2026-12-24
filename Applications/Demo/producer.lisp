(cl:in-package #:clim3-demo)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; A producer is a thread that has a function called over and over by
;;; the event loop of a port, with a delay before each call.  It ends
;;; when it is stopped, or when the port has no windows left.

(defclass producer ()
  ((%port :initarg :port :reader port)
   ;; The function that the event loop calls.
   (%action :initarg :action :reader action)
   ;; A function that returns the number of seconds between the previous
   ;; call and the next one.  It is called by the thread.
   (%delay :initarg :delay :reader delay)
   (%lock :initform (bt:make-lock "CLIM3 demo producer") :reader lock)
   (%condition :initform (bt:make-condition-variable) :reader changed)
   (%stopped-p :initform nil :accessor stopped-p)
   ;; The number of calls that have been posted but not made.
   (%pending-count :initform 0 :accessor pending-count)
   (%thread :accessor thread)))

;;; When this many calls are pending, the producer waits for the event
;;; loop to make some of them.
(defparameter *maximum-pending-count* 200)

;;; A producer that is late catches up, but never by more than this
;;; number of seconds.
(defparameter *maximum-lateness* 1/4)

(defun seconds-now ()
  (/ (get-internal-real-time) internal-time-units-per-second))

(defun make-pending-call (producer)
  (when (bt:with-lock-held ((lock producer))
	  (decf (pending-count producer))
	  (bt:condition-notify (changed producer))
	  (not (stopped-p producer)))
    (funcall (action producer))))

;;; Wait until TIME, and until there are not too many pending calls.
;;; Return false if the producer was stopped, and otherwise count one
;;; more pending call.
(defun wait-for-turn (producer time)
  (bt:with-lock-held ((lock producer))
    (loop
      (let ((remaining (- time (seconds-now))))
	(cond ((stopped-p producer)
	       (return nil))
	      ((plusp remaining)
	       (bt:condition-wait (changed producer) (lock producer)
				  :timeout remaining))
	      ((>= (pending-count producer) *maximum-pending-count*)
	       (bt:condition-wait (changed producer) (lock producer)))
	      (t
	       (incf (pending-count producer))
	       (return t)))))))

(defun produce (producer)
  (loop for time = (+ (seconds-now) (funcall (delay producer)))
	  then (+ (max time (- (seconds-now) *maximum-lateness*))
		  (funcall (delay producer)))
	while (and (wait-for-turn producer time)
		   (clim3:call-in-event-loop
		    (port producer)
		    (lambda () (make-pending-call producer))))))

;;; Every delay is multiplied by this number.  A test that does not want
;;; to wait uses zero.
(defparameter *delay-factor* 1)

;;; Return a new producer for the current port.  DELAY is a function that
;;; returns a number of seconds, and ACTION is a function that the event
;;; loop is to call after each delay.
(defun start-producer (delay action)
  (let* ((factor *delay-factor*)
	 (producer (make-instance 'producer
		     :port clim3:*port*
		     :delay (lambda () (* factor (funcall delay)))
		     :action action)))
    (setf (thread producer)
	  (bt:make-thread (lambda () (produce producer))
			  :name "CLIM3 demo producer"))
    producer))

;;; Return when the thread of PRODUCER has ended.  None of the calls
;;; that are still pending will be made.  This function must be called
;;; by the thread that runs the event loop.
(defun stop-producer (producer)
  (bt:with-lock-held ((lock producer))
    (setf (stopped-p producer) t)
    (bt:condition-notify (changed producer)))
  (bt:join-thread (thread producer))
  nil)
