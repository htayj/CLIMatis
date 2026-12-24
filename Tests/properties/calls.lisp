(cl:in-package #:clim3-properties)

;;; Functions posted with CLIM3:CALL-IN-EVENT-LOOP, on the queue of the
;;; framebuffer port and on the mailbox of the SDL port. The SDL port has a zone
;;; entry without a native window, so no display is needed.

(defclass counting-zone (clim3:wrap)
  ((paints :initform 0 :accessor counting-zone-paints)))

(defmethod clim3-ext:paint :before ((zone counting-zone))
  (incf (counting-zone-paints zone)))

(defun recolor (zone number)
  (setf (clim3:children zone)
        (clim3:opaque (clim3:make-color (/ (mod number 256) 255) 0 0))))

(defun make-call-port (kind)
  (ecase kind
    (:framebuffer (make-instance 'test-port))
    (:sdl (make-instance 'clim3-sdl:sdl-port))))

(defun call-with-call-port (kind function)
  (let* ((port (make-call-port kind))
         (zone (make-instance 'counting-zone))
         (entry (clim3-framebuffer:make-zone-entry port zone))
         (clim3:*port* port)
         (clim3:*key-handler* clim3:*null-key-handler*)
         (clim3:*button-handler* clim3:*null-button-handler*))
    (when (eq kind :framebuffer)
      (setf (test-entry-alive entry) t))
    (push entry (clim3-framebuffer:zone-entries port))
    (set-test-entry-size entry 10 10)
    (setf (clim3-ext:parent zone) port)
    (funcall function port zone entry)))

(defmacro with-call-port ((kind port zone entry) &body body)
  `(call-with-call-port ,kind (lambda (,port ,zone ,entry)
                                (declare (ignorable ,zone ,entry))
                                ,@body)))

(defun run-calls (port)
  "Do what the event loop does until nothing is left, and return true if so."
  (if (typep port 'clim3-sdl:sdl-port)
      (loop until (zerop (clim3-sdl:process-events port)))
      (progn (loop while (clim3-framebuffer:call-posted-function port))
             (clim3-framebuffer:update-entries port)))
  t)

(define-condition planted-error (error) ())

(defun call-operation-p (operation)
  (or (equal operation '(:run))
      (and (consp operation) (eq (first operation) :post)
           (member (second operation) '(:return :throw :error :post))
           t)))

(define-generator gen-call-operation () #'call-operation-p
  (frequency (1 (tuple :run))
             (4 (tuple :post (gen-member :return :return :throw :error :post)))))

(defproperty calls.are-made-once-and-in-order
    ((kind (gen-member :framebuffer :sdl))
     (operations (list (gen-call-operation))))
    (:suite :clim3.properties.calls)
  (with-call-port (kind port zone entry)
    (let ((posted '())
          (called '())
          (number 0))
      (labels ((post (exit)
                 (let ((id (incf number)))
                   (push id posted)
                   (holds (clim3:call-in-event-loop
                           port
                           (lambda ()
                             (push id called)
                             (recolor zone id)
                             (ecase exit
                               (:return nil)
                               (:throw (throw 'exit nil))
                               (:error (error 'planted-error))
                               (:post (post :return))))))))
               (run ()
                 (loop until (catch 'exit
                               (handler-case (run-calls port)
                                 (planted-error () nil))))
                 (holds (equal called posted))
                 (let ((pixels (clim3-framebuffer:pixel-array entry)))
                   (holds (= (aref pixels 5 5)
                             (if called (ash (mod (first called) 256) 16) #xffffff))))))
        (loop for (operation exit) in operations
              do (if (eq operation :post)
                     (post exit)
                     (run)))
        (run)))))

(defproperty calls.keep-the-order-of-each-thread
    ((kind (gen-member :framebuffer :sdl))
     (counts (list (gen-integer-in 0 60) :max-length 4)))
    (:suite :clim3.properties.calls :cost :stateful)
  (with-call-port (kind port zone entry)
    (let* ((called '())
           (threads (loop for count in counts
                          for thread from 0
                          collect (let ((count count) (thread thread))
                                    (bt:make-thread
                                     (lambda ()
                                       (dotimes (index count)
                                         (let ((id (cons thread index)))
                                           (clim3:call-in-event-loop
                                            port (lambda () (push id called))))))
                                     :name "caller")))))
      (loop while (some #'bt:thread-alive-p threads)
            do (run-calls port))
      (mapc #'bt:join-thread threads)
      (run-calls port)
      (loop for count in counts
            for thread from 0
            do (holds (equal (loop for (caller . index) in (reverse called)
                                   when (= caller thread) collect index)
                             (alexandria:iota count)))))))

(defproperty calls.need-a-window
    ((kind (gen-member :framebuffer :sdl)))
    (:suite :clim3.properties.calls)
  (with-call-port (kind port zone entry)
    (let ((called nil))
      (setf (clim3-framebuffer:zone-entries port) '())
      (holds (null (clim3:call-in-event-loop port (lambda () (setf called t)))))
      (run-calls port)
      (holds (null called)))))

(defparameter *endless-seconds* 3/10)

;;; A function that posts itself again never lets the mailbox become empty. The
;;; keys are pushed from within, so that their place in the sequence is known.
(defproperty calls.do-not-starve-the-display
    ((intervals (list (gen-integer-in 0 200) :max-length 10)))
    (:suite :clim3.properties.calls :cost :window)
  (with-call-port (:sdl port zone entry)
    (let* ((mailbox (clim3-sdl::mailbox port))
           (clim3:*key-handler* (make-instance 'recording-key-handler))
           (*zone-log* '())
           (earliest-end (+ (wall-now) *endless-seconds*))
           (latest-end (+ (wall-now) (* 10 *endless-seconds*)))
           (remaining intervals)
           (until-next (or (first intervals) 0))
           (pushed 0)
           (number 0))
      (labels ((endless-p ()
                 (or (< (wall-now) earliest-end)
                     (and (< (counting-zone-paints zone) 5)
                          (< (wall-now) latest-end))))
               (run ()
                 (recolor zone (incf number))
                 (when (and remaining (minusp (decf until-next)))
                   (clim3-sdl:mailbox-push
                    mailbox (list :key-press entry (+ (char-code #\a) pushed) 0))
                   (incf pushed)
                   (pop remaining)
                   (setf until-next (or (first remaining) 0)))
                 (when (endless-p)
                   (clim3:call-in-event-loop port #'run))))
        (clim3:call-in-event-loop port #'run)
        (loop while (endless-p)
              do (clim3-sdl:process-events port))
        (holds (>= (counting-zone-paints zone) 5))
        (run-calls port)
        (holds (equal (reverse *zone-log*)
                      (loop for index below pushed
                            collect (list :key-press
                                          (list (code-char (+ (char-code #\a) index)))))))))))
