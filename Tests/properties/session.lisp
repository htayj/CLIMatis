;;;; The baton of a port: of the threads that run its event loop, one runs
;;;; at a time, whatever ends them and wherever.

(cl:in-package #:clim3-properties)

(defun session-baton (port)
  (clim3-framebuffer::baton port))

(defun session-baton-free-p (baton)
  "Nobody has BATON, and the current thread can take it at once."
  (and (clim3-framebuffer::take-baton baton :timeout 2)
       (progn (clim3-framebuffer::give-baton baton) t)
       (null (clim3-framebuffer::baton-owner baton))))

(defproperty session.one-thread-has-the-baton
    ((threads (gen-integer-in 2 4))
     (rounds (gen-integer-in 1 30)))
    (:suite :clim3.properties.session)
  (let ((baton (clim3-framebuffer::make-baton))
        (inside 0)
        (violations 0)
        (turns 0))
    (flet ((run ()
             (dotimes (i rounds)
               (clim3-framebuffer::call-with-baton
                baton
                (lambda ()
                  (unless (zerop inside) (incf violations))
                  (incf inside)
                  (sb-thread:thread-yield)
                  (incf turns)
                  (decf inside))))))
      (mapc #'bt:join-thread
            (loop repeat threads
                  collect (bt:make-thread #'run :name "baton"))))
    (holds (zerop violations))
    (holds (= turns (* threads rounds)))
    (holds (session-baton-free-p baton))))

;;; A thread that waits without the baton is ended at one of the steps.  The
;;; forms around the wait that clean up run with the baton.
(defproperty session.cleanup-forms-run-with-the-baton
    ((place (gen-member :before-giving :given :waited :taken)))
    (:suite :clim3.properties.session)
  (let* ((baton (clim3-framebuffer::make-baton))
         (seen :not-run)
         (thread
           (bt:make-thread
            (lambda ()
              (let ((clim3-framebuffer::*transition-hook*
                      (lambda (name)
                        (when (eq name place)
                          (sb-thread:abort-thread)))))
                (clim3-framebuffer::call-with-baton
                 baton
                 (lambda ()
                   (unwind-protect
                        (clim3-framebuffer::call-without-baton
                         baton (lambda () (sb-thread:thread-yield)))
                     (setf seen (clim3-framebuffer::holds-baton-p baton)))))))
            :name "baton")))
    (sb-thread:join-thread thread :default nil)
    (holds (eq seen t) "A form that cleans up ran without the baton.")
    (holds (session-baton-free-p baton))))

(defproperty session.a-thread-that-has-ended-does-not-keep-the-baton
    ((killed-p (gen-boolean)))
    (:suite :clim3.properties.session)
  (let* ((baton (clim3-framebuffer::make-baton))
         (thread (bt:make-thread
                  (lambda ()
                    (clim3-framebuffer::take-baton baton)
                    (when killed-p
                      (sb-thread:abort-thread)))
                  :name "baton")))
    (sb-thread:join-thread thread :default nil)
    (holds (eq (clim3-framebuffer::baton-owner baton) thread))
    (holds (session-baton-free-p baton))))

;;; A thread that runs the event loop has the baton while it handles an
;;; event, and not while it waits.
(defproperty session.a-loop-gives-the-baton-while-it-waits
    ((events (gen-integer-in 1 3)))
    (:suite :clim3.properties.session)
  (let* ((port (clim3:make-port :test))
         (baton (session-baton port))
         (called 0)
         (had-baton-p t)
         (done (bt:make-semaphore))
         (thread nil))
    (clim3:connect (clim3:wrap) port)
    (setf thread (bt:make-thread
                  (lambda ()
                    (catch 'session-end
                      (clim3:event-loop port)))
                  :name "loop"))
    (unwind-protect
         (dotimes (i events)
           ;; The loop waits, so the baton can be had.
           (holds (clim3-framebuffer::take-baton baton :timeout 5)
                  "A loop that waits keeps the baton.")
           (clim3-ext:post-event
            port (list :call nil
                       (lambda ()
                         (unless (clim3-framebuffer::holds-baton-p baton)
                           (setf had-baton-p nil))
                         (incf called)
                         (bt:signal-semaphore done))))
           (sleep 1/20)
           (holds (= called i) "An event is handled while another thread has the baton.")
           (clim3-framebuffer::give-baton baton)
           (holds (bt:wait-on-semaphore done :timeout 5))
           (holds (= called (1+ i))))
      (clim3-ext:post-event port (list :call nil (lambda () (throw 'session-end nil))))
      (bt:join-thread thread)
      (clim3:destroy-port port))
    (holds had-baton-p)
    (holds (session-baton-free-p baton))))
