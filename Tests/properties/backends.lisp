(cl:in-package #:clim3-properties)

;;; No thread of this test enters SDL.  One caller stops waiting and another
;;; one arrives while the first driver is still starting or running.
(5am:def-test backends.starting-the-driver-only-once (:suite :clim3.properties.backends)
  (let ((clim3-sdl::*driver* nil)
        (clim3-sdl::*latest-driver* nil)
        (clim3-sdl::*broken-p* nil)
        (clim3-sdl::*library* t)
        (ready (sb-thread:make-semaphore))
        (end (sb-thread:make-semaphore))
        (first nil))
    (call-with-replaced
     'clim3-sdl::driver-main
     (lambda (original driver promise)
       (declare (ignore original driver))
       (sb-thread:wait-on-semaphore ready :timeout 10)
       (clim3-sdl::fulfill promise '(t) nil)
       (sb-thread:wait-on-semaphore end :timeout 10))
     (lambda ()
       (unwind-protect
            (progn
              (let ((clim3-sdl::*command-timeout* 1/10))
                (5am:signals clim3-sdl:driver-unresponsive (clim3-sdl::ensure-driver)))
              (setf first clim3-sdl::*latest-driver*)
              (sb-thread:signal-semaphore ready 2)
              (5am:is (eq first (clim3-sdl::ensure-driver))))
         (sb-thread:signal-semaphore end 2)
         (dolist (driver (remove-duplicates (list first clim3-sdl::*latest-driver*)))
           (unless (null driver)
             (bt:join-thread (clim3-sdl::driver-thread driver)))))))))

;;; The driver can leave in the middle of a batch of commands, without ever
;;; seeing SDL_EVENT_QUIT.
(5am:def-test backends.a-driver-that-leaves-loses-its-windows
    (:suite :clim3.properties.backends)
  (let* ((clim3-sdl::*broken-p* nil)
         (clim3-sdl::*activity* clim3-sdl::*activity*)
         (driver (clim3-sdl::make-driver))
         (mailbox (clim3-port:make-mailbox))
         (native (clim3-sdl::make-native-window :id 1 :entry :entry :mailbox mailbox))
         (first (clim3-sdl::make-promise))
         (next (clim3-sdl::make-promise)))
    (setf (gethash 1 (clim3-sdl::driver-windows driver)) native
          (clim3-sdl::driver-commands driver)
          (list (cons (lambda () (throw 'leave nil)) first)
                (cons (constantly nil) next)))
    (call-with-replaced
     'clim3-sdl::initialize-sdl (constantly t)
     (lambda ()
       (catch 'leave
         (clim3-sdl::driver-main driver (clim3-sdl::make-promise)))))
    (5am:is-true (clim3-sdl::driver-finished-p driver))
    (5am:is-false (clim3-sdl::native-window-alive-p native))
    (5am:is-true (clim3-sdl::native-window-lost-p native))
    (5am:is (equal '(:lost :entry) (clim3-port:mailbox-pop mailbox)))
    (dolist (promise (list first next))
      (5am:is-true (clim3-sdl::promise-done-p promise))
      (5am:is (typep (clim3-sdl::promise-error promise) 'clim3-sdl:sdl-error)))
    (let ((clim3-sdl::*latest-driver* driver)
          (clim3-sdl::*driver* driver))
      (setf (clim3-sdl::driver-thread driver)
            (bt:make-thread #'sb-thread:abort-thread :name "ended driver"))
      (5am:signals clim3-sdl:sdl-error (clim3-sdl::ensure-driver)))))

(5am:def-test backends.no-wait-after-a-library-failure (:suite :clim3.properties.backends)
  (let ((clim3-sdl::*broken-p* nil)
        (clim3-sdl::*activity* clim3-sdl::*activity*)
        (driver (clim3-sdl::make-driver))
        (thread (bt:current-thread))
        (waited-p nil))
    (setf (clim3-sdl::driver-commands driver)
          (list (cons (lambda () (clim3-sdl::note-broken driver)) (clim3-sdl::make-promise))))
    (call-with-replaced
     'clim3-sdl::initialize-sdl (constantly t)
     (lambda ()
       (call-with-replaced
        'clim3-sdl::sdl-wait-event-timeout
        (lambda (original event limit)
          (if (eq (bt:current-thread) thread)
              (progn (setf waited-p t) nil)
              (funcall original event limit)))
        (lambda () (clim3-sdl::driver-main driver (clim3-sdl::make-promise))))))
    (5am:is-false waited-p)))

;;; The close comes after the caller's check, before the driver runs the command.
(defproperty backends.commands-are-for-the-same-live-window
    ((change (gen-member :none :destroyed :replaced)))
    (:suite :clim3.properties.backends)
  (let* ((driver (clim3-sdl::make-driver))
         (port (make-instance 'clim3-sdl:sdl-port))
         (entry (clim3-framebuffer:make-zone-entry port (clim3:wrap)))
         (native (clim3-sdl::make-native-window :id 1))
         (windows (clim3-sdl::driver-windows driver))
         (called-p nil))
    (setf (clim3-sdl::native entry) native (gethash 1 windows) native)
    (call-with-replaced
     'clim3-sdl::call-in-driver
     (lambda (original function)
       (declare (ignore original))
       (ecase change
         (:none nil)
         (:destroyed (setf (clim3-sdl::native-window-alive-p native) nil)
                     (remhash 1 windows))
         (:replaced (setf (gethash 1 windows) (clim3-sdl::make-native-window :id 1))))
       (funcall function driver))
     (lambda ()
       (clim3-sdl::call-with-native-window
        (lambda (owner window) (setf called-p (and (eq driver owner) (eq native window))))
        entry)))
    (holds (eq called-p (eq change :none)))))
