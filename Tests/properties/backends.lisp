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
