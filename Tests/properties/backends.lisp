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

;;; The window goes away while a button is down in the field, and while it has
;;; the keyboard or not.
(defproperty backends.reopened-window-has-no-old-input
    ((keyboard-p (gen-boolean)))
    (:suite :clim3.properties.backends :cost :window)
  (let* ((port (make-instance 'test-port))
         (clim3:*port* port)
         (field (clim3-gadgets:text-field))
         (root (clim3:window field)))
    (clim3:connect root port)
    (let ((entry (clim3-framebuffer:find-zone-entry port root)))
      (flet ((handle (kind &rest arguments)
               (clim3-ext:post-event port (list* kind entry arguments))
               (clim3-framebuffer:call-posted-function port)))
        (unwind-protect
             (progn
               (when keyboard-p
                 (handle :focus-in))
               (clim3:focus field)
               (handle :button-press 1 0 2 2 1)
               (clim3-framebuffer:update-entries port)
               (holds (eq field (clim3:captured-zone port)))
               (holds (clim3-ext:pressed-buttons port root))
               (let ((wanted (first (test-port-text-inputs port))))
                 (holds (first wanted))
                 (setf (test-port-text-inputs port) '())
                 (clim3-framebuffer:destroy-zone-entry port entry)
                 (handler-bind ((clim3:close-requested
                                  (lambda (condition)
                                    (declare (ignore condition))
                                    (invoke-restart 'continue))))
                   (handle :closed))
                 (clim3-framebuffer:update-entries port)
                 (holds (equal wanted (first (test-port-text-inputs port)))))
               (holds (eq field (clim3-ext:focused-zone port root)))
               (holds (null (clim3:captured-zone port)))
               (holds (null (clim3-ext:pressed-buttons port root)))
               (holds (null (clim3-framebuffer::pointer-position entry)))
               (holds (null (clim3-ext:window-focused-p port root))))
          (clim3:disconnect root port))))))

;;; It counts the windows that it was asked to open.
(defclass refusing-window-port (test-port)
  ((refusing-p :initform nil :accessor refusing-window-p)
   (attempts :initform 0 :accessor window-attempts)))

(defmethod clim3-framebuffer:realize-zone-entry :before
    ((port refusing-window-port) entry width height)
  (declare (ignore entry width height))
  (incf (window-attempts port))
  (when (refusing-window-p port)
    (error "There is no window.")))

(defproperty backends.failed-reopening-is-not-tried-again
    ((updates (gen-integer-in 1 4)))
    (:suite :clim3.properties.backends :cost :window)
  (let* ((port (make-instance 'refusing-window-port))
         (clim3:*port* port)
         (root (clim3:window (clim3:wrap))))
    (clim3:connect root port)
    (clim3-framebuffer:destroy-zone-entry
     port (clim3-framebuffer:find-zone-entry port root))
    (clim3-ext:post-event
     port (list :closed (clim3-framebuffer:find-zone-entry port root)))
    (handler-bind ((clim3:close-requested
                     (lambda (condition)
                       (declare (ignore condition))
                       (invoke-restart 'continue))))
      (clim3-framebuffer:call-posted-function port))
    (setf (refusing-window-p port) t)
    (holds (handler-case (progn (clim3-framebuffer:update-entries port) nil)
             (error () t)))
    (setf (refusing-window-p port) nil)
    (loop repeat updates do (clim3-framebuffer:update-entries port))
    (holds (= (window-attempts port) 2))
    (clim3:disconnect root port)
    (clim3:connect root port)
    (holds (= (window-attempts port) 3))
    (holds (test-entry-alive (clim3-framebuffer:find-zone-entry port root)))
    (clim3:disconnect root port)))

(defclass changing-clipboard-port (clipboard-port)
  ((reads :initform 0 :accessor clipboard-reads)))

(defmethod clim3-ext:system-clipboard-text ((port changing-clipboard-port) selection)
  (if (= (incf (clipboard-reads port)) 1) (call-next-method) "later"))

(defproperty backends.paste-reads-once
    ((contents (gen-member '(:string #\a) '(:object 2) '(:nothing)))
     (hidden-p (gen-boolean)))
    (:suite :clim3.properties.backends :cost :window)
  (let* ((clim3-port::*selections* nil)
         (port (make-instance 'changing-clipboard-port :texts (make-hash-table)))
         (clim3:*port* port)
         (field (clim3-gadgets:text-field :hidden-p hidden-p))
         (object (build-contents contents)))
    (clim3:connect field port)
    (unwind-protect
         (progn
           (clim3:focus field)
           (setf (clim3:clipboard port) object)
           (clim3-gadgets::paste field)
           (holds (= 1 (clipboard-reads port)))
           (holds (equal (or (expected-clipboard-text object) "") (clim3-gadgets:value field))))
      (clim3:disconnect field port))))

(defproperty backends.clx-character-keysyms
    ((key (gen-member '(#xe9 #xe9) '(#x20ac #x20ac) '(#x010003bb #x3bb)
                      '(#x0101f600 #x1f600) '(#x0110ffff #x10ffff)
                      '(#x1b1 #x105) '(#x6c1 #x430) '(#x6ff #x42a) '(#x7f2 #x3c3)
                      '(#x4b1 #x30a2) '(#x5c7 #x627) '(#xce0 #x5d0) '(#xdf9 #xe59)
                      '(#x13bd #x153)
                      '(#x0100d800 nil) '(#x01110000 nil) '(#x1008ff13 nil)
                      '(#xfe51 nil) '(#x1a4 nil) '(#x80 nil) '(#x20 #x20) '(0 nil)))
     (single-p (gen-boolean))
     (state (gen-integer-in 0 #xff)))
    (:suite :clim3.properties.backends)
  (destructuring-bind (keysym code) key
    (holds (equal (clim3-clx-framebuffer::decode-keysyms
                   (make-instance 'clim3-clx-framebuffer::clx-framebuffer-port)
                   (vector keysym (if single-p 0 keysym)) state)
                  (and code (cons (code-char code) (clx-state-names state)))))))
