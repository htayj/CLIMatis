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

;;; An output that fails in one step, and that knows how often it was called.
(defclass failing-output (clim3-sdl::output)
  ((failure :initarg :failure :reader output-failure)
   (calls :initform '() :accessor output-calls)))

(defun call-failing-output (output step)
  (push step (output-calls output))
  (funcall (output-failure output) step)
  nil)

(defmethod clim3-sdl::advance ((output failing-output))
  (call-failing-output output :advance))

(defmethod clim3-sdl::prepare ((output failing-output))
  (call-failing-output output :prepare))

(defun call-without-sdl (wait function)
  "Call FUNCTION, which can run DRIVER-MAIN in this thread. WAIT is called without
arguments when the driver would wait for events."
  (let ((thread (bt:current-thread)))
    (flet ((here (replacement)
             (lambda (original &rest arguments)
               (if (eq (bt:current-thread) thread)
                   (funcall replacement)
                   (apply original arguments)))))
      (call-with-replaced
       'clim3-sdl::initialize-sdl (here (constantly t))
       (lambda ()
         (call-with-replaced
          'clim3-sdl::sdl-quit (here (constantly nil))
          (lambda ()
            (call-with-replaced
             'clim3-sdl::sdl-wait-event-timeout (here wait) function))))))))

(defun planned-condition (kind)
  (ecase kind
    (:memory-fault (make-condition 'sb-sys:memory-fault-error :address 0))
    (:error (make-condition 'clim3-sdl:sdl-error :message "planned"))))

;;; One window fails, and somebody gives the driver a command just before that.
;;; After a memory fault, or if nothing handles the error, the driver ends.
(defproperty backends.no-call-after-a-memory-fault
    ((place (gen-member :advance :prepare :wait)) (kind (gen-member :memory-fault :error)))
    (:suite :clim3.properties.backends)
  (let* ((clim3-sdl::*broken-p* nil)
         (clim3-sdl::*activity* clim3-sdl::*activity*)
         (driver (clim3-sdl::make-driver))
         (mailbox (clim3-port:make-mailbox))
         (promise (clim3-sdl::make-promise))
         (ends-p (or (eq place :wait) (eq kind :memory-fault)))
         (failed-p nil)
         (calls-after 0)
         (waits 0))
    (labels ((fail (step)
               (cond (failed-p
                      (incf calls-after))
                     ((eq step place)
                      (setf failed-p t)
                      (push (cons (constantly '()) promise)
                            (clim3-sdl::driver-commands driver))
                      (error (planned-condition kind)))))
             (wait ()
               (incf waits)
               (fail :wait)
               (setf (clim3-sdl::driver-stop-p driver) t)
               nil))
      (let ((natives (loop for id from 1 to 2
                           collect (clim3-sdl::make-native-window
                                    :id id :entry id :mailbox mailbox
                                    :output (make-instance 'failing-output
                                              :window nil :failure #'fail)))))
        (dolist (native natives)
          (setf (gethash (clim3-sdl::native-window-id native)
                         (clim3-sdl::driver-windows driver))
                native))
        (call-without-sdl #'wait
                          (lambda ()
                            (clim3-sdl::driver-main driver (clim3-sdl::make-promise))))
        (holds failed-p)
        (holds (= (clim3-sdl::driver-error-count driver) 1))
        (holds (eq ends-p clim3-sdl::*broken-p*))
        (holds (eq ends-p (zerop calls-after)))
        (holds (= waits (if (and ends-p (not (eq place :wait))) 0 1)))
        ;; The driver ends in any case.
        (holds (clim3-sdl::driver-finished-p driver))
        (holds (clim3-sdl::promise-done-p promise))
        (holds (typep (clim3-sdl::promise-error promise) 'clim3-sdl:sdl-error))
        (holds (every #'clim3-sdl::native-window-lost-p natives))
        (holds (null (set-exclusive-or '((:lost 1) (:lost 2))
                                       (loop repeat 2
                                             collect (clim3-port:mailbox-pop mailbox))
                                       :test #'equal)))))))

;;; Functions of the libraries are replaced by this one, which is called in the same way
;;; as they are.
(defvar *library-calls* 0)

(cffi:defcallback count-library-call :void ((argument :pointer))
  (declare (ignore argument))
  (incf *library-calls*))

(defun call-with-counted-library (function)
  "Call FUNCTION, and return how often it has destroyed a window of SDL or an object of
Wayland in this thread."
  (let* ((*library-calls* 0)
         (pointer (cffi:callback count-library-call))
         (clim3-sdl::*sdl-destroy-window-pointer* pointer)
         (clim3-sdl::*wayland-symbols* (make-hash-table :test #'equal)))
    (setf (gethash "wl_proxy_destroy" clim3-sdl::*wayland-symbols*) pointer)
    (funcall function)
    *library-calls*))

(defproperty backends.no-window-is-destroyed-after-a-memory-fault
    ((kind (gen-member :memory-fault :error)))
    (:suite :clim3.properties.backends)
  (let ((clim3-sdl::*broken-p* nil)
        (driver (clim3-sdl::make-driver))
        (promise (clim3-sdl::make-promise)))
    (holds (= (if (eq kind :error) 1 0)
              (call-with-counted-library
               (lambda ()
                 (call-with-replaced
                  'clim3-sdl::sdl-create-window
                  (lambda (original &rest arguments)
                    (declare (ignore original arguments))
                    (cffi:make-pointer 1))
                  (lambda ()
                    (call-with-replaced
                     'clim3-sdl::make-output
                     (lambda (original &rest arguments)
                       (declare (ignore original arguments))
                       (error (planned-condition kind)))
                     (lambda ()
                       (clim3-sdl::run-command
                        driver
                        (lambda ()
                          (clim3-sdl::create-native-window
                           driver "" 1 1 :automatic nil nil (constantly t)))
                        promise)))))))))
    (holds (eq clim3-sdl::*broken-p* (eq kind :memory-fault)))
    (holds (typep (clim3-sdl::promise-error promise) 'clim3-sdl:sdl-error))))

;;; Whatever the driver was doing, the cleanup forms on the way out release something.
(defproperty backends.no-cleanup-in-a-library-after-a-memory-fault
    ((place (gen-member :command :event :advance :prepare :wait))
     (kind (gen-member :memory-fault :error)))
    (:suite :clim3.properties.backends)
  (let ((clim3-sdl::*broken-p* nil)
        (clim3-sdl::*activity* clim3-sdl::*activity*)
        (driver (clim3-sdl::make-driver))
        (thread (bt:current-thread))
        (left-p nil))
    (labels ((leave ()
               (setf left-p t)
               (unwind-protect (error (planned-condition kind))
                 (clim3-sdl::sdl-destroy-window (cffi:make-pointer 1))
                 (clim3-sdl::wl-proxy-destroy (cffi:make-pointer 1))))
             (act ()
               (setf (gethash 1 (clim3-sdl::driver-windows driver))
                     (clim3-sdl::make-native-window
                      :id 1 :entry 1 :mailbox (clim3-port:make-mailbox)
                      :output (make-instance 'failing-output
                                :window nil
                                :failure (lambda (step)
                                           (when (eq step place) (leave))))))
               (ecase place
                 (:command (clim3-sdl::run-command driver #'leave (clim3-sdl::make-promise)))
                 (:advance (clim3-sdl::advance-windows driver))
                 (:prepare (clim3-sdl::prepare-windows driver 1000))
                 (:wait (call-without-sdl
                         #'leave
                         (lambda ()
                           (clim3-sdl::driver-main driver (clim3-sdl::make-promise)))))
                 (:event (call-with-replaced
                          'clim3-sdl::translate-event
                          (lambda (original &rest arguments)
                            (if (eq (bt:current-thread) thread)
                                (leave)
                                (apply original arguments)))
                          (lambda ()
                            (clim3-sdl::try-to-translate-event
                             driver (cffi:null-pointer))))))))
      (holds (= (if (eq kind :error) 2 0) (call-with-counted-library #'act)))
      (holds left-p))))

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

(defun call-with-replacements (replacements function)
  "Call FUNCTION while each function in REPLACEMENTS, a list of lists of a name and a
function, is replaced as by CALL-WITH-REPLACED."
  (if (null replacements)
      (funcall function)
      (destructuring-bind ((name replacement) . others) replacements
        (call-with-replaced name replacement
                            (lambda () (call-with-replacements others function))))))

;;; Another thread opens the window. Its caller leaves before that, while that is done, or
;;; when it has the window but not the scale yet.
(defproperty backends.window-of-a-caller-that-left-is-closed
    ((moment (gen-member :never :before :while-opening :with-the-window))
     (reopening-p (gen-boolean)))
    (:suite :clim3.properties.backends)
  (let* ((driver (clim3-sdl::make-driver))
         (windows (clim3-sdl::driver-windows driver))
         (port (make-instance 'clim3-sdl:sdl-port))
         (entry (clim3-framebuffer:make-zone-entry port (clim3:window (clim3:wrap))))
         (posted '()))
    (when reopening-p
      (setf (clim3-sdl::native entry) (clim3-sdl::make-native-window :id 1 :alive-p nil)))
    (flet ((open-window (original &rest arguments)
             (declare (ignore original arguments))
             (values (setf (gethash 2 windows)
                           (clim3-sdl::make-native-window :id 2 :entry entry))
                     10 10 1))
           (close-window (original driver native)
             (declare (ignore original driver))
             (remhash (clim3-sdl::native-window-id native) windows))
           (call-in-driver (original function)
             (declare (ignore original))
             (when (eq moment :before)
               (push function posted)
               (throw 'left nil))
             (multiple-value-prog1 (funcall function driver)
               (when (eq moment :while-opening)
                 (throw 'left nil))))
           (post (original function)
             (declare (ignore original))
             (push function posted))
           (change-scale (original &rest arguments)
             (if (eq moment :with-the-window)
                 (throw 'left nil)
                 (apply original arguments))))
      (call-with-replacements
       `((clim3-sdl::create-native-window ,#'open-window)
         (clim3-sdl::destroy-native-window ,#'close-window)
         (clim3-sdl::call-in-driver ,#'call-in-driver)
         (clim3-sdl::post-to-driver ,#'post)
         (clim3-framebuffer:change-window-scale ,#'change-scale))
       (lambda ()
         (catch 'left
           (clim3-framebuffer:realize-zone-entry port entry 10 10))
         (dolist (function (reverse posted))
           (handler-case (funcall function driver)
             (clim3-sdl:sdl-error () nil))))))
    (holds (= (hash-table-count windows) (if (eq moment :never) 1 0)))))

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
