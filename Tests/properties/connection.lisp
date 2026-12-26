(cl:in-package #:clim3-properties)

;;; Properties of the SDL backend when the compositor goes away. Each trial has
;;; a compositor of its own, and the driver must connect to the next one.

(defun connection-skip-reason ()
  (or (sdl-skip-reason)
      (when (string= (or (uiop:getenv "WAYLAND_DISPLAY") "") "")
        "there is no Wayland display")
      (when (null (ignore-errors (uiop:run-program '("sway" "--version"))
                                 t))
        "sway is not installed")
      (when clim3-sdl::*broken-p*
        "a library that SDL uses failed when an earlier compositor was killed")))

(defun disconnect-driver ()
  "Have the driver believe that the connection was lost, and wait for its end."
  (let ((driver clim3-sdl::*driver*))
    (unless (or (null driver) (clim3-sdl::driver-finished-p driver))
      (clim3-sdl::with-zeroed-event (event)
        (setf (cffi:mem-ref event :uint32 0) clim3-sdl::+event-quit+)
        (sb-sys:without-interrupts (clim3-sdl::sdl-push-event event)))
      (bt:join-thread (clim3-sdl::driver-thread driver)))))

(defun wait-until (predicate &optional (seconds 20))
  (loop with end = (+ (wall-now) seconds)
        thereis (funcall predicate)
        while (< (wall-now) end)
        do (sleep 1/100)))

(defun call-with-own-compositor (function)
  "Call FUNCTION with a function that kills the compositor."
  (let ((directory (string-right-trim
                    '(#\Newline)
                    (uiop:run-program '("mktemp" "-d" "/tmp/clim3-connection.XXXXXX")
                                      :output :string)))
        (saved (loop for name in '("XDG_RUNTIME_DIR" "WAYLAND_DISPLAY")
                     collect (cons name (uiop:getenv name))))
        (process nil))
    (flet ((kill-compositor ()
             (when (uiop:process-alive-p process)
               (sb-posix:kill (uiop:process-info-pid process) sb-posix:sigkill))))
      (disconnect-driver)
      (unwind-protect
           (progn
             ;; An X server would leave its socket behind when the compositor is killed, and
             ;; these sockets are shared with the desktop.
             (with-open-file (stream (format nil "~A/config" directory) :direction :output)
               (write-line "xwayland disable" stream))
             (setf process
                   (uiop:launch-program
                    (list "env" "-u" "DISPLAY" "-u" "WAYLAND_DISPLAY" "-u" "SWAYSOCK"
                          (format nil "XDG_RUNTIME_DIR=~A" directory)
                          "WLR_BACKENDS=headless"
                          (format nil "WLR_RENDERER=~A"
                                  (if (probe-file "/dev/dri/renderD128") "gles2" "pixman"))
                          "WLR_LIBINPUT_NO_DEVICES=1" "sway" "-c"
                          (format nil "~A/config" directory))))
             (unless (wait-until (lambda ()
                                   (probe-file (format nil "~A/wayland-1" directory))))
               (error "The compositor did not start."))
             (sb-posix:setenv "XDG_RUNTIME_DIR" directory 1)
             (sb-posix:setenv "WAYLAND_DISPLAY" "wayland-1" 1)
             (with-driver-diagnosis ()
               (funcall function #'kill-compositor)))
        (loop for (name . value) in saved
              do (sb-posix:setenv name value 1))
        (when process
          (kill-compositor)
          (uiop:wait-process process))
        (disconnect-driver)
        (uiop:delete-directory-tree (uiop:ensure-directory-pathname directory)
                                    :validate t)))))

(defclass lost-application (clim3:standard-application)
  ((%veto-p :initarg :veto-p :reader veto-p*)
   (%exit-count :initform 0 :accessor exit-count)
   (%zone :initform (clim3:wrap) :reader lost-zone)))

(defmethod clim3:make-application-window ((application lost-application))
  (clim3:brick 300 200 (lost-zone application)))

(defmethod clim3:exit-application ((application lost-application))
  (incf (exit-count application))
  (unless (veto-p* application)
    (call-next-method)))

(defun driver-idle-p ()
  "True if no driver thread is left to use the processor."
  (wait-until (lambda ()
                (notany (lambda (thread)
                          (equal (bt:thread-name thread) "CLIM3 SDL driver"))
                        (bt:all-threads)))))

(defun run-until-loss (veto-p busy-p wait)
  "Run an application, kill its compositor when WAIT returns, and return the
application and what went wrong, or NIL, when it has ended."
  (call-with-own-compositor
   (lambda (kill)
     (let* ((application (make-instance 'lost-application :veto-p veto-p))
            (port (clim3:make-port :sdl))
            (stop-p nil)
            (thread (bt:make-thread
                     (lambda ()
                       (handler-case (clim3:run-application application :port port)
                         (error (condition) (princ-to-string condition)))))))
       (labels ((repaint ()
                  (setf (clim3:children (lost-zone application))
                        (clim3:opaque (clim3:make-color (random 1.0) 0 0)))
                  (unless stop-p (clim3:call-in-event-loop port #'repaint))))
         (unwind-protect
              (progn
                (when busy-p
                  (wait-until (lambda () (clim3-framebuffer:zone-entries port)))
                  (clim3:call-in-event-loop port #'repaint))
                (funcall wait)
                (funcall kill)
                (holds (wait-until (lambda () (not (bt:thread-alive-p thread)))))
                (holds (null (clim3-framebuffer:zone-entries port)))
                (holds (driver-idle-p))
                (values application (bt:join-thread thread)))
           (setf stop-p t)
           (when (bt:thread-alive-p thread)
             (bt:destroy-thread thread))))))))

(defproperty connection.loss-ends-an-application
    ((delay (gen-integer-in 0 150)) (veto-p (gen-member nil t))
     (busy-p (gen-member nil t)))
    (:suite :clim3.properties.connection :cost :window
     :skip-when (connection-skip-reason))
  ;; Without a graphics processor, Mesa can also fail when the connection is
  ;; lost while it shows a frame. No later trial of this process can work.
  (unless (classify (and clim3-sdl::*broken-p* :library-has-failed))
    (multiple-value-bind (application problem)
        (run-until-loss veto-p busy-p
                        (lambda ()
                          (holds (wait-until
                                  (lambda ()
                                    (plusp (clim3-sdl::driver-present-count
                                            clim3-sdl::*driver*)))))
                          (sleep (/ delay 1000))))
      (holds (null problem))
      (holds (zerop (shared-mapping-count)))
      (holds (= (exit-count application) 1)))))

;;; Nobody runs an event loop when the connection is lost. Each root zone is
;;; reported the next time that events are handled, and the port can be used
;;; again with another compositor.
(defproperty connection.loss-is-reported-later
    ((count (gen-integer-in 1 3)))
    (:suite :clim3.properties.connection :cost :window
     :skip-when (connection-skip-reason))
  (let ((port nil) (zones '()) (reported '()))
    (call-with-own-compositor
     (lambda (kill)
       (setf port (clim3:make-port :sdl))
       (loop repeat count
             do (push (clim3:brick 50 50 (clim3:opaque (clim3:make-color 0 0 1))) zones)
                (clim3:connect (first zones) port))
       (clim3-sdl:process-events port)
       (funcall kill)
       (holds (driver-idle-p))
       (loop repeat (1+ count)
             do (with-simple-restart (abort "Go on.")
                  (handler-bind ((clim3:connection-lost
                                   (lambda (condition)
                                     (push (clim3:zone condition) reported))))
                    (clim3-sdl:process-events port))))
       (holds (null (set-exclusive-or zones reported)))
       (holds (= (length reported) count))
       (holds (null (clim3-framebuffer:zone-entries port)))))
    (call-with-own-compositor
     (lambda (kill)
       (declare (ignore kill))
       (let ((zone (first zones)))
         (clim3:connect zone port)
         (unwind-protect
              (progn (sdl-settle port)
                     ;; The compositor has just been started, and it can give
                     ;; the window another size later.
                     (holds (settle-until
                             port
                             (lambda ()
                               (null (first-difference
                                      (clim3-sdl:read-window-pixels zone port)
                                      (shown-pixels (clim3-framebuffer:find-zone-entry
                                                     port zone))))))))
           (clim3:disconnect zone port)))))))

(defun shared-memory-expected-p ()
  (not (eq (clim3-sdl::presentation) :renderer)))

;;; With shared memory, no library is there that could fail.
(defproperty connection.loss-while-opening-is-survived
    ((delay (gen-integer-in 0 60)))
    (:suite :clim3.properties.connection :cost :window
     :skip-when (or (connection-skip-reason)
                    (unless (shared-memory-expected-p)
                      "the renderer can break the process")))
  (multiple-value-bind (application problem)
      (run-until-loss nil nil (lambda () (sleep (/ delay 1000))))
    (classify (if problem :lost-before-the-window-was-open :lost-later))
    (holds (if (null problem)
               (= (exit-count application) 1)
               (or (search "connection to the window system was lost" problem)
                   ;; The compositor was gone before the application connected.
                   (search "SDL_Init failed" problem))))
    (holds (not clim3-sdl::*broken-p*))
    (holds (zerop (shared-mapping-count)))))

;;; Mesa accesses memory that is not there when the connection is lost while it
;;; prepares to draw in a new window. This test is the last one, because SDL can
;;; not be used any more in this process if that happens.
(5am:def-test connection.loss-while-a-window-opens
    (:suite :clim3.properties.connection)
  (if (connection-skip-reason)
      (5am:skip (connection-skip-reason))
      (multiple-value-bind (application problem)
          (run-until-loss nil nil (lambda () (sleep 1/50)))
        (5am:is (if (null problem)
                    (= (exit-count application) 1)
                    (search "connection to the window system was lost" problem)))
        (when (shared-memory-expected-p)
          (5am:is-false clim3-sdl::*broken-p*))
        (when clim3-sdl::*broken-p*
          (5am:signals clim3-sdl:sdl-error (clim3:make-port :sdl))))))
