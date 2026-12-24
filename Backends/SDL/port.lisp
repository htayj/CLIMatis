(cl:in-package #:clim3-sdl)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The port.

(defclass sdl-port (clim3-framebuffer:framebuffer-port)
  ((%mailbox :initform (make-mailbox) :reader mailbox)
   ;; The number of invocations of the event loop that are active.
   (%loop-depth :initform 0 :accessor loop-depth)
   ;; The time at which the event loop last asked for an event.
   (%last-poll :initform 0 :accessor last-poll)))

(defclass sdl-zone-entry (clim3-framebuffer:zone-entry)
  ((%native :initform nil :accessor native)))

(defmethod clim3:make-port ((display-server (eql :sdl)))
  (ensure-driver)
  (make-instance 'sdl-port))

(clim3-ext:register-display-server
 :sdl 20
 (lambda ()
   (and (flet ((set-p (name)
		 (let ((value (uiop:getenv name)))
		   (and (not (null value)) (string/= value "")))))
	  (or (set-p "WAYLAND_DISPLAY") (set-p "DISPLAY")))
	(library-available-p))))

;;; The number of seconds without the event loop asking for an event
;;; after which we consider that no thread is looking after the port.
(defparameter *unattended-seconds* 3)

(defun attended-p (port)
  (and (plusp (loop-depth port))
       (< (- (get-internal-real-time) (last-poll port))
	  (* *unattended-seconds* internal-time-units-per-second))))

(defmethod clim3-framebuffer:make-zone-entry ((port sdl-port) zone)
  (make-instance 'sdl-zone-entry :port port :zone zone))

(defmethod clim3-framebuffer:realize-zone-entry
    ((port sdl-port) (entry sdl-zone-entry) width height)
  (let ((abandoned-p nil))
    (unwind-protect
	 (multiple-value-bind (native width height)
	     (call-in-driver
	      (lambda (driver)
		;; This thread can stop waiting before the driver gets
		;; here, in which case nobody would destroy the window.
		(when abandoned-p
		  (error 'sdl-error :message "the window is not wanted"))
		(create-native-window driver "CLIM3" width height
				      entry (mailbox port)
				      (lambda () (attended-p port)))))
	   (setf (native entry) native
		 (clim3-framebuffer:width entry) width
		 (clim3-framebuffer:height entry) height))
      (when (null (native entry))
	(setf abandoned-p t)
	(post-to-driver
	 (lambda (driver)
	   (let ((native (find entry (alexandria:hash-table-values
				      (driver-windows driver))
			       :key #'native-window-entry :test #'eq)))
	     (unless (null native)
	       (destroy-native-window driver native)))))))))

(defmethod clim3-framebuffer:destroy-zone-entry
    ((port sdl-port) (entry sdl-zone-entry))
  (let ((native (native entry)))
    (unless (null native)
      (call-in-driver
       (lambda (driver) (destroy-native-window driver native))))))

(defmethod clim3-framebuffer:present
    ((port sdl-port) (entry sdl-zone-entry) pixel-array)
  (let ((native (native entry)))
    (unless (null native)
      (call-in-driver
       (lambda (driver) (present-pixels driver native pixel-array))))))

(defmethod clim3-ext:standard-key-decoder
    ((port sdl-port) key-code modifiers)
  (decode-key key-code modifiers))

(defmethod clim3-ext:standard-button-decoder
    ((port sdl-port) button-code modifiers)
  (decode-button button-code modifiers))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Handling events.

(defun connected-p (port entry)
  (member entry (clim3-framebuffer:zone-entries port) :test #'eq))

(defmethod clim3:call-in-event-loop ((port sdl-port) function)
  (cond ((null (clim3-framebuffer:zone-entries port))
	 nil)
	(t
	 (mailbox-push (mailbox port) (list :call nil function))
	 t)))

(defun dispatch-event (port event)
  (destructuring-bind (kind entry &rest arguments) event
    (when (or (eq kind :call) (connected-p port entry))
      (ecase kind
	(:call
	 (destructuring-bind (function) arguments
	   (funcall function)))
	(:motion
	 (destructuring-bind (hpos vpos &rest modifiers) arguments
	   (apply #'clim3-framebuffer:handle-pointer-position
		  entry hpos vpos modifiers)))
	(:leave
	 (clim3-framebuffer:handle-pointer-leave entry))
	(:focus-in
	 (clim3-framebuffer:handle-focus-in entry))
	(:focus-out
	 (clim3-framebuffer:handle-focus-out entry))
	(:resize
	 (destructuring-bind (width height) arguments
	   (clim3-framebuffer:handle-resize entry width height)))
	((:button-press :button-release)
	 (destructuring-bind (button modifiers hpos vpos click-count) arguments
	   (clim3-framebuffer:handle-pointer-position
	    entry hpos vpos :modifiers modifiers)
	   (funcall (if (eq kind :button-press)
			#'clim3-framebuffer:handle-button-press
			#'clim3-framebuffer:handle-button-release)
		    entry button modifiers :click-count click-count)))
	(:scroll
	 (destructuring-bind (dx dy modifiers hpos vpos hsteps vsteps) arguments
	   (clim3-framebuffer:handle-pointer-position
	    entry hpos vpos :modifiers modifiers)
	   (clim3-framebuffer:handle-scroll
	    entry dx dy modifiers :hsteps hsteps :vsteps vsteps)))
	(:key-press
	 (destructuring-bind (key modifiers &key repeat-p) arguments
	   (clim3-framebuffer:handle-key-press
	    entry key modifiers :repeat-p repeat-p)))
	(:key-release
	 (destructuring-bind (key modifiers) arguments
	   (clim3-framebuffer:handle-key-release entry key modifiers)))
	((:close :closed)
	 (clim3-framebuffer:handle-close-request entry))))))

;;; The number of seconds to spend handling events before the windows
;;; are updated.  Events can arrive faster than they are handled, so
;;; waiting for the mailbox to be empty could take forever.
(defparameter *batch-seconds* 1/100)

;;; Bring the windows of PORT up to date, wait for at most TIMEOUT
;;; seconds for an event, handle the events that have arrived for at
;;; most *BATCH-SECONDS* seconds, and bring the windows up to date
;;; again.  At least one event is handled if there is one, and events
;;; that remain are left for the next call.  Return the number of events
;;; handled.  The event loop consists of calling this function over and
;;; over, and a program that has a loop of its own can call it from
;;; there.
(defun process-events (port &key (timeout 0))
  (let ((clim3:*port* port)
	(mailbox (mailbox port))
	(count 0))
    (clim3-framebuffer:update-entries port)
    (setf (last-poll port) (get-internal-real-time))
    (let* ((event (mailbox-pop mailbox :timeout timeout))
	   (deadline (+ (get-internal-real-time)
			(* *batch-seconds* internal-time-units-per-second))))
      (loop until (null event)
	    do (incf count)
	       (dispatch-event port event)
	       (setf (last-poll port) (get-internal-real-time))
	       (setf event (if (< (last-poll port) deadline)
			       (mailbox-pop mailbox)
			       nil))))
    (unless (zerop count)
      (clim3-framebuffer:update-entries port))
    count))

(defmethod clim3:event-loop ((port sdl-port))
  (incf (loop-depth port))
  (unwind-protect
       (loop (process-events port :timeout 1/2))
    (decf (loop-depth port))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Functions for testing.

(defun entry-of (zone port)
  (or (clim3-framebuffer:find-zone-entry port zone)
      (error "The zone ~s is not connected to the port ~s." zone port)))

;;; Return what SDL draws in the window of ZONE.
(defun read-window-pixels (zone port)
  (let ((native (native (entry-of zone port))))
    (call-in-driver (lambda (driver) (read-native-pixels driver native)))))

(defun resize-window (zone port width height)
  (let ((native (native (entry-of zone port))))
    (call-in-driver
     (lambda (driver)
       (declare (ignore driver))
       (unless (sdl-set-window-size (native-window-pointer native)
				    width height)
	 (sdl-failure "SDL_SetWindowSize"))))))

;;; Have SDL deliver an event for the window of ZONE, as if the window
;;; system had sent it.
(defun inject-event (zone port kind &key (hpos 0) (vpos 0) (button 1)
				      (scancode 4) (modifiers 0) (ticks 1)
				      (horizontal-ticks 0) (click-count 1)
				      repeat-p)
  (let ((native (native (entry-of zone port))))
    (with-zeroed-event (event)
      (setf (cffi:mem-ref event :uint32 0)
	    (ecase kind
	      (:motion +event-mouse-motion+)
	      (:button-press +event-mouse-button-down+)
	      (:button-release +event-mouse-button-up+)
	      (:wheel +event-mouse-wheel+)
	      (:key-press +event-key-down+)
	      (:key-release +event-key-up+)
	      (:leave +event-window-mouse-leave+)
	      (:focus-in +event-window-focus-gained+)
	      (:focus-out +event-window-focus-lost+)
	      (:exposed +event-window-exposed+)
	      (:close +event-window-close-requested+)))
      (setf (cffi:mem-ref event :uint32 16) (native-window-id native))
      (ecase kind
	(:motion
	 (setf (cffi:mem-ref event :float 28) (float hpos 1f0)
	       (cffi:mem-ref event :float 32) (float vpos 1f0)))
	((:button-press :button-release)
	 (setf (cffi:mem-ref event :uint8 24) button
	       (cffi:mem-ref event :uint8 25) (if (eq kind :button-press) 1 0)
	       (cffi:mem-ref event :uint8 26) click-count
	       (cffi:mem-ref event :float 28) (float hpos 1f0)
	       (cffi:mem-ref event :float 32) (float vpos 1f0)))
	(:wheel
	 (setf (cffi:mem-ref event :float 24) (float horizontal-ticks 1f0)
	       (cffi:mem-ref event :float 28) (float ticks 1f0)
	       (cffi:mem-ref event :float 36) (float hpos 1f0)
	       (cffi:mem-ref event :float 40) (float vpos 1f0)
	       (cffi:mem-ref event :int32 44) (truncate horizontal-ticks)
	       (cffi:mem-ref event :int32 48) (truncate ticks)))
	((:key-press :key-release)
	 (setf (cffi:mem-ref event :int 24) scancode
	       (cffi:mem-ref event :uint16 32) modifiers
	       (cffi:mem-ref event :uint8 36) (if (eq kind :key-press) 1 0)
	       (cffi:mem-ref event :uint8 37) (if repeat-p 1 0)))
	((:leave :focus-in :focus-out :exposed :close)
	 nil))
      (unless (sdl-push-event event)
	(sdl-failure "SDL_PushEvent")))))
