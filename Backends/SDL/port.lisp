(cl:in-package #:clim3-sdl)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The port.

(defclass sdl-port (clim3-framebuffer:framebuffer-port)
  ())

(defclass sdl-zone-entry (clim3-framebuffer:zone-entry)
  ((%native :initform nil :accessor native)
   ;; The field and whether its composition is still current. Only the
   ;; event loop reads or changes the pair; the driver copies its identity.
   (%text-address :initform nil :accessor text-address)))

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

(defmethod clim3-framebuffer:make-zone-entry ((port sdl-port) zone)
  (make-instance 'sdl-zone-entry :port port :zone zone))

;;; The title of a window that does not have any.
(defparameter *default-title* "CLIM3")

(defun window-title (zone)
  (or (clim3:title zone) *default-title*))

;;; Have the driver destroy what it has opened for ENTRY.
(defun close-abandoned-window (entry)
  (post-to-driver
   (lambda (driver)
     (loop for native in (alexandria:hash-table-values (driver-windows driver))
	   do (when (eq (native-window-entry native) entry)
		(destroy-native-window driver native))))))

(defmethod clim3-framebuffer:realize-zone-entry
    ((port sdl-port) (entry sdl-zone-entry) width height)
  (let ((abandoned-p nil)
	(done-p nil)
	(presentation (presentation)))
    (unwind-protect
	 (multiple-value-bind (native width height scale)
	     (call-in-driver
	      (lambda (driver)
		;; This thread can stop waiting before the driver gets
		;; here, in which case nobody would destroy the window.
		(when abandoned-p
		  (error 'sdl-error :message "the window is not wanted"))
		(create-native-window driver (window-title (clim3-framebuffer:zone entry))
				      width height
				      presentation entry (clim3-ext:event-queue port)
				      (lambda () (clim3-framebuffer:attended-p port)))))
	   (setf (native entry) native
		 (clim3-framebuffer:width entry) width
		 (clim3-framebuffer:height entry) height)
	   (clim3-framebuffer:change-window-scale entry scale)
	   (setf done-p t))
      ;; ENTRY can still have its previous window, which is gone.
      (unless done-p
	(setf abandoned-p t)
	(close-abandoned-window entry)))))

;;; Return true if NATIVE is a window that DRIVER still has.  This is for the
;;; driver thread, which is the one that destroys windows.
(defun current-window-p (driver native)
  (and (native-window-alive-p native)
       (eq native (gethash (native-window-id native) (driver-windows driver)))))

;;; Have the driver call FUNCTION with itself and the native window of
;;; ENTRY, unless that window is gone by the time that the driver gets there.
(defun call-with-native-window (function entry)
  (let ((native (native entry)))
    (when (and (not (null native)) (native-window-alive-p native))
      (handler-case
	  (call-in-driver (lambda (driver)
			    (when (current-window-p driver native)
			      (funcall function driver native))))
	(sdl-error (condition)
	  ;; When the process ends, there is no use in saying that the window
	  ;; could not be destroyed first.
	  (unless (or (native-window-lost-p native) (exiting-p))
	    (error condition)))))))

(defmethod clim3-framebuffer:destroy-zone-entry
    ((port sdl-port) (entry sdl-zone-entry))
  (call-with-native-window #'destroy-native-window entry))

;;; The window system can refuse.  If it does not, there is an event.
(defmethod clim3-framebuffer:request-window-size
    ((port sdl-port) (entry sdl-zone-entry) width height)
  (call-with-native-window
   (lambda (driver native)
     (declare (ignore driver))
     (unless (sdl-set-window-size (native-window-pointer native) width height)
       (sdl-failure "SDL_SetWindowSize")))
   entry))

(defmethod clim3-framebuffer:present
    ((port sdl-port) (entry sdl-zone-entry) pixel-array)
  (call-with-native-window
   (lambda (driver native) (present-pixels driver native pixel-array))
   entry))

(defmethod clim3-framebuffer:present-damage
    ((port sdl-port) (entry sdl-zone-entry) pixel-array damage)
  (call-with-native-window
   (lambda (driver native) (present-pixels driver native pixel-array damage))
   entry))

(defmethod clim3-framebuffer:update-entry-attributes
    ((port sdl-port) (entry sdl-zone-entry) title icon)
  (call-with-native-window
   (lambda (driver native)
     (declare (ignore driver))
     (show-attributes native (or title *default-title*) icon))
   entry))

(defmethod clim3-framebuffer:lost-p ((entry sdl-zone-entry))
  (let ((native (native entry)))
    (and (not (null native)) (native-window-lost-p native))))

;;; Have the driver call FUNCTION with itself.  Return NIL if the
;;; connection to the window system is lost, which the event loop reports.
(defun call-unless-lost (port function)
  (flet ((lost-p ()
	   (some #'clim3-framebuffer:lost-p
		 (clim3-framebuffer:zone-entries port))))
    (unless (lost-p)
      (handler-case (call-in-driver function)
	(sdl-error (condition)
	  (unless (lost-p)
	    (error condition)))))))

(defmethod clim3-ext:system-clipboard-text ((port sdl-port) selection)
  (call-unless-lost port (lambda (driver)
			   (declare (ignore driver))
			   (read-selection selection))))

(defmethod (setf clim3-ext:system-clipboard-text)
    (text (port sdl-port) selection)
  (call-unless-lost port (lambda (driver)
			   (declare (ignore driver))
			   (write-selection selection (or text ""))))
  text)

;;; SDL has one cursor for all windows.
(defmethod clim3-ext:set-cursor ((port sdl-port) window cursor)
  (declare (ignore window))
  (post-to-driver (lambda (driver) (show-cursor driver cursor))))

;;; Capture the field here, never on the driver thread. A move of its
;;; caret keeps the address. A cancellation starts another composition,
;;; even if focus has come back to the same field before the driver runs.
(defun post-text-input (port window kind area cancel-p)
  (let ((entry (clim3-framebuffer:find-zone-entry port window)))
    (unless (or (null entry) (null (native entry)))
      (let ((native (native entry))
	    (field (and (or kind cancel-p) (clim3-ext:focused-zone port window)))
	    (old (text-address entry)))
	(when (or cancel-p (not (eq (car old) field)))
	  (when old (setf (cdr old) nil))
	  (setf (text-address entry) (and field (cons field t))))
	(let ((address (text-address entry)))
	  (post-to-driver
	   (lambda (driver)
	     (change-text-input driver native kind area address cancel-p))))))))

(defmethod clim3-ext:set-text-input ((port sdl-port) window kind area)
  (post-text-input port window kind area nil))

(defmethod clim3-ext:cancel-composition ((port sdl-port) window)
  (post-text-input port window nil nil t))

(defmethod clim3-ext:standard-key-decoder
    ((port sdl-port) key-code modifiers)
  (decode-key key-code modifiers))

(defmethod clim3-ext:standard-button-decoder
    ((port sdl-port) button-code modifiers)
  (decode-button button-code modifiers))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Functions for testing.

(defun entry-of (zone port)
  (or (clim3-framebuffer:find-zone-entry port zone)
      (error "The zone ~s is not connected to the port ~s." zone port)))

;;; A saved entry can still look alive, and another driver can have reused
;;; its window number. Check identity on the driver, before using the output
;;; or building an event. Do not start a driver just to inspect an old entry.
(defun call-with-test-window (native function)
  (flet ((stale () (error 'sdl-error :message "The window is no longer current.")))
    (unless (and native *driver* (native-window-alive-p native)) (stale))
    (call-in-driver (lambda (driver)
		      (unless (current-window-p driver native) (stale))
		      (funcall function native)))))

(defmacro with-test-window ((name native) &body body)
  `(call-with-test-window ,native (lambda (,name) ,@body)))

;;; The number of seconds to wait until the window system wants the most
;;; recent pixels.  It never does for a window that nobody can see.
(defparameter *settling-time* 1)

;;; Return the pixels that the window system was given for the window of
;;; ZONE.
(defun read-window-pixels (zone port)
  (let ((native (native (entry-of zone port))))
    (flet ((ask (function)
	     (with-test-window (window native)
	       (funcall function (native-window-output window)))))
      (loop repeat (ceiling *settling-time* 1/200)
	    until (ask #'settled-p)
	    do (sleep 1/200))
      (ask #'read-output-pixels))))

;;; WIDTH and HEIGHT are in units.
(defun resize-window (zone port width height)
  (clim3-framebuffer:request-window-size port (entry-of zone port) width height))

;;; Return the kind of text that SDL gives us for the window of ZONE, and
;;; the area of the caret as a list, or NIL if it is not active.
(defun window-text-input (zone port)
  (call-with-native-window
   (lambda (driver native)
     (declare (ignore driver))
     (let ((window (native-window-pointer native)))
       (if (not (sdl-text-input-active window))
	   nil
	   (cffi:with-foreign-objects ((rectangle :int 4) (cursor :int))
	     (sdl-get-text-input-area window rectangle cursor)
	     (values (native-window-text-kind native)
		     (loop for i from 0 below 4
			   collect (cffi:mem-aref rectangle :int i)))))))
   (entry-of zone port)))

;;; Have SDL deliver an event for the window of ZONE, as if the window
;;; system had sent it.  HPOS and VPOS are in units.  The memory for TEXT is
;;; never freed, because nobody knows when SDL is done with it.
(defun inject-event (zone port kind &key (hpos 0) (vpos 0) (button 1)
				      (scancode 4) (key 0) (modifiers 0) (ticks 1)
				      (horizontal-ticks 0) (click-count 1)
				      repeat-p (text "") (cursor -1))
  (with-test-window (native (native (entry-of zone port)))
    (with-zeroed-event (event)
      (setf (cffi:mem-ref event :uint32 0)
	    (ecase kind
	      (:motion +event-mouse-motion+)
	      (:button-press +event-mouse-button-down+)
	      (:button-release +event-mouse-button-up+)
	      (:wheel +event-mouse-wheel+)
	      (:key-press +event-key-down+)
	      (:key-release +event-key-up+)
	      (:text +event-text-input+)
	      (:composition +event-text-editing+)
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
	       (cffi:mem-ref event :uint32 28) key
	       (cffi:mem-ref event :uint16 32) modifiers
	       (cffi:mem-ref event :uint8 36) (if (eq kind :key-press) 1 0)
	       (cffi:mem-ref event :uint8 37) (if repeat-p 1 0)))
	((:text :composition)
	 (setf (cffi:mem-ref event :pointer 24)
	       (cffi:foreign-string-alloc text :encoding :utf-8))
	 (when (eq kind :composition)
	   (setf (cffi:mem-ref event :int32 32) cursor
		 (cffi:mem-ref event :int32 36) 0)))
	((:leave :focus-in :focus-out :exposed :close)
	 nil))
      ;; As in WAKE, this thread must not leave SDL in the middle.
      (unless (clim3-runtime:without-leaving (sdl-push-event event))
	(sdl-failure "SDL_PushEvent")))))
