(cl:in-package #:clim3-sdl)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The driver.
;;;
;;; SDL requires that the functions that deal with windows and events
;;; all be called from the same thread.  The thread that runs the
;;; event loop of a port is whatever thread the application happens to
;;; use, and it can be stopped for a long time, for instance while the
;;; debugger is active.  For those reasons, a single thread, called
;;; the driver, makes every call to SDL, for as long as the Lisp image
;;; exists.
;;;
;;; The driver waits for events from SDL.  It translates each one to a
;;; list and puts that list in the mailbox of the port that the window
;;; of the event belongs to.  It answers the window system even when
;;; no application thread is running, and it shows the most recent
;;; contents of a window again whenever the window system asks for it.
;;;
;;; Another thread has the driver do something by giving it a command,
;;; which is a function without parameters, and by then waiting for
;;; the result.

(define-condition driver-unresponsive (sdl-error)
  ())

(defstruct promise
  (lock (bt:make-lock "CLIM3 SDL promise"))
  (condition (bt:make-condition-variable :name "CLIM3 SDL promise"))
  (done-p nil)
  (values '())
  (error nil))

(defstruct driver
  (thread nil)
  (lock (bt:make-lock "CLIM3 SDL driver"))
  ;; A list of commands, each one a CONS of a function and a promise.
  (commands '())
  ;; The type of the SDL event that we use to wake the driver up.
  (wake-type 0)
  ;; True if the connection to the window system was lost.  The driver
  ;; then executes no more commands, and its thread ends.
  (finished-p nil)
  ;; Maps the SDL identity of each window to its NATIVE-WINDOW.
  (windows (make-hash-table))
  ;; Maps the name of each cursor that has been used to an SDL cursor.
  (cursors (make-hash-table))
  (event-count 0)
  (present-count 0)
  (error-count 0)
  (last-error nil))

(defstruct native-window
  id
  pointer
  renderer
  (texture nil)
  (texture-width 0)
  (texture-height 0)
  ;; The zone entry that the events of this window are for.
  entry
  mailbox
  ;; A function without parameters that returns true if some thread
  ;; is running the event loop of the port of this window.
  pumping-p
  (alive-p t)
  ;; True if the window is gone because the connection was lost.
  (lost-p nil))

(defvar *driver* nil)

;;; True if a function of SDL, or of a library that it uses, accessed
;;; memory that is not there.  Such a function can hold locks and leave
;;; anything in disorder, so SDL is not called again in this process.
(defvar *broken-p* nil)

(defvar *driver-lock* (bt:make-lock "CLIM3 SDL driver start"))

;;; What the driver does right now, and since when.  The first element is
;;; a string, or a function that some other thread wants to have called.
(defvar *activity* '("not started" . 0))

(defun note-activity (activity)
  (setf *activity* (cons activity (get-internal-real-time))))

(defun describe-activity ()
  (destructuring-bind (activity . start) *activity*
    (format nil "for ~,1f seconds, it has been ~a"
	    (/ (- (get-internal-real-time) start)
	       internal-time-units-per-second)
	    (if (functionp activity)
		(format nil "executing ~s"
			(nth-value 2 (function-lambda-expression activity)))
		activity))))

;;; The number of seconds to wait for the driver to execute a command.
(defparameter *command-timeout* 30)

(defun fulfill (promise values error)
  (bt:with-lock-held ((promise-lock promise))
    (setf (promise-values promise) values
	  (promise-error promise) error
	  (promise-done-p promise) t)
    (bt:condition-notify (promise-condition promise))))

;;; Wait until PROMISE is done and return NIL, or return a string that
;;; says why it is not going to be.  Only time during which this thread
;;; can run counts.  When the entire process has been stopped for a while,
;;; for instance because the machine was suspended, the driver has not had
;;; a chance to answer.
(defun wait-for-promise (promise thread)
  (let ((step 1/4)
	(waited 0))
    (bt:with-lock-held ((promise-lock promise))
      (loop until (promise-done-p promise)
	    do (let ((start (get-internal-real-time)))
		 (bt:condition-wait (promise-condition promise)
				    (promise-lock promise)
				    :timeout step)
		 (incf waited
		       (min step (/ (- (get-internal-real-time) start)
				    internal-time-units-per-second))))
	       (cond ((promise-done-p promise)
		      nil)
		     ((not (bt:thread-alive-p thread))
		      (return "the driver thread is no longer running"))
		     ((> waited *command-timeout*)
		      (return (format nil "the driver thread did not answer ~
					   within ~d seconds; ~a"
				      *command-timeout*
				      (describe-activity)))))))))

;;; Wait for PROMISE and return its values, or signal its error.
(defun await (promise thread)
  (let ((problem (wait-for-promise promise thread)))
    ;; The error may bring up the debugger, and the driver must be able
    ;; to go on meanwhile, so this thread can not hold the lock here.
    (unless (null problem)
      (error 'driver-unresponsive :message problem)))
  (if (null (promise-error promise))
      (values-list (promise-values promise))
      (error (promise-error promise))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; SDL events.

(defconstant +event-size+ 128)

(defconstant +event-quit+ #x100)
(defconstant +event-window-exposed+ #x204)
(defconstant +event-window-resized+ #x206)
(defconstant +event-window-pixel-size-changed+ #x207)
(defconstant +event-window-mouse-leave+ #x20d)
(defconstant +event-window-focus-gained+ #x20e)
(defconstant +event-window-focus-lost+ #x20f)
(defconstant +event-window-close-requested+ #x210)
(defconstant +event-key-down+ #x300)
(defconstant +event-key-up+ #x301)
(defconstant +event-mouse-motion+ #x400)
(defconstant +event-mouse-button-down+ #x401)
(defconstant +event-mouse-button-up+ #x402)
(defconstant +event-mouse-wheel+ #x403)

(defmacro with-zeroed-event ((event) &body body)
  `(cffi:with-foreign-object (,event :uint8 +event-size+)
     (loop for i from 0 below +event-size+
	   do (setf (cffi:mem-aref ,event :uint8 i) 0))
     ,@body))

(defun event-type (event)
  (cffi:mem-ref event :uint32 0))

(defun event-window-id (event)
  (cffi:mem-ref event :uint32 16))

;;; The driver thread sleeps in SDL, so we wake it up with an event.
;;; The function SDL_PushEvent can be called from any thread.  It has a
;;; lock while it adds the event, and a thread that is interrupted there
;;; and does not return would keep that lock for ever, so interrupts
;;; have to wait.
(defun wake (driver)
  (sb-sys:without-interrupts
    (with-zeroed-event (event)
      (setf (cffi:mem-ref event :uint32 0) (driver-wake-type driver))
      (sdl-push-event event))))

;;; The modifiers that select which character a key gives.
(defconstant +level-modifiers+
  (logior +mod-shift+ +mod-caps+ +mod-mode+ +mod-num+))

;;; Return the key code and the modifier state to pass to the key
;;; handler for a key event.
(defun translate-key (event)
  (let* ((scancode (cffi:mem-ref event :int 24))
	 (modifiers (cffi:mem-ref event :uint16 32))
	 (plain (sdl-get-key-from-scancode scancode 0 nil))
	 (key (sdl-get-key-from-scancode
	       scancode (logand modifiers +level-modifiers+) nil)))
    (values key
	    (if (= key plain)
		modifiers
		(logandc2 modifiers +mod-shift+)))))

(defun window-size (window)
  (cffi:with-foreign-objects ((width :int) (height :int))
    (unless (sdl-get-window-size window width height)
      (sdl-failure "SDL_GetWindowSize"))
    (values (cffi:mem-ref width :int) (cffi:mem-ref height :int))))

(defun translate-event (driver event)
  (let* ((type (event-type event))
	 (native (gethash (event-window-id event) (driver-windows driver))))
    (when (= type +event-quit+)
      (finish-driver driver)
      (return-from translate-event))
    (incf (driver-event-count driver))
    (unless (or (null native) (not (native-window-alive-p native)))
      (let ((entry (native-window-entry native)))
	(flet ((deliver (kind &rest arguments)
		 (mailbox-push (native-window-mailbox native)
			       (list* kind entry arguments)))
	       (pointer-position (hpos-offset vpos-offset)
		 (values (floor (cffi:mem-ref event :float hpos-offset))
			 (floor (cffi:mem-ref event :float vpos-offset)))))
	  (cond
	    ((= type +event-window-exposed+)
	     (redraw driver native))
	    ((or (= type +event-window-resized+)
		 (= type +event-window-pixel-size-changed+))
	     (multiple-value-bind (width height)
		 (window-size (native-window-pointer native))
	       (deliver :resize width height))
	     (redraw driver native))
	    ((= type +event-window-mouse-leave+)
	     (deliver :leave))
	    ((= type +event-window-focus-gained+)
	     (deliver :focus-in))
	    ((= type +event-window-focus-lost+)
	     (deliver :focus-out))
	    ((= type +event-window-close-requested+)
	     (cond ((funcall (native-window-pumping-p native))
		    (deliver :close))
		   (t
		    ;; No thread is there to decide, so the window goes
		    ;; away and the port tidies up the next time it is
		    ;; used.
		    (destroy-native-window driver native)
		    (deliver :closed))))
	    ((= type +event-key-down+)
	     (multiple-value-bind (key modifiers) (translate-key event)
	       (if (zerop (cffi:mem-ref event :uint8 37))
		   (deliver :key-press key modifiers)
		   (deliver :key-press key modifiers :repeat-p t))))
	    ((= type +event-key-up+)
	     (multiple-value-bind (key modifiers) (translate-key event)
	       (deliver :key-release key modifiers)))
	    ((= type +event-mouse-motion+)
	     (multiple-value-bind (hpos vpos) (pointer-position 28 32)
	       (deliver :motion hpos vpos :modifiers (sdl-get-mod-state))))
	    ((or (= type +event-mouse-button-down+)
		 (= type +event-mouse-button-up+))
	     (let ((button (cffi:mem-ref event :uint8 24)))
	       (multiple-value-bind (hpos vpos) (pointer-position 28 32)
		 (deliver (if (= type +event-mouse-button-down+)
			      :button-press
			      :button-release)
			  ;; The codes 4 to 7 are for the scroll wheel.
			  (if (<= button 3) button (+ button 4))
			  (sdl-get-mod-state)
			  hpos vpos
			  (max 1 (cffi:mem-ref event :uint8 26))))))
	    ((= type +event-mouse-wheel+)
	     ;; SDL counts away from the user and to the right as
	     ;; positive.
	     (let ((sign (if (= (cffi:mem-ref event :uint32 32) 1) -1 1)))
	       (multiple-value-bind (hpos vpos) (pointer-position 36 40)
		 (deliver :scroll
			  (* sign (cffi:mem-ref event :float 24))
			  (* (- sign) (cffi:mem-ref event :float 28))
			  (sdl-get-mod-state)
			  hpos vpos
			  (* sign (cffi:mem-ref event :int32 44))
			  (* (- sign) (cffi:mem-ref event :int32 48))))))))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Windows.  The functions in this section are called only by the
;;; driver thread.

(defconstant +window-resizable+ #x20)
(defconstant +pixel-format-xrgb8888+ #x16161804)
(defconstant +texture-access-streaming+ 1)

(defun create-native-window (driver title width height entry mailbox pumping-p)
  (let ((window (sdl-create-window title width height +window-resizable+)))
    (when (cffi:null-pointer-p window)
      (sdl-failure "SDL_CreateWindow"))
    (let ((renderer (sdl-create-renderer window (cffi:null-pointer))))
      (when (cffi:null-pointer-p renderer)
	(let ((message (sdl-get-error)))
	  (sdl-destroy-window window)
	  (error 'sdl-error
		 :message (format nil "SDL_CreateRenderer failed: ~a" message))))
      ;; We never want to wait for the display in order to present.
      (sdl-set-render-vsync renderer 0)
      (let ((native (make-native-window :id (sdl-get-window-id window)
					:pointer window
					:renderer renderer
					:entry entry
					:mailbox mailbox
					:pumping-p pumping-p)))
	(setf (gethash (native-window-id native) (driver-windows driver))
	      native)
	(multiple-value-bind (width height) (window-size window)
	  (values native width height))))))

(defun destroy-texture (native)
  (unless (null (native-window-texture native))
    (sdl-destroy-texture (native-window-texture native))
    (setf (native-window-texture native) nil
	  (native-window-texture-width native) 0
	  (native-window-texture-height native) 0)))

(defun destroy-native-window (driver native)
  (when (native-window-alive-p native)
    (setf (native-window-alive-p native) nil)
    (remhash (native-window-id native) (driver-windows driver))
    (destroy-texture native)
    (sdl-destroy-renderer (native-window-renderer native))
    (sdl-destroy-window (native-window-pointer native))))

;;; Draw the texture of the window, without presenting the result.
(defun draw-texture (native)
  (let ((renderer (native-window-renderer native)))
    (sdl-set-render-draw-color renderer 255 255 255 255)
    (sdl-render-clear renderer)
    (unless (null (native-window-texture native))
      ;; The texture is drawn at its own size, in the upper-left
      ;; corner of the window.  While the window is being resized,
      ;; the two sizes can differ.
      (cffi:with-foreign-object (rectangle :float 4)
	(setf (cffi:mem-aref rectangle :float 0) 0f0
	      (cffi:mem-aref rectangle :float 1) 0f0
	      (cffi:mem-aref rectangle :float 2)
	      (float (native-window-texture-width native) 1f0)
	      (cffi:mem-aref rectangle :float 3)
	      (float (native-window-texture-height native) 1f0))
	(sdl-render-texture renderer (native-window-texture native)
			    (cffi:null-pointer) rectangle)))))

;;; Show the most recent contents of the window again.
(defun redraw (driver native)
  (when (native-window-alive-p native)
    (draw-texture native)
    (sdl-render-present (native-window-renderer native))
    (incf (driver-present-count driver))))

(defun present-pixels (driver native pixel-array)
  (when (native-window-alive-p native)
    (let ((height (array-dimension pixel-array 0))
	  (width (array-dimension pixel-array 1)))
      (unless (and (not (null (native-window-texture native)))
		   (= width (native-window-texture-width native))
		   (= height (native-window-texture-height native)))
	(destroy-texture native)
	(let ((texture (sdl-create-texture (native-window-renderer native)
					   +pixel-format-xrgb8888+
					   +texture-access-streaming+
					   width height)))
	  (when (cffi:null-pointer-p texture)
	    (sdl-failure "SDL_CreateTexture"))
	  (setf (native-window-texture native) texture
		(native-window-texture-width native) width
		(native-window-texture-height native) height)))
      (cffi:with-pointer-to-vector-data
	  (pixels (sb-ext:array-storage-vector pixel-array))
	(unless (sdl-update-texture (native-window-texture native)
				    (cffi:null-pointer) pixels (* 4 width))
	  (sdl-failure "SDL_UpdateTexture")))
      (redraw driver native))))

;;; Return what the renderer of the window draws, as an array of the
;;; same kind as the pixel arrays that are presented.
(defun read-native-pixels (driver native)
  (declare (ignore driver))
  (draw-texture native)
  (let ((surface (sdl-render-read-pixels (native-window-renderer native)
					 (cffi:null-pointer))))
    (when (cffi:null-pointer-p surface)
      (sdl-failure "SDL_RenderReadPixels"))
    (let ((converted (sdl-convert-surface surface +pixel-format-xrgb8888+)))
      (sdl-destroy-surface surface)
      (when (cffi:null-pointer-p converted)
	(sdl-failure "SDL_ConvertSurface"))
      (unwind-protect
	   (let* ((width (cffi:mem-ref converted :int 8))
		  (height (cffi:mem-ref converted :int 12))
		  (pitch (cffi:mem-ref converted :int 16))
		  (pixels (cffi:mem-ref converted :pointer 24))
		  (result (make-array (list height width)
				      :element-type '(unsigned-byte 32))))
	     (dotimes (row height)
	       (dotimes (column width)
		 (setf (aref result row column)
		       (logand #xffffff
			       (cffi:mem-ref pixels :uint32
					     (+ (* row pitch) (* 4 column)))))))
	     result)
	(sdl-destroy-surface converted)
	(sdl-render-present (native-window-renderer native))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Cursors.  The functions in this section are called only by the driver
;;; thread.

(defparameter *cursor-numbers*
  '((:default . 0) (:text . 1) (:wait . 2) (:crosshair . 3) (:progress . 4)
    (:nwse-resize . 5) (:nesw-resize . 6) (:ew-resize . 7) (:ns-resize . 8)
    (:move . 9) (:not-allowed . 10) (:pointer . 11)))

;;; Return the SDL cursor for NAME, or a null pointer if there is none.
(defun find-native-cursor (driver name)
  (let ((cursors (driver-cursors driver)))
    (or (gethash name cursors)
	(setf (gethash name cursors)
	      (sdl-create-system-cursor
	       (or (cdr (assoc name *cursor-numbers*)) 0))))))

(defun show-cursor (driver name)
  (let ((cursor (find-native-cursor driver name)))
    (when (cffi:null-pointer-p cursor)
      (setf cursor (find-native-cursor driver :default)))
    (unless (cffi:null-pointer-p cursor)
      (sdl-set-cursor cursor))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The clipboard.  The functions in this section are called only by the
;;; driver thread.

;;; SDL returns an empty string if there is no text.
(defun read-selection (selection)
  (let ((pointer (ecase selection
		   (:clipboard (sdl-get-clipboard-text))
		   (:primary (sdl-get-primary-selection-text)))))
    (if (cffi:null-pointer-p pointer)
	nil
	(unwind-protect
	     ;; Some other program may have supplied bytes that are not
	     ;; valid.
	     (let ((babel-encodings:*suppress-character-coding-errors* t))
	       (values (cffi:foreign-string-to-lisp pointer
						    :encoding :utf-8)))
	  (sdl-free pointer)))))

(defun write-selection (selection text)
  (unless (ecase selection
	    (:clipboard (sdl-set-clipboard-text text))
	    (:primary (sdl-set-primary-selection-text text)))
    (sdl-failure "Setting the clipboard")))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The driver thread.

(defconstant +init-video+ #x20)

(defun initialize-sdl (driver)
  ;; SDL must not replace the handlers that the Lisp system has for
  ;; signals such as the one for interrupting a thread.
  (sdl-set-hint "SDL_NO_SIGNAL_HANDLERS" "1")
  (sdl-set-hint "SDL_QUIT_ON_LAST_WINDOW_CLOSE" "0")
  (sdl-set-hint "SDL_APP_ID" "clim3")
  (unless (sdl-init +init-video+)
    (sdl-failure "SDL_Init"))
  (let ((type (sdl-register-events 1)))
    (when (zerop type)
      (sdl-failure "SDL_RegisterEvents"))
    (setf (driver-wake-type driver) type)))

(defun note-error (driver condition)
  (incf (driver-error-count driver))
  (setf (driver-last-error driver) (princ-to-string condition)))

(defun fulfill-with-loss (promise)
  (fulfill promise '()
	   (make-condition 'sdl-error
	     :message "the connection to the window system was lost")))

;;; SDL sends an event of type SDL_EVENT_QUIT when it has lost the
;;; connection to the window system, and it does not wait for events any
;;; more after that.  Every window is gone.
(defun finish-driver (driver)
  (let ((commands (bt:with-lock-held ((driver-lock driver))
		    (setf (driver-finished-p driver) t)
		    (shiftf (driver-commands driver) '())))
	(windows (alexandria:hash-table-values (driver-windows driver))))
    (clrhash (driver-windows driver))
    (loop for native in windows
	  do (setf (native-window-lost-p native) t
		   (native-window-alive-p native) nil))
    (loop for (nil . promise) in commands
	  do (fulfill-with-loss promise))
    (loop for native in windows
	  do (mailbox-push (native-window-mailbox native)
			   (list :lost (native-window-entry native))))))

(defun note-broken (driver)
  (setf *broken-p* t)
  (finish-driver driver))

(defun run-commands (driver)
  (let ((commands (bt:with-lock-held ((driver-lock driver))
		    (shiftf (driver-commands driver) '()))))
    (loop for (function . promise) in commands
	  do (handler-case
		 (if (driver-finished-p driver)
		     (fulfill-with-loss promise)
		     (fulfill promise
			      (multiple-value-list (funcall function)) nil))
	       (sb-sys:memory-fault-error ()
		 (note-broken driver)
		 (fulfill-with-loss promise))
	       (error (condition)
		 (fulfill promise '() condition))))))

(defun try-to-translate-event (driver event)
  (note-activity "translating an event")
  (handler-case (translate-event driver event)
    (sb-sys:memory-fault-error ()
      (note-broken driver))
    (error (condition)
      (note-error driver condition))))

;;; Translate every event that SDL has right now.
(defun translate-pending-events (driver event)
  (loop until (driver-finished-p driver)
	while (sdl-poll-event event)
	do (try-to-translate-event driver event)))

(defun driver-main (driver promise)
  ;; Libraries that SDL uses for drawing do arithmetic that the Lisp
  ;; system would otherwise report as errors.
  (sb-int:with-float-traps-masked
      (:invalid :divide-by-zero :overflow :underflow :inexact)
    (note-activity "starting SDL")
    (handler-case (initialize-sdl driver)
      (error (condition)
	(fulfill promise '() condition)
	(return-from driver-main)))
    (fulfill promise '(t) nil)
    (cffi:with-foreign-object (event :uint8 +event-size+)
      (loop until (driver-finished-p driver) do
	(run-commands driver)
	(note-activity "waiting for events")
	;; The time limit is only there in case an event that was meant
	;; to wake us up got lost.
	(when (sdl-wait-event-timeout event 1000)
	  (try-to-translate-event driver event)
	  (translate-pending-events driver event))))
    (note-activity "ending SDL")
    ;; This also destroys what remains of the windows.
    (unless *broken-p*
      (handler-case (sdl-quit)
	(sb-sys:memory-fault-error ()
	  (setf *broken-p* t))))))

(defun ensure-driver ()
  (bt:with-lock-held (*driver-lock*)
    (when (and (not (null *driver*)) (driver-finished-p *driver*))
      (bt:join-thread (driver-thread *driver*)))
    (when *broken-p*
      (error 'sdl-error
	     :message (format nil "it, or a library that it uses, has failed, ~
				   and it can not be used again before Lisp ~
				   is restarted")))
    (when (or (null *driver*)
	      (not (bt:thread-alive-p (driver-thread *driver*))))
      (load-sdl-library)
      (let ((driver (make-driver))
	    (promise (make-promise)))
	(setf (driver-thread driver)
	      (bt:make-thread (lambda () (driver-main driver promise))
			      :name "CLIM3 SDL driver"))
	(await promise (driver-thread driver))
	(setf *driver* driver)))
    *driver*))

;;; Have DRIVER execute the command FUNCTION, and return the promise of
;;; its result without waiting.
(defun submit-command (driver function)
  (let ((promise (make-promise)))
    ;; The driver finishes only when it has the lock, so SDL is still
    ;; there when we wake the driver up.  No interrupt may come between
    ;; the command and the wake-up call, or the command could stay there.
    (unless (bt:with-lock-held ((driver-lock driver))
	      (sb-sys:without-interrupts
		(unless (driver-finished-p driver)
		  (setf (driver-commands driver)
			(append (driver-commands driver)
				(list (cons (lambda ()
					      (note-activity function)
					      (funcall function driver))
					    promise))))
		  (wake driver)
		  t)))
      (fulfill-with-loss promise))
    promise))

;;; Have the driver thread call FUNCTION some time, if there is a
;;; driver.
(defun post-to-driver (function)
  (let ((driver *driver*))
    (when (and (not (null driver)) (bt:thread-alive-p (driver-thread driver)))
      (submit-command driver function))))

;;; Have the driver thread call FUNCTION with the driver as its
;;; argument, and return the values that it returns.  An error that
;;; FUNCTION signals is signaled in the calling thread instead.
(defun call-in-driver (function)
  (let ((driver (ensure-driver)))
    (if (eq (bt:current-thread) (driver-thread driver))
	(funcall function driver)
	(await (submit-command driver function) (driver-thread driver)))))

;;; The library is loaded again, possibly at some other address, when
;;; a saved image starts.
(defun forget-driver ()
  (setf *driver* nil
	*broken-p* nil
	*library* nil))

(pushnew 'forget-driver sb-ext:*init-hooks*)

(defun driver-statistics ()
  (if (null *driver*)
      '()
      (list :events (driver-event-count *driver*)
	    :presents (driver-present-count *driver*)
	    :errors (driver-error-count *driver*)
	    :last-error (driver-last-error *driver*)
	    :windows (hash-table-count (driver-windows *driver*))
	    :video-driver (call-in-driver
			   (lambda (driver)
			     (declare (ignore driver))
			     (sdl-get-current-video-driver))))))
