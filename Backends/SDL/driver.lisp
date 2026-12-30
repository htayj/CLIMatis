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
  (startup (make-promise))
  (lock (bt:make-lock "CLIM3 SDL driver"))
  ;; A list of commands, each one a CONS of a function and a promise.
  (commands '())
  ;; The type of the SDL event that we use to wake the driver up.
  (wake-type 0)
  ;; True if the connection to the window system was lost.  The driver
  ;; then executes no more commands, and its thread ends.
  (finished-p nil)
  ;; True if the driver is to finish because the Lisp process ends.
  (stop-p nil)
  ;; Maps the SDL identity of each window to its NATIVE-WINDOW.
  (windows (make-hash-table))
  ;; The keys that are down and that have no modifier of their own in SDL.
  ;; See NOTE-KEY.
  (held-keys '())
  ;; Maps the name of each cursor that has been used to an SDL cursor.
  (cursors (make-hash-table))
  ;; The connection for shared memory, NIL if there can not be one, or
  ;; :UNKNOWN if no window has been opened yet.
  (connection :unknown)
  (event-count 0)
  (present-count 0)
  ;; The longest time that preparing a buffer has kept anything else waiting,
  ;; in seconds.
  (longest-preparation 0)
  (error-count 0)
  (last-error nil))

(defstruct native-window
  id
  pointer
  output
  ;; The zone entry that the events of this window are for.
  entry
  mailbox
  ;; A function without parameters that returns true if some thread
  ;; is running the event loop of the port of this window.
  pumping-p
  ;; The kind of text that SDL gives us for this window.  See
  ;; SET-TEXT-INPUT.
  (text-kind nil)
  ;; Opaque to the driver. The event loop alone reads its contents.
  text-address
  ;; Wayland forwards preedit and commit in wire order. A commit can
  ;; follow the next preedit in the same batch. Only editing events tell
  ;; us its state: DONE sends an empty one if the batch had no preedit.
  (composing-p nil)
  ;; A shortcut suppresses its own text, not the next window's commit.
  (text-unwanted-p nil)
  ;; Physical keys held across a start of text input on Wayland.
  (without-text '())
  (alive-p t)
  ;; True if the window is gone because the connection was lost.
  (lost-p nil))

(defvar *driver* nil)

;;; The driver that was started most recently.  It is *DRIVER* once SDL has
;;; been started.
(defvar *latest-driver* nil)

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

;;; The number of seconds to wait for the driver when the process ends.
(defparameter *exit-timeout* 2)

;;; True from the time that Lisp has been told to exit.
(defun exiting-p ()
  (not (null sb-impl::*exit-in-progress*)))

(defun time-limit ()
  (if (exiting-p) *exit-timeout* *command-timeout*))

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
		     ((> waited (time-limit))
		      (return (format nil "the driver thread did not answer ~
					   within ~d seconds; ~a"
				      (time-limit)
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
(defconstant +event-window-hidden+ #x203)
(defconstant +event-window-exposed+ #x204)
(defconstant +event-window-resized+ #x206)
(defconstant +event-window-pixel-size-changed+ #x207)
(defconstant +event-window-mouse-leave+ #x20d)
(defconstant +event-window-focus-gained+ #x20e)
(defconstant +event-window-focus-lost+ #x20f)
(defconstant +event-window-close-requested+ #x210)
(defconstant +event-key-down+ #x300)
(defconstant +event-key-up+ #x301)
(defconstant +event-text-editing+ #x302)
(defconstant +event-text-input+ #x303)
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

;;; SDL tells us that a key has been released also when a window loses the
;;; focus or goes away while the key is down.  The event may then be for a
;;; window that we no longer have.
(defun note-key-event (driver event)
  (setf (driver-held-keys driver)
	(note-key (driver-held-keys driver)
		  (cffi:mem-ref event :uint32 28) (cffi:mem-ref event :int 24)
		  (= (event-type event) +event-key-down+))))

(defun modifier-state (driver)
  (complete-modifiers (sdl-get-mod-state) (driver-held-keys driver)))

;;; Return the key code and the modifier state to pass to the key
;;; handler for a key event, and what KEY-DATA returns for it.
(defun translate-key (driver event)
  (let* ((scancode (cffi:mem-ref event :int 24))
	 (modifiers (complete-modifiers (cffi:mem-ref event :uint16 32)
					(driver-held-keys driver)))
	 (plain (sdl-get-key-from-scancode scancode 0 nil))
	 (key (sdl-get-key-from-scancode
	       scancode (level-modifiers modifiers) nil)))
    (values key
	    (if (= key plain)
		modifiers
		(logandc2 modifiers +mod-shift+))
	    (key-data scancode plain
		      (sdl-get-key-from-scancode scancode +mod-shift+ nil)
		      modifiers))))

;;; Return the text of an event of either kind.
(defun event-text (event)
  (let ((babel-encodings:*suppress-character-coding-errors* t)
	(pointer (cffi:mem-ref event :pointer 24)))
    (if (cffi:null-pointer-p pointer)
	""
	(values (cffi:foreign-string-to-lisp pointer :encoding :utf-8)))))

;;; Wayland repeats the text saved at the original press. A press while
;;; input was off saved none. A modifier change can fill the cache later;
;;; in that case SDL has already queued the repeat's text in the same pump.
(defun queued-text-p (native)
  (cffi:with-foreign-object (next :uint8 +event-size+)
    ;; A command can wake the driver between a repeat and its text.
    ;; Skip such events but never look past another key or a preedit.
    (and (plusp (sdl-peep-events next 1 1 +event-key-down+ +event-text-input+))
	 (= (event-type next) +event-text-input+)
	 (= (event-window-id next) (native-window-id native)))))

(defun text-follows-p (native event repeat-p)
  (let ((active-p (sdl-text-input-active (native-window-pointer native)))
	(key (cffi:mem-ref event :int 24)))
    (cond ((not repeat-p)
	   (if (or active-p (not (equal (sdl-get-current-video-driver) "wayland")))
	       (setf (native-window-without-text native)
		     (delete key (native-window-without-text native)))
	       (pushnew key (native-window-without-text native)))
	   active-p)
	  (t
	   (and active-p
		(or (not (member key (native-window-without-text native)))
		    (queued-text-p native)))))))

(defun addressed-text (native text)
  (let ((address (native-window-text-address native)))
    (if (null address) text (cons address text))))

(defun translate-event (driver event)
  (let ((type (event-type event))
	(native (gethash (event-window-id event) (driver-windows driver))))
    (when (= type +event-quit+)
      (finish-driver driver)
      (return-from translate-event))
    (incf (driver-event-count driver))
    (when (or (= type +event-key-down+) (= type +event-key-up+))
      (note-key-event driver event))
    (unless (or (null native) (not (native-window-alive-p native)))
      (let ((entry (native-window-entry native))
	    (text-unwanted-p (shiftf (native-window-text-unwanted-p native) nil)))
	(flet ((deliver (kind &rest arguments)
		 (mailbox-push (native-window-mailbox native)
			       (list* kind entry arguments)))
	       (pointer-position (hpos-offset vpos-offset)
		 (let ((window (native-window-pointer native)))
		   (multiple-value-call #'pixel-position
		     (cffi:mem-ref event :float hpos-offset)
		     (cffi:mem-ref event :float vpos-offset)
		     (window-size window) (window-pixel-size window)))))
	  (cond
	    ((= type +event-window-exposed+)
	     (redraw driver native))
	    ((= type +event-window-hidden+)
	     (update-output driver native #'note-hidden))
	    ((or (= type +event-window-resized+)
		 (= type +event-window-pixel-size-changed+))
	     (let ((window (native-window-pointer native)))
	       (multiple-value-bind (width height) (window-pixel-size window)
		 (deliver :resize width height (window-pixel-scale window))))
	     (redraw driver native))
	    ((= type +event-window-mouse-leave+)
	     (deliver :leave))
	    ((= type +event-window-focus-gained+)
	     (deliver :focus-in))
	    ((= type +event-window-focus-lost+)
	     (setf (native-window-without-text native) nil)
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
	     (multiple-value-bind (key modifiers data) (translate-key driver event)
	       ;; A dead key or an input method can withhold the text.
	       (setf (native-window-text-unwanted-p native)
		     (logtest (logior +mod-gui+ +mod-hyper+) modifiers))
	       (let ((repeat-p (not (zerop (cffi:mem-ref event :uint8 37)))))
		 (deliver :key-press key modifiers :key-data data :repeat-p repeat-p
			  :text-follows-p (text-follows-p native event repeat-p)))))
	    ((= type +event-key-up+)
	     (setf (native-window-without-text native)
		   (delete (cffi:mem-ref event :int 24) (native-window-without-text native)))
	     (multiple-value-bind (key modifiers data) (translate-key driver event)
	       (deliver :key-release key modifiers :key-data data)))
	    ((= type +event-text-input+)
	     (unless text-unwanted-p
	       (deliver :text (addressed-text native (event-text event)))))
	    ((= type +event-text-editing+)
	     (let ((cursor (cffi:mem-ref event :int32 32))
		   (text (event-text event)))
	       (setf (native-window-composing-p native) (plusp (length text)))
	       (deliver :composition (addressed-text native text)
			(if (minusp cursor) nil cursor))))
	    ((= type +event-mouse-motion+)
	     (multiple-value-bind (hpos vpos) (pointer-position 28 32)
	       (deliver :motion hpos vpos :modifiers (modifier-state driver))))
	    ((or (= type +event-mouse-button-down+)
		 (= type +event-mouse-button-up+))
	     (let ((button (cffi:mem-ref event :uint8 24)))
	       (multiple-value-bind (hpos vpos) (pointer-position 28 32)
		 (deliver (if (= type +event-mouse-button-down+)
			      :button-press
			      :button-release)
			  ;; The codes 4 to 7 are for the scroll wheel.
			  (if (<= button 3) button (+ button 4))
			  (modifier-state driver)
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
			  (modifier-state driver)
			  hpos vpos
			  (* sign (cffi:mem-ref event :int32 44))
			  (* (- sign) (cffi:mem-ref event :int32 48))))))))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Windows.  The functions in this section are called only by the
;;; driver thread.

(defconstant +window-resizable+ #x20)
;;; Without this flag, a window has one pixel for each point, and the
;;; window system enlarges it on a display that has a scale.
(defconstant +window-high-pixel-density+ #x2000)

;;; How windows show their pixels.  The value :SHARED-MEMORY means that the
;;; Wayland compositor gets them without the help of OpenGL, :RENDERER that
;;; SDL draws them, and :AUTOMATIC is the first of the two that works.  The
;;; value in the thread that opens a window is used for that window.
(defvar *presentation* :automatic)

(defun presentation ()
  (let ((name (uiop:getenv "CLIM3_SDL_PRESENTATION")))
    (if (and (eq *presentation* :automatic)
	     (not (null name)) (string/= name ""))
	(or (find name '(:automatic :shared-memory :renderer)
		  :test #'string-equal)
	    (error 'sdl-error
		   :message (format nil "CLIM3_SDL_PRESENTATION is ~s, and not ~
					 automatic, shared-memory or renderer"
				    name)))
	*presentation*)))

;;; Return the connection for shared memory, or NIL if there is none.
(defun ensure-connection (driver)
  (when (eq (driver-connection driver) :unknown)
    (setf (driver-connection driver)
	  (if (equal (sdl-get-current-video-driver) "wayland")
	      (open-connection)
	      nil)))
  (driver-connection driver))

(defun make-output (driver window presentation)
  (let ((connection (if (eq presentation :renderer)
			nil
			(ensure-connection driver))))
    (cond ((not (null connection))
	   (make-shared-memory-output connection window
				      (lambda () (wake driver))))
	  ((eq presentation :shared-memory)
	   (error 'sdl-error
		  :message "windows can not be shown with shared memory"))
	  (t
	   (make-renderer-output window)))))

;;; WIDTH and HEIGHT are in points.  Return the native window, its size in
;;; pixels, and its scale.
(defun create-native-window
    (driver title width height presentation entry mailbox pumping-p)
  (let ((window (sdl-create-window title width height
				   (logior +window-resizable+
					   +window-high-pixel-density+))))
    (when (cffi:null-pointer-p window)
      (sdl-failure "SDL_CreateWindow"))
    (let* ((output (let ((output nil))
		     (unwind-protect
			  (setf output (make-output driver window presentation))
		       (when (null output)
			 (sdl-destroy-window window)))))
	   (native (make-native-window :id (sdl-get-window-id window)
				       :pointer window
				       :output output
				       :entry entry
				       :mailbox mailbox
				       :pumping-p pumping-p)))
      (setf (gethash (native-window-id native) (driver-windows driver))
	    native)
      (multiple-value-bind (width height) (window-pixel-size window)
	(values native width height (window-pixel-scale window))))))

(defun destroy-native-window (driver native)
  (when (native-window-alive-p native)
    (setf (native-window-alive-p native) nil)
    (remhash (native-window-id native) (driver-windows driver))
    (destroy-output (native-window-output native))))

;;; The value of SDL_PIXELFORMAT_ARGB8888.
(defconstant +pixel-format-argb8888+ #x16362004)

;;; Return true if the window system takes icons.  SDL copies the pixels.
(defun set-window-icon (window icon)
  (destructuring-bind (height width) (array-dimensions icon)
    (cffi:with-pointer-to-vector-data
	(pixels (sb-ext:array-storage-vector icon))
      (let ((surface (sdl-create-surface-from
		      width height +pixel-format-argb8888+ pixels (* 4 width))))
	(when (cffi:null-pointer-p surface)
	  (sdl-failure "SDL_CreateSurfaceFrom"))
	(unwind-protect (sdl-set-window-icon window surface)
	  (sdl-destroy-surface surface))))))

;;; SDL can not take an icon away again.
(defun show-attributes (native title icon)
  (let ((window (native-window-pointer native)))
    (sdl-set-window-title window title)
    (unless (or (null icon) (zerop (array-total-size icon)))
      (set-window-icon window icon))))

;;; Call FUNCTION with the output of the window, and count what is presented.
(defun update-output (driver native function)
  (when (native-window-alive-p native)
    (let* ((output (native-window-output native))
	   (count (present-count output)))
      (unwind-protect (funcall function output)
	(incf (driver-present-count driver)
	      (- (present-count output) count))))))

;;; Show the most recent contents of the window again.
(defun redraw (driver native)
  (update-output driver native #'refresh))

(defun present-pixels (driver native pixel-array &optional (damage :everything))
  (update-output driver native
		 (lambda (output) (show-pixels output pixel-array damage))))

;;; Do what the windows could not do before the window system asked for it.
(defun advance-windows (driver)
  (note-activity "showing pixels that had to wait")
  (loop for native in (alexandria:hash-table-values (driver-windows driver))
	do (handler-case (noting-faults (update-output driver native #'advance))
	     (error (condition)
	       (note-error driver condition)))))

;;; Do a piece of the work that makes it faster to show something later, and
;;; return the number of milliseconds to wait for events before the next one,
;;; which is at most LIMIT.
(defun prepare-windows (driver limit)
  (note-activity "preparing buffers")
  (let ((start (seconds))
	(delay (/ limit 1000)))
    (loop for native in (alexandria:hash-table-values (driver-windows driver))
	  while (plusp delay)
	  do (handler-case
		 (setf delay (min delay
				  (or (noting-faults
					(update-output driver native #'prepare))
				      delay)))
	       (error (condition)
		 (note-error driver condition))))
    (setf (driver-longest-preparation driver)
	  (max (driver-longest-preparation driver) (- (seconds) start)))
    (values (ceiling (* 1000 delay)))))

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
;;; Text input.  The functions in this section are called only by the driver
;;; thread.

(defconstant +text-input-type-password-hidden+ 4)

;;; An input method does not remember or suggest what is hidden.
(defun start-hidden-text-input (window)
  (let ((properties (sdl-create-properties)))
    (unwind-protect
	 (progn (sdl-set-number-property properties "SDL.textinput.type"
					 +text-input-type-password-hidden+)
		(sdl-start-text-input-with-properties window properties))
      (sdl-destroy-properties properties))))

;;; AREA is in units of the root zone, and such a unit is a point of SDL.
(defun set-text-input-area (window area)
  (destructuring-bind (hpos vpos width height) area
    (cffi:with-foreign-object (rectangle :int 4)
      (loop for value in (list (floor hpos) (floor vpos)
			       (ceiling width) (ceiling height))
	    for i from 0
	    do (setf (cffi:mem-aref rectangle :int i) value))
      (sdl-set-text-input-area window rectangle 0))))

;;; SDL decides whether to make text when it pumps the key, not at its
;;; timestamp. Read the already pumped prefix in order before changing that
;;; decision or the address of the text. PEEKEVENT with a null buffer counts
;;; it; GETEVENT never pumps. New arrivals cannot extend this pass.
;;; Return true if this consumed a wake for the driver.
(defun read-input-prefix (driver)
  (let ((count (sdl-peep-events (cffi:null-pointer) 0 1 0 #xffff))
	(woken-p nil))
    (when (minusp count) (sdl-failure "SDL_PeepEvents"))
    (cffi:with-foreign-object (event :uint8 +event-size+)
      (loop repeat count until (driver-finished-p driver)
	    do (case (sdl-peep-events event 1 2 0 #xffff)
		 (1 (when (= (event-type event) (driver-wake-type driver))
		      (setf woken-p t))
		    (try-to-translate-event driver event))
		 (0 (return))
		 (otherwise (sdl-failure "SDL_PeepEvents")))))
    woken-p))

;;; RUN-COMMANDS has already taken its batch. A wake can be for a command
;;; that arrived since then. Leave one for the next wait, not one per event.
(defun drain-input-events (driver)
  (when (and (read-input-prefix driver) (not (driver-finished-p driver)))
    (wake driver)))

(defun start-text-input (window kind)
  (if (eq kind :hidden)
      (start-hidden-text-input window)
      (sdl-start-text-input window)))

;;; SDL's Wayland driver has no ClearComposition. Stopping input disables
;;; the protocol object (or resets the IME); restore the same kind of input.
;;; That also forgets a dead key, so it is only done for a composition.
(defun cancel-text-composition (window kind composing-p)
  (cond ((equal (sdl-get-current-video-driver) "wayland")
	 (when (and kind composing-p)
	   (sdl-stop-text-input window)
	   (start-text-input window kind)))
	(t (sdl-clear-composition window))))

(defun change-text-input (driver native kind area address cancel-p)
  (when (or cancel-p (not (eq kind (native-window-text-kind native)))
	    (not (eq address (native-window-text-address native))))
    (drain-input-events driver))
  ;; The drain may itself have closed this window.
  (when (native-window-alive-p native)
    (let ((window (native-window-pointer native)))
      (setf (native-window-text-address native) address)
      (when cancel-p
	(return-from change-text-input
	  (cancel-text-composition window (native-window-text-kind native)
				   (shiftf (native-window-composing-p native) nil))))
      (unless (eq kind (native-window-text-kind native))
	(unless (null (native-window-text-kind native))
	  (sdl-stop-text-input window))
	(setf (native-window-text-kind native) kind
	      (native-window-composing-p native) nil)
	(when kind (start-text-input window kind)))
      (unless (null area)
	(set-text-input-area window area)))))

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

(define-condition selection-refused (sdl-error clim3:clipboard-refused) ())

;;; In particular, SDL on Wayland returns false when the seat has no
;;; primary selection device.  Keep the SDL diagnostic for callers.
(defun check-selection-write (selection success message)
  (unless success
    (error 'selection-refused :message (format nil "Setting ~a failed: ~a" selection message))))

(defun write-selection (selection text)
  (let ((success (ecase selection
		   (:clipboard (sdl-set-clipboard-text text))
		   (:primary (sdl-set-primary-selection-text text)))))
    (check-selection-write selection success (unless success (sdl-get-error)))))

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

;;; The driver goes on after an error, but not after a memory fault.
(defun note-error (driver condition)
  (incf (driver-error-count driver))
  (setf (driver-last-error driver) (princ-to-string condition))
  (when (typep condition 'sb-sys:memory-fault-error)
    (note-broken driver)))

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
			   (list :lost (native-window-entry native))))
    (unless *broken-p*
      (loop for native in windows
	    do (abandon-output (native-window-output native))))))

(defun note-broken (driver)
  (setf *broken-p* t)
  (finish-driver driver))

(defun run-command (driver function promise)
  (handler-case
      (if (driver-finished-p driver)
	  (fulfill-with-loss promise)
	  (fulfill promise
		   (multiple-value-list (noting-faults (funcall function)))
		   nil))
    (sb-sys:memory-fault-error ()
      (note-broken driver)
      (fulfill-with-loss promise))
    (error (condition)
      (fulfill promise '() condition))))

(defun run-commands (driver)
  (let ((commands (bt:with-lock-held ((driver-lock driver))
		    (shiftf (driver-commands driver) '()))))
    (unwind-protect
	 (loop until (null commands)
	       do (destructuring-bind (function . promise) (first commands)
		    (run-command driver function promise))
		  (pop commands))
      ;; Some are left only if one of them has ended the thread.
      (unless (null commands)
	(note-broken driver)
	(loop for (nil . promise) in commands
	      do (fulfill-with-loss promise))))))

(defun try-to-translate-event (driver event)
  (note-activity "translating an event")
  (handler-case (noting-faults (translate-event driver event))
    (error (condition)
      (note-error driver condition))))

;;; Translate every event that SDL has right now.
(defun translate-pending-events (driver event)
  (loop until (driver-finished-p driver)
	while (sdl-poll-event event)
	do (try-to-translate-event driver event)))

(defun run-driver (driver promise)
  ;; Libraries that SDL uses for drawing do arithmetic that the Lisp
  ;; system would otherwise report as errors.
  (sb-int:with-float-traps-masked
      (:invalid :divide-by-zero :overflow :underflow :inexact)
    (note-activity "starting SDL")
    (handler-case (initialize-sdl driver)
      (error (condition)
	(when (typep condition 'sb-sys:memory-fault-error)
	  (note-broken driver))
	(fulfill promise '() condition)
	(return-from run-driver)))
    (fulfill promise '(t) nil)
    (cffi:with-foreign-object (event :uint8 +event-size+)
      (loop
	(when (driver-stop-p driver)
	  (finish-driver driver))
	(when (driver-finished-p driver)
	  (return))
	(run-commands driver)
	(advance-windows driver)
	;; If nothing is to be prepared, the time limit is only there in case
	;; an event that was meant to wake us up got lost.
	(let ((limit (prepare-windows driver 1000)))
	  ;; Each of the three can have ended in a memory fault.
	  (when (driver-finished-p driver)
	    (return))
	  (note-activity "waiting for events")
	  (when (sdl-wait-event-timeout event limit)
	    (try-to-translate-event driver event)
	    (translate-pending-events driver event)))))
    (note-activity "ending SDL")
    ;; This also destroys what remains of the windows.
    (unless *broken-p*
      (when (typep (driver-connection driver) 'connection)
	(close-connection (driver-connection driver)))
      (handler-case (sdl-quit)
	(sb-sys:memory-fault-error ()
	  (setf *broken-p* t))))))

;;; If the thread ends in any other way than by returning, nobody knows what
;;; state SDL is in.  An error that nothing else handles ends it as well,
;;; because every window would be frozen while the driver is in the debugger.
(defun driver-main (driver promise)
  (let ((returned-p nil))
    (unwind-protect
	 (handler-case (progn (noting-faults (run-driver driver promise))
			      (setf returned-p t))
	   (serious-condition (condition)
	     (note-error driver condition)))
      (unless returned-p
	(note-broken driver)
	(unless (promise-done-p promise)
	  (fulfill-with-loss promise))))))

(defun ensure-driver ()
  (bt:with-lock-held (*driver-lock*)
    (when (and (not (null *latest-driver*)) (driver-finished-p *latest-driver*))
      (sb-thread:join-thread (driver-thread *latest-driver*) :default nil))
    (when *broken-p*
      (error 'sdl-error
	     :message (format nil "it, or a library that it uses, has failed, ~
				   and it can not be used again before Lisp ~
				   is restarted")))
    (when (or (null *latest-driver*)
	      (not (bt:thread-alive-p (driver-thread *latest-driver*))))
      (when (exiting-p)
	(error 'sdl-error :message "Lisp is about to exit"))
      (load-sdl-library)
      (let ((driver (make-driver)))
	(sb-sys:without-interrupts
	  (setf (driver-thread driver)
		(bt:make-thread (lambda () (driver-main driver (driver-startup driver)))
				:name "CLIM3 SDL driver")
		*latest-driver* driver))))
    ;; Whoever started it can have stopped waiting for it.
    (unless (eq *driver* *latest-driver*)
      (await (driver-startup *latest-driver*) (driver-thread *latest-driver*))
      (setf *driver* *latest-driver*))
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
	*latest-driver* nil
	*broken-p* nil
	*library* nil
	*wayland-library* nil)
  (loop for resolver being the hash-values of *resolvers*
	do (funcall resolver t))
  (clrhash *wayland-symbols*)
  (clrhash *event-functions*))

(pushnew 'forget-driver sb-ext:*init-hooks*)

;;; When Lisp exits, it first ends all other threads wherever they are, and
;;; then calls the function exit of C.  If the driver is then in a library, for
;;; instance because a window is being opened, it leaves locks behind that exit
;;; waits for, so that the process never ends.  For that reason, the driver
;;; finishes in an orderly way before that.  If it does not do so in time, the
;;; process ends without the function exit.
(defun stop-driver-at-exit ()
  (let ((driver *latest-driver*))
    (unless (or (null driver)
		(null (driver-thread driver))
		(not (bt:thread-alive-p (driver-thread driver))))
      (bt:with-lock-held ((driver-lock driver))
	(setf (driver-stop-p driver) t)
	;; If SDL is still being started, the driver looks before it sleeps.
	(unless (or (driver-finished-p driver)
		    (zerop (driver-wake-type driver)))
	  (wake driver)))
      (when (eq (sb-thread:join-thread (driver-thread driver)
				       :default :failed
				       :timeout *exit-timeout*)
		:failed)
	(when (bt:thread-alive-p (driver-thread driver))
	  ;; mallet:disable no-ignore-errors -- the process ends in any case
	  (ignore-errors (finish-output *standard-output*))
	  (ignore-errors (finish-output *error-output*))
	  ;; mallet:enable no-ignore-errors
	  (sb-ext:exit :code sb-impl::*exit-in-progress* :abort t))))))

;;; Other functions come first, because this one may not return.
(unless (member 'stop-driver-at-exit sb-ext:*exit-hooks*)
  (setf sb-ext:*exit-hooks*
	(append sb-ext:*exit-hooks* (list 'stop-driver-at-exit))))

(defun driver-statistics ()
  (if (null *driver*)
      '()
      (list :events (driver-event-count *driver*)
	    :presents (driver-present-count *driver*)
	    :longest-preparation (driver-longest-preparation *driver*)
	    :errors (driver-error-count *driver*)
	    :last-error (driver-last-error *driver*)
	    :windows (hash-table-count (driver-windows *driver*))
	    :video-driver (call-in-driver
			   (lambda (driver)
			     (declare (ignore driver))
			     (sdl-get-current-video-driver))))))
