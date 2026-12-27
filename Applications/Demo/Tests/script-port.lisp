(cl:in-package #:clim3-demo-test)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; A port that has no window system, and the events of which are
;;; given in advance.

(defclass script-port (clim3-framebuffer:framebuffer-port)
  ((%events :initarg :events :accessor events)
   (%name :initarg :name :reader name)
   (%width :initarg :width :reader width)
   (%height :initarg :height :reader height)
   ;; The time in seconds, which only changes when the script says so.
   (%seconds :initform 0 :accessor seconds)
   ;; The pixel array most recently presented.
   (%frame :initform nil :accessor frame)))

(defvar *script-port* nil)

(defmethod clim3-framebuffer:make-zone-entry ((port script-port) zone)
  (make-instance 'clim3-framebuffer:zone-entry :port port :zone zone))

(defmethod clim3-framebuffer:realize-zone-entry
    ((port script-port) entry width height)
  (setf (clim3-framebuffer:width entry) (or (width port) width)
	(clim3-framebuffer:height entry) (or (height port) height)))

(defmethod clim3-framebuffer:destroy-zone-entry ((port script-port) entry)
  nil)

(defmethod clim3-framebuffer:present ((port script-port) entry pixel-array)
  (setf (frame port) pixel-array))

;;; Keystrokes and modifiers are already decoded in the script.
(defmethod clim3-ext:standard-key-decoder
    ((port script-port) key-code modifiers)
  key-code)

(defmethod clim3-ext:standard-button-decoder
    ((port script-port) button-code modifiers)
  (append (clim3-sdl:decode-button button-code 0) modifiers))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Pixels.

(defun copy-frame (pixels)
  (let ((copy (make-array (array-dimensions pixels)
			  :element-type '(unsigned-byte 32))))
    (dotimes (i (array-total-size pixels) copy)
      (setf (row-major-aref copy i) (row-major-aref pixels i)))))

;;; Return a copy of what the window shows right now.
(defun current-frame ()
  (copy-frame (frame *script-port*)))

(defun write-png (pixels pathname)
  (let* ((height (array-dimension pixels 0))
	 (width (array-dimension pixels 1))
	 (png (make-instance 'zpng:png
		:color-type :truecolor :width width :height height))
	 (data (zpng:data-array png)))
    (dotimes (v height)
      (dotimes (h width)
	(let ((pixel (aref pixels v h)))
	  (setf (aref data v h 0) (ldb (byte 8 16) pixel)
		(aref data v h 1) (ldb (byte 8 8) pixel)
		(aref data v h 2) (ldb (byte 8 0) pixel)))))
    (ensure-directories-exist pathname)
    (zpng:write-png png pathname)))

;;; Write what the window shows to a file, provided that the
;;; environment variable CLIM3_DEMO_SNAPSHOTS names a directory.
(defun take-snapshot (port name)
  (let ((directory (uiop:getenv "CLIM3_DEMO_SNAPSHOTS")))
    (unless (or (null directory) (string= directory ""))
      (write-png (frame port)
		 (merge-pathnames
		  (format nil "~(~a~)-~a.png" (or (name port) "launcher") name)
		  (uiop:ensure-directory-pathname directory))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Events.

(defun script-entry (port)
  (or (first (clim3-framebuffer:zone-entries port))
      (error "The window of the script is closed.")))

;;; Another thread can post a function at any time, but it is only
;;; called when the script says so.  That way, a script always gives the
;;; same result.

(defparameter *posting-seconds* 20)

(defun run-posted-functions (port count)
  (loop with deadline = (+ (get-internal-real-time)
			   (* *posting-seconds* internal-time-units-per-second))
	repeat count
	do (loop until (clim3-framebuffer:call-posted-function port)
		 do (when (> (get-internal-real-time) deadline)
		      (error "No function was posted for ~d seconds."
			     *posting-seconds*))
		    (sleep 1/1000))))

(defun handle-script-event (port event)
  (let ((entry (script-entry port)))
    (destructuring-bind (kind &rest arguments) event
      (ecase kind
	(:move
	 (destructuring-bind (hpos vpos) arguments
	   (clim3-framebuffer:handle-pointer-position entry hpos vpos)))
	(:press
	 (destructuring-bind (button &rest modifiers) arguments
	   (case button
	     (4 (clim3-framebuffer:handle-scroll entry 0 -1 modifiers))
	     (5 (clim3-framebuffer:handle-scroll entry 0 1 modifiers))
	     (6 (clim3-framebuffer:handle-scroll entry -1 0 modifiers))
	     (7 (clim3-framebuffer:handle-scroll entry 1 0 modifiers))
	     (t (clim3-framebuffer:handle-button-press
		 entry button modifiers)))))
	(:release
	 (destructuring-bind (button &rest modifiers) arguments
	   (clim3-framebuffer:handle-button-release entry button modifiers)))
	(:click
	 (setf (events port)
	       (list* `(:move ,@arguments) '(:press 1) '(:release 1)
		      (events port))))
	(:key
	 (clim3-framebuffer:handle-key-press entry arguments 0))
	(:resize
	 (destructuring-bind (width height) arguments
	   (setf (clim3-framebuffer:width entry) width
		 (clim3-framebuffer:height entry) height)))
	(:close
	 (clim3-framebuffer:handle-close-request entry))
	(:wait
	 (incf (seconds port) (first arguments)))
	(:run-posted
	 (run-posted-functions port (first arguments)))
	(:snapshot
	 (check-no-text-is-pressed (name port) (first arguments))
	 (take-snapshot port (first arguments)))
	(:call
	 (let ((more (funcall (first arguments) (clim3-demo:current-demo))))
	   (when (consp more)
	     (setf (events port) (append more (events port))))))))))

(defmethod clim3:event-loop ((port script-port))
  (loop
    (clim3-framebuffer:update-entries port)
    (when (null clim3:*button-handler*)
      (error "There is no button handler."))
    (when (null (events port))
      (throw 'end-of-script :end-of-script))
    (handle-script-event port (pop (events port)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Commands that scripts have run, for checking that the tests of a
;;; demo run each one of its commands.

(defvar *commands-run* '())

(defun commands-run ()
  *commands-run*)

(defmethod clim3:acquire-action :around ((view clim3:view))
  (let ((action (call-next-method)))
    (unless (null *script-port*)
      (pushnew (if (consp action) (first action) action) *commands-run*))
    action))

;;; Run the demo with the name NAME, or the launcher if NAME is NIL,
;;; and have it receive EVENTS.  Return the pixel array that the
;;; window shows at the end.  The second value is :END-OF-SCRIPT, or
;;; NIL if the application returned before that.
;;;
;;; An event is one of the following:
;;;
;;;   (:move HPOS VPOS)
;;;   (:press BUTTON . MODIFIERS)   the buttons 4 to 7 are the wheel
;;;   (:release BUTTON . MODIFIERS)
;;;   (:click HPOS VPOS)      move, press and release button 1
;;;   (:key . KEYSTROKE)      for example (:key #\z :control)
;;;   (:resize WIDTH HEIGHT)
;;;   (:close)                the user closes the window
;;;   (:wait SECONDS)        advance the clock, without really waiting
;;;   (:run-posted COUNT)     wait until COUNT functions have been posted
;;;                           by other threads, and call them
;;;   (:snapshot NAME)
;;;   (:call FUNCTION)
;;;
;;; FUNCTION is called with the demo that is running, or with NIL if
;;; the launcher is shown.  If it returns a list, then that list
;;; contains events to be handled next.  An error in the application
;;; is signaled to the caller unless CATCH-ERRORS is true.
(defun run-script (name events &key (width 900) (height 640) catch-errors)
  (let* ((*script-port* (make-instance 'script-port
			  :name name :events events
			  :width width :height height))
	 (clim3-demo:*catch-errors* catch-errors)
	 (clim3-demo::*delay-factor* 0)
	 (clim3-demo:*clock* (lambda () (seconds *script-port*)))
	 (outcome (catch 'end-of-script
		    (clim3-demo:demo :port *script-port* :start name))))
    ;; No zone changes another one while it is painted.
    (is (zerop (clim3-port:counters-areas-painted-again
		(clim3-port:work-counters *script-port*))))
    (values (current-frame) outcome)))
