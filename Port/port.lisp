(in-package #:clim3-port)

(defclass clim3:port ()
  (;; The name that MAKE-PORT was called with.
   (%display-server :initform nil :accessor display-server)
   (%destroyed-p :initform nil :accessor clim3-ext:destroyed-p)
   ;; The layers that are open, the most recent one first.  Only that one
   ;; gets input, and no zone of any other window does.  See the class
   ;; LAYER.
   (%layers :initform '() :accessor clim3-ext:layers)
   ;; What the pointer is on, or NIL.  It belongs to the pointer
   ;; documentation.
   (%pointer-state :initform nil :accessor pointer-state)))

(defparameter clim3:*port* nil)

;;; FIXME: add a comment

(defmethod (setf clim3-ext:parent) :after
    ((new-parent clim3:port) (zone clim3:zone))
  (clim3-ext:set-clients zone new-parent))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function MAKE-PORT.
;;;
;;; The argument to this function is a keyword symbol indicating
;;; what kind of port to make.

(defgeneric clim3:make-port (display-server))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Function REGISTER-DISPLAY-SERVER.
;;;
;;; Each backend calls this function in order to make itself known.
;;; NAME is the keyword symbol that MAKE-PORT accepts for the backend.
;;; AVAILABLE-P is a function without parameters that returns true if
;;; a port of that kind can be made right now.  When several backends
;;; are available, the one with the highest PRIORITY is the default.

(defvar *display-servers* '())

(defun clim3-ext:register-display-server (name priority available-p)
  (setf *display-servers*
	(sort (cons (list name priority available-p)
		    (remove name *display-servers* :key #'first))
	      #'> :key #'second))
  name)

(defun environment-display-server ()
  (let ((value (uiop:getenv "CLIM3_DISPLAY_SERVER")))
    (if (or (null value) (string= value ""))
	nil
	(intern (string-upcase value) '#:keyword))))

;;; Return the name in the environment variable CLIM3_DISPLAY_SERVER if
;;; it is set, and otherwise the name of the available display server that
;;; has the highest priority.
(defun default-display-server ()
  (or (environment-display-server)
      (first (find-if #'funcall *display-servers* :key #'third))
      (error "None of the display servers ~s is available."
	     (mapcar #'first *display-servers*))))

(defmethod clim3:make-port ((display-server (eql :default)))
  (clim3:make-port (default-display-server)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Finding ports.
;;;
;;; The ports that MAKE-PORT has made and that have not been destroyed
;;; are kept in a list of weak pointers, so that a port that nobody uses
;;; any more can be reclaimed.

(defvar *ports* '())

(defvar *ports-lock* (bt:make-lock "CLIM3 ports"))

;;; Return a list of the ports, oldest port first.
(defun existing-ports ()
  (bt:with-lock-held (*ports-lock*)
    (setf *ports* (delete-if-not #'trivial-garbage:weak-pointer-value *ports*))
    (loop for pointer in *ports*
	  for port = (trivial-garbage:weak-pointer-value pointer)
	  unless (or (null port) (clim3-ext:destroyed-p port))
	    collect port)))

(defmethod clim3:make-port :around (display-server)
  (let ((port (call-next-method)))
    (when (null (display-server port))
      (setf (display-server port) display-server)
      (bt:with-lock-held (*ports-lock*)
	(setf *ports*
	      (append *ports* (list (trivial-garbage:make-weak-pointer port))))))
    port))

;;; Call FUNCTION with each port that MAKE-PORT has made and that has not
;;; been destroyed.
(defun clim3:map-over-ports (function)
  (mapc function (existing-ports))
  nil)

;;; Return a port for DISPLAY-SERVER, which is a name that MAKE-PORT
;;; accepts.  Make one only if there is none.  A port has a single event
;;; loop, so this function is for adding a window to an application that
;;; is running.
(defun clim3:find-port (&optional (display-server :default))
  (let ((name (if (eq display-server :default)
		  (default-display-server)
		  display-server)))
    (or (find name (existing-ports) :key #'display-server)
	(clim3:make-port name))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function DESTROY-PORT.
;;;
;;; Disconnect every zone from PORT, forget its events and its timers, and
;;; close the connection to the display server.  PORT can not be used any
;;; more.  Do nothing if PORT has already been destroyed.
;;;
;;; This function can be called from any thread.  If some other thread
;;; runs the event loop of PORT, then that thread does the work, and this
;;; function does not wait for it.  When it is done, that thread signals
;;; CLOSE-REQUESTED for each zone that was connected.  If no handler
;;; transfers control, it invokes the ABORT restart.
;;;
;;; An event loop during which its own thread destroys the port returns.

(defgeneric clim3:destroy-port (port))

;;; Evaluate BODY with PORT and *PORT* bound to a new port for
;;; DISPLAY-SERVER, and destroy it afterwards.
(defmacro clim3:with-port ((port &optional (display-server :default))
			   &body body)
  `(let* ((,port (clim3:make-port ,display-server))
	  (clim3:*port* ,port))
     (unwind-protect (progn ,@body)
       (clim3:destroy-port ,port))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Condition CLOSE-REQUESTED.
;;;
;;; This condition is signaled, by means of SIGNAL, in the thread that
;;; runs the event loop when the user asks for the window of a root
;;; zone to be closed.  If no handler transfers control, the zone is
;;; disconnected and the ABORT restart is invoked.  A handler can invoke
;;; the CONTINUE restart, and then the event loop goes on and the window
;;; stays open, unless the handler has disconnected the zone.

(define-condition clim3:close-requested ()
  ((%zone :initarg :zone :reader clim3:zone)
   (%port :initarg :port :reader clim3:port))
  (:report (lambda (condition stream)
	     (format stream "The user asked for the window of ~s to be closed."
		     (clim3:zone condition)))))

;;; This condition is signaled instead when the window is gone because
;;; the connection to the window system was lost.  A handler can save
;;; what the user has done, but it can not ask the user anything.  If
;;; the zone remains connected, the condition is signaled again the next
;;; time events are handled.

(define-condition clim3:connection-lost (clim3:close-requested)
  ()
  (:report (lambda (condition stream)
	     (format stream "The connection to the window of ~s was lost."
		     (clim3:zone condition)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic functions TITLE and ICON.
;;;
;;; Return what the window system is to show for the root zone WINDOW, or
;;; NIL.  See the class WINDOW.  The port asks each time that it updates
;;; the display.

(defgeneric clim3:title (window))

(defmethod clim3:title (window)
  (declare (ignore window))
  nil)

(defgeneric (setf clim3:title) (new-title window))

(defgeneric clim3:icon (window))

(defmethod clim3:icon (window)
  (declare (ignore window))
  nil)

(defgeneric (setf clim3:icon) (new-icon window))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function CONNECT.
;;;
;;; Take a zone and a port and connect the zone to the port.
;;;
;;; Signal an error if the zone is already connected.

(defgeneric clim3:connect (zone port))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function DISCONNECT.
;;;
;;; Take a zone and a port and disconnect the zone from the port.
;;;
;;; Do nothing if the zone is not connected to this port.

(defgeneric clim3:disconnect (zone port))

;;; This function is called when ZONE has been disconnected from PORT, no
;;; matter why.
(defgeneric clim3-ext:note-disconnected (zone port))

(defmethod clim3-ext:note-disconnected (zone port)
  (declare (ignore zone port))
  nil)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function EVENT-LOOP.
;;;
;;; At present, an error is signaled if some other thread is running the event
;;; loop of PORT.

(defgeneric clim3:event-loop (port))

;;; Return the thread that runs the event loop of PORT, or NIL if none does.
(defgeneric clim3-port:event-loop-thread (port))

(defmethod clim3-port:event-loop-thread (port)
  (declare (ignore port))
  nil)

;;; True if several threads can run the event loop of a port, or
;;; applications on it, at the same time.  Only tests bind it for now.
(defvar *several-runners-p* nil)

;;; The thread that a function that is posted for no window is for, or
;;; NIL.  See CALL-IN-APPLICATION.
(defvar *call-thread* nil)

;;; A function that returns the thread of the current application, or NIL.
(defvar *application-thread-function* (constantly nil))

;;; Call FUNCTION, without arguments, while the current thread counts as
;;; one that runs the event loop of PORT, although it may be doing
;;; something else for a while.
(defgeneric call-as-runner (port function))

(defmethod call-as-runner (port function)
  (declare (ignore port))
  (funcall function))

;;; Call FUNCTION while the current thread is the one of the threads of
;;; PORT that runs, and return its values.
(defgeneric call-holding-baton (port function))

(defmethod call-holding-baton (port function)
  (declare (ignore port))
  (funcall function))

;;; Call FUNCTION, which takes long and touches nothing of PORT, while the
;;; other threads of PORT can run, and return its values.
(defgeneric call-releasing-baton (port function))

(defmethod call-releasing-baton (port function)
  (declare (ignore port))
  (funcall function))

;;; Evaluate BODY while the current thread is the one of the threads that
;;; run the event loop of PORT that runs.  A thread that does not run the
;;; event loop needs this around whatever it does with a window or a zone
;;; of PORT.  Connecting and disconnecting do it themselves.
(defmacro clim3:with-baton ((&optional (port 'clim3:*port*)) &body body)
  `(call-holding-baton ,port (lambda () ,@body)))

;;; Evaluate BODY, which takes long, while the other threads that run the
;;; event loop of PORT can run.  BODY must not touch a window or a zone of
;;; PORT and must not wait for an event.
(defmacro clim3:with-baton-released ((&optional (port 'clim3:*port*))
				     &body body)
  `(call-releasing-baton ,port (lambda () ,@body)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function PROCESS-EVENTS.
;;;
;;; Bring the windows of PORT up to date, wait for at most TIMEOUT
;;; seconds for an event, handle the timers that are due and the events
;;; that have arrived, and bring the windows up to date again.  Only some
;;; of the events are handled if there are too many.  Return the number
;;; of events handled.  The event loop consists of calling this function
;;; over and over, and a program that has a loop of its own can call it
;;; from there.

(defgeneric clim3:process-events (port &key timeout))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic functions POST-EVENT and NEXT-EVENT.
;;;
;;; These functions are for backends.  EVENT is a list.  Any thread can
;;; call POST-EVENT, and it does not wait.  NEXT-EVENT is called by the
;;; thread that runs the event loop.  It removes the oldest event and
;;; returns it, or it returns NIL if there is none after TIMEOUT seconds
;;; or if a timer is due before that.

(defgeneric clim3-ext:post-event (port event))

(defgeneric clim3-ext:next-event (port &key timeout))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function CALL-IN-EVENT-LOOP.
;;;
;;; Arrange for FUNCTION to be called without arguments in the thread
;;; that runs the event loop of PORT.  This function can be called
;;; from any thread, and it returns at once.  Zones must only be
;;; modified by the thread that runs the event loop, so this is how
;;; another thread shows something.
;;;
;;; The functions are called in the order in which they were posted,
;;; and the display is updated after one or more of them have been
;;; called.  FUNCTION is called in the dynamic environment of the event
;;; loop, just like a key handler.  In particular, an error in FUNCTION
;;; is signaled in the event loop, and FUNCTION can transfer control
;;; out of the event loop.  Neither has any influence on the functions
;;; that remain; they are called when the event loop runs again.
;;;
;;; Return true if FUNCTION has been posted.  It then stays with the
;;; port until an event loop runs, even if none is running now.
;;; Return false, and forget about FUNCTION, if no zone is connected to
;;; PORT.  If the last zone is disconnected after FUNCTION was posted,
;;; FUNCTION is still called if an event loop runs again, but not
;;; otherwise.

(defgeneric clim3:call-in-event-loop (port function))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function REFRESH-POINTER.
;;;
;;; Find out again which zones the pointer is in and which one of them is
;;; to be highlighted, and tell them if that has changed.  The event loop
;;; does this whenever it updates the display, so only client code that
;;; can not wait for that needs to call this function.

(defgeneric clim3-ext:refresh-pointer (port))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function SET-CURSOR.
;;;
;;; Give the pointer the shape CURSOR, which is one of the names that the
;;; function CURSOR can return, while it is in the window that shows the
;;; root zone WINDOW.  This function is for backends.  It is only called
;;; when the pointer is in that window.

(defgeneric clim3-ext:set-cursor (port window cursor))

(defmethod clim3-ext:set-cursor (port window cursor)
  (declare (ignore port window cursor))
  nil)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic functions SET-TEXT-INPUT and CANCEL-COMPOSITION.
;;;
;;; These functions are for backends.  WINDOW is the root zone of the
;;; window.
;;;
;;; SET-TEXT-INPUT is called when something has changed about the text that
;;; the window wants.  KIND is what ACCEPTS-TEXT-P returned for the zone
;;; that has the focus, or NIL if text is not wanted.  AREA is a list of
;;; the position in the window, the width and the height of the caret, in
;;; units of the root zone, and the window of an input method is to be shown
;;; next to it.
;;;
;;; While text is wanted, a backend that can do so gives the text that is
;;; typed as such, together with the keys.  See HANDLE-TEXT-INPUT.
;;;
;;; CANCEL-COMPOSITION makes the input method forget the text that is being
;;; composed.

(defgeneric clim3-ext:set-text-input (port window kind area))

(defmethod clim3-ext:set-text-input (port window kind area)
  (declare (ignore port window kind area))
  nil)

(defgeneric clim3-ext:cancel-composition (port window))

(defmethod clim3-ext:cancel-composition (port window)
  (declare (ignore port window))
  nil)

;;; Return true if the window that shows the hierarchy with the root zone
;;; ROOT has the keyboard.  PORT is NIL if ROOT is not connected.

(defgeneric clim3-ext:window-focused-p (port root))

(defmethod clim3-ext:window-focused-p ((port null) root)
  (declare (ignore root))
  nil)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic functions CAPTURED-ZONE and RELEASE-CAPTURE.
;;;
;;; The zone that accepts the press of a button captures the pointer.
;;; From then on, and until no button is down, it is the only zone that
;;; is offered the events of the pointer, wherever the pointer is.
;;; Meanwhile, only that zone and the zones that contain it are entered
;;; and left.  A method that transfers control when it is called with
;;; the press counts as having accepted it.
;;;
;;; When the capture ends, the zone gets a CAPTURE-LOST-EVENT, after the
;;; release of the last button if that is the reason.  The other reasons
;;; are that the zone is no longer connected, that the window has lost
;;; the keyboard, that the user has made the gesture :ABORT, and that
;;; RELEASE-CAPTURE or CAPTURE-POINTER has been called.  No zone and no
;;; key handler sees the key press of that gesture.
;;;
;;; The release of a button that was pressed when no zone accepted it is
;;; not offered to any zone.
;;;
;;; CAPTURED-ZONE returns the zone that has captured the pointer, or NIL
;;; if there is none.

(defgeneric clim3:captured-zone (port))

(defmethod clim3:captured-zone ((port clim3:port))
  nil)

(defgeneric clim3:release-capture (port))

;;; Let ZONE capture the pointer, and give the events that ZONE would get
;;; to CLIENT instead.  The capture lasts until a button is released and
;;; no other one is down, so it can also start when no button is down.
;;; Whoever had the pointer before gets a CAPTURE-LOST-EVENT, except ZONE
;;; itself, so that ZONE can call this function when it handles a press.
;;; It is then as if ZONE had accepted that press.  Return false, and do
;;; nothing, if ZONE is not connected to PORT, which can be NIL.

(defgeneric clim3-ext:capture-pointer (port zone client))

(defmethod clim3-ext:capture-pointer ((port null) zone client)
  (declare (ignore zone client))
  nil)

;;; Return the most recent position of the pointer in the window of ZONE,
;;; relative to ZONE, as two values.  Return NIL if ZONE is not connected
;;; to PORT, which can be NIL.

(defgeneric clim3-ext:pointer-position (port zone))

(defmethod clim3-ext:pointer-position ((port null) zone)
  (declare (ignore zone))
  nil)

;;; Return a list of the buttons that are down in the window with the root
;;; zone ROOT.
(defgeneric clim3-ext:pressed-buttons (port root))

;;; Return the root zone of the window that the pointer is in.  If it is in
;;; none, return the one of the oldest window, or NIL if there is no window.

(defgeneric clim3-ext:pointer-window (port))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function UPDATE-DISPLAY.
;;;
;;; Make sure that the windows of PORT show the current state of their
;;; zones.  The event loop does this by itself.

(defgeneric clim3-ext:update-display (port))

;;; Bound by a runner when several applications can have windows on a
;;; port.  The function calls a thunk in the drawing context of a window.
(defvar clim3-ext:*window-context* nil)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function REDISPLAY.

(defgeneric clim3-ext:repaint (port))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function TEXT-POSITIONS.
;;;
;;; Take a port, a text style and a string, and return a vector with
;;; one more element than the string has characters.  Element I is the
;;; width of the first I characters, so it is the horizontal position
;;; of a caret between character I - 1 and character I.

(defgeneric clim3:text-positions (port text-style string))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function TEXT-INK-EXTENTS.
;;;
;;; Take a port, a text style and a string, and return the left, the
;;; right, the top, and the bottom edge of the smallest rectangle that
;;; contains every pixel that painting the string modifies.  The
;;; positions are relative to the left edge of the text and to its
;;; baseline.  The left edge is negative and the right edge is larger
;;; than the width of the text when a character sticks out.
;;;
;;; The default method is for a port that only knows the dimensions of
;;; the text style.

(defgeneric clim3:text-ink-extents (port text-style string))

(defmethod clim3:text-ink-extents ((port clim3:port) text-style string)
  (values 0
	  (clim3:text-width port text-style string)
	  (- (clim3:text-style-ascent port text-style))
	  (clim3:text-style-descent port text-style)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function TEXT-ASCENT.
;;;
;;; Take a port, a text style and a string, and return the ascent of
;;; the text on that port, i.e., the largest number of pixels above
;;; the baseline of any of the characters in the string.

(defgeneric clim3:text-ascent (port text-style string))

(defmethod clim3:text-ascent ((port clim3:port) text-style string)
  (max 0 (- (nth-value 2 (clim3:text-ink-extents port text-style string)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function TEXT-DESCENT.
;;;
;;; Take a port, a text style and a string, and return the descent of
;;; the text on that port, i.e., the largest number of pixels below
;;; the baseline of any of the characters in the string.

(defgeneric clim3:text-descent (port text-style string))

(defmethod clim3:text-descent ((port clim3:port) text-style string)
  (max 0 (nth-value 3 (clim3:text-ink-extents port text-style string))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function TEXT-WIDTH.
;;;
;;; Take a port, a text style and a string, and return the width of
;;; the text on that port, i.e., the distance from its left edge to the
;;; left edge of a text that follows it.  This is the last element of
;;; the vector that TEXT-POSITIONS returns.

(defgeneric clim3:text-width (port text-style string))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function TEXT-PREFIX-LENGTH.
;;;
;;; Take a port, a text style, a string, and a width in pixels, and
;;; return the length of the largest prefix of the string that is not
;;; wider than that.

(defgeneric clim3:text-prefix-length (port text-style string width))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function TEXT-STYLE-ASCENT.
;;;
;;; Take a port and a text style, and return the ascent of the text
;;; style on that port i.e., the largest number of pixels above the
;;; baseline of any of the characters in the text style.

(defgeneric clim3:text-style-ascent (port text-style))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function TEXT-STYLE-DESCENT.
;;;
;;; Take a port and a text style, and return the descent of the text
;;; style on that port i.e., the largest number of pixels below the
;;; baseline of any of the characters in the text style.

(defgeneric clim3:text-style-descent (port text-style))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function TEXT-STYLE-FONT.
;;;
;;; Take a port and a text style, and return the object that the port
;;; uses to draw text in that style.  The components that the text
;;; style does not specify are those of *DEFAULT-TEXT-STYLE*.

(defgeneric clim3-ext:text-style-font (port text-style))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function REGISTER-FONT-FAMILY.
;;;
;;; Make it possible to use NAME as the family of a text style on
;;; PORT.  FILES is a list of elements of the form (FACE FILENAME), and
;;; GENERIC is the generic family that takes the place of the font
;;; family when it lacks a face or is not installed.

(defgeneric clim3-ext:register-font-family (port name &key files generic))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function STANDARD-KEY-DECODER.
;;;

(defgeneric clim3-ext:standard-key-decoder (port keycode modifier))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Function STANDARD-KEY-DECODER.

(defun clim3:standard-key-decoder (key-code modifiers)
  (clim3-ext:standard-key-decoder clim3:*port* key-code modifiers))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic functions for traversing zones and areas

(defgeneric clim3-ext:call-with-zone (port thunk zone))

(defgeneric clim3-ext:call-with-area (port thunk hpos vpos width heigt))

(defgeneric clim3-ext:call-with-position (port thunk hpos vpos))

;;; Call FUNCTION with the size in pixels of an area at the origin that is
;;; WIDTH units wide and HEIGHT units high.  Meanwhile, a unit is one pixel.
(defgeneric clim3-ext:call-with-pixels (port function width height))

(defmethod clim3-ext:call-with-pixels (port function width height)
  (declare (ignore port))
  (funcall function width height))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Macros for traversing zones and areas
;;;

(defmacro clim3:with-zone (zone &body body)
  `(clim3-ext:call-with-zone clim3:*port* (lambda () ,@body) ,zone))

(defmacro clim3:with-area ((hpos vpos width height) &body body)
  `(clim3-ext:call-with-area clim3:*port* (lambda () ,@body) ,hpos  ,vpos ,width ,height))

(defmacro clim3:with-position ((hpos vpos) &body body)
  `(clim3-ext:call-with-position clim3:*port* (lambda () ,@body) ,hpos  ,vpos))

;;; WIDTH and HEIGHT are variables that contain the size in units of the
;;; area to paint.  Evaluate BODY with the same variables bound to its size
;;; in pixels, and with a unit that is one pixel.  This is for a method on
;;; PAINT that computes what each pixel looks like.
(defmacro clim3:with-pixels ((width height) &body body)
  `(clim3-ext:call-with-pixels clim3:*port* (lambda (,width ,height) ,@body)
			       ,width ,height))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Key handler

(defgeneric clim3:handle-key-press (key-handler key-code modifiers))
(defgeneric clim3:handle-key-release (key-handler key-code modifiers))
(defgeneric clim3:submit-keystroke (key-processor keystroke))

(defclass clim3:key-handler () ())

(defclass clim3:null-key-handler (clim3:key-handler) ())

(defmethod clim3:handle-key-press
    ((key-handler clim3:null-key-handler) key-code modifiers)
  (declare (ignore key-code modifiers))
  nil)

(defmethod clim3:handle-key-release
    ((key-handler clim3:null-key-handler) key-code modifiers)
  (declare (ignore key-code modifiers))
  nil)

(defparameter clim3:*null-key-handler* (make-instance 'clim3:null-key-handler))

(defparameter clim3:*key-handler* clim3:*null-key-handler*)

(defclass clim3:read-keystroke-key-handler (clim3:key-handler)
  ((%receiver :initarg :receiver :reader receiver)))

(defmethod clim3:handle-key-press
    ((key-handler clim3:read-keystroke-key-handler) key-code modifiers)
  (funcall (receiver key-handler)
	   (clim3:standard-key-decoder key-code modifiers)))

(defmethod clim3:handle-key-release
    ((key-handler clim3:read-keystroke-key-handler) key-code modifiers)
  (declare (ignore key-code modifiers))
  nil)

(defun clim3:read-keystroke ()
  (let ((clim3:*key-handler*
	  (make-instance 'clim3:read-keystroke-key-handler
	     :receiver (lambda (keystroke)
			 (return-from clim3:read-keystroke keystroke)))))
    (clim3:event-loop clim3:*port*)))

;;; A KEY PROCESSOR KEY HANDLER is a key handler that contains a key
;;; processor and that uses the standard key decoder to decode the key
;;; and then it calls SUBMIT KEYSTROKE on the key processor and the
;;; decoded key stroke.
;;; FIXME: improve terminology!
(defclass clim3:key-processor-key-handler (clim3:key-handler)
  ((%processor :initarg :processor :reader processor)))

(defmethod clim3:handle-key-press
    ((key-handler clim3:key-processor-key-handler) key-code modifiers)
  (let ((keystroke (clim3:standard-key-decoder key-code modifiers)))
    (unless (null keystroke)
      ;; The keystroke is nil if a modifier key was pressed
      (clim3:submit-keystroke (processor key-handler)
			      keystroke))))

(defmethod clim3:handle-key-release
    ((key-handler clim3:key-processor-key-handler) key-code modifiers)
  (declare (ignore key-code modifiers))
  nil)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function STANDARD-BUTTON-DECODER.
;;;

(defgeneric clim3-ext:standard-button-decoder (port button-code modifier))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Function STANDARD-BUTTON-DECODER.

(defun clim3:standard-button-decoder (button-code modifiers)
  (clim3-ext:standard-button-decoder clim3:*port* button-code modifiers))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Button handler

(defgeneric clim3:handle-button-press (button-handler button-code modifiers))
(defgeneric clim3:handle-button-release (button-handler button-code modifiers))

(defclass clim3:button-handler () ())

(defclass clim3:null-button-handler (clim3:button-handler) ())

(defmethod clim3:handle-button-press
    ((button-handler clim3:null-button-handler) button-code modifiers)
  (declare (ignore button-code modifiers))
  nil)

(defmethod clim3:handle-button-release
    ((button-handler clim3:null-button-handler) button-code modifiers)
  (declare (ignore button-code modifiers))
  nil)

(defparameter clim3:*null-button-handler* (make-instance 'clim3:null-button-handler))

(defparameter clim3:*button-handler* clim3:*null-button-handler*)

