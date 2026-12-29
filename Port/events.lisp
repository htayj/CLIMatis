(cl:in-package #:clim3-port)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Events.
;;;
;;; An event is an object that says what the user did.  The port makes
;;; it in the thread that runs the event loop, and everything in it is
;;; already decoded, so that a method on HANDLE-EVENT does not depend
;;; on the backend.

;;; The WINDOW of an event is the root zone of the window that the
;;; event is for, or NIL.  The TIMESTAMP is in the units and has the
;;; origin of GET-INTERNAL-REAL-TIME.
(defclass clim3:event ()
  ((%window :initform nil :initarg :window :reader clim3:event-window)
   (%timestamp :initform (get-internal-real-time)
	       :initarg :timestamp
	       :reader clim3:event-timestamp)))

;;; The KEYSTROKE is NIL if the key does not give any keystroke, such as
;;; a modifier key.
;;;
;;; The rest is for programs that a keystroke does not tell enough, such as
;;; a terminal.  Each is NIL if the port does not know it.  The PHYSICAL-KEY
;;; is the number of the key on the page for keyboards of the USB HID usage
;;; tables.  The BASE-KEY is what the key gives without any modifier: a
;;; character, a keyword as in a keystroke, or the name of a modifier.  The
;;; SHIFTED-KEY is the character that it gives with the shift key alone.  The
;;; HELD-MODIFIERS are the names of all modifiers that are in effect, also the
;;; ones that a keystroke leaves out.
(defclass clim3:key-event (clim3:event)
  ((%keystroke :initform nil
	       :initarg :keystroke
	       :reader clim3:event-keystroke)
   (%repeat-p :initform nil :initarg :repeat-p :reader clim3:event-repeat-p)
   (%physical-key :initform nil
		  :initarg :physical-key
		  :reader clim3-ext:event-physical-key)
   (%base-key :initform nil :initarg :base-key :reader clim3-ext:event-base-key)
   (%shifted-key :initform nil
		 :initarg :shifted-key
		 :reader clim3-ext:event-shifted-key)
   (%held-modifiers :initform '()
		    :initarg :held-modifiers
		    :reader clim3-ext:event-held-modifiers)))

(defclass clim3:key-press-event (clim3:key-event) ())

(defclass clim3:key-release-event (clim3:key-event) ())

;;; The user has typed TEXT, which is a string.  These events are offered
;;; to the same zones as the ones of the keyboard.  A port only makes them
;;; while the zone that has the focus wants them.  See ACCEPTS-TEXT-P.
;;; EVENT-REPEAT-P returns true if the text is from a key that is held down.
;;; KEY-PRESS is the event for the press of the key that gave the text, which
;;; is not offered to anyone itself, or NIL if the text is not from one key.
(defclass clim3:text-input-event (clim3:event)
  ((%text :initarg :text :reader clim3:event-text)
   (%key-press :initform nil
	       :initarg :key-press
	       :reader clim3-ext:event-key-press)
   (%repeat-p :initform nil :initarg :repeat-p :reader clim3:event-repeat-p)))

;;; The user is composing TEXT by means of an input method, and it can
;;; still change.  The text is empty when that is over.  A TEXT-INPUT-EVENT
;;; follows if it has been accepted.  CURSOR is the number of characters of
;;; TEXT that are before the caret, or NIL if there is to be no caret.
(defclass clim3:composition-event (clim3:event)
  ((%text :initarg :text :reader clim3:event-text)
   (%cursor :initform nil :initarg :cursor :reader clim3:event-cursor)))

;;; The position is relative to the window, in units of the root zone, and
;;; it consists of integers.  HPLACE and VPLACE are the exact place, or NIL
;;; if it is the same.  MODIFIERS is a list of the
;;; names of the modifiers, as in a keystroke, and BUTTONS is a list of
;;; the names of the buttons that are down after the event.
(defclass clim3:pointer-event (clim3:event)
  ((%hpos :initarg :hpos :reader clim3:event-hpos)
   (%vpos :initarg :vpos :reader clim3:event-vpos)
   (%hplace :initform nil :initarg :hplace :reader event-hplace)
   (%vplace :initform nil :initarg :vplace :reader event-vplace)
   (%modifiers :initform '()
	       :initarg :modifiers
	       :reader clim3:event-modifiers)
   (%buttons :initform '() :initarg :buttons :reader clim3:event-buttons)))

(defclass clim3:motion-event (clim3:pointer-event) ())

;;; BUTTON is the name of the button, for instance :BUTTON-1.  The
;;; CLICK-COUNT is 1 for a press on its own, 2 for the second press of a
;;; double click, and so on.
(defclass clim3:button-event (clim3:pointer-event)
  ((%button :initarg :button :reader clim3:event-button)
   (%click-count :initform 1
		 :initarg :click-count
		 :reader clim3:event-click-count)))

(defclass clim3:button-press-event (clim3:button-event) ())

(defclass clim3:button-release-event (clim3:button-event) ())

;;; The distance is in lines, where one step of an ordinary wheel is
;;; one line.  It is not necessarily an integer.  A positive DY means
;;; that the user wants to see what is further down, and a positive DX
;;; what is further to the right.
(defclass clim3:scroll-event (clim3:pointer-event)
  ((%dx :initform 0 :initarg :dx :reader clim3:event-dx)
   (%dy :initform 0 :initarg :dy :reader clim3:event-dy)))

;;; This is always the last event of a capture.  See CAPTURED-ZONE.
(defclass clim3:capture-lost-event (clim3:event) ())

;;; See SCHEDULE.
(defclass clim3:timer-event (clim3:event)
  ((%tag :initform nil :initarg :tag :reader clim3:event-tag)))

(defclass clim3:window-event (clim3:event) ())

(defclass clim3:resize-event (clim3:window-event)
  ((%width :initarg :width :reader clim3:event-width)
   (%height :initarg :height :reader clim3:event-height)))

;;; The window gets the keyboard, or it no longer has it.  These events
;;; are offered to the same zones as the ones of the keyboard.
(defclass clim3:focus-in-event (clim3:window-event) ())

(defclass clim3:focus-out-event (clim3:window-event) ())

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function HANDLE-EVENT.
;;;
;;; The port offers an event to one client after the other.  A method
;;; returns true if CLIENT has handled EVENT, and then no other client
;;; is asked.  A method can also transfer control.
;;;
;;; An event of the pointer is offered to the zones of the path at the
;;; position of the pointer, innermost zone first.  See
;;; MAP-OVER-ZONES-AT-POSITION.
;;;
;;; The press of a button is also handled if ACCEPTS-PRESS-P returned true
;;; before the call, no matter what the method returns.
;;;
;;; The default method must not be specialized for ZONE, because that
;;; class can precede a mixin in the class precedence list.

(defgeneric clim3:handle-event (client event))

(defmethod clim3:handle-event ((client t) event)
  (declare (ignore event))
  nil)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function ACCEPTS-PRESS-P.
;;;
;;; Return true if HANDLE-EVENT would handle EVENT, which is the press of
;;; a button.  This is how the zone to highlight and the documentation of
;;; the pointer are found before there is a press.  A method must not have side effects, and
;;; it can use the button, the modifiers and the click count of EVENT,
;;; but not the position.
;;;
;;; A class with a method on HANDLE-EVENT for the press of a button should
;;; have one on this function, too.  Without it, presses work, but a
;;; presentation around the zone can be highlighted when it will not get
;;; them.

(defgeneric clim3-ext:accepts-press-p (zone event))

(defmethod clim3-ext:accepts-press-p (zone event)
  (declare (ignore zone event))
  nil)

;;; Return what the press EVENT would do if ZONE took it, which can be compared
;;; with SAME-EFFECT-P: NIL for nothing, :FOCUS if it only gives ZONE the focus,
;;; and otherwise ZONE, or a list that says it.
(defgeneric clim3-ext:press-effect (zone event)
  (:method (zone event)
    (declare (ignore event))
    zone))

(defun clim3-ext:same-effect-p (effect1 effect2)
  (or (eql effect1 effect2)
      (and (consp effect1)
	   (consp effect2)
	   (= (length effect1) (length effect2))
	   (every #'eql effect1 effect2))))

;;; Some zones take a press for something inside them that does not take it
;;; itself, such as an entry of a menu.  Return a list of all such parts.
(defgeneric clim3-ext:press-parts (zone)
  (:method (zone)
    (declare (ignore zone))
    '()))

;;; What is in view of the zone that AREAS-TO-READ is called with: a list of the
;;; first row, in units of the zone, and the one after the last, or NIL if that
;;; is not known.
(defvar clim3-ext:*rows-in-view* nil)

;;; Return what there is to read in ZONE itself, not in its children: a list of
;;; lists of the horizontal and the vertical position, the width and the height
;;; of an area in ZONE, in reading order.  Hints keep off these areas.  A method
;;; can leave out what is not in *ROWS-IN-VIEW*.  ZONE has a size, but it can
;;; have changed since then.
(defgeneric clim3-ext:areas-to-read (zone)
  (:method (zone)
    (declare (ignore zone))
    '()))

;;; Return the part of ZONE that the press EVENT is for, or NIL.
(defgeneric clim3-ext:pressed-part (zone event)
  (:method (zone event)
    (declare (ignore zone event))
    nil))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function PREVIEW-EVENT.
;;;
;;; This function is called with each layer that can get input before an
;;; event is offered to any client: the press of a key, text, and the press
;;; or the release of a button.  A method can remove what the layer shows.
;;; It returns true if the event has been used up.
;;;
;;; For a release, the value does not matter.  Whoever has the pointer must
;;; learn that the button is up, and so must the button handler.  While a
;;; zone has the pointer, a press is given to it alone, without this function
;;; being called.

(defgeneric clim3-ext:preview-event (client event))

(defmethod clim3-ext:preview-event (client event)
  (declare (ignore client event))
  nil)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function OFFER-UNCLAIMED-KEY.
;;;
;;; Called once for a key press declined by the focus path, before Tab
;;; traversal and application commands.  SCOPE is the modal input layer
;;; or, when there is none, the root of the window.

(defgeneric clim3-ext:offer-unclaimed-key (scope event))

(defmethod clim3-ext:offer-unclaimed-key (scope event)
  (declare (ignore scope event))
  nil)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Positions.

;;; The place of a point that is somewhere in a unit or in a pixel is given
;;; by the position of an area of 1 by 1 with that point as its center.  The
;;; pointer is at the center of a pixel, so its place is the position of the
;;; pixel, and it is an integer unless something is scaled.

;;; Convert the place of a point in pixels to units, of which SCALE pixels
;;; make one.
(defun scale-place (place scale)
  (if (= scale 1)
      place
      (- (/ (+ place 1/2) scale) 1/2)))

;;; Return the position of the unit that contains the point at PLACE.
(defun clim3-ext:unit-at (place)
  (if (integerp place)
      place
      (values (floor (+ place 1/2)))))

;;; Return the root of the hierarchy that ZONE belongs to, and as a
;;; second and a third value the position of ZONE relative to that root.
;;; The fourth value is the number of units of the root that a unit of ZONE
;;; has.  When a zone between the two is scaled, the position need not be an
;;; integer.
(defun clim3-ext:root-zone (zone)
  (let ((hpos 0)
	(vpos 0)
	(scale 1))
    (loop for parent = (clim3-ext:parent zone)
	  while (clim3:zone-p parent)
	  do (let ((child-scale (clim3-ext:child-scale parent)))
	       (setf hpos (* child-scale (+ hpos (clim3:hpos zone)))
		     vpos (* child-scale (+ vpos (clim3:vpos zone)))
		     scale (* child-scale scale)))
	     (setf zone parent))
    (values zone hpos vpos scale)))

;;; Return the position relative to ZONE of the unit that contains the point
;;; at the place HPOS, VPOS of the root, as two values.
(defun unit-position (zone hpos vpos)
  (multiple-value-bind (root zone-hpos zone-vpos scale)
      (clim3-ext:root-zone zone)
    (declare (ignore root))
    (values (clim3-ext:unit-at (scale-place (- hpos zone-hpos) scale))
	    (clim3-ext:unit-at (scale-place (- vpos zone-vpos) scale)))))

;;; Return the position of the pointer event EVENT relative to ZONE as
;;; two values.  The place where ZONE is when this function is called
;;; counts, and not the place where it was when EVENT happened.
(defun clim3:event-position (event zone)
  (unit-position zone
		 (or (event-hplace event) (clim3:event-hpos event))
		 (or (event-vplace event) (clim3:event-vpos event))))
