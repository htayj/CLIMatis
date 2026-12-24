(cl:in-package #:clim3-framebuffer)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; A framebuffer port is a port that paints every zone hierarchy
;;; connected to it into an array of pixels, and then hands that array
;;; to some window system in order to have it displayed.
;;;
;;; This file contains everything that does not depend on the window
;;; system.  A backend defines a subclass of FRAMEBUFFER-PORT and a
;;; subclass of ZONE-ENTRY, and it supplies methods on the generic
;;; functions MAKE-ZONE-ENTRY, REALIZE-ZONE-ENTRY, DESTROY-ZONE-ENTRY,
;;; and PRESENT.  Its event loop calls HANDLE-CLOSE-REQUEST and
;;; UPDATE-ENTRY, and the functions in the file input.lisp.

;;; A zone entry represents a root zone connected to the port together
;;; with the top-level window that displays it.
(defclass zone-entry ()
  ((%port :initarg :port :reader port)
   (%zone :initarg :zone :reader zone)
   ;; The size of the window as last reported by the window system.
   (%width :initform 0 :accessor width)
   (%height :initform 0 :accessor height)
   ;; The number of pixels of the window that a unit of the zone has.  It
   ;; is modified by means of CHANGE-WINDOW-SCALE.
   (%window-scale :initform 1 :accessor window-scale)
   ;; The title and the icon that the window system has been given.
   (%attributes :initform '(nil nil) :accessor attributes)
   ;; True if the window was closed before anybody could be asked.
   (%gone-p :initform nil :accessor gone-p)
   (%pixel-array :initform (make-array '(0 0) :element-type '(unsigned-byte 32))
		 :accessor pixel-array)
   ;; A skeleton of the visible zone hierarchy as it was when the
   ;; pixel array was last presented, or NIL if there is none.
   (%hierarchy :initform nil :accessor hierarchy)
   (%motion-zones :initform '() :accessor motion-zones)
   ;; The zones that have been told that the pointer is inside them,
   ;; innermost zone first.
   (%entered-zones :initform '() :accessor entered-zones)
   ;; The zone that HIGHLIGHT has been called with, or NIL.
   (%highlighted-zone :initform nil :accessor highlighted-zone)
   ;; Either NIL, meaning that the pointer is not in the window, or a
   ;; CONS of the horizontal and the vertical position of the pointer, in
   ;; pixels.
   (%pointer-position :initform nil :accessor pointer-position)
   ;; The most recent position of the pointer, which is still there when
   ;; the pointer has left the window.
   (%last-position :initform (cons 0 0) :accessor last-position)
   ;; The names of the modifiers and of the buttons that are down.
   (%modifiers :initform '() :accessor modifiers)
   (%buttons :initform '() :accessor buttons)
   ;; The zone that has the focus of the keyboard, or NIL, and the zones
   ;; that contained it when it was last seen, innermost zone first.
   (%focused-zone :initform nil :accessor focused-zone)
   (%focus-ancestors :initform '() :accessor focus-ancestors)
   ;; The layer that the focus is in, or NIL if it is in no layer, and a
   ;; list of elements of the form (LAYER ZONE ANCESTORS) that say where it
   ;; is when some other layer is closed.
   (%focus-layer :initform nil :accessor focus-layer)
   (%suspended-focuses :initform '() :accessor suspended-focuses)
   ;; True if the window has the keyboard.
   (%keyboard-p :initform nil :accessor keyboard-p)
   ;; The last two arguments of the most recent call to SET-TEXT-INPUT.
   (%text-input :initform '(nil nil) :accessor text-input)
   ;; Either NIL, or the CAPTURE that is in effect or whose zone has yet
   ;; to be told that it is over.
   (%capture :initform nil :accessor capture)
   ;; True if the most recent key press ended a capture.
   (%aborting-p :initform nil :accessor aborting-p)))

;;; Return a new zone entry for PORT and ZONE, without creating any
;;; window.
(defgeneric make-zone-entry (port zone))

;;; Create the window of ENTRY with a size as close as possible to
;;; WIDTH and HEIGHT, which are in units, and set the width and the height
;;; of ENTRY to the size in pixels that the window actually has.  If the
;;; window has a scale, then CHANGE-WINDOW-SCALE must be called as well.
(defgeneric realize-zone-entry (port entry width height))

;;; Destroy the window of ENTRY.
(defgeneric destroy-zone-entry (port entry))

;;; Return the current width and height of the window of ENTRY as two
;;; values.
(defgeneric entry-size (port entry))

(defmethod entry-size ((port framebuffer-port) (entry zone-entry))
  (values (width entry) (height entry)))

;;; Display PIXEL-ARRAY in the window of ENTRY.  The array has as many
;;; rows as the window is high and as many columns as it is wide, and
;;; neither dimension is zero.
(defgeneric present (port entry pixel-array))

;;; Have the window of ENTRY show TITLE, which is a string or NIL, and
;;; ICON, which is an array with the element type (UNSIGNED-BYTE 32) or NIL.
;;; A backend ignores what its window system does not have.
(defgeneric update-entry-attributes (port entry title icon))

(defmethod update-entry-attributes (port entry title icon)
  (declare (ignore port entry title icon))
  nil)

(defun refresh-attributes (entry)
  (let ((title (clim3:title (zone entry)))
	(icon (clim3:icon (zone entry))))
    (unless (and (equal title (first (attributes entry)))
		 (eq icon (second (attributes entry))))
      (setf (attributes entry) (list title icon))
      (update-entry-attributes (port entry) entry title icon))))

;;; Ask the window system to give the window of ENTRY a size as close as
;;; possible to WIDTH and HEIGHT, which are in units.  If the size changes,
;;; HANDLE-RESIZE is called later, in the same way as when the user changes
;;; it.
(defgeneric request-window-size (port entry width height))

(defmethod request-window-size (port entry width height)
  nil)

(defun find-zone-entry (port zone)
  (find zone (zone-entries port) :key #'zone :test #'eq))

(defmethod clim3-ext:window-scale ((port framebuffer-port) zone)
  (let ((entry (find-zone-entry port zone)))
    (if (null entry) 1 (window-scale entry))))

;;; Have ENTRY be painted with SCALE pixels for each unit of its zone.
(defun change-window-scale (entry scale)
  (check-type scale (real (0)))
  (let ((scale (rationalize scale)))
    (unless (= scale (window-scale entry))
      (setf (window-scale entry) scale)
      (clim3-ext:window-scale-changed (zone entry)))))

;;; Give the zone of ENTRY the size that covers WIDTH by HEIGHT pixels.
(defun impose-window-size (entry width height)
  (let ((scale (window-scale entry)))
    (clim3-ext:impose-size (zone entry)
			   (covering-units width scale)
			   (covering-units height scale))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; A skeleton of the visible zone hierarchy.
;;;
;;; We build a skeletal version of the visible zone hierarchy each
;;; time we paint, so that it can be compared to the hierarchy the
;;; next time around the event loop in order to determine whether we
;;; need to paint anything at all.

(defclass skeleton ()
  ((%zone :initarg :zone :reader skeleton-zone)
   (%hpos :initarg :hpos :reader skeleton-hpos)
   (%vpos :initarg :vpos :reader skeleton-vpos)
   (%width :initarg :width :reader skeleton-width)
   (%height :initarg :height :reader skeleton-height)
   (%scale :initarg :scale :reader skeleton-scale)
   (%appearance :initarg :appearance :reader skeleton-appearance)
   (%children :initform '() :initarg :children :reader skeleton-children)))

;;; Call FUNCTION with each child of ZONE that is at least partially
;;; inside the area given by HMIN, VMIN, HMAX, and VMAX, and with the
;;; part of that area that is inside the child, expressed in the
;;; coordinate system of the child.  The children are traversed from
;;; top to bottom.
(defun map-over-visible-children (function zone hmin vmin hmax vmax)
  (let ((scale (clim3-ext:child-scale zone)))
    (unless (= scale 1)
      (setf hmin (floor hmin scale)
	    vmin (floor vmin scale)
	    hmax (ceiling hmax scale)
	    vmax (ceiling vmax scale))))
  (clim3-ext:map-over-children-top-to-bottom
   (lambda (child)
     (let ((chpos (clim3:hpos child))
	   (cvpos (clim3:vpos child))
	   (cwidth (clim3:width child))
	   (cheight (clim3:height child)))
       (when (and (< chpos hmax)
		  (< cvpos vmax)
		  (> (+ chpos cwidth) hmin)
		  (> (+ cvpos cheight) vmin))
	 (funcall function child
		  (max 0 (- hmin chpos))
		  (max 0 (- vmin cvpos))
		  (min cwidth (- hmax chpos))
		  (min cheight (- vmax cvpos))))))
   zone))

;;; The parameters HMIN, VMIN, HMAX, and VMAX are in the coordinate
;;; system of ZONE, and they are inside ZONE.
(defun build-visible-hierarchy (zone hmin vmin hmax vmax)
  (let ((children '()))
    (map-over-visible-children
     (lambda (child hmin vmin hmax vmax)
       (push (build-visible-hierarchy child hmin vmin hmax vmax) children))
     zone hmin vmin hmax vmax)
    (make-instance 'skeleton
      :zone zone
      :hpos (clim3:hpos zone)
      :vpos (clim3:vpos zone)
      :width (clim3:width zone)
      :height (clim3:height zone)
      :scale (clim3-ext:scale zone)
      :appearance (clim3-ext:appearance zone)
      :children (nreverse children))))

(defun visible-hierarchy-unchanged-p (skeleton zone hmin vmin hmax vmax)
  (and (eq (skeleton-zone skeleton) zone)
       (= (skeleton-hpos skeleton) (clim3:hpos zone))
       (= (skeleton-vpos skeleton) (clim3:vpos zone))
       (= (skeleton-width skeleton) (clim3:width zone))
       (= (skeleton-height skeleton) (clim3:height zone))
       (= (skeleton-scale skeleton) (clim3-ext:scale zone))
       (equal (skeleton-appearance skeleton) (clim3-ext:appearance zone))
       (let ((children (skeleton-children skeleton)))
	 (map-over-visible-children
	  (lambda (child hmin vmin hmax vmax)
	    (if (and (not (null children))
		     (visible-hierarchy-unchanged-p
		      (car children) child hmin vmin hmax vmax))
		(pop children)
		(return-from visible-hierarchy-unchanged-p nil)))
	  zone hmin vmin hmax vmax)
	 ;; If there are any children left in the skeleton, then
	 ;; something has changed.
	 (null children))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Updating a window.

(defun paint-visible-area (zone pixel-array &optional (background #xffffff))
  (let ((height (array-dimension pixel-array 0))
	(width (array-dimension pixel-array 1)))
    (fill (sb-ext:array-storage-vector pixel-array) background)
    (with-entire-array (width height)
      (let ((*pixel-array* pixel-array))
	(with-root (zone)
	  (clim3-ext:paint zone))))))

;;; Lay out the zone hierarchy of ENTRY, and paint and present it if
;;; it has changed since last time or if FORCE is true.
(defun update-entry-once (entry force)
  (let* ((port (port entry))
	 (zone (zone entry))
	 (clim3:*port* port))
    (multiple-value-bind (width height) (entry-size port entry)
      (let ((width (max 0 width))
	    (height (max 0 height)))
	(impose-window-size entry width height)
	(unless (and (= height (array-dimension (pixel-array entry) 0))
		     (= width (array-dimension (pixel-array entry) 1)))
	  (setf (hierarchy entry) nil)
	  (setf (pixel-array entry)
		(make-array (list height width)
			    :element-type '(unsigned-byte 32)
			    :initial-element #x00ffffff)))
	(layout-visible-zones zone width height)
	(let ((unchanged-p (and (not (null (hierarchy entry)))
				(visible-hierarchy-unchanged-p
				 (hierarchy entry) zone 0 0
					 (clim3:width zone) (clim3:height zone)))))
	  (if unchanged-p
	      (when (and force (plusp width) (plusp height))
		(present port entry (pixel-array entry)))
	      (let ((skeleton (build-visible-hierarchy
				 zone 0 0
				 (clim3:width zone) (clim3:height zone))))
		;; If painting or presenting transfers control, then we
		;; must start over next time.
		(setf (hierarchy entry) nil)
		(paint-visible-area zone (pixel-array entry))
		(when (and (plusp width) (plusp height))
		  (present port entry (pixel-array entry)))
		(setf (hierarchy entry) skeleton))))))))

;;; The largest number of times that a window is updated in a row
;;; because zones react to where the pointer is by changing.
(defparameter *maximum-update-rounds* 4)

;;; The window system has closed the window of ENTRY, but its zone is still
;;; connected, so whoever was asked wants to keep it.  Open it again.
(defun reopen-entry (entry)
  (setf (gone-p entry) nil)
  (setf (attributes entry) '(nil nil))
  (realize-zone-entry (port entry) entry
		      (clim3:width (zone entry)) (clim3:height (zone entry)))
  (setf (hierarchy entry) nil))

;;; Make sure the window of ENTRY shows the current state of its zone
;;; hierarchy, and that the zones containing the pointer know about
;;; it.  The pixel array is presented if it had to be painted again or
;;; if FORCE is true.
(defun update-entry (entry &key force)
  (when (gone-p entry)
    (reopen-entry entry))
  (refresh-attributes entry)
  (loop repeat *maximum-update-rounds*
	do (update-entry-once entry force)
	   (setf force nil)
	   ;; A zone that is told about the pointer typically changes
	   ;; the hierarchy, and that can move the zones again.
	   (unless (and (refresh-entry entry)
			(find-zone-entry (port entry) (zone entry)))
	     (return))))

(defun update-entries (port &key force)
  ;; Updating an entry can run code that disconnects a zone.
  (loop for entry in (copy-list (zone-entries port))
	do (when (member entry (zone-entries port) :test #'eq)
	     (update-entry entry :force force))))

(defmethod clim3-ext:update-display ((port framebuffer-port))
  (update-entries port))

(defmethod clim3-ext:repaint ((port framebuffer-port))
  (update-entries port :force t))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Connecting and disconnecting.

(defparameter *default-window-width* 640)

(defparameter *default-window-height* 480)

(defparameter *maximum-window-size* 16384)

;;; Return the size to ask for when creating a window for ZONE.  A
;;; zone with a preferred size of zero is one that is willing to take
;;; on any size.
(defun initial-window-size (zone)
  (clim3-ext:ensure-hsprawl-valid zone)
  (clim3-ext:ensure-vsprawl-valid zone)
  (multiple-value-bind (width height) (clim3:natural-size zone)
    (values (if (plusp width)
		(min width *maximum-window-size*)
		*default-window-width*)
	    (if (plusp height)
		(min height *maximum-window-size*)
		*default-window-height*))))

;;; Return true if a window with SCALE that is PIXEL-WIDTH by PIXEL-HEIGHT
;;; pixels large is WIDTH by HEIGHT units large, apart from rounding.
(defun window-size-p (pixel-width pixel-height scale width height)
  (and (<= (abs (- pixel-width (* scale width))) 1/2)
       (<= (abs (- pixel-height (* scale height))) 1/2)))

;;; Return true if a window for ZONE with the size and the scale that are
;;; given would be as large as ZONE wants to be with the scale that it has
;;; now.  Otherwise the user or the window system has chosen the size.
(defun natural-window-size-p (zone pixel-width pixel-height scale)
  (multiple-value-call #'window-size-p
    pixel-width pixel-height scale (initial-window-size zone)))

;;; Characters do not have the same width at every scale, apart from the
;;; factor, so a zone can want another size when the scale has changed.
(defun fit-window-to-zone (entry)
  (multiple-value-bind (width height) (initial-window-size (zone entry))
    (unless (window-size-p (width entry) (height entry) (window-scale entry)
			   width height)
      (request-window-size (port entry) entry width height))))

(defun check-not-destroyed (port)
  (when (clim3-ext:destroyed-p port)
    (error "The port ~s has been destroyed." port)))

(defmethod clim3:connect ((zone clim3:zone) (port framebuffer-port))
  (unless (null (clim3-ext:parent zone))
    (error "The zone ~s already has a parent." zone))
  (check-not-destroyed port)
  (let ((entry (make-zone-entry port zone))
	(clim3:*port* port)
	(connected-p nil))
    ;; The entry must exist when we set the parent of the zone,
    ;; because that is when the motion zones look for it.
    (push entry (zone-entries port))
    (unwind-protect
	 (progn
	   (setf (clim3-ext:parent zone) port)
	   (multiple-value-bind (width height) (initial-window-size zone)
	     (realize-zone-entry port entry width height)
	     (setf connected-p t)
	     (when (window-size-p (width entry) (height entry)
				  (window-scale entry) width height)
	       (fit-window-to-zone entry))))
      (unless connected-p
	(setf (zone-entries port) (remove entry (zone-entries port)))
	(setf (clim3-ext:parent zone) nil)))
    (update-entry entry :force t)
    zone))

(defmethod clim3:disconnect ((zone clim3:zone) (port framebuffer-port))
  (let ((entry (find-zone-entry port zone)))
    (unless (null entry)
      (setf (zone-entries port) (remove entry (zone-entries port)))
      (unwind-protect
	   (destroy-zone-entry port entry)
	(setf (clim3-ext:parent zone) nil))
      ;; Tell the zones containing the pointer that the pointer is no
      ;; longer there.  We do this last, because it runs client code.
      (setf (pointer-position entry) nil)
      (setf (buttons entry) '())
      (setf (shown-cursor port) '(nil . nil))
      (unwind-protect (end-capture entry)
	(unwind-protect (leave-every-zone entry)
	  (unwind-protect (unhighlight entry)
	    (unwind-protect (set-focus entry nil)
	      (setf (suspended-focuses entry) '())
	      (clim3-ext:note-disconnected zone port)))))))
  zone)

;;; The backend calls this function when the user asks for the window
;;; of ENTRY to be closed.
(defun handle-close-request (entry &optional (condition 'clim3:close-requested))
  (let ((zone (zone entry))
	(port (port entry)))
    (with-simple-restart (continue "Go on, and leave ~s connected." zone)
      (signal condition :zone zone :port port)
      (clim3:disconnect zone port)
      (abort))))

;;; Close the connection to the display server, if there is one.  No zone
;;; is connected to PORT any more.
(defgeneric close-port (port))

(defmethod close-port ((port framebuffer-port))
  nil)

;;; Disconnecting a zone runs client code, which can transfer control.
(defun disconnect-every-zone (port)
  (unless (null (zone-entries port))
    (unwind-protect
	 (clim3:disconnect (zone (first (zone-entries port))) port)
      (disconnect-every-zone port))))

(defun tear-down (port)
  (setf (clim3-ext:destroyed-p port) t)
  (unwind-protect (disconnect-every-zone port)
    (clim3-port:mailbox-clear (clim3-ext:event-queue port))
    (close-port port)))

(defmethod clim3:destroy-port ((port framebuffer-port))
  (let ((thread (loop-thread port)))
    (cond ((clim3-ext:destroyed-p port)
	   nil)
	  ((or (null thread)
	       (eq thread (bt:current-thread))
	       (not (bt:thread-alive-p thread)))
	   (tear-down port))
	  (t
	   (clim3-ext:post-event port (list :destroy nil)))))
  nil)

;;; Some other thread has destroyed PORT.
(defun handle-destruction (port)
  (unless (clim3-ext:destroyed-p port)
    (let ((zones (mapcar #'zone (zone-entries port))))
      (tear-down port)
      (loop for zone in zones
	    do (signal 'clim3:close-requested :zone zone :port port))
      (abort))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Rendering without a window.

;;; Lay out and paint the hierarchy of ENTRY at the size WIDTH, HEIGHT
;;; into a new pixel array and return that array.  Nothing is
;;; presented and ENTRY is not modified.
(defun render-zone (entry width height)
  (let* ((zone (zone entry))
	 (clim3:*port* (port entry))
	 (pixel-array (make-array (list height width)
				  :element-type '(unsigned-byte 32))))
    (impose-window-size entry width height)
    (layout-visible-zones zone width height)
    (paint-visible-area zone pixel-array)
    pixel-array))
