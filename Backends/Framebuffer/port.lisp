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
;;; and PRESENT.  Its event loop calls HANDLE-POINTER-POSITION,
;;; HANDLE-POINTER-LEAVE, HANDLE-CLOSE-REQUEST, and UPDATE-ENTRY.

;;; A zone entry represents a root zone connected to the port together
;;; with the top-level window that displays it.
(defclass zone-entry ()
  ((%port :initarg :port :reader port)
   (%zone :initarg :zone :reader zone)
   ;; The size of the window as last reported by the window system.
   (%width :initform 0 :accessor width)
   (%height :initform 0 :accessor height)
   (%pixel-array :initform (make-array '(0 0) :element-type '(unsigned-byte 32))
		 :accessor pixel-array)
   ;; A skeleton of the visible zone hierarchy as it was when the
   ;; pixel array was last presented, or NIL if there is none.
   (%hierarchy :initform nil :accessor hierarchy)
   (%motion-zones :initform '() :accessor motion-zones)
   (%zone-containing-pointer :initform nil :accessor zone-containing-pointer)
   ;; Either NIL, meaning that the pointer is not in the window, or a
   ;; CONS of the horizontal and the vertical position of the pointer.
   (%pointer-position :initform nil :accessor pointer-position)))

;;; Return a new zone entry for PORT and ZONE, without creating any
;;; window.
(defgeneric make-zone-entry (port zone))

;;; Create the window of ENTRY with a size as close as possible to
;;; WIDTH and HEIGHT, and set the width and the height of ENTRY to the
;;; size that the window actually has.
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

(defun find-zone-entry (port zone)
  (find zone (zone-entries port) :key #'zone :test #'eq))

(defmethod clim3-ext:notify-child-hsprawl-changed
    (zone (port framebuffer-port))
  nil)

(defmethod clim3-ext:notify-child-vsprawl-changed
    (zone (port framebuffer-port))
  nil)

(defmethod clim3-ext:notify-child-position-changed
    (zone (port framebuffer-port))
  nil)

(defmethod clim3-ext:notify-child-depth-changed
    (zone (port framebuffer-port))
  nil)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Pointer position.

;;; Return the root of the hierarchy that ZONE belongs to, and as a
;;; second value the position of ZONE relative to that root.
(defun root-zone (zone)
  (let ((hpos 0)
	(vpos 0))
    (loop for parent = (clim3-ext:parent zone)
	  while (clim3:zone-p parent)
	  do (incf hpos (clim3:hpos zone))
	     (incf vpos (clim3:vpos zone))
	     (setf zone parent))
    (values zone hpos vpos)))

(defmethod (setf clim3-ext:client) :after
    ((new-client framebuffer-port) (zone clim3:motion))
  (let ((entry (find-zone-entry new-client (root-zone zone))))
    (unless (null entry)
      (pushnew zone (motion-zones entry) :test #'eq))))

(defun call-motion-handlers (entry hpos vpos)
  ;; A zone that now belongs to some other client will never come back
  ;; without being registered again, so we can forget about it.
  (setf (motion-zones entry)
	(remove (port entry) (motion-zones entry)
		:key #'clim3-ext:client :test-not #'eq))
  (loop for zone in (motion-zones entry)
	do (multiple-value-bind (root zone-hpos zone-vpos) (root-zone zone)
	     ;; A zone that is in a part of the hierarchy that is
	     ;; temporarily detached keeps its client, so we must check
	     ;; that it is still in this hierarchy.
	     (when (eq root (zone entry))
	       (funcall (clim3:handler zone)
			zone (- hpos zone-hpos) (- vpos zone-vpos))))))

;;; Return the topmost zone of the hierarchy of ENTRY that is an
;;; instance of VISIT and that contains the position HPOS, VPOS, or NIL
;;; if there is no such zone.
(defun find-visited-zone (entry hpos vpos)
  (labels ((traverse (zone hpos vpos)
	     (when (and (<= 0 hpos (1- (clim3:width zone)))
			(<= 0 vpos (1- (clim3:height zone))))
	       (if (and (typep zone 'clim3:visit)
			(funcall (clim3:inside-p zone) hpos vpos))
		   (return-from find-visited-zone zone)
		   (clim3-ext:map-over-children-top-to-bottom
		    (lambda (child)
		      (traverse child
				(- hpos (clim3:hpos child))
				(- vpos (clim3:vpos child))))
		    zone)))))
    (traverse (zone entry) hpos vpos)
    nil))

;;; Make sure that the zone that has been told that the pointer is
;;; inside it is the one that the pointer is in right now.  This
;;; function must be called whenever the pointer or the zones might
;;; have moved.  Return true if some zone was told anything.
(defun refresh-pointer (entry)
  (let* ((previous (zone-containing-pointer entry))
	 (position (pointer-position entry))
	 (current (if (null position)
		      nil
		      (find-visited-zone entry (car position) (cdr position)))))
    (unless (eq current previous)
      ;; The functions LEAVE and ENTER may transfer control, so we
      ;; record each step before taking it.
      (unless (null previous)
	(setf (zone-containing-pointer entry) nil)
	(clim3:leave previous))
      (unless (null current)
	(setf (zone-containing-pointer entry) current)
	(clim3:enter current))
      t)))

(defun handle-pointer-position (entry hpos vpos)
  (let ((previous (pointer-position entry)))
    (unless (and (not (null previous))
		 (= hpos (car previous))
		 (= vpos (cdr previous)))
      (setf (pointer-position entry) (cons hpos vpos))
      (call-motion-handlers entry hpos vpos)))
  (refresh-pointer entry))

(defun handle-pointer-leave (entry)
  (setf (pointer-position entry) nil)
  (refresh-pointer entry))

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
   (%appearance :initarg :appearance :reader skeleton-appearance)
   (%children :initform '() :initarg :children :reader skeleton-children)))

;;; Call FUNCTION with each child of ZONE that is at least partially
;;; inside the area given by HMIN, VMIN, HMAX, and VMAX, and with the
;;; part of that area that is inside the child, expressed in the
;;; coordinate system of the child.  The children are traversed from
;;; top to bottom.
(defun map-over-visible-children (function zone hmin vmin hmax vmax)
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
      :appearance (clim3-ext:appearance zone)
      :children (nreverse children))))

(defun visible-hierarchy-unchanged-p (skeleton zone hmin vmin hmax vmax)
  (and (eq (skeleton-zone skeleton) zone)
       (= (skeleton-hpos skeleton) (clim3:hpos zone))
       (= (skeleton-vpos skeleton) (clim3:vpos zone))
       (= (skeleton-width skeleton) (clim3:width zone))
       (= (skeleton-height skeleton) (clim3:height zone))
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

(defmacro with-entire-array ((width height) &body body)
  `(let ((*hpos* 0)
	 (*vpos* 0)
	 (*hstart* 0)
	 (*vstart* 0)
	 (*hend* ,width)
	 (*vend* ,height))
     ,@body))

(defun layout-visible-zones (zone width height)
  (labels ((aux (zone)
	     (when (typep zone 'clim3-ext:compound-mixin)
	       (clim3-ext:impose-child-layouts zone)
	       (clim3-ext:map-over-children
		(lambda (child)
		  (clim3:with-zone child
		    (aux child)))
		zone))))
    (with-entire-array (width height)
      (aux zone))))

(defun paint-visible-area (zone pixel-array)
  (let ((height (array-dimension pixel-array 0))
	(width (array-dimension pixel-array 1)))
    (fill (sb-ext:array-storage-vector pixel-array) #x00ffffff)
    (with-entire-array (width height)
      (let ((*pixel-array* pixel-array))
	(clim3-ext:paint zone)))))

;;; Lay out the zone hierarchy of ENTRY, and paint and present it if
;;; it has changed since last time or if FORCE is true.
(defun update-entry-once (entry force)
  (let* ((port (port entry))
	 (zone (zone entry))
	 (clim3:*port* port))
    (multiple-value-bind (width height) (entry-size port entry)
      (let ((width (max 0 width))
	    (height (max 0 height)))
	(clim3-ext:impose-size zone width height)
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
				 (hierarchy entry) zone 0 0 width height))))
	  (if unchanged-p
	      (when (and force (plusp width) (plusp height))
		(present port entry (pixel-array entry)))
	      (let ((skeleton (build-visible-hierarchy zone 0 0 width height)))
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

;;; Make sure the window of ENTRY shows the current state of its zone
;;; hierarchy, and that the zone containing the pointer knows about
;;; it.  The pixel array is presented if it had to be painted again or
;;; if FORCE is true.
(defun update-entry (entry &key force)
  (loop repeat *maximum-update-rounds*
	do (update-entry-once entry force)
	   (setf force nil)
	   ;; A zone that is told about the pointer typically changes
	   ;; the hierarchy, and that can move the zones again.
	   (unless (and (refresh-pointer entry)
			(find-zone-entry (port entry) (zone entry)))
	     (return))))

(defun update-entries (port &key force)
  ;; Updating an entry can run code that disconnects a zone.
  (loop for entry in (copy-list (zone-entries port))
	do (when (member entry (zone-entries port) :test #'eq)
	     (update-entry entry :force force))))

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

(defmethod clim3:connect ((zone clim3:zone) (port framebuffer-port))
  (unless (null (clim3-ext:parent zone))
    (error "The zone ~s already has a parent." zone))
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
	     (realize-zone-entry port entry width height))
	   (setf connected-p t))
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
      ;; Tell the zone containing the pointer that the pointer is no
      ;; longer there.  We do this last, because it runs client code.
      (handle-pointer-leave entry)))
  zone)

;;; The backend calls this function when the user asks for the window
;;; of ENTRY to be closed.
(defun handle-close-request (entry &optional (condition 'clim3:close-requested))
  (let ((zone (zone entry))
	(port (port entry)))
    (signal condition :zone zone :port port)
    (clim3:disconnect zone port)
    (abort)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Functions posted by other threads.
;;;
;;; These functions are kept in a queue of the port, and the event loop
;;; of the backend calls CALL-POSTED-FUNCTION repeatedly.  A backend
;;; that has a queue of events of its own can use that one instead, by
;;; supplying a method on CALL-IN-EVENT-LOOP.

(defmethod clim3:call-in-event-loop ((port framebuffer-port) function)
  (cond ((null (zone-entries port))
	 nil)
	(t
	 (bt:with-lock-held ((posted-functions-lock port))
	   (push function (posted-functions port)))
	 t)))

;;; Remove the function that was posted first and call it.  Return
;;; false if there is none.
(defun call-posted-function (port)
  (let ((function
	  (bt:with-lock-held ((posted-functions-lock port))
	    (when (null (next-functions port))
	      (setf (next-functions port)
		    (reverse (shiftf (posted-functions port) '()))))
	    (pop (next-functions port)))))
    (cond ((null function)
	   nil)
	  (t
	   (funcall function)
	   t))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Fonts.  All framebuffer ports have the same font families.

(defmethod clim3-ext:text-style-font ((port framebuffer-port) text-style)
  (clim3-fonts:text-style-to-font text-style))

(defmethod clim3-ext:register-font-family
    ((port framebuffer-port) name &key files generic)
  (clim3-fonts:register-font-family name :files files :generic generic))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Text dimensions.

(defmethod clim3:text-style-ascent ((port framebuffer-port) text-style)
  (clim3-fonts:ascent (clim3-ext:text-style-font port text-style)))

(defmethod clim3:text-style-descent ((port framebuffer-port) text-style)
  (clim3-fonts:descent (clim3-ext:text-style-font port text-style)))

(defmethod clim3:text-positions ((port framebuffer-port) text-style string)
  (clim3-fonts:text-positions
   (clim3-ext:text-style-font port text-style) string))

(defmethod clim3:text-ink-extents ((port framebuffer-port) text-style string)
  (clim3-fonts:text-ink-extents
   (clim3-ext:text-style-font port text-style) string))

(defmethod clim3:text-width ((port framebuffer-port) text-style string)
  (clim3-fonts:text-width (clim3-ext:text-style-font port text-style) string))

(defmethod clim3:text-prefix-length
    ((port framebuffer-port) text-style string width)
  (clim3-fonts:text-prefix-length
   (clim3-ext:text-style-font port text-style) string width))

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
    (clim3-ext:impose-size zone width height)
    (layout-visible-zones zone width height)
    (paint-visible-area zone pixel-array)
    pixel-array))
