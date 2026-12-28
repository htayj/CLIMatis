(cl:in-package #:clim3-layout)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class FITTING-SCROLL.
;;;
;;; A fitting scroll is like a VSCROLL, but it is not larger than its
;;; child.  So nothing can be scrolled unless there is not enough room for
;;; the child.

(defclass clim3-ext:fitting-scroll
    (clim3:standard-zone
     clim3-ext:at-most-one-child-mixin
     clim3-ext:scroll-mixin
     clim3-ext:changing-child-hsprawl-changes-hsprawl-mixin
     clim3-ext:changing-child-vsprawl-changes-vsprawl-mixin
     clim3-ext:changing-children-changes-both-sprawls-mixin
     clim3-ext:changing-child-position-changes-nothing-mixin
     clim3-ext:child-depth-insignificant-mixin)
  ())

(defun sprawl-up-to (sprawl)
  (let ((size (clim3-sprawl:size sprawl)))
    (clim3-sprawl:sprawl 0 size size)))

(defmethod clim3-ext:compute-hsprawl ((zone clim3-ext:fitting-scroll))
  (let ((child (clim3:child zone)))
    (setf (clim3-ext:hsprawl zone)
	  (cond ((null child)
		 (clim3-sprawl:sprawl 0 0 nil))
		(t
		 (clim3-ext:ensure-hsprawl-valid child)
		 (sprawl-up-to (clim3:hsprawl child)))))))

(defmethod clim3-ext:compute-vsprawl ((zone clim3-ext:fitting-scroll))
  (let ((child (clim3:child zone)))
    (setf (clim3-ext:vsprawl zone)
	  (cond ((null child)
		 (clim3-sprawl:sprawl 0 0 nil))
		(t
		 (clim3-ext:ensure-vsprawl-valid child)
		 (sprawl-up-to (clim3:vsprawl child)))))))

(defmethod clim3-ext:compute-vsprawl-for-width
    ((zone clim3-ext:fitting-scroll) width)
  (sprawl-up-to (clim3-ext:vsprawl-for-width (clim3:child zone) width)))

(defmethod clim3-ext:impose-child-layouts ((zone clim3-ext:fitting-scroll))
  (let ((child (clim3:child zone))
	(width (clim3:width zone)))
    (unless (null child)
      (clim3-ext:ensure-hsprawl-valid child)
      (setf (clim3-ext:hpos child) 0)
      (clim3-ext:impose-size child width (height-for-width child width))
      (limit-child-position zone child))))

(defmethod clim3-ext:scrollable-p
    ((zone clim3-ext:fitting-scroll) orientation)
  (eq orientation :vertical))

(defun clim3-ext:fitting-scroll (child)
  (make-instance 'clim3-ext:fitting-scroll :child child))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class FLOATING.
;;;
;;; A floating zone is a wrap that is in a layer.  Its place depends on
;;; the ANCHOR, which is either a zone in the same window, or a list of a
;;; position in the window, a width and a height.  The SIDE is where to put
;;; the floating zone:
;;;
;;;   :BELOW   below the anchor, with the left edges aligned
;;;   :RIGHT   to the right of the anchor, with the top edges aligned
;;;   :CENTER  in the center of the window, no matter where the anchor is
;;;   :TOP     at the top of the window, and as wide as the window
;;;   :BOTTOM  at the bottom of the window, and as wide as the window
;;;   :CLEAR   directly above or below the anchor, wherever there is more
;;;            room, and as wide as the window.  It never covers the anchor.
;;;
;;; All other zones leave room for the ones at the bottom.  Those have the
;;; height of the highest one, so the most recent one covers the others.
;;;
;;; If there is not enough room there, then the floating zone is on the
;;; opposite side of the anchor, or the opposite edges are aligned.  If
;;; that does not help either, then it covers the anchor.  It is always
;;; inside the window, so it is made smaller if it is larger than that.

(defclass clim3-ext:floating (clim3:wrap)
  ((%anchor :initform nil :initarg :anchor :reader anchor)
   (%side :initarg :side :reader side)
   ;; The area of the anchor when it was last in the window.
   (%anchor-area :initform '(0 0 0 0) :accessor anchor-area)))

;;; Return the start of an extent of SIZE that is after the extent from
;;; START to END, or before it.  Everything is between 0 and LIMIT.
(defun place-beside (start end size limit)
  (max 0 (min (- limit size)
	      (if (and (> (+ end size) limit) (>= (- start size) 0))
		  (- start size)
		  end))))

;;; Return the start of an extent of SIZE that starts at START, or ends at
;;; END.
(defun place-along (start end size limit)
  (max 0 (min (- limit size)
	      (if (and (> (+ start size) limit) (>= (- end size) 0))
		  (- end size)
		  start))))

(defun place-in-center (size limit)
  (floor (max 0 (- limit size)) 2))

;;; Return the room above an anchor or below it, whichever is larger, and
;;; true if it is the room above.
(defun room-clear-of (area max-height)
  (destructuring-bind (hpos vpos width height) area
    (declare (ignore hpos width))
    (let ((above (max 0 (min vpos max-height)))
	  (below (max 0 (- max-height (max 0 (+ vpos height))))))
      (values (max above below) (>= above below)))))

;;; Return the position of a zone of the size WIDTH, HEIGHT in an area of
;;; the size MAX-WIDTH, MAX-HEIGHT.
(defun floating-position (area side width height max-width max-height)
  (destructuring-bind (hpos vpos anchor-width anchor-height) area
    (let ((hend (+ hpos anchor-width))
	  (vend (+ vpos anchor-height)))
      (ecase side
	(:below
	 (values (place-along hpos hend width max-width)
		 (place-beside vpos vend height max-height)))
	(:right
	 (values (place-beside hpos hend width max-width)
		 (place-along vpos vend height max-height)))
	(:center
	 (values (place-in-center width max-width)
		 (place-in-center height max-height)))
	(:top
	 (values 0 0))
	(:bottom
	 (values 0 (- max-height height)))
	(:clear
	 (values 0 (if (nth-value 1 (room-clear-of area max-height))
		       (- (min vpos max-height) height)
		       vend)))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class LAYER.
;;;
;;; A layer covers an entire window.  Its children are floating zones, and
;;; the most recent one is on top.  A layer is not one of the CHILDREN of
;;; the window, so client code can replace the child of the window, or
;;; update it, without having to know about layers.
;;;
;;; The layer that was added most recently to any window of a port is the
;;; only one that gets input.  See the slot LAYERS of the class PORT.

(defclass clim3-ext:layer
    (clim3:standard-zone
     clim3-ext:list-children-mixin
     clim3-ext:changing-child-hsprawl-changes-nothing-mixin
     clim3-ext:changing-child-vsprawl-changes-nothing-mixin
     clim3-ext:changing-children-changes-nothing-mixin
     clim3-ext:changing-child-position-not-allowed-mixin
     clim3-ext:child-depth-insignificant-mixin)
  (;; The port that has the layer in its list, or NIL.  The client can be gone
   ;; when the window has been closed.
   (%input-port :initform nil :accessor input-port))
  (:default-initargs :hsprawl (clim3-sprawl:sprawl 0 0 nil)
		     :vsprawl (clim3-sprawl:sprawl 0 0 nil)))

;;; A layer that only follows the pointer need not take the keyboard
;;; focus away from the zone behind it.
(defgeneric suspends-focus-p (layer))

(defmethod suspends-focus-p ((layer clim3-ext:layer))
  t)

(defmethod clim3-ext:compute-height-depends-on-width-p ((zone clim3-ext:layer))
  nil)

(defmethod clim3-ext:map-over-children-bottom-to-top
    (function (zone clim3-ext:layer))
  (mapc function (reverse (clim3:children zone))))

;;; Lay out the zones that contain ANCHOR, but not the window or the layer
;;; that they are in, because that one is being laid out.
(defun lay-out-around (anchor)
  (let ((zones '()))
    (loop for zone = (clim3-ext:parent anchor) then (clim3-ext:parent zone)
	  until (or (not (clim3:zone-p zone))
		    (typep zone '(or clim3:window clim3-ext:layer)))
	  do (push zone zones))
    (loop for zone in zones
	  do (clim3-port:with-root (zone)
	       (clim3-ext:impose-child-layouts zone)))))

;;; How far to the right of the left edge of its anchor FLOATING begins, in
;;; units of the anchor.
(defgeneric anchor-indent (floating))

(defmethod anchor-indent (floating)
  (declare (ignore floating))
  0)

;;; The area of the anchor in units of the window.  When the anchor is not
;;; in the window any more, it is the most recent one.
(defun current-anchor-area (floating window)
  (let ((anchor (anchor floating)))
    (cond ((null anchor)
	   nil)
	  ((listp anchor)
	   (setf (anchor-area floating) anchor))
	  ((eq (clim3-ext:root-zone anchor) window)
	   (lay-out-around anchor)
	   (multiple-value-bind (root hpos vpos scale)
	       (clim3-ext:root-zone anchor)
	     (declare (ignore root))
	     (let ((indent (anchor-indent floating)))
	       (setf (anchor-area floating)
		     (list (floor (+ hpos (* scale indent)))
			   (floor vpos)
			   (ceiling (* scale (- (clim3:width anchor) indent)))
			   (ceiling (* scale (clim3:height anchor)))))))))
    (anchor-area floating)))

;;; Return the height of the floating zones at the bottom of LAYER when it has
;;; the size WIDTH, HEIGHT.
(defun bottom-height (layer width height)
  (loop for floating in (clim3:children layer)
	when (eq (side floating) :bottom)
	  do (clim3-ext:ensure-hsprawl-valid floating)
	  and collect (height-for-width floating width) into heights
	finally (return (min height (reduce #'max heights :initial-value 0)))))

(defun lay-out-floating-zone (floating layer)
  (let* ((max-width (clim3:width layer))
	 (full-height (clim3:height layer))
	 (max-height (if (eq (side floating) :bottom)
			 full-height
			 (- full-height
			    (bottom-height layer max-width full-height))))
	 (area (current-anchor-area floating (clim3-ext:parent layer))))
    (clim3-ext:ensure-hsprawl-valid floating)
    (let* ((bottom-p (eq (side floating) :bottom))
	   (width (if (member (side floating) '(:top :bottom :clear))
		      max-width
		      (min max-width
			   (clim3-sprawl:size (clim3:hsprawl floating)))))
	   (height (if bottom-p
		       (bottom-height layer width full-height)
		       (min (if (eq (side floating) :clear)
				(nth-value 0 (room-clear-of area max-height))
				max-height)
			    (height-for-width floating width)))))
      (multiple-value-bind (hpos vpos)
	  (floating-position area (side floating) width height max-width
			       (if (eq (side floating) :clear)
				   max-height
				   full-height))
	(setf (clim3-ext:hpos floating) hpos)
	(setf (clim3-ext:vpos floating) (min vpos (- max-height height)))
	(clim3-ext:impose-size floating width height)))))

;;; The anchor of a floating zone can be in one that is below it.
(defmethod clim3-ext:impose-child-layouts ((zone clim3-ext:layer))
  (loop for floating in (reverse (clim3:children zone))
	do (lay-out-floating-zone floating zone)))

;;; Show ZONE on top of the other zones in LAYER, and return the floating
;;; zone that contains it.
(defun clim3-ext:float-zone (layer zone &key (anchor '(0 0 0 0)) (side :below))
  (check-type side (member :below :right :center :top :bottom :clear))
  (let ((floating (make-instance 'clim3-ext:floating
		    :child zone :anchor anchor :side side)))
    (push floating (clim3:children layer))
    floating))

;;; Have FLOATING be beside another anchor, which is as for FLOAT-ZONE.
(defun clim3-ext:move-floating (floating anchor)
  (setf (slot-value floating '%anchor) anchor))

;;; Remove FLOATING from LAYER.  Do nothing if it is not there.
(defun clim3-ext:sink-zone (layer floating)
  (when (eq (clim3-ext:parent floating) layer)
    (setf (clim3:children layer)
	  (remove floating (clim3:children layer) :test #'eq))))

;;; Return the floating zone of LAYER that the pointer event EVENT is in, or
;;; NIL if there is none.
(defun clim3-ext:floating-at-p (layer event)
  (if (eq (clim3:event-window event) (clim3-ext:parent layer))
      (find-if (lambda (floating)
		 (multiple-value-bind (hpos vpos)
		     (clim3:event-position event floating)
		   (and (< -1 hpos (clim3:width floating))
			(< -1 vpos (clim3:height floating)))))
	       (clim3:children layer))
      nil))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The layers of a window.

(defmethod clim3-ext:map-over-children
    :after (function (zone clim3:window))
  (mapc function (clim3-ext:layers zone)))

(defmethod clim3-ext:map-over-children-top-to-bottom
    (function (zone clim3:window))
  (mapc function (clim3-ext:layers zone))
  (unless (null (clim3:child zone))
    (funcall function (clim3:child zone))))

(defmethod clim3-ext:map-over-children-bottom-to-top
    (function (zone clim3:window))
  (unless (null (clim3:child zone))
    (funcall function (clim3:child zone)))
  (mapc function (reverse (clim3-ext:layers zone))))

;;; Return true if what the window shows leaves room for the floating zones
;;; at the bottom of LAYER.  Then everything in the window can still be seen
;;; if it can be scrolled.
(defgeneric clim3-ext:takes-space-p (layer))

(defmethod clim3-ext:takes-space-p (layer)
  (declare (ignore layer))
  nil)

;;; Return the height that the layers of WINDOW leave for what it shows.
(defun height-above-layers (window)
  (let ((width (clim3:width window))
	(height (clim3:height window)))
    (- height
       (loop for layer in (clim3-ext:layers window)
	     when (clim3-ext:takes-space-p layer)
	       maximize (bottom-height layer width height) into taken
	     finally (return (or taken 0))))))

;;; The size is set once, because each other value marks the child.
(defmethod clim3-ext:impose-child-layouts ((zone clim3:window))
  (let ((child (clim3:child zone))
	(width (clim3:width zone)))
    (ensure-child-sprawls-valid zone width)
    (unless (null child)
      (setf (clim3-ext:hpos child) 0)
      (setf (clim3-ext:vpos child) 0)
      (clim3-ext:impose-size child width (height-above-layers zone)))))

;;; The window lays out what it shows according to the height of the zones at
;;; the bottom of LAYER, so it must hear when that can be another one.
(defun note-bottom-changed (layer)
  (when (clim3-ext:takes-space-p layer)
    (clim3-zone::mark-parent layer clim3-zone::+layout-needed+)))

(defmethod (setf clim3:children) :after (new-children (layer clim3-ext:layer))
  (declare (ignore new-children))
  (note-bottom-changed layer))

(defmethod clim3-ext:notify-child-hsprawl-changed :after
    ((child clim3-ext:floating) (layer clim3-ext:layer))
  (when (eq (side child) :bottom)
    (note-bottom-changed layer)))

(defmethod clim3-ext:notify-child-vsprawl-changed :after
    ((child clim3-ext:floating) (layer clim3-ext:layer))
  (when (eq (side child) :bottom)
    (note-bottom-changed layer)))

(defmethod clim3-ext:impose-child-layouts :after ((zone clim3:window))
  (loop for layer in (clim3-ext:layers zone)
	do (setf (clim3-ext:hpos layer) 0)
	   (setf (clim3-ext:vpos layer) 0)
	   (clim3-ext:impose-size
	    layer (clim3:width zone) (clim3:height zone))))

;;; Put LAYER on top of what WINDOW shows, and have it get all input of the
;;; port that WINDOW is connected to.
(defun clim3-ext:add-layer (window layer)
  (let ((port (clim3-ext:parent window)))
    (unless (typep port 'clim3:port)
      (error "The window ~s is not connected." window))
    (clim3-ext:check-unconnected (list layer))
    (push layer (clim3-ext:layers window))
    (push layer (clim3-ext:layers port))
    (setf (input-port layer) port)
    (setf (clim3-ext:parent layer) window)
    layer))

;;; Put LAYER on top of what WINDOW shows, but below the layers that get all
;;; input.  An overlay is an instance of VISIT, and where the pointer is
;;; not inside it, the zones behind it get the input as if it were not
;;; there.
(defun clim3-ext:add-overlay (window layer)
  (clim3-ext:check-unconnected (list layer))
  (setf (clim3-ext:layers window)
	(append (clim3-ext:layers window) (list layer)))
  (setf (clim3-ext:parent layer) window)
  layer)

(defmethod clim3-ext:preview-event ((layer clim3-ext:layer) event)
  (loop for floating in (copy-list (clim3:children layer))
	  thereis (clim3-ext:preview-event floating event)))

;;; Remove LAYER.  This does not call any client code, and it is all that
;;; has to be done, because whoever got input before is determined anew.
(defun clim3-ext:remove-layer (window layer)
  (let ((port (shiftf (input-port layer) nil)))
    (setf (clim3-ext:layers window)
	  (remove layer (clim3-ext:layers window) :test #'eq))
    (unless (null port)
      (setf (clim3-ext:layers port)
	    (remove layer (clim3-ext:layers port) :test #'eq)))
    (setf (clim3-ext:parent layer) nil)))
