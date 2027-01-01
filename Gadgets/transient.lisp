(cl:in-package #:clim3-gadgets)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class OVERFLOW-SCROLL.
;;;
;;; An overflow scroll is as large as its contents if there is enough room.
;;; Otherwise, the contents can be scrolled, and there is a strip above and
;;; below them with an arrow that is there when there is more to see in that
;;; direction.  A click on a strip scrolls by a page.

(define-symbol-macro *strip-height* (metric :strip-height))

(defclass strip (part)
  ;; -1 for the strip above the contents, and 1 for the other one.
  ((%direction :initarg :direction :reader direction)))

(defclass overflow-viewport (clim3-ext:fitting-scroll)
  (;; The height and the one of the child in the most recent layout.
   (%old-height :initform 0 :accessor old-height)
   (%old-child-height :initform 0 :accessor old-child-height)))

(defmethod clim3-ext:slot-roles append ((zone overflow-viewport))
  '((%old-height :derived) (%old-child-height :derived)))

;;; Return the start and the end of what has the focus, relative to CHILD, or
;;; NIL if that is not inside CHILD.
(defun focus-extent (child)
  (let ((focused (clim3:focused-zone (clim3-ext:root-zone child))))
    (if (null focused)
	nil
	(loop with start = 0
	      with end = (clim3:height focused)
	      for zone = focused then parent
	      for parent = (clim3-ext:parent zone)
	      until (eq zone child)
	      do (unless (clim3:zone-p parent)
		   (return nil))
		 (let ((scale (clim3-ext:child-scale parent)))
		   (setf start (floor (* scale (+ start (clim3:vpos zone))))
			 end (ceiling (* scale (+ end (clim3:vpos zone))))))
	      finally (return (values start end))))))

;;; When the view becomes smaller, for instance because the user has made the
;;; window smaller, what has the focus stays in the view.  It does not come
;;; back into it if the user has scrolled away.  The zones inside the child are
;;; laid out later, so where they are is only known if the child is as before.
(defmethod clim3-ext:impose-child-layouts :after ((zone overflow-viewport))
  (let* ((child (clim3:child zone))
	 (child-height (if (null child) 0 (clim3:height child)))
	 (old-height (old-height zone))
	 (height (clim3:height zone))
	 (same-child-p (= child-height (old-child-height zone))))
    (setf (old-height zone) height
	  (old-child-height zone) child-height)
    (when (and same-child-p (< height old-height) (< height child-height))
      (multiple-value-bind (start end) (focus-extent child)
	(unless (null start)
	  (let ((position (- (clim3:vpos child))))
	    (when (and (<= position start)
		       (<= end (+ position old-height))
		       (> end (+ position height)))
	      (setf (clim3-ext:vpos child)
		    (- (min start (- end height)))))))))))

;;; This function is called when EVENT has scrolled something in LAYER.
(defgeneric note-scrolled (layer event))

(defmethod note-scrolled (layer event)
  (declare (ignore layer event))
  nil)

(defun find-layer (zone)
  (loop for ancestor = zone then (clim3-ext:parent ancestor)
	while (clim3:zone-p ancestor)
	do (when (typep ancestor 'clim3-ext:layer)
	     (return ancestor))))

(defmethod clim3:handle-event
    ((zone overflow-viewport) (event clim3:scroll-event))
  (let ((handled-p (call-next-method)))
    (when handled-p
      (note-scrolled (find-layer zone) event))
    handled-p))

(defclass overflow-scroll (clim3:vbox)
  ((%viewport :initarg :viewport :reader viewport)))

(defun overflow-scroll (zone)
  (let* ((viewport (make-instance 'overflow-viewport :child zone))
	 (before (make-instance 'strip :direction -1))
	 (after (make-instance 'strip :direction 1))
	 (scroll (make-instance 'overflow-scroll
		   :viewport viewport
		   :children (list before viewport after))))
    (setf (slot-value before '%gadget) scroll)
    (setf (slot-value after '%gadget) scroll)
    scroll))

(defmethod clim3-ext:compute-hsprawl ((zone overflow-scroll))
  (clim3-ext:map-over-children #'clim3-ext:ensure-hsprawl-valid zone)
  (setf (clim3-ext:hsprawl zone) (clim3:hsprawl (viewport zone))))

(defmethod clim3-ext:compute-vsprawl ((zone overflow-scroll))
  (clim3-ext:map-over-children #'clim3-ext:ensure-vsprawl-valid zone)
  (setf (clim3-ext:vsprawl zone) (clim3:vsprawl (viewport zone))))

(defmethod clim3-ext:compute-vsprawl-for-width ((zone overflow-scroll) width)
  (clim3-ext:vsprawl-for-width (viewport zone) width))

(defmethod clim3-ext:impose-child-layouts ((zone overflow-scroll))
  (clim3-ext:map-over-children #'clim3-ext:ensure-hsprawl-valid zone)
  (destructuring-bind (before viewport after) (clim3:children zone)
    (let* ((width (clim3:width zone))
	   (height (clim3:height zone))
	   (strip-height
	     (if (or (<= (clim3-sprawl:size
			  (clim3-ext:vsprawl-for-width viewport width))
			 height)
		     (< height (* 4 *strip-height*)))
		 0
		 *strip-height*)))
      (impose-area before 0 0 width strip-height)
      (impose-area viewport 0 strip-height
		   width (- height (* 2 strip-height)))
      (impose-area after 0 (- height strip-height) width strip-height))))

(defun more-to-see-p (strip)
  (let ((viewport (viewport (gadget strip))))
    (if (minusp (direction strip))
	(plusp (clim3-ext:scroll-position viewport :vertical))
	(< (clim3-ext:scroll-position viewport :vertical)
	   (clim3-ext:scroll-limit viewport :vertical)))))

(defmethod clim3-ext:appearance ((zone strip))
  (list (more-to-see-p zone) (role-ink 'clim3:menu-item)))

(defun paint-triangle (points color)
  (if (monochrome-p)
      ;; Scanline spans avoid gray antialias pixels on diagonal edges.
      (loop for y from (reduce #'min points :key #'cdr) to (reduce #'max points :key #'cdr)
            for xs = (loop for a in points for b in (append (rest points) (list (first points)))
                           unless (= (cdr a) (cdr b))
                             when (<= (min (cdr a) (cdr b)) y (max (cdr a) (cdr b)))
                               collect (+ (car a) (* (- (car b) (car a))
                                                    (/ (- y (cdr a)) (- (cdr b) (cdr a))))))
            when xs do (let ((x (ceiling (reduce #'min xs))))
                         (clim3:with-area (x y (1+ (- (floor (reduce #'max xs)) x)) 1)
                           (clim3:paint-opaque color))))
      (clim3:fill-path (clim3:polygon-path points) color)))

(defmethod clim3-ext:looks-the-same-anywhere-p ((zone strip))
  t)

(defmethod clim3-ext:paint ((zone strip))
  (when (more-to-see-p zone)
    (let ((middle (floor (clim3:width zone) 2))
	  (top 3)
	  (bottom (- (clim3:height zone) 3)))
      (paint-triangle (if (minusp (direction zone))
			  (list (cons middle top)
				(cons (+ middle 6) bottom)
				(cons (- middle 6) bottom))
			  (list (cons middle bottom)
				(cons (- middle 6) top)
				(cons (+ middle 6) top)))
                      (role-ink 'clim3:menu-item)))))

(defmethod clim3-ext:accepts-press-p ((zone strip) event)
  (declare (ignore event))
  t)

(defmethod clim3:handle-event ((zone strip) (event clim3:button-press-event))
  (clim3:scroll-by-units
   (viewport (gadget zone)) :vertical :page (direction zone))
  t)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class TRANSIENT-LAYER.
;;;
;;; A transient layer shows zones on top of a window for as long as some
;;; function runs.  No other zone of the port gets any input meanwhile, and
;;; when the function is done, no matter how, everything is as before.
;;;
;;; The user can dismiss the layer with the gesture :ABORT, and if
;;; PRESS-DISMISSES-P is true, also by pressing a button outside the zones
;;; and by going to another window.

(defclass transient-layer (clim3-ext:layer clim3:visit)
  ((%tag :initform (list 'dismissed) :reader tag)
   ;; True while a call of CALL-WITH-TRANSIENT-LAYER is in progress.
   (%open-p :initform nil :accessor open-p)
   (%press-dismisses-p :initform t :initarg :press-dismisses-p
		       :reader press-dismisses-p)
   ;; A function without parameters that the return key calls when no zone
   ;; in the layer wants it, or NIL.
   (%on-return :initform nil :initarg :on-return :reader on-return)))

;;; Have CALL-WITH-TRANSIENT-LAYER return VALUES.
(defun leave-layer (layer &rest values)
  (when (open-p layer)
    (throw (tag layer) (values-list values))))

(defun dismiss (layer)
  (leave-layer layer nil))

;;; This is for when it is not known who would be interrupted.
(defun dismiss-later (layer port)
  (clim3-ext:post-event port (list :call nil (lambda () (dismiss layer)))))

;;; Call THUNK while LAYER is on top of WINDOW, which is connected to PORT.
;;; Return what THUNK returns, or NIL if the layer is dismissed or if the
;;; window is closed.
(defgeneric call-with-transient-layer (port window layer thunk))

;;; A drag is given up first, because its client can still be told
;;; something then.
(defmethod call-with-transient-layer (port window layer thunk)
  (clim3:release-capture port)
  (multiple-value-prog1
      (catch (tag layer)
	(unwind-protect
	     (let ((clim3-ext:*input-context* '())
		   (clim3-presentation:*requests-behind-menu* '())
		   (clim3-ext:*command-table* nil)
		   (clim3:*key-handler* clim3:*null-key-handler*)
		   (clim3:*button-handler*
		     (make-instance 'clim3:null-button-handler)))
	       (clim3-ext:add-layer window layer)
	       (setf (open-p layer) t)
	       (funcall thunk))
	  (setf (open-p layer) nil)
	  (clim3-ext:remove-layer window layer)
	  (loop until (null (clim3:children layer))
		do (hide-transient-zone
		    layer (first (clim3:children layer))))))
    ;; What is done next can take some time.
    (clim3-ext:update-display port)))

(defclass transient-zone (clim3-ext:floating)
  ((%scroll :initarg :scroll :reader scroll-of)))

;;; Show ZONE in LAYER, and return the zone that contains it, which is an
;;; instance of CLASS.  The other keyword arguments are the ones of
;;; FLOAT-ZONE.
(defun show-transient-zone (layer zone &key (anchor '(0 0 0 0)) (side :below)
					 (class 'transient-zone))
  (let* ((scroll (overflow-scroll zone))
	 (transient (make-instance class
                      :child (popup-frame scroll)
		      :scroll scroll :anchor anchor :side side)))
    (push transient (clim3:children layer))
    transient))

;;; Remove TRANSIENT from LAYER, and set the zone in it free.
(defun hide-transient-zone (layer transient)
  (clim3-ext:sink-zone layer transient)
  (setf (clim3:child (viewport (scroll-of transient))) nil))

(defmethod clim3-ext:accepts-press-p ((layer transient-layer) event)
  (declare (ignore event))
  t)

;;; The zones in the layer are asked first.
(defmethod clim3:handle-event ((layer transient-layer) event)
  (declare (ignore event))
  t)

(defmethod clim3:handle-event
    ((layer transient-layer) (event clim3:button-press-event))
  (when (and (press-dismisses-p layer)
	     (null (clim3-ext:floating-at-p layer event)))
    (dismiss layer))
  t)

(defmethod clim3:handle-event
    ((layer transient-layer) (event clim3:focus-out-event))
  (when (press-dismisses-p layer)
    (dismiss layer))
  t)

(defmethod clim3:handle-event
    ((layer transient-layer) (event clim3:key-press-event))
  (let ((keystroke (clim3:event-keystroke event))
	(window (clim3-ext:parent layer)))
    (cond ((clim3:event-matches-p event :abort)
	   (dismiss layer))
	  ((and (equal keystroke '(#\Return)) (not (null (on-return layer))))
	   (funcall (on-return layer)))
	  ((equal keystroke '(#\Tab))
	   (clim3:focus-next window layer))
	  ((equal keystroke '(#\Tab :shift))
	   (clim3:focus-previous window layer)))
    t))

;;; When the window is closed, nobody can answer any more.  The other
;;; transient layers were opened later than the oldest one, so they go away
;;; with it.
(defmethod clim3-ext:note-disconnected ((zone clim3:window) port)
  (let ((layer (find-if (lambda (layer) (typep layer 'transient-layer))
			(clim3-ext:layers zone)
			:from-end t))
	(overlay (find-overlay zone)))
    (unless (null layer)
      (dismiss-later layer port))
    (unless (null overlay)
      (loop for transient in (copy-list (clim3:children overlay))
	    do (note-window-closed transient port)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class OVERLAY.
;;;
;;; What an overlay shows at an edge of the window does not keep the user
;;; from using the rest of the window.  The overlay is there as long as it
;;; shows something.

(defclass overlay (clim3-ext:layer clim3:visit) ())

(defmethod clim3-ext:takes-space-p ((layer overlay))
  t)

(defmethod initialize-instance :after ((layer overlay) &key)
  (setf (slot-value layer 'clim3-input::%inside-p)
	(lambda (hpos vpos)
	  (flet ((within-p (place position size)
		   (< -1 (- (clim3-ext:unit-at place) position) size)))
	    (some (lambda (floating)
		    (and (within-p hpos (clim3:hpos floating)
				   (clim3:width floating))
			 (within-p vpos (clim3:vpos floating)
				   (clim3:height floating))))
		  (clim3:children layer))))))

(defmethod clim3-ext:accepts-press-p ((layer overlay) event)
  (declare (ignore event))
  t)

;;; What the pointer is on is not what is behind it.
(defmethod clim3:handle-event ((layer overlay) (event clim3:pointer-event))
  t)

(defun find-overlay (window)
  (find-if (lambda (layer) (typep layer 'overlay))
	   (clim3-ext:layers window)))

;;; While a layer gets all input of the port, a zone that is to get any must
;;; be in that layer.
(defun edge-layer (window layer)
  (cond ((and (not (null layer)) (eq (clim3-ext:parent layer) window))
	 layer)
	((find-overlay window))
	(t
	 (clim3-ext:add-overlay window (make-instance 'overlay)))))

;;; Show ZONE at the edge SIDE of WINDOW, which is :TOP or :BOTTOM, and return
;;; the transient zone, which is an instance of CLASS.  SIDE can also be :CLEAR
;;; if ANCHOR is a zone in WINDOW.  LAYER is the layer that gets all input while
;;; ZONE is to get any, or NIL.
(defun show-edge-zone
    (window zone side class
     &key (layer (first (clim3-ext:layers (clim3-ext:parent window)))) anchor)
  (show-transient-zone (edge-layer window layer) zone
		       :side side :class class :anchor (or anchor '(0 0 0 0))))

;;; Do nothing if TRANSIENT is not there any more.
(defun hide-edge-zone (transient)
  (let ((layer (clim3-ext:parent transient)))
    (unless (null layer)
      (hide-transient-zone layer transient)
      (when (and (typep layer 'overlay) (null (clim3:children layer)))
	(clim3-ext:remove-layer (clim3-ext:parent layer) layer)))))

;;; This function is called when the window that shows TRANSIENT at an edge
;;; has been closed.
(defgeneric note-window-closed (transient port))

(defmethod note-window-closed (transient port)
  (declare (ignore port))
  (hide-edge-zone transient))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Where to show something.

;;; Return the window that contains ZONE, or if ZONE is NIL, the one that
;;; the pointer is in.
(defun transient-window (zone)
  (let ((window (if (null zone)
		    (clim3-ext:pointer-window clim3:*port*)
		    (clim3-ext:root-zone zone))))
    (unless (and (typep window 'clim3:window)
		 (typep (clim3-ext:parent window) 'clim3:port))
      (error "Nothing can be shown on top of ~s, which is not an instance of ~
	      CLIM3:WINDOW that is connected to a port."
	     window))
    window))
