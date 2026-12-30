(cl:in-package #:clim3-framebuffer)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; This file turns what the user does into events, and offers them to
;;; the zones.
;;;
;;; The backend calls one of the functions HANDLE-... with codes of its
;;; own.  Any of them can run client code, which can transfer control, so
;;; the state of the entry is modified before client code is called.
;;;
;;; An input event that no zone accepts is given to the button handler or
;;; to the key handler, together with the codes of the backend.

;;; Return the names of the modifiers that MODIFIERS, which is in the
;;; representation of the backend, stands for.
(defgeneric decode-modifiers (port modifiers))

(defmethod decode-modifiers ((port framebuffer-port) modifiers)
  (rest (clim3-ext:standard-button-decoder port 1 modifiers)))

;;; Return true if ZONE is in the hierarchy of ENTRY, and ENTRY is
;;; connected.
(defun attached-p (entry zone)
  (and (member entry (zone-entries (port entry)) :test #'eq)
       (eq (clim3-ext:root-zone zone) (zone entry))))

;;; Return the most recent layer, or NIL if there is none, and as a second
;;; value true if ENTRY gets no input because that layer is in some other
;;; window.
(defun input-layer (entry &key for-focus)
  (let* ((layers (clim3-ext:layers (port entry)))
	 (layer (if for-focus (find-if #'clim3-layout::suspends-focus-p layers) (first layers))))
    (cond ((null layer)
	   (values nil nil))
	  ((eq (clim3-ext:parent layer) (zone entry))
	   (values layer nil))
	  (t
	   (values nil t)))))

(defun inside-p (container zone)
  (loop for ancestor = zone then (clim3-ext:parent ancestor)
	while (clim3:zone-p ancestor)
	  thereis (eq ancestor container)))

;;; Return true if ZONE, which is in the hierarchy of ENTRY, can get input.
(defun reachable-p (entry zone)
  (multiple-value-bind (layer blocked-p) (input-layer entry)
    (and (not blocked-p)
	 (or (null layer) (inside-p layer zone)))))

;;; Offer EVENT to each one of ZONES until one of them accepts it.
;;; Return that zone, or NIL if there is none.  A zone that has been
;;; removed by one that was asked before it is not asked.
(defun offer-event (entry zones event)
  (loop for zone in zones
	do (when (and (attached-p entry zone)
		      (clim3-ext:with-scale-of (zone)
			(clim3:handle-event zone event)))
	     (return zone))))

;;; Return true if a layer has used up EVENT before any zone was asked.
(defun preview (entry event)
  (multiple-value-bind (layer blocked-p) (input-layer entry)
    (loop for layer in (cond (blocked-p '())
			     ((not (null layer)) (list layer))
			     ((typep (zone entry) 'clim3:window)
			      (copy-list (clim3-ext:layers (zone entry)))))
	    thereis (clim3-ext:preview-event layer event))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Motion zones.
;;;
;;; A zone keeps its client when it is detached, and it is not told when it
;;; gets from one window of a port into another one.  So the port lists all of
;;; them, and which ones are in a window is found out when the pointer moves
;;; and something was attached meanwhile.
;;; The zone that was listed most recently comes first.

(defstruct (listing (:copier nil) (:predicate nil))
  (port nil :read-only t)
  ;; Weak pointers to the zone, and to the entry of the window that it was in.
  (zone nil :read-only t)
  (entry nil :read-only t))

;;; Return the zone of LISTING, or NIL if it does not exist any more, has
;;; been listed again, or belongs to some other client now.
(defun listed-zone (listing)
  (let ((zone (trivial-garbage:weak-pointer-value (listing-zone listing))))
    (if (and (not (null zone))
	     (eq (clim3-input::listing zone) listing)
	     (eq (clim3-ext:client zone) (listing-port listing)))
	zone
	nil)))

;;; Return the listings of the zones in the window of ENTRY.  Some of them can
;;; have been detached since then.
(defun find-motion-zones (entry)
  (unless (eql (attachments-seen entry) (counter-value *attachments*))
    (setf (attachments-seen entry) (counter-value *attachments*))
    (setf (motion-zones entry)
	  (remove-if-not (lambda (listing)
			   (let ((zone (listed-zone listing)))
			     (and (not (null zone))
				  (eq (clim3-ext:root-zone zone)
				      (zone entry)))))
			 (motion-listings (port entry)))))
  (motion-zones entry))

(defun list-motion-zone (port zone entry)
  (let ((listing (make-listing :port port
			       :zone (trivial-garbage:make-weak-pointer zone)
			       :entry (and entry (trivial-garbage:make-weak-pointer entry)))))
    (setf (clim3-input::listing zone) listing)
    (count-up *attachments*)
    (push listing (motion-listings port)))
  (when (minusp (decf (motion-room port)))
    (setf (motion-listings port)
	  (remove-if-not #'listed-zone (motion-listings port)))
    (setf (motion-room port) (max 16 (length (motion-listings port))))))

;;; A zone keeps its place in the list until it is told in another window.
(defmethod (setf clim3-ext:client) :after
    ((new-client framebuffer-port) (zone clim3:motion))
  (let ((entry (find-zone-entry new-client (clim3-ext:root-zone zone)))
	(listing (clim3-input::listing zone)))
    (unless (and (not (null listing))
		 (eq (listing-port listing) new-client)
		 (or (null entry)
		     (and (listing-entry listing)
			 (eq (trivial-garbage:weak-pointer-value (listing-entry listing))
			     entry))))
      (list-motion-zone new-client zone entry))))

(defun call-motion-handlers (entry hpos vpos)
  (loop with hplace = (scale-place hpos (window-scale entry))
	with vplace = (scale-place vpos (window-scale entry))
	for listing in (find-motion-zones entry)
	for zone = (trivial-garbage:weak-pointer-value (listing-zone listing))
	do ;; The handlers before can have moved it, or closed the window.
	   (when (and (not (null zone))
		      (attached-p entry zone)
		      (reachable-p entry zone))
	     (clim3-ext:with-scale-of (zone)
	       (multiple-value-call (clim3:handler zone)
		 zone (unit-position zone hplace vplace))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The focus of the keyboard.

(defun ancestors (zone)
  (loop for parent = (clim3-ext:parent zone) then (clim3-ext:parent parent)
	while (clim3:zone-p parent)
	  collect parent))

(defun lose-focus (entry)
  (let ((zone (shiftf (focused-zone entry) nil)))
    (unless (null zone)
      ;; A different field may want exactly the same kind and area. Its
      ;; backend must still learn that the address of the text has changed.
      ;; Even a read-only field can have an address to retire.
      (setf (text-input entry) nil)
      (clim3-ext:with-scale-of (zone)
	(clim3:focus-lost zone)))))

(defun gain-focus (entry zone)
  (setf (focus-ancestors entry) (ancestors zone))
  (setf (focused-zone entry) zone)
  (clim3-ext:with-scale-of (zone)
    (clim3:focus-gained zone)))

(defun set-focus (entry zone)
  (unless (or (eq zone (focused-zone entry))
	      (and (not (null zone)) (not (clim3:accepts-focus-p zone))))
    (lose-focus entry)
    ;; FOCUS-LOST can give the focus to some zone, or remove ZONE.
    (when (and (not (null zone))
	       (null (focused-zone entry))
	       (attached-p entry zone))
      (gain-focus entry zone))))

(defun next-focused-zone (entry ancestors)
  (find-if (lambda (ancestor)
	     (and (typep ancestor 'clim3:focusable)
		  (attached-p entry ancestor)
		  (clim3:accepts-focus-p ancestor)))
	   ancestors))

;;; If a zone that is to get the focus back has been removed, find another
;;; one.
(defun refresh-suspended-focuses (entry)
  (loop for suspended in (suspended-focuses entry)
	do (destructuring-bind (layer zone ancestors) suspended
	     (declare (ignore layer))
	     (unless (null zone)
	       (unless (attached-p entry zone)
		 (setf zone (next-focused-zone entry ancestors)))
	       (setf (second suspended) zone
		     (third suspended)
		     (if (null zone) '() (ancestors zone)))))))

;;; If a layer has been opened or closed since the last time, move the
;;; focus, and return true.  The zone that gets it back is not asked.
(defun refresh-focus-layer (entry)
  (multiple-value-bind (layer blocked-p) (input-layer entry :for-focus t)
    (cond ((or blocked-p (eq layer (focus-layer entry)))
	   nil)
	  (t
	   (push (list (focus-layer entry)
		       (focused-zone entry) (focus-ancestors entry))
		 (suspended-focuses entry))
	   (refresh-suspended-focuses entry)
	   (let ((zone (second (assoc layer (suspended-focuses entry)))))
	     (setf (focus-layer entry) layer)
	     (setf (suspended-focuses entry)
		   (remove-if (lambda (suspended)
				(let ((other (first suspended)))
				  (or (eq other layer)
				      (not (or (null other)
					       (attached-p entry other))))))
			      (suspended-focuses entry)))
	     (lose-focus entry)
	     (unless (or (null zone) (not (null (focused-zone entry))))
	       (gain-focus entry zone)))
	   t))))

;;; If the zone that has the focus has been removed, find another one.
;;; Return true if the focus has moved.
(defun refresh-focus (entry)
  (refresh-suspended-focuses entry)
  (let ((changed-p (refresh-focus-layer entry))
	(zone (focused-zone entry)))
    (cond ((null zone)
	   changed-p)
	  ((attached-p entry zone)
	   (setf (focus-ancestors entry) (ancestors zone))
	   changed-p)
	  (t
	   (set-focus entry (next-focused-zone entry (focus-ancestors entry)))
	   t))))

(defmethod clim3-ext:focused-zone ((port framebuffer-port) root)
  (let* ((entry (find-zone-entry port root))
	 (zone (if (null entry) nil (focused-zone entry))))
    (if (and (not (null zone)) (attached-p entry zone))
	zone
	nil)))

;;; A zone behind a layer gets the focus when the layer is closed.
(defmethod (setf clim3-ext:focused-zone)
    (zone (port framebuffer-port) root)
  (let ((entry (find-zone-entry port root)))
    (unless (null entry)
      (refresh-focus entry)
      (let ((suspended
	      (if (or (null zone) (null (focus-layer entry))
		      (inside-p (focus-layer entry) zone))
		  nil
		  (find-if (lambda (suspended)
			     (or (null (first suspended))
				 (inside-p (first suspended) zone)))
			   (suspended-focuses entry)))))
	(cond ((null suspended)
	       (set-focus entry zone))
	      ((clim3:accepts-focus-p zone)
	       (setf (second suspended) zone
		     (third suspended) (ancestors zone)))))))
  zone)

;;; Offer EVENT, which is a key press or text, to the zones that keys are
;;; for, and return true if one of them accepts it.  If that is the one that
;;; has the focus, then the user must see what happens there.
(defun offer-typed-event (entry event)
  (let ((zone (offer-event entry (focus-path entry) event)))
    (when (and (not (null zone))
	       (eq zone (focused-zone entry))
	       (attached-p entry zone))
      (clim3-ext:show-focus-area zone))
    (not (null zone))))

;;; Return the zones that keys are for.
(defun focus-path (entry)
  (refresh-focus entry)
  (let ((zone (focused-zone entry)))
    ;; A drag keeps the focus, but keys still go only to the input layer.
    (if (or (null zone) (not (reachable-p entry zone)))
	(list (or (input-layer entry) (zone entry)))
	(cons zone (ancestors zone)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Capture.

;;; The events are given to the client, which is the zone itself unless
;;; CAPTURE-POINTER has been called.
(defclass capture ()
  ((%zone :initarg :zone :reader zone)
   (%client :initarg :client :reader client)
   ;; True if all buttons are up, but the zone has not been told yet.
   (%over-p :initform nil :accessor over-p)))

;;; Give EVENT to the client of CAPTURE.
(defun tell-client (capture event)
  (clim3-ext:with-scale-of ((zone capture))
    (clim3:handle-event (client capture) event)))

(defun captured-zone (entry)
  (let ((capture (capture entry)))
    (if (or (null capture) (over-p capture))
	nil
	(zone capture))))

(defmethod clim3:captured-zone ((port framebuffer-port))
  (some #'captured-zone (zone-entries port)))

(defun tell-capture-lost (entry capture)
  (tell-client capture (make-instance 'clim3:capture-lost-event
			 :window (zone entry))))

;;; Return true if there was a client to tell.
(defun end-capture (entry)
  (let ((capture (shiftf (capture entry) nil)))
    (unless (null capture)
      (tell-capture-lost entry capture)
      t)))

;;; End the capture if there is a reason for it.
(defun finish-capture (entry)
  (let ((capture (capture entry)))
    (when (and (not (null capture))
	       (or (over-p capture)
		   (not (attached-p entry (zone capture)))
		   (not (reachable-p entry (zone capture)))))
      (end-capture entry))))

(defmethod clim3:release-capture ((port framebuffer-port))
  (loop for entry in (copy-list (zone-entries port))
	do (end-capture entry)))

;;; A zone behind a layer can not capture the pointer.
;;;
;;; The new capture is in effect before the previous client is told,
;;; because that client can capture the pointer in turn.
(defmethod clim3-ext:capture-pointer ((port framebuffer-port) zone client)
  (let ((entry (find-zone-entry port (clim3-ext:root-zone zone))))
    (unless (or (null entry) (not (reachable-p entry zone)))
      (let ((previous (shiftf (capture entry)
			      (make-instance 'capture
				:zone zone :client client))))
	(unless (or (null previous)
		    (and (not (over-p previous))
			 (eq (zone previous) zone)
			 (eq (client previous) zone)))
	  (tell-capture-lost entry previous)))
      t)))

(defmethod clim3-ext:pointer-position ((port framebuffer-port) zone)
  (let ((entry (find-zone-entry port (clim3-ext:root-zone zone))))
    (if (null entry)
	nil
	(destructuring-bind (hpos . vpos) (last-position entry)
	  (unit-position zone
			 (scale-place hpos (window-scale entry))
			 (scale-place vpos (window-scale entry)))))))

(defmethod clim3-ext:pressed-buttons ((port framebuffer-port) root)
  (let ((entry (find-zone-entry port root)))
    (if (null entry) '() (copy-list (buttons entry)))))

(defmethod clim3-ext:pointer-window ((port framebuffer-port))
  (let* ((entries (zone-entries port))
	 (entry (or (find-if #'pointer-position entries)
		    (first (last entries)))))
    (if (null entry) nil (zone entry))))

;;; Offer the press EVENT to each one of ZONES until one of them accepts
;;; it, and let that zone have the pointer.  A zone that no longer has
;;; the pointer after it was asked, for instance because it gave the
;;; pointer to some client, has also accepted the press.  Return true if
;;; there is such a zone.
(defun offer-press (entry zones event)
  (let ((clim3-ext:*pointed-zone* (clim3-ext:find-sensitive-zone zones)))
    (loop for zone in zones
	  do (when (attached-p entry zone)
	       ;; HANDLE-EVENT can transfer control, and it can run the
	       ;; event loop, so the zone has the pointer from the start.
	       (let ((capture (make-instance 'capture :zone zone :client zone))
		     (accepted-p (clim3-ext:accepts-press-p zone event)))
		 (setf (capture entry) capture)
		 (when (or (tell-client capture event) accepted-p)
		   (return t))
		 (if (eq (capture entry) capture)
		     (setf (capture entry) nil)
		     (return t)))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The zones that the pointer is in.

;;; Return the zones of the path at the pixel HPOS, VPOS, innermost zone
;;; first.  A layer covers everything below it.
(defun path-at-pixel (entry hpos vpos)
  (let ((path '()))
    (unless (nth-value 1 (input-layer entry))
      (clim3-ext:map-over-zones-at-position
       (lambda (zone hpos vpos)
	 (declare (ignore hpos vpos))
	 (push zone path))
       (zone entry)
       (scale-place hpos (window-scale entry))
       (scale-place vpos (window-scale entry))))
    path))

(defun path-at-pointer (entry)
  (let ((position (pointer-position entry)))
    (if (null position)
	'()
	(path-at-pixel entry (car position) (cdr position)))))

;;; What PATH-AT-POINTER has returned, and the number of marks that had been
;;; set before.  This is only for the time in which one event is handled or one
;;; update looks at the pointer.
(defstruct (path-finder (:copier nil) (:conc-name finder-)
			(:constructor make-path-finder (entry)))
  entry
  (marks nil)
  (path '()))

;;; Return the same as PATH-AT-POINTER, but do not search again unless some
;;; zone has been marked since.
(defun found-path (finder)
  (unless (eql (finder-marks finder) (counter-value *marks-set*))
    (setf (finder-marks finder) (counter-value *marks-set*))
    (setf (finder-path finder) (path-at-pointer (finder-entry finder))))
  (finder-path finder))

;;; Whoever tells a zone something calls this function afterwards.  The zone can
;;; have changed what an INSIDE-P function returns, or have moved the pointer,
;;; and that marks nothing.
(defun forget-path (finder)
  (setf (finder-marks finder) nil))

(defun ancestor-p (zone other)
  (member zone (ancestors other) :test #'eq))

(defun zones-to-enter (entry finder)
  (let* ((path (found-path finder))
	 (captured (captured-zone entry))
	 (outer (member captured path :test #'eq)))
    (remove-if-not (lambda (zone)
		     (and (typep zone 'clim3:visit)
			  (or (null captured)
			      (member zone outer :test #'eq)
			      (ancestor-p zone captured))))
		   path)))

;;; Insert ZONE into ENTERED, just outside those zones that are inside
;;; ZONE according to PATH.
(defun insert-entered-zone (zone entered path)
  (let ((inner (ldiff path (member zone path :test #'eq))))
    (flet ((inner-p (other) (member other inner :test #'eq)))
      (append (remove-if-not #'inner-p entered)
	      (list zone)
	      (remove-if #'inner-p entered)))))

;;; Return true if there was a highlighted zone.
(defun unhighlight (entry)
  (let ((zone (shiftf (highlighted-zone entry) nil)))
    (unless (null zone)
      (clim3-ext:with-scale-of (zone)
	(clim3:unhighlight zone))
      t)))

;;; Return the zones of the path at the pointer, without those that are
;;; not entered because some other zone has the pointer.
(defun reachable-zones (entry finder)
  (remove-if (lambda (zone)
	       (and (typep zone 'clim3:visit)
		    (not (member zone (entered-zones entry) :test #'eq))))
	     (found-path finder)))

;;; Return the arguments for NOTE-SENSITIVE-ZONE.  While the keys have a
;;; target, the pointer is taken to be there.
(defun find-highlight (entry finder)
  (let ((target (current-target (port entry))))
    (cond ((null target)
	   (let ((zones (reachable-zones entry finder)))
	     (multiple-value-call #'values
	       zones (clim3-ext:find-sensitive-zone zones))))
	  ((eq (target-entry target) entry)
	   (values (list (target-zone target)) (target-zone target)
		   (clim3-ext:key-gestures)))
	  (t
	   (values '() nil '())))))

;;; Return true if some other zone is highlighted now, or if none is any
;;; more.
(defun refresh-highlight (entry finder)
  (multiple-value-bind (zones zone gestures) (find-highlight entry finder)
    (clim3-ext:note-sensitive-zone zones zone gestures)
    (unless (eq zone (highlighted-zone entry))
      (unhighlight entry)
      (unless (null zone)
	(setf (highlighted-zone entry) zone)
	(clim3-ext:with-scale-of (zone)
	  (clim3:highlight zone)))
      t)))

;;; Return the shape that the pointer should have.
(defun wanted-cursor (entry finder)
  (let ((captured (captured-zone entry)))
    (or (some #'clim3:cursor
	      (if (null captured)
		  (found-path finder)
		  (list captured)))
	:default)))

(defun refresh-cursor (entry finder)
  (unless (null (pointer-position entry))
    (let ((port (port entry))
	  (cursor (wanted-cursor entry finder)))
      (unless (and (eq (zone entry) (car (shown-cursor port)))
		   (eq cursor (cdr (shown-cursor port))))
	(setf (shown-cursor port) (cons (zone entry) cursor))
	(clim3-ext:set-cursor port (zone entry) cursor)))))

;;; Return the last two arguments for SET-TEXT-INPUT.
(defun wanted-text-input (entry)
  (let* ((zone (clim3-ext:focused-zone (port entry) (zone entry)))
	 (kind (if (or (null zone) (not (reachable-p entry zone))
		       (not (null (hint-set (port entry)))))
		   nil
		   (clim3:accepts-text-p zone))))
    (if (null kind)
	(list nil nil)
	(multiple-value-bind (root zone-hpos zone-vpos scale)
	    (clim3-ext:root-zone zone)
	  (declare (ignore root))
	  (multiple-value-bind (hpos vpos width height)
	      (clim3-ext:with-scale-of (zone)
		(clim3:text-cursor-area zone))
	    (flet ((covering (start position size)
		     (let ((position (+ start (* scale position))))
		       (values (floor position)
			       (- (ceiling (+ position (* scale size)))
				  (floor position))))))
	      (multiple-value-bind (hpos width) (covering zone-hpos hpos width)
		(multiple-value-bind (vpos height)
		    (covering zone-vpos vpos height)
		  (list kind (list hpos vpos width height))))))))))

(defun refresh-text-input (entry)
  (when (member entry (zone-entries (port entry)) :test #'eq)
    (let ((wanted (wanted-text-input entry)))
      (unless (equal wanted (text-input entry))
	(setf (text-input entry) wanted)
	(destructuring-bind (kind area) wanted
	  (clim3-ext:set-text-input (port entry) (zone entry) kind area))))))

;;; Make sure that the zones that have been told that the pointer is
;;; inside them are the ones that the pointer is in right now.  Zones
;;; are left innermost zone first, and they are entered outermost zone
;;; first.  This function must be called whenever the pointer or the
;;; zones might have moved.  Return true if some zone was told anything.
(defun refresh-entry (entry &optional (finder (make-path-finder entry)))
  (let* ((focus-changed-p (refresh-focus entry))
	 (changed-p (or (finish-capture entry) focus-changed-p))
	 (position (pointer-position entry))
	 (path (zones-to-enter entry finder)))
    ;; The functions LEAVE and ENTER can run the event loop, or
    ;; disconnect the zone.  Then PATH is no longer valid.
    (flet ((valid-p () (eq position (pointer-position entry))))
      (loop for zone = (find-if-not (lambda (zone) (member zone path :test #'eq))
				    (entered-zones entry))
	    while (and (not (null zone)) (valid-p))
	    do (setf (entered-zones entry)
		     (remove zone (entered-zones entry) :test #'eq))
	       (setf changed-p t)
	       (clim3-ext:with-scale-of (zone)
		 (clim3:leave zone))
	       (forget-path finder))
      (loop for zone in (reverse path)
	    while (valid-p)
	    do (unless (member zone (entered-zones entry) :test #'eq)
		 (setf (entered-zones entry)
		       (insert-entered-zone zone (entered-zones entry) path))
		 (setf changed-p t)
		 (clim3-ext:with-scale-of (zone)
		   (clim3:enter zone))
		 (forget-path finder)))
      (when (and (valid-p) (refresh-highlight entry finder))
	(setf changed-p t)
	(forget-path finder))
      (when (valid-p)
	(refresh-cursor entry finder))
      (refresh-text-input entry)
      changed-p)))

(defmethod clim3-ext:refresh-pointer ((port framebuffer-port))
  (loop for entry in (copy-list (zone-entries port))
	do (refresh-entry entry)))

;;; Tell every zone that the pointer is in that it is not, even if one
;;; of them transfers control when it is told.
(defun leave-every-zone (entry)
  (unless (null (entered-zones entry))
    (unwind-protect (let ((zone (pop (entered-zones entry))))
		      (clim3-ext:with-scale-of (zone)
			(clim3:leave zone)))
      (leave-every-zone entry))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Events of the pointer.

(defun make-pointer-event (entry class &rest initargs)
  (let* ((position (last-position entry))
	 (hplace (scale-place (car position) (window-scale entry)))
	 (vplace (scale-place (cdr position) (window-scale entry))))
    (apply #'make-instance class
	   :window (zone entry)
	   :hpos (clim3-ext:unit-at hplace)
	   :vpos (clim3-ext:unit-at vplace)
	   :hplace hplace
	   :vplace vplace
	   :modifiers (modifiers entry)
	   :buttons (buttons entry)
	   initargs)))

;;; Return true if some zone accepted the event, or if a zone has the
;;; pointer.
(defun offer-pointer-event (entry event &optional (finder (make-path-finder entry)))
  (when (finish-capture entry)
    (forget-path finder))
  (let ((captured (captured-zone entry)))
    (cond ((not (null captured))
	   (tell-client (capture entry) event)
	   t)
	  ((nth-value 1 (input-layer entry))
	   (when (typep event 'clim3:button-press-event)
	     (clim3:handle-event (first (clim3-ext:layers (port entry))) event))
	   t)
	  ((typep event 'clim3:button-press-event)
	   (or (preview entry event)
	       (progn (forget-path finder)
		      (offer-press entry (found-path finder) event))))
	  (t
	   (not (null (offer-event entry (found-path finder) event)))))))

;;; Give the release EVENT to the zone that has the pointer.  Return
;;; false if there is none.
(defun offer-release (entry event)
  (preview entry event)
  (finish-capture entry)
  (unless (null (captured-zone entry))
    (let ((capture (capture entry)))
      (when (null (buttons entry))
	(setf (over-p capture) t))
      (tell-client capture event)
      (finish-capture entry)
      t)))

;;; If MODIFIERS is not given, the ones of the previous event still
;;; apply.
(defun handle-pointer-position
    (entry hpos vpos &key (modifiers nil modifiers-p))
  (when modifiers-p
    (setf (modifiers entry) (decode-modifiers (port entry) modifiers)))
  (let* ((previous (pointer-position entry))
	 (moved-p (or (null previous)
		      (/= hpos (car previous))
		      (/= vpos (cdr previous))))
	 (finder (make-path-finder entry)))
    (when moved-p
      (end-target (port entry))
      (setf (last-position entry) (cons hpos vpos))
      (setf (pointer-position entry) (last-position entry))
      (call-motion-handlers entry hpos vpos))
    (refresh-entry entry finder)
    (when moved-p
      (offer-pointer-event
       entry (make-pointer-event entry 'clim3:motion-event) finder))))

(defun handle-pointer-leave (entry)
  (setf (pointer-position entry) nil)
  (refresh-entry entry))

;;; The position of the button is the one of the pointer, so the backend
;;; first calls HANDLE-POINTER-POSITION if it knows a more recent one.
(defun handle-button-press (entry button-code modifiers &key (click-count 1))
  (destructuring-bind (button . names)
      (clim3-ext:standard-button-decoder (port entry) button-code modifiers)
    (end-hints (port entry))
    (end-target (port entry))
    (setf (modifiers entry) names)
    (pushnew button (buttons entry))
    (unless (offer-pointer-event
	     entry
	     (make-pointer-event entry 'clim3:button-press-event
				 :button button :click-count click-count))
      (clim3:handle-button-press
       clim3:*button-handler* button-code modifiers))))

(defun handle-button-release (entry button-code modifiers &key (click-count 1))
  (destructuring-bind (button . names)
      (clim3-ext:standard-button-decoder (port entry) button-code modifiers)
    (setf (modifiers entry) names)
    (setf (buttons entry) (remove button (buttons entry)))
    (unless (offer-release
	     entry
	     (make-pointer-event entry 'clim3:button-release-event
				 :button button :click-count click-count))
      (clim3:handle-button-release
       clim3:*button-handler* button-code modifiers))))

;;; The largest number of presses of a button that a single turn of the
;;; wheel is translated to.
(defparameter *maximum-wheel-steps* 20)

;;; Every backend uses the button codes 4 to 7 for the wheel: up, down,
;;; left, and right.
(defun call-button-handler-for-wheel (steps negative positive modifiers)
  (loop with button-code = (if (minusp steps) negative positive)
	repeat (min (abs steps) *maximum-wheel-steps*)
	do (clim3:handle-button-press
	    clim3:*button-handler* button-code modifiers)
	   (clim3:handle-button-release
	    clim3:*button-handler* button-code modifiers)))

;;; DX and DY are the ones of the event.  They need not be integers.
;;; HSTEPS and VSTEPS are the entire steps that the wheel has been turned
;;; by, for the button handler.
(defun handle-scroll (entry dx dy modifiers
		      &key (hsteps (truncate dx)) (vsteps (truncate dy)))
  (end-hints (port entry))
  (end-target (port entry))
  (setf (modifiers entry) (decode-modifiers (port entry) modifiers))
  (unless (offer-pointer-event
	   entry (make-pointer-event entry 'clim3:scroll-event :dx dx :dy dy))
    (call-button-handler-for-wheel vsteps 4 5 modifiers)
    (call-button-handler-for-wheel hsteps 6 7 modifiers)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Events of the keyboard and of the window.

;;; Move the focus if EVENT is a press of the tab key.  Return true if
;;; there is a zone that has the focus as a result.
(defun handle-tab (entry event)
  (let ((keystroke (if (typep event 'clim3:key-press-event)
		       (clim3:event-keystroke event)
		       nil)))
    (cond ((equal keystroke '(#\Tab))
	   (clim3:focus-next (zone entry)))
	  ((equal keystroke '(#\Tab :shift))
	   (clim3:focus-previous (zone entry)))
	  (t
	   nil))))

;;; The gesture :ABORT ends a capture, and means nothing else then.  The
;;; same goes for the repetitions while the key is held down.  Return true
;;; if EVENT was used up that way.
(defun abort-capture (entry event)
  (cond ((not (typep event 'clim3:key-press-event))
	 nil)
	((and (clim3:event-repeat-p event) (aborting-p entry))
	 t)
	((setf (aborting-p entry)
	       (and (not (null (captured-zone entry)))
		    (clim3:event-matches-p event :abort)))
	 (end-capture entry)
	 t)))

;;; Return true if EVENT is a press that gives a keystroke.
(defun keystroke-press-p (event)
  (and (typep event 'clim3:key-press-event)
       (not (null (clim3:event-keystroke event)))))

(defun offer-to-focus (entry event)
  (flet ((offer ()
	   (or (if (typep event 'clim3:key-press-event)
		   (offer-typed-event entry event)
		   (not (null (offer-event entry (focus-path entry) event))))
	       (and (typep event 'clim3:key-press-event)
		    (clim3-ext:offer-unclaimed-key
		     (or (input-layer entry) (zone entry)) event))
	       (not (null (handle-tab entry event))))))
    (if (keystroke-press-p event)
	(call-and-end-target (port entry) #'offer)
	(offer))))

;;; Offer EVENT to the zones that keys are for, and then to the
;;; application.  Return true if one of them accepted it.
(defun offer-key-event (entry event)
  (or (abort-capture entry event)
      (and (keystroke-press-p event)
	   (offer-to-hints (port entry) event))
      (nth-value 1 (input-layer entry))
      (and (typep event 'clim3:key-press-event)
	   (preview entry event))
      (and (keystroke-press-p event)
	   (offer-target-key entry event))
      (offer-to-focus entry event)
      (and (boundp 'clim3:*application*)
	   (clim3:handle-event (symbol-value 'clim3:*application*) event))))

(defun make-key-event (entry class key-code modifiers &rest initargs)
  (apply #'make-instance class
	 :window (zone entry)
	 :keystroke (clim3-ext:standard-key-decoder
		     (port entry) key-code modifiers)
	 initargs))

;;; Return true if KEYSTROKE stands for the character in it and nothing
;;; else.
(defun text-keystroke-p (keystroke)
  (and (characterp (first keystroke))
       (graphic-char-p (first keystroke))
       (subsetp (rest keystroke) '(:shift :lock))))

;;; If TEXT-FOLLOWS-P is true, then the backend also calls
;;; HANDLE-TEXT-INPUT if the key gives any text, so that the key press is
;;; not needed for that.  KEY-DATA is a list of initialization arguments for
;;; what else the backend knows about the key.
(defun handle-key-press
    (entry key-code modifiers &key repeat-p text-follows-p key-data)
  (let* ((event (apply #'make-key-event entry 'clim3:key-press-event
		       key-code modifiers :repeat-p repeat-p key-data))
	 (text-p (and text-follows-p
		      (text-keystroke-p (clim3:event-keystroke event)))))
    ;; The focus can change between this press and its text, or after
    ;; SDL made both events but before we got to the press.
    (setf (press-for-text entry) (when text-p (cons event (focused-zone entry))))
    (unless (or text-p (offer-key-event entry event))
      (clim3:handle-key-press clim3:*key-handler* key-code modifiers))))

;;; A window without the layer that gets the input accepts no text.
(defun offer-text-event (entry event)
  (if (nth-value 1 (input-layer entry))
      nil
      (or (preview entry event)
	  (call-and-end-target
	   (port entry)
	   (lambda () (offer-typed-event entry event))))))

;;; The physical key of the keypad that gives a period or a comma, depending on
;;; the layout.
(defconstant +keypad-decimal-key+ 99)

;;; Return true if TEXT is what the key press PRESS gives, and not something
;;; from an input method or from a sequence of keys.  For SDL, the key and its
;;; text can differ in case while Caps Lock is on, and it does not know which
;;; character the layout has for the decimal key.
(defun text-of-press-p (text press)
  (and (= (length text) 1)
       (let ((typed (char text 0))
	     (named (first (clim3:event-keystroke press))))
	 (or (char= typed named)
	     (and (char-equal typed named)
		  (member :caps-lock (clim3-ext:event-held-modifiers press)))
	     (and (eql +keypad-decimal-key+ (clim3-ext:event-physical-key press))
		  (find typed ".,")
		  t)))))

;;; Return the event for the key press that gave TEXT, or NIL, and as a second
;;; value true if TEXT is from a key that is held down.  A key that ended a
;;; sequence of keys gives the text of the sequence again while it is held
;;; down. A press gives its text only once. The third value is the focus
;;; at the pending press. The fourth says whether there was one: the last
;;; key of a composition can give text quite unlike its own character.
(defun take-press-of-text (entry text)
  (let* ((pending (shiftf (press-for-text entry) nil))
	 (latest (car pending))
	 (press (if (and (not (null latest)) (text-of-press-p text latest))
		    latest
		    nil))
	 (origin (if (null latest)
		     nil
		     (list text (clim3:event-keystroke latest))))
	 (previous (shiftf (latest-text entry) origin))
	 (same-p (and (= (length text) 1) (equal origin previous))))
    (values press
	    (and (not (null latest))
		 (clim3:event-repeat-p latest)
		 (or same-p (not (null press))))
	    (cdr pending)
	    (not (null pending)))))

;;; Return the argument KEY-DATA of HANDLE-KEY-PRESS that gave EVENT.
(defun key-data (event)
  (list :physical-key (clim3-ext:event-physical-key event)
	:base-key (clim3-ext:event-base-key event)
	:shifted-key (clim3-ext:event-shifted-key event)
	:held-modifiers (clim3-ext:event-held-modifiers event)))

;;; An asynchronous backend can enclose text with its address:
;;; ((field . current-p) . string). A late commit is still the user's
;;; text, but it is not a keystroke for the new focus or for a hint.
;;; A late preedit has no effect, even after a return to the same field.
(defun current-text-p (entry address)
  (and (cdr address) (eq (car address) (focused-zone entry))
       (attached-p entry (car address))))

(defun deliver-late-text (entry field event)
  (when (and field (attached-p entry field) (clim3:accepts-text-p field))
    (offer-event entry (list field) event)))

;;; The backend can be a little late to notice that text is no longer
;;; wanted.  If no zone accepts TEXT, then its characters are what the keys
;;; would have been.  A backend that calls this function uses the code of a
;;; character as its key code.
(defun handle-text-input (entry input)
  (let* ((address (when (consp input) (car input)))
	 (text (if address (cdr input) input)))
    (multiple-value-bind (press repeat-p field pending-p)
	(take-press-of-text entry text)
      (let ((event (make-instance 'clim3:text-input-event
		     :window (zone entry) :text text
		     :repeat-p repeat-p :key-press press)))
	;; A press without a focus can be typeahead for a field that
	;; has appeared since. Only an unpaired commit uses the address.
	(cond ((and pending-p field
		    (not (and (eq field (focused-zone entry)) (attached-p entry field))))
	       (deliver-late-text entry field event))
	      ((and (not pending-p) address (not (current-text-p entry address)))
	       (deliver-late-text entry (car address) event))
	      ((or (offer-text-to-hints (port entry) text)
		   (offer-text-event entry event)))
	      ;; An addressed commit rejected by its field is not a command.
	      ((and address (not pending-p)) nil)
	      (t
	       (loop with key-data = (if (null press) '() (key-data press))
		     for char across text
		     do (when (member entry (zone-entries (port entry)) :test #'eq)
			  (handle-key-press entry (char-code char) 0
					    :repeat-p repeat-p :key-data key-data)))))))))

(defun handle-composition (entry text cursor)
  (when (consp text)
    (unless (current-text-p entry (car text))
      (return-from handle-composition))
    (setf text (cdr text)))
  (setf (press-for-text entry) nil)
  (offer-text-event entry
		    (make-instance 'clim3:composition-event
		      :window (zone entry) :text text :cursor cursor)))

(defun handle-key-release (entry key-code modifiers &key key-data)
  (setf (press-for-text entry) nil)
  (unless (offer-key-event
	   entry (apply #'make-key-event entry 'clim3:key-release-event
			key-code modifiers key-data))
    (clim3:handle-key-release clim3:*key-handler* key-code modifiers)))

;;; Another window gets the releases of the buttons that are still down.
(defun handle-focus-out (entry)
  (setf (keyboard-p entry) nil)
  (setf (press-for-text entry) nil)
  (setf (latest-text entry) nil)
  (setf (buttons entry) '())
  (end-hints (port entry))
  (end-capture entry)
  (offer-event entry (focus-path entry)
	       (make-instance 'clim3:focus-out-event :window (zone entry))))

;;; ENTRY has a new window.  What happened to the pointer and to the keys while
;;; it had none is not known, and the new window has not been asked for text.
(defun forget-input (entry)
  (setf (pointer-position entry) nil
	(modifiers entry) '()
	(buttons entry) '()
	(aborting-p entry) nil
	(press-for-text entry) nil
	(latest-text entry) nil
	(text-input entry) '(nil nil)
	(shown-cursor (port entry)) '(nil . nil))
  (if (keyboard-p entry)
      (handle-focus-out entry)
      (end-capture entry)))

(defun handle-focus-in (entry)
  (setf (keyboard-p entry) t)
  (offer-event entry (focus-path entry)
	       (make-instance 'clim3:focus-in-event :window (zone entry))))

(defmethod clim3-ext:window-focused-p ((port framebuffer-port) root)
  (let ((entry (find-zone-entry port root)))
    (and (not (null entry)) (keyboard-p entry))))

;;; WIDTH and HEIGHT are in pixels, and the event has the size in units.  A
;;; window that is moved to another display can get another size and another
;;; scale at the same time.  A window that is as large as its zone wants to
;;; be stays so.
(defun handle-resize
    (entry width height &optional (scale (window-scale entry)))
  (let ((natural-p (and (/= scale (window-scale entry))
			(natural-window-size-p (zone entry) width height scale))))
    (change-window-scale entry scale)
    (setf (width entry) width
	  (height entry) height)
    (when natural-p
      (fit-window-to-zone entry)))
  (offer-event entry (list (zone entry))
	       (make-instance 'clim3:resize-event
		 :window (zone entry)
		 :width (covering-units width (window-scale entry))
		 :height (covering-units height (window-scale entry)))))
