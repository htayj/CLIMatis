;;; Letters at everything that can be clicked.

(cl:in-package #:clim3-framebuffer)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Hints.
;;;
;;; While hints are shown, each zone in view that a click does something to
;;; has a label at its corner.  Typing the letters of a label is the same as
;;; a click on that zone.  The last letter together with the shift key is a
;;; click with the button for menus.  Together with the control key, it makes
;;; the zone the target of the keys, or gives it the focus.
;;;
;;; The labels are chosen once, so what an application writes meanwhile does
;;; not change any of them.  They follow the zones that they belong to.

(defparameter *hint-letters* "asdfghjkl")

(defparameter *hint-text-style* (clim3:text-style :free :sans :bold 9))

(defparameter *hint-color* (clim3:make-color 1.0 0.87 0.35))

(defparameter *hint-text-color* (clim3:make-color 0.1 0.1 0.1))

(defparameter *hint-typed-color* (clim3:make-color 0.72 0.55 0.2))

(defparameter *hint-edge-color* (clim3:make-color 0.45 0.33 0.05))

(defstruct (hint (:copier nil) (:predicate nil))
  (entry nil :read-only t)
  (zone nil :read-only t)
  (object nil :read-only t)
  ;; The zone that takes the press for ZONE, or NIL.  See PRESS-PARTS.
  (whole nil :read-only t)
  (label nil :read-only t)
  ;; The zone that shows the label.
  (sign nil :read-only t))

(defstruct (hint-set (:copier nil) (:predicate nil))
  (hints '() :read-only t)
  ;; True if gadgets have a label although an argument is asked for.
  (everything-p nil :read-only t)
  (typed "")
  ;; An element (WINDOW . LAYER) for each window.
  (layers '()))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The labels.

(defun number-word (number length letters)
  (let ((word (make-string length)))
    (loop for i from (1- length) downto 0
	  do (multiple-value-bind (quotient digit)
		 (floor number (length letters))
	       (setf (char word i) (char letters digit))
	       (setf number quotient)))
    word))

;;; Return a list of COUNT different words, none of which starts another
;;; one.  They have the same length, except that the first ones can be
;;; shorter by one letter, and there are as many of those as possible.
(defun hint-labels (count &optional (letters *hint-letters*))
  (let* ((base (length letters))
	 (length (loop for length from 1
		       when (>= (expt base length) count)
			 return length))
	 (long-count (expt base length))
	 (short-count (if (= length 1)
			  0
			  (floor (- long-count count) (1- base)))))
    (append (loop for i below short-count
		  collect (number-word i (1- length) letters))
	    (loop for i from (* base short-count)
		  repeat (- count short-count)
		  collect (number-word i length letters)))))

(defun sign-content (label typed-count)
  (flet ((text (string color)
	   (clim3-text:text string *hint-text-style* color))
	 (on-color (zone color)
	   (let ((background (clim3:opaque color)))
	     (setf (clim3:depth background) (1+ (clim3:depth zone)))
	     (clim3:pile* zone background))))
    (let ((label (string-upcase label)))
      (on-color
       (clim3:border
	1 (on-color
	   (clim3:border
	    1 (clim3:hbox* (text (subseq label 0 typed-count)
				 *hint-typed-color*)
			   (text (subseq label typed-count)
				 *hint-text-color*)))
	   *hint-color*))
       *hint-edge-color*))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; What has a label.

(defun click-event ()
  (cdr (assoc :select (clim3-ext:press-gestures) :test #'eq)))

;;; Return the zone that EVENT, which is the press of a button, is for when
;;; the zones in PATH are the ones at the pointer.  See OFFER-PRESS.
(defun press-taker (path event)
  (let ((clim3-ext:*pointed-zone* (clim3-ext:find-sensitive-zone path)))
    (find-if (lambda (zone) (clim3-ext:accepts-press-p zone event)) path)))

(defun press-at-pixel (entry hpos vpos)
  (let ((hplace (scale-place hpos (window-scale entry)))
	(vplace (scale-place vpos (window-scale entry))))
    (make-instance 'clim3:button-press-event
      :window (zone entry)
      :hpos (clim3-ext:unit-at hplace) :vpos (clim3-ext:unit-at vplace)
      :hplace hplace :vplace vplace)))

;;; Return the position of a pixel where a click is for ZONE, or NIL.  If
;;; WHOLE is true, it is the zone that takes the press for ZONE.
(defun find-click-place (entry zone event &optional whole)
  (find-place entry zone
	      (lambda (path hpos vpos)
		(let ((taker (press-taker path event)))
		  (when (and (not (null whole)) (eq taker whole))
		    (setf taker (clim3-ext:pressed-part
				 whole (press-at-pixel entry hpos vpos))))
		  (values (eq taker zone)
			  (if (or (null taker) (inside-p taker zone))
			      nil
			      taker))))))

;;; Return true if a click could be for ZONE if it were the pointed zone.  A
;;; layer takes a click only to go away.
(defun clickable-p (zone event)
  (and (not (typep zone 'clim3-ext:layer))
       (let ((clim3-ext:*pointed-zone* zone))
	 (clim3-ext:accepts-press-p zone event))))

;;; Return the zones in the window of ENTRY that are to have a label, topmost
;;; one first, each one in a list with the zone that takes the press for it,
;;; or NIL.  The second value is a list of all zones in view.
;;;
;;; A zone does not have one if a press on it does nothing, or only the same as
;;; one on a zone inside it.  Around zones that have a label, the focus alone is
;;; not enough, either.
(defun zones-to-hint (entry everything-p)
  (multiple-value-bind (layer blocked-p) (input-layer entry)
    (let ((event (click-event))
	  (gestures (clim3-ext:key-gestures))
	  (found '())
	  (zones '()))
      (labels ((note (zone whole)
		 (destructuring-bind (hpos vpos . rest)
		     (visible-area entry zone)
		   (declare (ignore rest))
		   (push (list vpos hpos zone whole) found)))
	       (wanted-p (zone)
		 (and (or everything-p
			  (eq (clim3-ext:key-target-p zone gestures) t))
		      (clickable-p zone event)
		      (find-click-place entry zone event)))
	       (worth-a-label-p (effect effects)
		 (not (or (null effect)
			  (and (eq effect :focus) (not (null effects)))
			  (member effect effects
				  :test #'clim3-ext:same-effect-p))))
	       ;; Return the effects of what has a label in ZONE.
	       (traverse (zone)
		 (push zone zones)
		 (let ((effects (mapcan #'traverse
					(children-in-view entry zone nil))))
		   (when everything-p
		     (dolist (part (clim3-ext:press-parts zone))
		       (when (find-click-place entry part event zone)
			 (note part zone)
			 (push part effects))))
		   (when (wanted-p zone)
		     (let ((effect (clim3-ext:press-effect zone event)))
		       (when (worth-a-label-p effect effects)
			 (note zone nil)
			 (push effect effects))))
		   effects)))
	(unless (or blocked-p
		    (null event)
		    (not (typep (zone entry) 'clim3:window)))
	  (traverse (or layer (zone entry)))))
      (values
       (mapcar #'cddr
	       (stable-sort (nreverse found)
			    (lambda (place1 place2)
			      (or (< (first place1) (first place2))
				  (and (= (first place1) (first place2))
				       (< (second place1) (second place2)))))))
       zones))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class HINT-LAYER.
;;;
;;; The layer is not an instance of VISIT, and it does not get any input.

(defclass hint-layer (clim3-ext:layer)
  ((%entry :initarg :entry :reader entry)
   ;; All hints in the window.  The children are the signs of those that
   ;; start with what has been typed.
   (%hints :initarg :hints :reader hints)
   ;; The zones in all windows that were in view when the hints were shown.
   (%zones :initarg :zones :reader zones)))

(defun hint-alive-p (hint)
  (let ((zone (hint-zone hint)))
    (and (attached-p (hint-entry hint) zone)
	 (eql (hint-object hint) (clim3-ext:key-object zone)))))

;;; Distances from the place where a label should be, in sizes of a label,
;;; shortest one first.  A step to the side is longer than one up or down.
(defparameter *hint-shifts*
  (flet ((distance (shift)
	   (+ (* 5 (abs (car shift))) (* 2 (abs (cdr shift))))))
    (stable-sort (loop for v from -40 to 40
		       append (loop for h from -20 to 20
				    collect (cons h v)))
		 #'< :key #'distance)))

(defun areas-meet-p (area1 area2)
  (destructuring-bind (hmin1 vmin1 hmax1 vmax1) area1
    (declare (type fixnum hmin1 vmin1 hmax1 vmax1))
    (destructuring-bind (hmin2 vmin2 hmax2 vmax2) area2
      (declare (type fixnum hmin2 vmin2 hmax2 vmax2))
      (and (< hmin1 hmax2) (< hmin2 hmax1)
	   (< vmin1 vmax2) (< vmin2 vmax1)))))

;;; Return the area for a sign of the size WIDTH, HEIGHT that is as close as
;;; possible to HPOS, VPOS, inside LAYER, and not in one of the areas TAKEN.
;;; Signs cover each other only if there is no room at all.
(defun free-area (layer hpos vpos width height taken)
  (let* ((hmax (max 0 (- (clim3:width layer) width)))
	 (vmax (max 0 (- (clim3:height layer) height)))
	 (hpos (max 0 (min hpos hmax)))
	 (vpos (max 0 (min vpos vmax))))
    (flet ((area (hpos vpos)
	     (list hpos vpos (+ hpos width) (+ vpos height))))
      (loop for (h . v) in *hint-shifts*
	    for left = (+ hpos (* h width))
	    for top = (+ vpos (* v height))
	    do (when (and (<= 0 left hmax) (<= 0 top vmax))
		 (let ((area (area left top)))
		   (when (notany (lambda (other) (areas-meet-p area other))
				 taken)
		     (return area))))
	    finally (return (area hpos vpos))))))

(defun unit-area (area scale)
  (destructuring-bind (hmin vmin hmax vmax) area
    (list (floor hmin scale) (floor vmin scale)
	  (ceiling hmax scale) (ceiling vmax scale))))

;;; Return the position in pixels of the upper left corner of ZONE in the window
;;; of ENTRY, and the number of pixels in one of its units.
(defun place-in-window (entry zone)
  (let ((hpos 0) (vpos 0) (scale 1))
    (loop for child = zone then parent
	  for parent = (clim3-ext:parent child)
	  while (clim3:zone-p parent)
	  do (let ((child-scale (clim3-ext:child-scale parent)))
	       (setf hpos (* child-scale (+ (clim3:hpos child) hpos))
		     vpos (* child-scale (+ (clim3:vpos child) vpos))
		     scale (* child-scale scale))))
    (let ((window-scale (window-scale entry)))
      (values (* window-scale hpos) (* window-scale vpos)
	      (* window-scale scale)))))

;;; Return the areas in view that there is something to read in in ZONE itself.
;;; The second value is the first one of them that is in view from top to bottom,
;;; or NIL.
(defun readable-areas (entry zone)
  (let ((view (visible-area entry zone))
	(areas '())
	(whole nil))
    (unless (empty-area-p view)
      (multiple-value-bind (left top scale) (place-in-window entry zone)
	(let ((clim3-ext:*rows-in-view*
		(list (floor (- (second view) top) scale)
		      (ceiling (- (fourth view) top) scale))))
	  (loop for (hpos vpos width height)
		  in (clim3-ext:with-scale-of (zone)
		       (clim3-ext:areas-to-read zone))
		for area = (list (ceiling (+ left (* scale hpos)))
				 (ceiling (+ top (* scale vpos)))
				 (ceiling (+ left (* scale (+ hpos width))))
				 (ceiling (+ top (* scale (+ vpos height)))))
		for seen = (area-intersection view area)
		unless (empty-area-p seen)
		  do (let ((units (unit-area seen (window-scale entry))))
		       (push units areas)
		       (when (and (null whole)
				  (= (second seen) (second area))
				  (= (fourth seen) (fourth area)))
			 (setf whole units)))))))
    (values (nreverse areas) whole)))

;;; Return what a label should not cover: a list with an element for each area,
;;; which is a list of the zone, the area, and true if the area is one that the
;;; zone wants to be read.  A zone with a label counts as a whole if there is
;;; nothing to read in it.
(defun things-to-read (layer)
  (let ((entry (entry layer))
	(around (make-hash-table :test #'eq))
	(things '()))
    (dolist (zone (zones layer))
      (when (attached-p entry zone)
	(let ((areas (readable-areas entry zone)))
	  (unless (null areas)
	    (loop for ancestor = zone then (clim3-ext:parent ancestor)
		  while (and (clim3:zone-p ancestor)
			     (not (gethash ancestor around)))
		  do (setf (gethash ancestor around) t))
	    (dolist (area areas)
	      (push (list zone area t) things))))))
    (dolist (hint (hints layer))
      (let ((zone (hint-zone hint)))
	(when (and (not (gethash zone around)) (attached-p entry zone))
	  (let ((area (visible-area entry zone)))
	    (unless (empty-area-p area)
	      (push (list zone (unit-area area (window-scale entry)) nil)
		    things))))))
    things))

;;; Return the area that the sign for ZONE belongs to.  A zone that is broken
;;; into several lines begins with the first one in view, if possible one that is
;;; not cut off at the top or at the bottom.
(defun area-to-label (entry zone)
  (or (if (null (clim3:children zone))
	  (multiple-value-bind (areas whole) (readable-areas entry zone)
	    (or whole (first areas)))
	  nil)
      (unit-area (visible-area entry zone) (window-scale entry))))

;;; Return the part of AREA, which belongs to THING, that a sign to the left of
;;; ZONE has to keep off, or NIL.  ZONE-HMIN is the left edge of ZONE.  Of a
;;; text that ZONE stands in, that is what is before ZONE.
(defun area-to-spare (thing area text-p zone zone-hmin)
  (cond ((inside-p zone thing)
	 nil)
	((not (inside-p thing zone))
	 area)
	((not text-p)
	 nil)
	(t
	 (destructuring-bind (hmin vmin hmax vmax) area
	   (let ((area (list hmin vmin (min hmax zone-hmin) vmax)))
	     (if (empty-area-p area) nil area))))))

;;; Return the vertical position for a sign in the first line of a zone.
(defun row-place (vmin vmax height)
  (+ vmin (min 4 (floor (- vmax vmin height) 2))))

;;; Return the area to the left of ZONE for a sign of the size WIDTH, HEIGHT, or
;;; NIL if there is no room.  AREA is the one of ZONE.  If something else is too
;;; close, the sign can cover the edge of ZONE with up to half of its width.
;;;
;;; If ZONE stands in a text, the sign would be over the word before ZONE
;;; otherwise, so it can cover ZONE with all of its width.  Lines of text are
;;; close to each other, so there only what is in the lines of ZONE counts.
(defun area-beside (layer zone area width height taken things)
  (destructuring-bind (hmin vmin hmax vmax) area
    (declare (ignore hmax))
    (let* ((top (max 0 (row-place vmin vmax height)))
	   (bottom (+ top height))
	   (near (list (- hmin width) top (+ hmin width) bottom))
	   (close-things (remove-if-not (lambda (thing)
					  (areas-meet-p near (second thing)))
					things))
	   (in-text-p (loop for (thing nil text-p) in close-things
			    thereis (and text-p
					 (not (eq thing zone))
					 (inside-p thing zone))))
	   (others (append (loop for other in taken
				 when (areas-meet-p near other)
				   collect other)
			   (loop for (thing its-area text-p) in close-things
				 for spared = (area-to-spare thing its-area text-p
							     zone hmin)
				 when (and (not (null spared))
					   (or (not in-text-p)
					       (and (< (second spared) vmax)
						    (< vmin (fourth spared)))))
				   collect spared)))
	   (gap (list (- hmin width) top hmin bottom))
	   (left (loop for other in others
		       when (areas-meet-p gap other)
			 maximize (third other) into right
		       finally (return (max 0 (- hmin width) (or right 0)))))
	   (place (list left top (+ left width) bottom)))
      (and (<= (- (+ left width) hmin) (if in-text-p width (floor width 2)))
	   (<= bottom (clim3:height layer))
	   (<= (+ left width) (clim3:width layer))
	   (notany (lambda (other) (areas-meet-p place other)) others)
	   place))))

;;; A sign is to the left of its zone, because the first letters of a text say
;;; the most.  If there is no room, its center is at the upper left corner.  In a
;;; column of low zones, that would be between two of them, so there it is in
;;; the row of its zone.
(defun sign-area (layer zone area width height taken things)
  (destructuring-bind (hmin vmin hmax vmax) area
    (declare (ignore hmax))
    (or (area-beside layer zone area width height taken things)
	(free-area layer
		   (- hmin (floor width 2))
		   (if (< (- vmax vmin) (* 2 height))
		       (row-place vmin vmax height)
		       (- vmin (floor height 2)))
		   width height taken))))

;;; The signs that are not shown keep their places, so that the others do not
;;; move while the user types.
(defmethod clim3-ext:impose-child-layouts ((layer hint-layer))
  (let ((taken '())
	(things (things-to-read layer))
	(entry (entry layer)))
    (dolist (hint (hints layer))
      (let* ((zone (hint-zone hint))
	     (area (if (hint-alive-p hint)
		       (area-to-label entry zone)
		       '(0 0 0 0))))
	(lay-out-sign
	 layer (hint-sign hint)
	 (if (empty-area-p area)
	     nil
	     (lambda (width height)
	       (let ((place (sign-area layer zone area width height
				       taken things)))
		 (push place taken)
		 place))))))))

;;; FINDER returns the area for a sign of some size.  It is NIL if the sign is
;;; not to be seen.
(defun lay-out-sign (layer sign finder)
  (let ((shown-p (eq (clim3-ext:parent sign) layer)))
    (when shown-p
      (clim3-ext:ensure-hsprawl-valid sign)
      (clim3-ext:ensure-vsprawl-valid sign))
    (destructuring-bind (hmin vmin hmax vmax)
	(if (null finder)
	    '(0 0 0 0)
	    (funcall finder
		     (clim3-sprawl:size (clim3:hsprawl sign))
		     (clim3-sprawl:size (clim3:vsprawl sign))))
      (when shown-p
	(setf (clim3-ext:hpos sign) hmin)
	(setf (clim3-ext:vpos sign) vmin)
	(clim3-ext:impose-size sign (- hmax hmin) (- vmax vmin))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Showing the hints and taking them away.

(defun end-hints (port)
  (let ((set (shiftf (hint-set port) nil)))
    (unless (null set)
      (loop for (window . layer) in (hint-set-layers set)
	    do (setf (clim3:children layer) '())
	       (clim3-ext:remove-layer window layer)))))

;;; The second value is a list of the zones in view, in all windows.
(defun make-hints (port everything-p)
  (let ((places '())
	(zones '()))
    (dolist (entry (zone-entries port))
      (multiple-value-bind (its-places its-zones)
	  (zones-to-hint entry everything-p)
	(setf places (append places (loop for place in its-places
					  collect (cons entry place))))
	(setf zones (append its-zones zones))))
    (values
     (loop for (entry zone whole) in places
	   for label in (hint-labels (length places))
	   collect (make-hint :entry entry :zone zone :whole whole
			      :object (clim3-ext:key-object zone)
			      :label label
			      :sign (clim3:wrap (sign-content label 0))))
     zones)))

(defun show-hint-set (port hints zones everything-p)
  (setf (hint-set port)
	(make-hint-set
	 :hints hints
	 :everything-p everything-p
	 :layers
	 (loop for entry in (remove-duplicates (mapcar #'hint-entry hints))
	       for its-hints = (remove entry hints
				       :key #'hint-entry :test-not #'eq)
	       for layer = (make-instance 'hint-layer
			     :entry entry :hints its-hints
			     :zones zones
			     :children (mapcar #'hint-sign its-hints))
	       do (push layer (clim3-ext:layers (zone entry)))
		  (setf (clim3-ext:parent layer) (zone entry))
	       collect (cons (zone entry) layer)))))

;;; While an argument is asked for, only what can be one has a label, unless
;;; there is nothing of that kind.
(defun show-hints (port &optional (everything-p
				   (not (clim3-ext:argument-wanted-p))))
  (end-hints port)
  (multiple-value-bind (hints zones) (make-hints port everything-p)
    (cond ((not (null hints))
	   (show-hint-set port hints zones everything-p)
	   t)
	  (everything-p
	   nil)
	  (t
	   (show-hints port t)))))

(defmethod clim3-ext:show-hints ((port framebuffer-port))
  (if (some #'captured-zone (zone-entries port))
      nil
      (show-hints port)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Doing what a click does.

;;; Offer the press EVENT to the zones at the pixel HPOS, VPOS, and then the
;;; release, and put the pointer back to where it was.  Nobody is told that it
;;; has moved.  The press can run the event loop, for example in a menu, so
;;; the release is also in the queue.  It is there as well if the press
;;; transfers control.
(defun click-at-pixel (entry hpos vpos event)
  (let ((position (pointer-position entry))
	(last-position (last-position entry))
	(place (cons hpos vpos))
	(button (clim3:event-button event))
	(over-p nil))
    (labels ((make-event (class)
	       (setf (modifiers entry) (clim3:event-modifiers event))
	       (make-pointer-event entry class :button button
				   :click-count (clim3:event-click-count event)))
	     (put-back ()
	       (setf (modifiers entry) '())
	       (when (eq (last-position entry) place)
		 (setf (last-position entry) last-position)
		 (setf (pointer-position entry) position)
		 (refresh-entry entry)))
	     (release ()
	       (unless over-p
		 (setf over-p t)
		 (setf (buttons entry) (remove button (buttons entry)))
		 (when (member entry (zone-entries (port entry)) :test #'eq)
		   (unwind-protect
			(offer-release
			 entry (make-event 'clim3:button-release-event))
		     (put-back))))))
      (clim3-ext:post-event (port entry) (list :call nil #'release))
      (setf (last-position entry) place)
      (setf (pointer-position entry) place)
      (refresh-entry entry)
      (pushnew button (buttons entry))
      (offer-pointer-event entry (make-event 'clim3:button-press-event))
      (release))))

;;; Make ZONE the target of the keys, or give the focus to the innermost zone
;;; around it that accepts it.
(defun choose-zone (entry zone)
  (if (eq (clim3-ext:key-target-p zone (clim3-ext:key-gestures)) t)
      (setf (target (port entry))
	    (make-target :entry entry :zone zone
			 :object (clim3-ext:key-object zone)))
      (let ((zone (next-focused-zone entry (cons zone (ancestors zone)))))
	(unless (null zone)
	  (clim3:focus zone)))))

;;; KIND is the name of a gesture that a button can make, or :CHOOSE.
(defun perform-hint (hint kind)
  (let ((entry (hint-entry hint))
	(zone (hint-zone hint))
	(event (cdr (assoc kind (clim3-ext:press-gestures) :test #'eq))))
    (end-target (port entry))
    (when (and (hint-alive-p hint) (reachable-p entry zone))
      (multiple-value-bind (hpos vpos)
	  (find-click-place entry zone (click-event) (hint-whole hint))
	(cond ((null hpos)
	       nil)
	      ((eq kind :choose)
	       (choose-zone entry zone))
	      ((not (null event))
	       (click-at-pixel entry hpos vpos event)))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Typing a label.

;;; Return the zones that show the labels that start with what has been
;;; typed.
(defun update-signs (set)
  (let* ((typed (hint-set-typed set))
	 (count (length typed)))
    (flet ((shown-p (hint)
	     (alexandria:starts-with-subseq typed (hint-label hint))))
      (dolist (hint (hint-set-hints set))
	(when (shown-p hint)
	  (setf (clim3:child (hint-sign hint))
		(sign-content (hint-label hint) count))))
      (loop for (nil . layer) in (hint-set-layers set)
	    do (setf (clim3:children layer)
		     (mapcar #'hint-sign
			     (remove-if-not #'shown-p (hints layer))))))))

(defun type-hint-letter (port letter kind)
  (let* ((set (hint-set port))
	 (typed (concatenate 'string (hint-set-typed set) (string letter)))
	 (hints (remove-if-not (lambda (hint)
				 (alexandria:starts-with-subseq
				  typed (hint-label hint)))
			       (hint-set-hints set)))
	 (hint (find typed hints :key #'hint-label :test #'string=)))
    (cond ((null hints)
	   (end-hints port))
	  ((null hint)
	   (setf (hint-set-typed set) typed)
	   (update-signs set))
	  (t
	   (end-hints port)
	   (perform-hint hint kind)))))

(defun take-letter-back (port)
  (let* ((set (hint-set port))
	 (typed (hint-set-typed set)))
    (cond ((string= typed "")
	   (end-hints port))
	  (t
	   (setf (hint-set-typed set) (subseq typed 0 (1- (length typed))))
	   (update-signs set)))))

;;; A letter can be in upper case because Caps Lock is on.
(defun type-hint-character (port char modifiers)
  (type-hint-letter port (char-downcase char)
		    (cond ((member :control modifiers)
			   :choose)
			  ((or (member :shift modifiers)
			       (and (upper-case-p char)
				    (not (member :lock modifiers))))
			   :menu)
			  (t
			   :select))))

;;; Return true if EVENT, which is the press of a key, is for the hints or
;;; shows them.
(defun offer-to-hints (port event)
  (destructuring-bind (key . modifiers) (clim3:event-keystroke event)
    (cond ((clim3:event-matches-p event :hints)
	   (if (null (hint-set port))
	       (clim3-ext:show-hints port)
	       (show-hints port (not (hint-set-everything-p (hint-set port))))))
	  ((null (hint-set port))
	   nil)
	  ((clim3:event-matches-p event :abort)
	   (end-hints port)
	   t)
	  ((eql key #\Backspace)
	   (take-letter-back port)
	   t)
	  ((and (characterp key) (graphic-char-p key) (char/= key #\Space))
	   (type-hint-character port key modifiers)
	   t)
	  (t
	   (end-hints port)
	   nil))))

(defun offer-text-to-hints (port text)
  (cond ((null (hint-set port))
	 nil)
	(t
	 (loop for char across text
	       until (null (hint-set port))
	       do (type-hint-character port char '()))
	 t)))
