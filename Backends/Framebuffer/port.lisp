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
   ;; The thread that the window belongs to, or NIL.  See
   ;; OWNER-FOR-NEW-WINDOW.
   (%owner :initform nil :accessor owner)
   ;; :PROVISIONAL from the moment the entry is in the list of the port
   ;; until its window exists, then :LIVE, and :CLOSING from the moment it
   ;; is taken out of the list until nothing of it is left.  This, the
   ;; debtor and the list itself change with the lock of the mailbox.
   (%state :initform :live :accessor entry-state)
   ;; The thread that is connecting or disconnecting the window and has to
   ;; finish that, or NIL.
   (%debtor :initform nil :accessor debtor)
   ;; True from the moment the window exists until it is destroyed.
   (%realized-p :initform nil :accessor realized-p)
   ;; True if the user has asked to close the window and a thread other
   ;; than its owner has taken that request.
   (%close-wanted-p :initform nil :accessor close-wanted-p)
   ;; The request to close the window that has been put to its thread,
   ;; which is the decider, and that thread.  The request stays in the
   ;; mailbox until it is settled: see RESERVE-CLOSE.
   (%reserved-close :initform nil :accessor reserved-close)
   (%decider :initform nil :accessor decider)
   ;; The thread whose handlers are being asked whether the window is to
   ;; be closed, or NIL.  It changes with the lock of the mailbox.
   (%asked :initform nil :accessor asked)
   ;; The size of the window as last reported by the window system.
   (%width :initform 0 :accessor width)
   (%height :initform 0 :accessor height)
   ;; The number of pixels of the window that a unit of the zone has.  It
   ;; is modified by means of CHANGE-WINDOW-SCALE.
   (%window-scale :initform 1 :accessor window-scale)
   ;; The value of FONT-GENERATION when the texts were measured.
   (%font-generation :initform (clim3-fonts:font-generation)
		     :accessor font-generation)
   ;; The title and the icon that the window system has been given.
   (%attributes :initform '(nil nil) :accessor attributes)
   ;; True if the window was closed before anybody could be asked.
   (%gone-p :initform nil :accessor gone-p)
   (%pixel-array :initform (make-array '(0 0) :element-type '(unsigned-byte 32))
		 :accessor pixel-array)
   ;; A skeleton of the visible zone hierarchy as it was when the
   ;; pixel array was last presented, or NIL if there is none.
   (%hierarchy :initform nil :accessor hierarchy)
   ;; What DISPLAY-ENVIRONMENT returned when the hierarchy was made.
   (%environment :initform nil :accessor environment)
   ;; True if every zone that changes without being marked is known to the
   ;; skeleton, NIL if there are zones that can not be known, and :UNKNOWN if
   ;; nobody has looked yet.
   (%marks-complete-p :initform :unknown :accessor marks-complete-p)
   ;; True if zones were still marked at the end of the last update, so that
   ;; there are marks although nobody has done anything since.
   (%marked-late-p :initform nil :accessor marked-late-p)
   ;; The value of *DISTURBANCES* for which the hierarchy was made.
   (%disturbance :initform 0 :accessor disturbance)
   ;; What LOOK-COUNT returned before the last update.
   (%look-count :initform 0 :accessor look-count)
   ;; True if the zones in the hierarchy lead to their nodes.
   (%linked-p :initform nil :accessor linked-p)
   ;; The number of the most recent updates in a row that have made most nodes
   ;; again, and how many pixels the last one of them has painted.
   (%complete-update-count :initform 0 :accessor complete-update-count)
   (%complete-update-size :initform 0 :accessor complete-update-size)
   ;; What was painted in the last round, if zones changed between its layout
   ;; and its end.  The hierarchy does not tell what they looked like meanwhile.
   (%doubtful-areas :initform '() :accessor doubtful-areas)
   ;; The number of pixels that the current round has painted.
   (%damage-size :initform 0 :accessor damage-size)
   ;; The number of pixels that the largest round of the current update has
   ;; painted, or NIL if nothing was different, and whether some round has made
   ;; most nodes again.
   (%largest-damage-size :initform nil :accessor largest-damage-size)
   (%most-nodes-made-p :initform nil :accessor most-nodes-made-p)
   ;; The listings of the motion zones that were in the window when
   ;; *ATTACHMENTS* had the value ATTACHMENTS-SEEN, or NIL if nobody has
   ;; looked yet.
   (%motion-zones :initform '() :accessor motion-zones)
   (%attachments-seen :initform nil :accessor attachments-seen)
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
   (%aborting-p :initform nil :accessor aborting-p)
   ;; The event for the most recent key press if its text can still come.
   ;; Otherwise NIL.
   (%press-for-text :initform nil :accessor press-for-text)
   ;; A list of the most recent text and the keystroke of the press right
   ;; before it, or NIL if there was none.
   (%latest-text :initform nil :accessor latest-text)))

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

;;; Display PIXEL-ARRAY in the window of ENTRY, as PRESENT does.  It is the
;;; array that was presented most recently, and only the pixels in DAMAGE
;;; can have changed since then.  DAMAGE is a list of areas, each of which
;;; is a list of the horizontal and the vertical position of the first pixel
;;; and of the first pixel after it.
(defgeneric present-damage (port entry pixel-array damage))

(defmethod present-damage (port entry pixel-array damage)
  (declare (ignore damage))
  (present port entry pixel-array))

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
;;; Updating a window.

;;; Paint ZONE into PIXEL-ARRAY, wherever AREA is, which must be inside
;;; PIXEL-ARRAY.  Other pixels are left alone.
(defun paint-area (zone pixel-array area background)
  (destructuring-bind (*damage-hstart* *damage-vstart*
		       *damage-hend* *damage-vend*)
      area
    (with-entire-array ((array-dimension pixel-array 1)
			(array-dimension pixel-array 0))
      (let ((*pixel-array* pixel-array)
	    (*cover* (find-cover-of-root zone)))
	(when (null (cover-path *cover*))
	  (fill-clipping-region pixel-array background
				*damage-hstart* *damage-vstart*
				*damage-hend* *damage-vend*))
	(with-root (zone)
	  (clim3-ext:paint zone))))))

(defun paint-visible-area (zone pixel-array &optional (background #xffffff))
  (destructuring-bind (height width) (array-dimensions pixel-array)
    (paint-area zone pixel-array (list 0 0 width height) background)))

(defun paint-damage (zone pixel-array damage)
  (loop for area in damage
	do (paint-area zone pixel-array area #xffffff)))

(defun visible-skeleton (zone width height)
  (with-entire-array (width height)
    (with-root (zone)
      (build-visible-hierarchy
       zone 0 0 (clim3:width zone) (clim3:height zone)))))

;;; When this is true, then a window in which something has changed is
;;; painted completely.  The pixels are the same, so this is for finding
;;; errors and for comparing times.
(defparameter *complete-repaints-p* nil)

;;; Return the part of DAMAGE that is inside a window that is WIDTH by HEIGHT
;;; pixels large, together with what the window did not have when it was
;;; OLD-WIDTH by OLD-HEIGHT pixels large.
(defun damage-of-resizing (damage old-width old-height width height)
  (let ((region '()))
    (loop for (hstart vstart hend vend)
	    in (list* (list old-width 0 width height)
		      (list 0 old-height width height)
		      damage)
	  do (setf region
		   (add-area (list hstart vstart (min hend width) (min vend height))
			     region)))
    region))

;;; Moving the old pixels to where they belong in a window with another width
;;; takes time, too, so this is done only if it saves more than that.
(defun worth-keeping-p (damage width height)
  (< (* 2 (reduce #'+ damage :key #'area-size)) (* width height)))

;;; The value of *MARKS-SET* after the layout.
(defvar *marks-before* 0)

;;; Return true if ZONE or something in it can have changed since the layout.
;;; A zone in another window can also have been marked.  When only marked zones
;;; are looked at, then each of them is in the list of its parent, unless it
;;; has been looked at since it was marked.
(defun changed-since-layout-p (zone)
  (and (/= *marks-before* (counter-value *marks-set*))
       (or (null *round*)
	   (changed-p zone)
	   (not (null *late-zones*)))))

;;; Paint and present ENTRY, the zone of which looks like SKELETON in a window
;;; that is WIDTH by HEIGHT pixels large.  If this transfers control, then the
;;; hierarchy of ENTRY stays NIL, and we start over next time.
(defun repaint-entry (entry old-skeleton skeleton find-damage
		      width height force)
  (let ((port (port entry))
	(zone (zone entry))
	(old-array (pixel-array entry)))
    (destructuring-bind (old-height old-width) (array-dimensions old-array)
      (let* ((resized-p (not (and (= width old-width) (= height old-height))))
	     (complete-p (or *complete-repaints-p* (null old-skeleton)))
	     (differences (if complete-p
			      '()
			      (multiple-value-list
			       (funcall find-damage old-skeleton skeleton))))
	     (damage (reduce (lambda (region area)
			       (add-area area region))
			     (if complete-p '() (doubtful-areas entry))
			     :initial-value (first differences)))
	     (move nil)
	     (visible-p (and (plusp width) (plusp height))))
	(count-work counters-areas-painted-again (length (doubtful-areas entry)))
	(when (and clim3-ext:*check-noted-changes-p* (not (null damage)))
	  (check-damage skeleton damage))
	(when (and resized-p (not complete-p))
	  (setf damage (damage-of-resizing damage old-width old-height width height)
		complete-p (not (worth-keeping-p damage width height))))
	;; Whether the old pixels are worth keeping says nothing about how much
	;; has changed.
	(setf (damage-size entry)
	      (if (or *complete-repaints-p* (null old-skeleton))
		  (* width height)
		  (reduce #'+ damage :key #'area-size)))
	;; The pixels in a doubtful area can be wrong, so nobody may copy them.
	(unless (or complete-p resized-p (not (null (doubtful-areas entry))))
	  (setf move (find-move (second differences) skeleton (damage-size entry)))
	  (unless (null move)
	    (setf damage (move-damage move))))
	(when resized-p
	  (setf (pixel-array entry)
		;; Without a skeleton, something was interrupted, and the window
		;; system can still be reading the old array.
		(if (null old-skeleton)
		    (make-pixels height width)
		    (resized-pixels old-array height width (not complete-p)))))
	(let ((pixel-array (pixel-array entry)))
	  (unless (null move)
	    (move-pixels pixel-array move))
	  (if complete-p
	      (paint-visible-area zone pixel-array)
	      (paint-damage zone pixel-array damage))
	  (setf (doubtful-areas entry)
		(cond ((not (changed-since-layout-p zone)) '())
		      (complete-p (list (list 0 0 width height)))
		      (t damage)))
	  (cond ((not visible-p)
		 nil)
		((or complete-p force resized-p)
		 (present port entry pixel-array))
		((not (null move))
		 (present-damage port entry pixel-array
				 (add-area (move-area move) damage)))
		((not (null damage))
		 (present-damage port entry pixel-array damage))))))))

;;; The next update of ENTRY does not believe anything.  The zones are done
;;; before the entry forgets what was on display, and the thread can not
;;; be interrupted in between, so no zone is left that leads there.
(defun give-up-hierarchy (entry)
  (clim3-runtime:without-leaving
    (let ((skeleton (hierarchy entry)))
      (unless (null skeleton)
	(take-nodes skeleton)
	(setf (hierarchy entry) nil)))))

;;; Some fonts can have been found only after the texts of ENTRY were
;;; measured.  A window that is as large as its zone wants to be stays so.
(defun refresh-fonts (entry)
  (when (clim3-fonts:fonts-outdated-p (font-generation entry))
    (let ((natural-p (natural-window-size-p (zone entry)
					    (width entry) (height entry)
					    (window-scale entry))))
      (setf (font-generation entry) (clim3-fonts:font-generation))
      (clrhash (clim3-port:known-font-metrics (port entry)))
      (clim3-ext:text-dimensions-changed (zone entry))
      ;; Another glyph can be as wide as the one before.
      (give-up-hierarchy entry)
      (when natural-p
	(fit-window-to-zone entry)))))

;;; The styles of texts are completed with the default style, for instance,
;;; and what has been measured with another one is not valid any more.
(defun refresh-text-measures (entry)
  (let* ((zone (zone entry))
	 (measures (clim3-zone::text-measures))
	 (measures-before (clim3-zone::measured-with zone)))
    (unless (eq measures-before measures)
      (unless (null measures-before)
	(clim3-ext:text-dimensions-changed zone))
      (setf (clim3-zone::measured-with zone) measures))))

;;; When this is false, then every window is updated as one whose marks can not
;;; be believed.  The pixels are the same, so this is for tests.
(defparameter *marks-believed-p* t)

;;; Return true if SKELETON knows which zones must be asked.  Every update
;;; needs to know that, also if some zone is marked, because the marks do not
;;; say anything about the zones that must be asked.
(defun zones-to-ask-known-p (entry skeleton)
  (unless *marks-believed-p*
    (return-from zones-to-ask-known-p nil))
  (when (eq (marks-complete-p entry) :unknown)
    (setf (marks-complete-p entry) (find-zones-to-ask skeleton)))
  (marks-complete-p entry))

;;; Return true if nothing has changed since SKELETON was made.  The zones
;;; that something was done to are marked, and the others that can have
;;; changed are asked.
(defun nothing-changed-p (entry skeleton environment)
  (let ((zone (zone entry)))
    (and (not (null skeleton))
	 (null (doubtful-areas entry))
	 (equal environment (environment entry))
	 (not (changed-p zone))
	 (zones-to-ask-known-p entry skeleton)
	 (let ((*fractional-p* nil))
	   (ask-zones skeleton))
	 (not (changed-p zone))
	 (equal environment (display-environment)))))

;;; The value of *MOVES* after the layout, or NIL before that.
(defvar *moves-before*)

(defun watch-moves ()
  (setf *marks-before* (counter-value *marks-set*))
  (setf *moves-before* (counter-value *moves*))
  (setf *moves-count-p* t))

(defun moved-p ()
  (not (or (null *moves-before*)
	   (= *moves-before* (counter-value *moves*)))))

;;; How many times UPDATE-ENTRY has been called.
(declaim (type fixnum *updates*))
(defvar *updates* 0)

;;; The layout of a window in which nothing has changed sets no sprawl.  The
;;; mark that this leaves can be gone at the end of the same layout.
(defun count-disturbances ()
  (+ *updates* *sprawls-set*))

;;; Return true if a zone that was asked for something during a check has moved
;;; others, has changed a sprawl, or has updated or closed a window.  An update
;;; can change a hierarchy in place.
(defun check-disturbed-p ()
  (or (moved-p)
      (/= *disturbances-before* (count-disturbances))
      (not (eq (hierarchy *checked-entry*) *checked-skeleton*))))

;;; False if whoever checks an update has modified the pixels in order to see
;;; which ones are painted.
(defvar *check-pixels-p* t)

;;; Signal an error if DAMAGE, which is not empty, leaves out a part of a zone
;;; below SKELETON that must be painted together with any difference.
(defun check-damage (skeleton damage)
  (loop for (hstart vstart hend vend) in (unknown-areas skeleton)
	do (loop for row from vstart below vend
		 do (loop for column from hstart below hend
			  do (unless (damaged-p column row damage)
			       (error "The pixel in row ~d and column ~d is not ~
				       painted, and nobody knows its color."
				      row column))))))

(defun check-pixels (entry skeleton)
  (let* ((shown (pixel-array entry))
	 (height (array-dimension shown 0))
	 (width (array-dimension shown 1))
	 (new (make-pixels height width))
	 (unknown-areas (unknown-areas skeleton)))
    (declare (type pixel-array shown new))
    (paint-visible-area (zone entry) new)
    ;; What is called for painting can change something.
    (unless (or (changed-p (zone entry)) (check-disturbed-p))
      (dotimes (index (array-total-size new))
	(unless (= (row-major-aref shown index) (row-major-aref new index))
	  (multiple-value-bind (row column) (floor index width)
	    (unless (damaged-p column row unknown-areas)
	      (error "The pixel in row ~d and column ~d of ~s should have been ~
		      painted." row column (zone entry)))))))))

;;; Lay out everything in ENTRY, for which nothing is marked.  Signal an error
;;; if that moves a zone.
(defun check-layout (entry skeleton width height)
  (check-nothing-due skeleton)
  (let ((places (places-of-children skeleton)))
    (call-without-vain-marks
     (lambda ()
       (layout-visible-zones (zone entry) width height)
       (check-places skeleton)
       (check-places-of-children places))
     skeleton)))

;;; Return true if every zone in ENTRY that must be asked answers as before.
;;; Asking a zone places its children.  If that gives a child another size and
;;; then the one from before, the child has to be laid out again.
(defun same-answers-p (entry skeleton width height)
  (and (call-without-vain-marks
	(lambda ()
	  (when (let ((*fractional-p* nil))
		  (ask-zones skeleton))
	    (layout-visible-zones (zone entry) width height)
	    t))
	skeleton)
       (not (changed-p (zone entry)))
       (equal (environment entry) (display-environment))))

;;; Signal an error if some zone in ENTRY does not lead to the right node.
(defun check-links (entry skeleton)
  (when (linked-p entry)
    (check-nodes skeleton (skeleton-life skeleton)))
  (check-no-other-nodes skeleton (zone entry) (linked-p entry)))

;;; Signal an error if SKELETON or the pixels of ENTRY are not what a complete
;;; update makes, although no zone is marked.  If there is no error, then
;;; this has changed nothing.
(defun check-entry (entry skeleton width height)
  (let ((zone (zone entry))
	(*marks-stay-p* t)
	(*life* nil))
    (check-layout entry skeleton width height)
    (with-entire-array (width height)
      (with-root (zone)
	(check-nothing-changed skeleton zone 0 0
			       (clim3:width zone) (clim3:height zone))))
    (unless (changed-p zone)
      (let ((new (visible-skeleton zone width height)))
	(check-same-nodes skeleton new)
	(when (eq (marks-complete-p entry) t)
	  (unless (find-zones-to-ask new)
	    (complain "The marks in ~s can not be believed." zone))
	  (check-asked-nodes skeleton new)))
      (when *check-pixels-p*
	(check-pixels entry skeleton)))
    t))

;;; How often an update has ended in each way, as a property list, if it was
;;; to be checked: :COMPARED, or the reason why that was not possible.
(defvar *check-counts* '())

;;; Call FUNCTION, which checks ENTRY, and return what it returns, or NIL if it
;;; proves nothing.
(defun call-checking (function entry)
  (let ((*checked-entry* entry)
	(*checked-skeleton* (hierarchy entry))
	(*disturbances-before* (count-disturbances))
	(*moves-before* nil)
	(*moves-count-p* nil))
    (watch-moves)
    (catch 'changed-meanwhile
      (funcall function))))

;;; Check what the last round of an update has left, and return one of the
;;; names in *CHECK-COUNTS*.  Neither the counters nor the next update can
;;; tell that this was called.
;;;
;;; The places are compared first, because a zone that is asked is laid out,
;;; and that would repair what the update has done wrong.  The rest can only
;;; be compared if every zone still gives the same answers.
(defun check-display (entry)
  (let* ((outcome :compared)
	 (port (port entry))
	 (clim3:*port* port)
	 (skeleton (hierarchy entry))
	 (counters (work-counters port))
	 (marks-complete-p (marks-complete-p entry))
	 (updates *updates*)
	 (finished-p nil))
    (destructuring-bind (height width) (array-dimensions (pixel-array entry))
      (setf (work-counters port) (copy-counters counters))
      (unwind-protect
	   (progn
	     ;; This comes first, because asking a zone can mark something.
	     (unless (or (null skeleton) (changed-p (zone entry)))
	       (check-links entry skeleton)
	       (check-asked-children skeleton))
	     (cond ((or (null skeleton)
			(not (zones-to-ask-known-p entry skeleton)))
		    (setf outcome :marks-not-believed))
		   ((not (call-checking
			  (lambda ()
			    (check-layout entry skeleton width height)
			    (and (same-answers-p entry skeleton width height)
				 (check-entry entry skeleton width height)))
			  entry))
		    (setf outcome :other-answers)))
	     (setf finished-p t))
	(setf (work-counters port) counters)
	;; An update from inside of the check knows better.
	(when (= updates *updates*)
	  (setf (marks-complete-p entry) marks-complete-p))
	;; The next update repairs what was wrong.
	(unless finished-p
	  (give-up-hierarchy entry))))
    outcome))

;;; Lay out the zone hierarchy of ENTRY, and paint and present what has
;;; changed since SKELETON was made.  Return the skeleton of what is on
;;; display then.
;;; If CHANGED-P is true, somebody has marked a zone since then, or the
;;; window has another size.
(defun update-everything (entry skeleton changed-p width height force)
  (let ((zone (zone entry)))
    (layout-visible-zones zone width height)
    (watch-moves)
    (call-looking-at-zones
     (lambda ()
       ;; When something is different, there is no need to compare before
       ;; the new skeleton has been made.
       (cond ((or (null skeleton)
		  changed-p
		  (not (null (doubtful-areas entry)))
		  (not (visible-hierarchy-unchanged-p
			skeleton zone 0 0
			(clim3:width zone) (clim3:height zone))))
	      (let ((new-skeleton (visible-skeleton zone width height)))
		(repaint-entry entry skeleton new-skeleton #'find-damage
			       width height force)
		new-skeleton))
	     (t
	      (when (and force (plusp width) (plusp height))
		(present (port entry) entry (pixel-array entry)))
	      skeleton))))))

;;; The same for a window whose marks can be believed: only make the nodes again
;;; that can be different.
(defun update-marked-zones (entry skeleton width height force)
  (let ((zone (zone entry)))
    (layout-visible-zones zone width height #'lay-out-changed-zones)
    (watch-moves)
    (call-looking-at-zones
     (lambda ()
       (let ((new-skeleton (visible-skeleton zone width height)))
	 (repaint-entry entry skeleton new-skeleton #'damage-of-round
			width height force)
	 new-skeleton)))))

;;; Return the skeleton that follows SKELETON, or SKELETON itself if nothing has
;;; changed.
(defun update-skeleton (entry skeleton environment width height force)
  (let* ((zone (zone entry))
	 (resized-p (not (equal (list height width)
				(array-dimensions (pixel-array entry)))))
	 ;; Layouts can mark zones, also when the zones are only asked.
	 (changed-p (or resized-p
			(and (changed-p zone)
			     (not (marked-late-p entry))))))
    (cond ((and (not resized-p)
		(nothing-changed-p entry skeleton environment))
	   (when (and force (plusp width) (plusp height))
	     (present (port entry) entry (pixel-array entry)))
	   skeleton)
	  ((not (null *round*))
	   (prog1 (update-marked-zones entry skeleton width height force)
	     (setf (marks-complete-p entry) (round-connected-p *round*))))
	  (t
	   (let ((new-skeleton (update-everything entry skeleton changed-p
						  width height force)))
	     ;; It would take time to find out again and again that there are
	     ;; zones that can not be known.
	     (unless (and (eq new-skeleton skeleton)
			  (null (marks-complete-p entry)))
	       (setf (marks-complete-p entry) :unknown))
	     new-skeleton)))))

;;; While something is scrolled, every visible zone moves in each update, and an
;;; application can show other zones each time.  Then it takes less time to make
;;; every node without looking at the old ones, and to write nothing into the
;;; zones.  A single such update does not count, because the next one is faster
;;; after it.

;;; A smaller number of nodes is not worth it.  A window full of lines of text
;;; has more than this.
(defparameter *many-nodes* 200)

;;; After so many updates the other way is tried again in any case.
(defparameter *updates-between-trials* 50)

(defun everything-changes-p (entry)
  (>= (complete-update-count entry) 2))

;;; A round has made NEW from OLD, which can be the same skeleton with other
;;; nodes in it.  The zones that are told about the pointer after a large round
;;; often cause a small one, so the largest round of an update counts.
(defun note-round (entry old new)
  (let ((count (if (null *round*)
		   0
		   (+ (length (round-replacements *round*))
		      (length (round-new-nodes *round*)))))
	(size (damage-size entry)))
    (unless (and (eq old new) (zerop count) (zerop size))
      (setf (largest-damage-size entry)
	    (max size (or (largest-damage-size entry) 0))))
    (when (and (> count *many-nodes*)
	       (> (* 2 count) (count-nodes new)))
      (setf (most-nodes-made-p entry) t))))

;;; Decide at the end of an update how the next one is made.  If nothing was
;;; painted, that says nothing about how much changes.
(defun note-how-much-changed (entry)
  (let ((size (largest-damage-size entry)))
    (cond ((null size)
	   nil)
	  ((everything-changes-p entry)
	   (incf (complete-update-count entry))
	   (when (or (< 0 (* 2 size) (complete-update-size entry))
		     (> (complete-update-count entry) *updates-between-trials*))
	     (setf (complete-update-count entry) 0)))
	  ((zerop size)
	   nil)
	  ((most-nodes-made-p entry)
	   (incf (complete-update-count entry))
	   (setf (complete-update-size entry) size))
	  (t
	   (setf (complete-update-count entry) 0)))))

;;; The zone of ENTRY can also be in the window of another entry since then.
(defun connected-p (entry)
  (not (null (member entry (zone-entries (port entry)) :test #'eq))))

;;; While nodes are made and painted, a zone that is asked for something can
;;; move any zone to another place, even to one that has been looked at already
;;; or to another window.  Then nobody can say which node each zone has to have.
;;; This does not happen in earnest, so nothing is repaired: the window is
;;; painted anew, and every other window starts over at its next update.
(defvar *disturbances* (make-counter))

;;; Return true if nothing that the current update of ENTRY has called has
;;; updated or closed the window, moved a zone, or left some nodes out.
(defun undisturbed-p (entry)
  (and (null (hierarchy entry))
       (connected-p entry)
       (not (moved-p))
       (or (null *round*)
	   (zerop (round-depth *round*)))))

;;; A definition can arrive from another thread at any time, so the count is
;;; read before anything is looked at.
(defun refresh-look (entry)
  (let ((count (clim3-paint:look-count)))
    (unless (= count (look-count entry))
      (give-up-hierarchy entry)
      (setf (look-count entry) count))))

;;; Have the window of ENTRY show its zone hierarchy as it is now.  If FORCE
;;; is true, present all of it.  Return true if something that zones look at
;;; has changed meanwhile without any zone being marked.
(defun update-entry-once (entry force)
  (let ((zone (zone entry))
	(clim3:*port* (port entry)))
    (multiple-value-bind (width height) (entry-size (port entry) entry)
      (let ((width (max 0 width))
	    (height (max 0 height)))
	(impose-window-size entry width height)
	(setf (damage-size entry) 0)
	;; Another port can count one more at any time.
	(let ((disturbance (counter-value *disturbances*)))
	  (unless (= (disturbance entry) disturbance)
	    (give-up-hierarchy entry)
	    (setf (disturbance entry) disturbance)))
	(refresh-look entry)
	;; If anything transfers control before the end, then some marks can
	;; be gone, and we must start over next time.
	(let* ((skeleton (shiftf (hierarchy entry) nil))
	       (*life* (if (null skeleton)
			   (make-life)
			   (skeleton-life skeleton)))
	       (environment nil)
	       (*round* nil)
	       (*moves-before* nil)
	       (*moves-count-p* nil)
	       (*below-unit-p* nil)
	       (new-skeleton nil)
	       (abandoned-p t))
	  (unwind-protect
	       (progn
		 (setf environment (display-environment))
		 (when (and (not (null skeleton))
			    (linked-p entry)
			    (not (everything-changes-p entry))
			    (equal environment (environment entry))
			    (zones-to-ask-known-p entry skeleton))
		   (setf *round* (make-round)))
		 (catch 'abandoned
		   (setf new-skeleton
			 (update-skeleton entry skeleton environment
					  width height force))
		   (setf abandoned-p nil)))
	    (unless (or (null new-skeleton) (undisturbed-p entry))
	      (take-nodes new-skeleton)
	      (setf new-skeleton nil))
	    (cond ((not (null *round*))
		   (if (null new-skeleton)
		       (give-up-round *round* skeleton)
		       (finish-round *round*)))
		  ((null new-skeleton)
		   (unless (null skeleton)
		     (take-nodes skeleton)))
		  ((not (eq new-skeleton skeleton))
		   (unless (everything-changes-p entry)
		     (give-nodes new-skeleton))
		   (when (and (linked-p entry) (not (null skeleton)))
		     (take-nodes skeleton))
		   (setf (linked-p entry) (not (everything-changes-p entry)))))
	    (when (or (moved-p)
		      (not (null (hierarchy entry)))
		      (not (connected-p entry)))
	      (count-up *disturbances*))
	    (when (null new-skeleton)
	      (setf (linked-p entry) nil)
	      (give-up-hierarchy entry)))
	  (setf (environment entry) environment)
	  (setf (hierarchy entry) new-skeleton)
	  (unless (null new-skeleton)
	    (note-round entry skeleton new-skeleton))
	  (setf (marked-late-p entry) (changed-p zone))
	  (or abandoned-p
	      (moved-p)
	      (not (equal environment (display-environment)))))))))

;;; The largest number of times that a window is updated in a row
;;; because zones react to where the pointer is by changing.
(defparameter *maximum-update-rounds* 4)

;;; The window system has closed the window of ENTRY, but its zone is still
;;; connected, so whoever was asked wants to keep it.  Open it again.  If that
;;; fails, then no update tries it again, but the zone can be disconnected and
;;; connected.
(defun reopen-entry (entry)
  (setf (gone-p entry) nil)
  (setf (attributes entry) '(nil nil))
  (realize-zone-entry (port entry) entry
		      (clim3:width (zone entry)) (clim3:height (zone entry)))
  (give-up-hierarchy entry)
  (forget-input entry))

;;; Somebody can keep an entry whose window is closed, or be collected late.
;;; That must not keep the pixels and what was on display as well.
(defun let-go-of-window (entry)
  (setf (pixel-array entry) (make-array '(0 0) :element-type '(unsigned-byte 32)))
  (give-up-hierarchy entry)
  (setf (environment entry) nil)
  (setf (motion-zones entry) '()))

;;; Make sure the window of ENTRY shows the current state of its zone
;;; hierarchy, and that the zones containing the pointer know about
;;; it.  The pixel array is presented if it had to be painted again or
;;; if FORCE is true.
(defun update-entry (entry &key force)
  (incf *updates*)
  ;; This can be called while a zone in some window is looked at, painted, or
  ;; checked.
  (let ((*damage-hstart* 0)
	(*damage-vstart* 0)
	(*damage-hend* most-positive-fixnum)
	(*damage-vend* most-positive-fixnum)
	(*cover* nil)
	(*fractional-p* nil)
	(*marks-stay-p* nil)
	(*moves-count-p* nil)
	(*moves-before* nil)
	(*marks-before* *marks-before*)
	(*round* nil)
	(*life* nil)
	(*below-unit-p* nil)
	(clim3-ext:*critical-sections* (1+ clim3-ext:*critical-sections*)))
    (unwind-protect (update-connected-entry entry force)
      ;; Whoever closes the window during the update can not know what the
      ;; update still keeps after that.
      (unless (connected-p entry)
	(let-go-of-window entry)))))

(defun update-connected-entry (entry force)
  (when (gone-p entry)
    (reopen-entry entry)
    ;; The zones that are told about it can disconnect the window.
    (unless (connected-p entry)
      (return-from update-connected-entry)))
  (refresh-attributes entry)
  (refresh-fonts entry)
  (setf (largest-damage-size entry) nil)
  (setf (most-nodes-made-p entry) nil)
  (loop with outcome = :marks-left
	repeat *maximum-update-rounds*
	do (refresh-text-measures entry)
	   (let* ((changed-p ; mallet:suppress needless-let* -- the order matters
		    (update-entry-once entry force))
		  ;; A zone that is told about the pointer typically changes
		  ;; the hierarchy, and that can move the zones again.
		  (refreshed-p (refresh-entry entry)))
	     (setf force nil)
	     ;; What the update itself calls can also change something.  A
	     ;; zone that does so each time must not keep us here, so the
	     ;; next update looks at what is marked after the last round.
	     (unless (connected-p entry)
	       (return))
	     (unless (or refreshed-p changed-p (changed-p (zone entry)))
	       (when clim3-ext:*check-noted-changes-p*
		 (setf outcome (check-display entry)))
	       (unless (changed-p (zone entry))
		 (loop-finish))))
	finally (note-how-much-changed entry)
		(when clim3-ext:*check-noted-changes-p*
		  (incf (getf *check-counts*
			      (if (changed-p (zone entry)) :marks-left outcome)
			      0)))))

;;; Return true if the window of ENTRY is one that the current thread
;;; handles: it belongs to it or to nobody.
(defun own-entry-p (entry)
  (let ((owner (owner entry)))
    (or (null owner) (eq owner (bt:current-thread)))))

;;; A thread updates its own windows.
(defun update-entries (port &key force)
  ;; Updating an entry can run code that disconnects a zone.
  (loop for entry in (copy-list (zone-entries port))
	do (when (and (own-entry-p entry)
		      (eq (entry-state entry) :live)
		      (member entry (zone-entries port) :test #'eq))
	     (if clim3-ext:*window-context*
		 (funcall clim3-ext:*window-context* (zone entry)
			  (lambda () (update-entry entry :force force)))
		 (update-entry entry :force force)))))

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

;;; Return the threads that run the event loop of PORT, the one that has
;;; done so for the longest time first.
(defun live-runners (port)
  (loop for (thread) in (runners port)
	when (bt:thread-alive-p thread)
	  collect thread))

;;; Return the thread that a window belongs to that the current thread
;;; connects to PORT, or :REFUSED.  It is the current thread if it runs the
;;; event loop of PORT.  Otherwise, the window has no owner while no thread
;;; runs the loop, and the next one that does adopts it; it belongs to the
;;; thread that runs the loop if there is one; and when there are several,
;;; it belongs to CANDIDATE, the thread of the current application, which
;;; must be one of them.  The lock of the mailbox is held.
(defun owner-for-new-window (port candidate)
  (let ((runners (live-runners port))
	(thread (bt:current-thread)))
    (cond ((member thread runners) thread)
	  ((null runners) nil)
	  ((null (rest runners)) (first runners))
	  ((member candidate runners) candidate)
	  (t :refused))))

;;; Give ENTRY its owner and put it into the list of PORT, in one step:
;;; from then on events can be for it, and whoever takes them is known.
;;; The window itself is made afterwards.  The thread of the application
;;; is asked for before the lock is taken.
;;;
;;; The baton does not replace the lock: a thread that waits for an event
;;; has given the baton, and it reads the entries and their owners, under
;;; this lock, to see which events are its own.
(defun add-zone-entry (port entry)
  (let ((candidate (funcall clim3-port:*application-thread-function*))
	(refused-p nil))
    (clim3-port:with-mailbox-locked ((clim3-ext:event-queue port))
      (let ((owner (owner-for-new-window port candidate)))
	(cond ((clim3-ext:destroyed-p port)
	       (setf refused-p :destroyed))
	      ((eq owner :refused)
	       (setf refused-p t))
	      (t
	       (setf (owner entry) owner)
	       (setf (entry-state entry) :provisional)
	       (setf (debtor entry) (bt:current-thread))
	       (push entry (zone-entries port))))))
    (when (eq refused-p :destroyed)
      (check-not-destroyed port))
    (when refused-p
      (error "Several threads run the event loop of ~s, and the thread ~
              that connects a window is not one of them, so the window ~
              would belong to none.  Connect it in the thread of its ~
              application."
	     port))))

;;; A thread that does not run the event loop can connect and disconnect
;;; a window while others do.
(defmethod clim3:connect :around ((zone clim3:zone) (port framebuffer-port))
  (call-with-baton (baton port) #'call-next-method))

;;; The entry that the current thread may disconnect although it belongs
;;; to a living thread: see DISCONNECT-ABANDONED.
(defvar *authorized-entry* nil)

;;; A window is disconnected by the thread that it belongs to, because
;;; that runs code of its application.  Another thread does it for a
;;; window whose thread has ended, when no thread runs the event loop at
;;; all, when the port is destroyed, and for the one window that the user
;;; has asked to close while its thread does not run the loop.  Return
;;; true if the current thread may disconnect ZONE.  Otherwise an error is
;;; signaled, with a restart that leaves it to the owner, after which this
;;; returns false.
(defun check-may-disconnect (port zone)
  (let* ((entry (find-zone-entry port zone))
	 (owner (if (null entry) nil (owner entry))))
    (cond ((or (null owner)
	       (eq owner (bt:current-thread))
	       (eq entry *authorized-entry*)
	       (clim3-ext:destroyed-p port)
	       (not (bt:thread-alive-p owner))
	       (null (live-runners port)))
	   t)
	  (t
	   (restart-case
	       (error "The thread ~s disconnects ~s, which is in a window ~
                       of the thread ~s.  Have that thread do it, for ~
                       instance with CALL-IN-APPLICATION."
		      (bt:current-thread) zone owner)
	     (continue ()
	       :report (lambda (stream)
			 (format stream "Leave it to the thread ~s, which ~
                                         does it when it has its turn."
				 owner))
	       (clim3-ext:post-event
		port (list :call entry
			   (lambda () (clim3:disconnect zone port))))
	       nil))))))

;;; Connecting and disconnecting a window.
;;;
;;; Each of the functions below that says "in one step" changes what it
;;; changes with the lock of the mailbox and without interrupts, so a
;;; thread is ended or leaves only between two of them.  The thread that
;;; has begun is noted in the entry as its debtor.  It finishes in its own
;;; cleanup forms, each of which is protected against the one before
;;; leaving.  An entry whose debtor is gone is finished by any thread that
;;; has the baton: see FINISH-ABANDONED-ENTRIES.

;;; With the lock.  Return true if ENTRY is still being connected to PORT:
;;; code that ran meanwhile has neither taken it away nor destroyed the
;;; port.
(defun connecting-p (port entry)
  (and (not (clim3-ext:destroyed-p port))
       (eq (entry-state entry) :provisional)
       (member entry (zone-entries port) :test #'eq)))

(defun check-connecting (port entry)
  (unless (clim3-port:with-mailbox-locked ((clim3-ext:event-queue port))
	    (connecting-p port entry))
    (check-not-destroyed port)
    (error "The window of ~s was taken away while it was being connected."
	   (zone entry))))

;;; In one step: the window of ENTRY exists and is like any other, if it is
;;; still being connected; return true then.  The threads that wait are
;;; woken, because input for it may have come.
(defun commit-zone-entry (port entry)
  (let ((mailbox (clim3-ext:event-queue port)))
    (when (clim3-port:with-mailbox-locked (mailbox)
	    (when (connecting-p port entry)
	      (setf (entry-state entry) :live)
	      (setf (debtor entry) nil)
	      t))
      (clim3-port:mailbox-wake mailbox)
      t)))

;;; In one step: ENTRY is out of the list of PORT.
(defun remove-zone-entry (port entry)
  (clim3-port:with-mailbox-locked ((clim3-ext:event-queue port))
    (setf (zone-entries port) (remove entry (zone-entries port)))
    (setf (debtor entry) nil)))

;;; In one step: the current thread has left the entry unfinished.
(defun abandon-zone-entry (port entry)
  (clim3-port:with-mailbox-locked ((clim3-ext:event-queue port))
    (when (eq (debtor entry) (bt:current-thread))
      (setf (debtor entry) nil))))

;;; Make the window of ENTRY and note that it exists, or destroy it and
;;; note that it is gone.  The thread can not be interrupted between the
;;; effect and the note, so the window is neither made twice nor left over.
(defun realize-noted (port entry width height)
  (clim3-runtime:without-leaving
    (realize-zone-entry port entry width height)
    (setf (realized-p entry) t)))

;;; If the window system signals an error instead of destroying the
;;; window, the entry is a debt of the port, whether it stays in the list
;;; of the port or not.  Nothing tries again before the port is destroyed:
;;; see DESTROY-LEFT-WINDOWS.  A backend destroys what is left of a window
;;; that was destroyed in part.
(defun destroy-noted (port entry)
  (clim3-runtime:without-leaving
    (when (and (realized-p entry)
	       (not (member entry (undestroyed port) :test #'eq)))
      (let ((done-p nil))
	(unwind-protect
	     (progn
	       (destroy-zone-entry port entry)
	       (setf (realized-p entry) nil)
	       (setf done-p t))
	  (unless done-p
	    (clim3-port:with-mailbox-locked ((clim3-ext:event-queue port))
	      (push entry (undestroyed port)))))))))

;;; Try once more to destroy each window that the window system could not
;;; destroy.  If it signals again, say so and go on: the port is going.
;;; An entry stays a debt of the port until its window is destroyed or
;;; that has been said, so if this is left, the next call goes on with
;;; what is not finished.
(defun destroy-left-windows (port)
  (let ((mailbox (clim3-ext:event-queue port)))
    (loop for entry = (clim3-port:with-mailbox-locked (mailbox)
			(first (undestroyed port)))
	  until (null entry)
	  do (handler-case
		 (progn
		   (destroy-zone-entry port entry)
		   (setf (realized-p entry) nil))
	       (error (condition)
		 (handler-case
		     (format *error-output*
			     "~&The window of ~s could not be destroyed: ~a~%"
			     (zone entry) condition)
		   (error () nil))))
	     (clim3-port:with-mailbox-locked (mailbox)
	       (setf (undestroyed port)
		     (remove entry (undestroyed port) :test #'eq))))))

;;; Return true if no other entry of PORT has the zone of ENTRY.  Code that
;;; ran while the zone was being connected can have disconnected it and
;;; connected it again.
(defun only-entry-of-its-zone-p (port entry)
  (notany (lambda (other)
	    (and (not (eq other entry))
		 (eq (zone other) (zone entry))))
	  (zone-entries port)))

;;; Undo what CONNECT has done for ENTRY, which never became a window like
;;; any other.  If this is left, the entry stays without a debtor.
(defun roll-back-zone-entry (port entry)
  (let ((finished-p nil))
    (unwind-protect
	 (unwind-protect
	      (destroy-noted port entry)
	   (unwind-protect
		(when (and (eq (clim3-ext:parent (zone entry)) port)
			   (only-entry-of-its-zone-p port entry))
		  (setf (clim3-ext:parent (zone entry)) nil))
	     (remove-zone-entry port entry)
	     (setf finished-p t)))
      (unless finished-p
	(abandon-zone-entry port entry)))))

;;; A request to close a window.
;;;
;;; When the thread of a window takes a request to close it, the request
;;; stays in the mailbox and is noted in the entry, with the lock: it is
;;; reserved.  Then the thread signals CLOSE-REQUESTED.  While a handler
;;; runs, no thread takes a request to close that window, also not the
;;; thread itself in an event loop that the handler runs; its other events
;;; are handled as always.  The request is settled, and is out of the
;;; mailbox, when the thread disconnects the window, or else when the
;;; thread is done with the event, in HANDLE-NEXT-EVENT: a handler has
;;; refused with CONTINUE, or control has left anywhere between the taking
;;; of the request and the disconnecting of the window, by a transfer of
;;; control or because the thread is being ended, which all count as a
;;; refusal.  The requests to close the window that arrive while a handler
;;; runs are part of the one that is being decided; one that arrives later
;;; is a new request.

;;; In one step: the handlers of the current thread are being asked about
;;; ENTRY.  Until END-DECIDING no thread is asked about it, neither for a
;;; request in the mailbox nor because its connection is lost.
(defun begin-deciding (port entry)
  (clim3-port:with-mailbox-locked ((clim3-ext:event-queue port))
    (setf (asked entry) (bt:current-thread))))

;;; While the current thread takes an event in HANDLE-NEXT-EVENT, a list
;;; of the port and the entries whose request to close the thread has
;;; reserved there; else NIL, so also for whatever code runs between the
;;; taking and the end of the handler, on this port or another.
(defvar *close-frame* nil)

;;; The caller holds the lock.
(defun close-of-entry-p (port entry event)
  (and (close-event-p event)
       (eq (event-entry port event) entry)))

(defun forget-reservation (port entry)
  (let ((event (reserved-close entry)))
    (unless (null event)
      (clim3-port:delete-records-if
       (clim3-ext:event-queue port)
       (lambda (other) (eq other event)))
      (setf (reserved-close entry) nil)
      (setf (decider entry) nil))))

;;; With the lock: EVENT is put to the current thread, which is in
;;; HANDLE-NEXT-EVENT.
(defun reserve-close (entry event)
  (setf (reserved-close entry) event)
  (setf (decider entry) (bt:current-thread))
  (push entry (rest *close-frame*)))

;;; In one step: the request that was put to the current thread for ENTRY
;;; is settled.
(defun settle-close (port entry)
  (clim3-port:with-mailbox-locked ((clim3-ext:event-queue port))
    (when (eq (decider entry) (bt:current-thread))
      (forget-reservation port entry))))

;;; In one step: the handlers of the current thread have been asked about
;;; ENTRY.  The requests to close it that have arrived meanwhile are part
;;; of the one that was decided.
(defun end-deciding (port entry)
  (clim3-port:with-mailbox-locked ((clim3-ext:event-queue port))
    (let ((reserved (reserved-close entry)))
      (clim3-port:delete-records-if
       (clim3-ext:event-queue port)
       (lambda (event)
	 (and (not (eq event reserved))
	      (close-of-entry-p port entry event)))))
    (setf (asked entry) nil)))

;;; Call FUNCTION, which asks the handlers of the current thread whether
;;; the window of ENTRY is to be closed.
(defun call-deciding (port entry function)
  (clim3-runtime:without-leaving
    (unwind-protect
	 (progn
	   (begin-deciding port entry)
	   (clim3-runtime:with-leaving-allowed
	     (funcall function)))
      (end-deciding port entry))))

;;; In one step: ENTRY is being disconnected by the current thread, and is
;;; out of the list of PORT, so no event is dispatched to it any more.
;;; Its events are out of the mailbox, and with them a request to close it.
(defun begin-close (port entry)
  (clim3-port:with-mailbox-locked ((clim3-ext:event-queue port))
    (setf (entry-state entry) :closing)
    (setf (debtor entry) (bt:current-thread))
    (setf (close-wanted-p entry) nil)
    (forget-reservation port entry)
    (clim3-port:delete-records-if
     (clim3-ext:event-queue port)
     (lambda (event)
       (eq (event-entry port event) entry)))
    (setf (zone-entries port) (remove entry (zone-entries port)))))

;;; In one step: nothing of ENTRY is left.
(defun end-close (port entry)
  (clim3-port:with-mailbox-locked ((clim3-ext:event-queue port))
    (setf (zone-entries port) (remove entry (zone-entries port)))
    (setf (debtor entry) nil)))

;;; The entry that the primary method of DISCONNECT is called for.
(defvar *detached-entry* nil)

;;; Disconnect ENTRY.  It is out of the list, its window is destroyed and
;;; its zone has no parent before any code of a client runs, and none of
;;; that can be interrupted.  CONTINUATION then tells the zones, which
;;; runs code of clients and can be left; the pixels of the window and what
;;; was on display are let go of also then.
(defun close-zone-entry (port entry continuation)
  (let ((begun-p nil))
    (clim3-runtime:without-leaving
      (unwind-protect
	   (progn
	     ;; The event of a timer whose zone has gone to another window
	     ;; goes with the zone, not with this window.
	     (retarget-firings port)
	     (begin-close port entry)
	     (setf begun-p t)
	     (unwind-protect
		  (destroy-noted port entry)
	       (setf (clim3-ext:parent (zone entry)) nil))
	     (clim3-runtime:with-leaving-allowed
	       (transition :detached)
	       (let ((*detached-entry* entry))
		 (funcall continuation))))
	(when begun-p
	  (unwind-protect
	       (destroy-noted port entry)
	    (end-close port entry)
	    (let-go-of-window entry)))))))

(defmethod clim3:disconnect :around ((zone clim3:zone) (port framebuffer-port))
  (call-with-baton (baton port)
		   (lambda ()
		     (let ((entry (find-zone-entry port zone)))
		       (cond ((null entry)
			      zone)
			     ((check-may-disconnect port zone)
			      (close-zone-entry port entry #'call-next-method)
			      zone)
			     (t
			      zone))))))

(defmethod clim3:connect ((zone clim3:zone) (port framebuffer-port))
  (unless (null (clim3-ext:parent zone))
    (error "The zone ~s already has a parent." zone))
  (check-not-destroyed port)
  (let ((entry (make-zone-entry port zone))
	(clim3:*port* port)
	(committed-p nil)
	(width 0)
	(height 0))
    (clim3-runtime:without-leaving
      (unwind-protect
	   (progn
	     ;; The entry must exist when we set the parent of the zone,
	     ;; because that is when the motion zones look for it.
	     (add-zone-entry port entry)
	     (clim3-runtime:with-leaving-allowed
	       (transition :published)
	       (setf (clim3-ext:parent zone) port)
	       (setf (values width height) (initial-window-size zone)))
	     ;; What ran since the entry was published can have taken it away
	     ;; again, or destroyed the port.
	     (check-connecting port entry)
	     (realize-noted port entry width height)
	     (clim3-runtime:with-leaving-allowed
	       (transition :realized))
	     (if (commit-zone-entry port entry)
		 (setf committed-p t)
		 (check-connecting port entry)))
	;; Also when the entry is not in the list any more: what the window
	;; system has for it goes, and the zone has no parent.
	(when (and (not committed-p)
		   (or (member entry (zone-entries port) :test #'eq)
		       (realized-p entry)
		       (eq (clim3-ext:parent zone) port)))
	  (roll-back-zone-entry port entry))))
    (when (window-size-p (width entry) (height entry)
			 (window-scale entry) width height)
      (fit-window-to-zone entry))
    ;; The thread that the window belongs to updates it.
    (if (own-entry-p entry)
	(update-entry entry :force t)
	(clim3-ext:post-event port (list :expose entry)))
    zone))

(defmethod clim3:disconnect ((zone clim3:zone) (port framebuffer-port))
  (let ((entry *detached-entry*))
    (unless (or (null entry) (not (eq (zone entry) zone)))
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
	      ;; CLOSE-ZONE-ENTRY lets go of the window afterwards.
	      (clim3-ext:note-disconnected zone port)))))))
  zone)

;;; The handlers of CLOSE-REQUESTED have returned.  One of them may have
;;; disconnected the zone of ENTRY, or have run an event loop in which that
;;; happened, and the zone may be connected again since.
(defun still-to-close-p (port entry)
  (and (member entry (zone-entries port) :test #'eq)
       (own-entry-p entry)))

;;; The backend calls this function when the user asks for the window
;;; of ENTRY to be closed.
(defun handle-close-request (entry &optional (condition 'clim3:close-requested))
  (let ((zone (zone entry))
	(port (port entry)))
    (with-simple-restart (continue "Go on, and leave ~s connected." zone)
      (call-deciding port entry
		     (lambda ()
		       (signal condition :zone zone :port port)))
      (transition :decided)
      (when (still-to-close-p port entry)
	(clim3:disconnect zone port))
      (abort))))

;;; Close the connection to the display server, if there is one.  No zone
;;; is connected to PORT any more.
(defgeneric close-port (port))

(defmethod close-port ((port framebuffer-port))
  nil)

;;; Disconnecting a zone runs client code, which can transfer control.
;;; An entry that is still in the list afterwards is taken out, so that
;;; this ends.
(defun disconnect-every-zone (port)
  (unless (null (zone-entries port))
    (let ((entry (first (zone-entries port))))
      (unwind-protect
	   (unwind-protect
		(clim3:disconnect (zone entry) port)
	     ;; DISCONNECT was left before it took the window out.
	     (when (member entry (zone-entries port) :test #'eq)
	       (roll-back-zone-entry port entry)))
	(disconnect-every-zone port)))))

;;; Destroying a port has three stages.  First, in one step, the port is
;;; marked: nothing new is begun on it, nothing is put into its mailbox,
;;; and the threads that wait for an event or for the baton look again.
;;; Then the thread that marked it takes the baton like any other and
;;; takes everything out: the windows, of whichever thread, and what is
;;; left in the mailbox.  Last, in one step, the port is done.  The baton
;;; is never closed: a thread that waits for it, or comes later, takes it
;;; and finds that there is nothing for it to do.

;;; The ports that the current thread is destroying, from the mark on.
(defvar *draining-ports* '())

;;; In one step: PORT is marked as being destroyed by the current thread.
;;; Return false if there is nothing to do: the port is done, another
;;; thread that lives is at it, or the current thread is, further out.  A
;;; thread that finds the port left half destroyed goes on with it.
(defun begin-destruction (port)
  (let ((mailbox (clim3-ext:event-queue port))
	(thread (bt:current-thread)))
    (clim3-port:with-mailbox-locked (mailbox)
      (let ((destroyer (destroyer port)))
	(cond ((eq (destroy-stage port) :done)
	       nil)
	      ((member port *draining-ports* :test #'eq)
	       nil)
	      ((and (not (null destroyer))
		    (not (eq destroyer thread))
		    (bt:thread-alive-p destroyer))
	       nil)
	      (t
	       (setf (clim3-ext:destroyed-p port) t)
	       (setf (destroy-stage port) :draining)
	       (setf (destroyer port) thread)
	       (clim3-port:close-mailbox mailbox)
	       (wake-row (baton port))
	       t))))))

;;; In one step: the current thread, which has marked PORT, is at it no
;;; more.  If the port is not done, whoever calls next goes on with it.
(defun leave-destruction (port)
  (clim3-port:with-mailbox-locked ((clim3-ext:event-queue port))
    (when (eq (destroyer port) (bt:current-thread))
      (setf (destroyer port) nil))))

;;; Return true if it is still the current thread that destroys PORT.
(defun destroyer-p (port)
  (clim3-port:with-mailbox-locked ((clim3-ext:event-queue port))
    (and (eq (destroy-stage port) :draining)
	 (eq (destroyer port) (bt:current-thread)))))

;;; In one step: nothing of PORT is left.
(defun end-destruction (port)
  (let ((mailbox (clim3-ext:event-queue port)))
    (clim3-port:with-mailbox-locked (mailbox)
      (setf (destroy-stage port) :done)
      (setf (destroyer port) nil)
      (clim3-port:wake-waiters mailbox)
      (wake-row (baton port)))))

(defun tear-down (port)
  (clim3-runtime:without-leaving
    (when (begin-destruction port)
      (unwind-protect
	   (clim3-runtime:with-leaving-allowed
	     (let ((*draining-ports* (cons port *draining-ports*)))
	       (transition :destroying)
	       (handler-bind
		   ((waits-already
		      (lambda (condition)
			(declare (ignore condition))
			;; The thread stands in the row of this port.  The
			;; port is marked by now.
			(unless (holds-baton-p (baton port))
			  (signal-waits-already
			   "  The port ~s is marked as destroyed.  It is ~
                            destroyed when a thread runs its event loop ~
                            again or DESTROY-PORT is called again."
			   port)))))
		 (call-with-baton
		  (baton port)
		  (lambda ()
		    (when (destroyer-p port)
		      (clim3-runtime:without-leaving
			(unwind-protect
			     (clim3-runtime:with-leaving-allowed
			       (disconnect-every-zone port)
			       (transition :drained))
			  (clim3-port:mailbox-clear (clim3-ext:event-queue port))
			  ;; The port is done when no window is left that the
			  ;; window system could not destroy.  The connection
			  ;; is closed and that is noted, or neither.
			  (destroy-left-windows port)
			  (close-port port)
			  (end-destruction port)))))
		  ;; If the thread leaves with the port not done, it is at it
		  ;; no more before it gives the baton, so that whoever has
		  ;; the baton next goes on instead of finding it busy.
		  (lambda ()
		    (leave-destruction port))))))
	(leave-destruction port))))
  (eq (destroy-stage port) :done))

;;; Return true if the current thread destroys PORT itself: it has the
;;; baton, whether it runs the event loop or not; or it counts as a thread
;;; that runs the loop, in which case it takes the baton, for instance from
;;; the debugger; or no thread runs the loop; or the port is marked
;;; already.
(defun destroys-itself-p (port)
  (or (clim3-ext:destroyed-p port)
      (holds-baton-p (baton port))
      (clim3-port:with-mailbox-locked ((clim3-ext:event-queue port))
	(or (not (null (assoc (bt:current-thread) (runners port) :test #'eq)))
	    (null (live-runners port))))))

;;; A thread that does not destroy the port itself asks the threads that
;;; run the loop: the request is for none of them in particular, so
;;; whichever looks first takes it, and it does not go with a thread that
;;; leaves.
(defmethod clim3:destroy-port ((port framebuffer-port))
  (cond ((eq (destroy-stage port) :done)
	 t)
	((destroys-itself-p port)
	 (tear-down port))
	(t
	 (clim3-port:mailbox-push (clim3-ext:event-queue port)
				  (list :destroy nil))
	 nil)))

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
