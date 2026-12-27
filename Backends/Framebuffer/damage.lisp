(cl:in-package #:clim3-framebuffer)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; A skeleton of the visible zone hierarchy.
;;;
;;; We build a skeletal version of the visible zone hierarchy each
;;; time we paint, so that it can be compared to the hierarchy the
;;; next time around the event loop in order to determine whether we
;;; need to paint anything at all, and which part of the window.

(defstruct (skeleton (:copier nil))
  zone
  hpos vpos width height scale child-scale
  appearance
  kind
  ;; True if the parent may paint the zone after its siblings because it is
  ;; thinner than a pixel.
  thin-p
  ;; NIL if no pixel belongs to the zone.  Otherwise, a list of the
  ;; clipping region, the origin, the scale, and the exact clipping region
  ;; for the time that the zone is painted.
  place
  ;; From top to bottom.
  (children '())
  ;; The node that this one became a child of most recently.  During a round
  ;; that makes another node for the same zone, it is that one.  Afterwards it
  ;; is NIL in each node that is not on display any more: such a node can be in
  ;; an old generation, and then the garbage collector would keep whatever it
  ;; leads to, and what that leads to, and so on.
  (parent nil)
  ;; The arguments that MAP-OVER-VISIBLE-CHILDREN had after the zone, and
  ;; the value of *FRACTIONAL-P*, or NIL if that is the entire zone, as it is
  ;; for most of them, and false.
  area
  ;; True if the zone must be asked each time whether it has changed.
  ;; FIND-ZONES-TO-ASK sets this and the next one.
  (asked-p nil)
  ;; Those of CHILDREN that are such zones or contain one.
  (asked-children '())
  ;; The value of *LIFE* when the skeleton was made.
  (life nil :read-only t))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; From a zone to its node.
;;;
;;; The NODE of a zone that is visible is its place in the skeleton of the
;;; window as it was at the end of the last round of updating.  A zone can
;;; have the node of another window that it was in before, so a node is only
;;; believed if it has the LIFE of the skeleton in question.

;;; An object that every node of the skeleton of a window has, until that
;;; window gets a skeleton that was not made from the one before.  It is NIL
;;; when a skeleton is made that is not for a window.
(defvar *life* nil)

(defun make-life ()
  (list nil))

;;; Return true if SKELETON is on display.  This is asked after the zones of
;;; the new nodes have got them, and the zone of a node that is not on display
;;; any more has lost its node before the children of that node are looked at.
;;; So the parent answers for everything above it.
(defun alive-p (skeleton)
  (flet ((has-it-p (skeleton)
	   (eq (node (skeleton-zone skeleton)) skeleton)))
    (let ((parent (skeleton-parent skeleton)))
      (and (or (not (has-marks-p (skeleton-zone skeleton)))
	       (has-it-p skeleton))
	   (cond ((null parent)
		  t)
		 ((has-marks-p (skeleton-zone parent))
		  (has-it-p parent))
		 (t
		  ;; Such a zone can not tell.
		  (alive-p parent)))))))

(defun replaced-p (skeleton)
  (let ((parent (skeleton-parent skeleton)))
    (and (not (null parent))
	 (eq (skeleton-zone parent) (skeleton-zone skeleton)))))

(defun adopt-children (skeleton)
  (dolist (child (skeleton-children skeleton) skeleton)
    (unless (eq (skeleton-parent child) skeleton)
      (setf (skeleton-parent child) skeleton))))

(defun give-node (skeleton)
  (let ((zone (skeleton-zone skeleton)))
    (when (has-marks-p zone)
      (setf (node zone) skeleton))))

(defun give-nodes (skeleton)
  (give-node skeleton)
  (adopt-children skeleton)
  (mapc #'give-nodes (skeleton-children skeleton)))

(defun count-nodes (skeleton)
  (1+ (loop for child in (skeleton-children skeleton)
	    sum (count-nodes child))))

;;; Return the node that ZONE has in the skeleton with the life LIFE, or NIL.
(defun current-node (zone life)
  (when (has-marks-p zone)
    (let ((node (node zone)))
      (when (and (not (null node))
		 (eq (skeleton-life node) life))
	node))))

;;; Each zone in SKELETON that has got no other node is not visible any
;;; more.
(defun take-nodes (skeleton)
  (let ((zone (skeleton-zone skeleton)))
    (when (and (has-marks-p zone)
	       (eq (node zone) skeleton))
      (setf (node zone) nil)))
  (mapc #'take-nodes (skeleton-children skeleton)))

;;; Signal an error if some zone in SKELETON does not lead to its node.
(defun check-nodes (skeleton life)
  (let ((zone (skeleton-zone skeleton)))
    (unless (and (eq (skeleton-life skeleton) life)
		 (or (not (has-marks-p zone))
		     (eq (current-node zone life) skeleton)))
      (error "The zone ~s does not lead to its node." zone)))
  (dolist (child (skeleton-children skeleton))
    (check-nodes child life)))

;;; Signal an error if some zone in ZONE leads to a node that has the life of
;;; SKELETON and is not in it, or, if LINKED-P is false, to any such node.
(defun check-no-other-nodes (skeleton zone linked-p)
  (let ((nodes (make-hash-table :test #'eq)))
    (labels ((note (skeleton)
	       (setf (gethash skeleton nodes) t)
	       (mapc #'note (skeleton-children skeleton)))
	     (check (zone)
	       (let ((node (current-node zone (skeleton-life skeleton))))
		 (unless (or (null node) (gethash node nodes))
		   (error "The zone ~s leads to a node that is not on display."
			  zone)))
	       (clim3-ext:map-over-children #'check zone)))
      (when linked-p
	(note skeleton))
      (check zone))))

(defun current-place ()
  (list *hstart* *vstart* *hend* *vend*
	*hpos* *vpos* clim3-ext:*scale*
	*exact-hstart* *exact-vstart* *exact-hend* *exact-vend*))

(defun same-as-current-place-p (place)
  (flet ((next-is (value)
	   (eql (pop place) value)))
    (declare (inline next-is))
    (and (not (null place))
	 (next-is *hstart*) (next-is *vstart*)
	 (next-is *hend*) (next-is *vend*)
	 (next-is *hpos*) (next-is *vpos*)
	 (next-is clim3-ext:*scale*)
	 (next-is *exact-hstart*) (next-is *exact-vstart*)
	 (next-is *exact-hend*) (next-is *exact-vend*))))

(defmacro with-place ((place) &body body)
  `(destructuring-bind (*hstart* *vstart* *hend* *vend*
			*hpos* *vpos* clim3-ext:*scale*
			*exact-hstart* *exact-vstart* *exact-hend* *exact-vend*)
       ,place
     ,@body))

;;; Everything that a zone is asked is asked in the environment that it is
;;; painted in, if it is painted.
(defun call-in-place-of (skeleton function)
  (if (null (skeleton-place skeleton))
      (funcall function)
      (with-place ((skeleton-place skeleton))
	(funcall function))))

(defmacro in-place-of ((skeleton) &body body)
  (let ((function (gensym)))
    `(flet ((,function () ,@body))
       (declare (dynamic-extent #',function))
       (call-in-place-of ,skeleton #',function))))

(defun painted-area (skeleton)
  (subseq (skeleton-place skeleton) 0 4))

;;; True if some zone around the current one has an edge between pixels.
(defvar *fractional-p* nil)

;;; An area without the center of a pixel can get a pixel that is partially
;;; outside, and a zone next to the area can be visible there.  Return the
;;; number of units that such a zone can be away.
(defun visible-margin (scale)
  (if *fractional-p*
      (1+ (values (ceiling 2 scale)))
      0))

;;; Call FUNCTION with each child of ZONE that is at least partially
;;; inside the area given by HMIN, VMIN, HMAX, and VMAX, and with the
;;; part of that area that is inside the child, expressed in the
;;; coordinate system of the child.  The children are traversed from
;;; top to bottom.
(defun map-over-visible-children (function zone hmin vmin hmax vmax)
  (call-for-visible-children function zone hmin vmin hmax vmax
			     #'clim3-ext:map-over-children-top-to-bottom))

;;; The same, but MAP-OVER, which is called with a function and with ZONE, says
;;; which children are considered.
(defun call-for-visible-children (function zone hmin vmin hmax vmax map-over)
  (let* ((factor (clim3-ext:child-scale zone))
	 (scale (* (clim3-ext:scale zone) factor))
	 (*fractional-p* (or *fractional-p* (not (integerp scale))))
	 (margin (visible-margin scale)))
    (unless (= factor 1)
      (setf hmin (floor hmin factor)
	    vmin (floor vmin factor)
	    hmax (ceiling hmax factor)
	    vmax (ceiling vmax factor)))
    (funcall
     map-over
     (lambda (child)
       (let ((chpos (clim3:hpos child))
	     (cvpos (clim3:vpos child))
	     (cwidth (clim3:width child))
	     (cheight (clim3:height child)))
	 (when (and (< chpos (+ hmax margin))
		    (< cvpos (+ vmax margin))
		    (> (+ chpos cwidth) (- hmin margin))
		    (> (+ cvpos cheight) (- vmin margin)))
	   (funcall function child
		    (max 0 (- hmin chpos))
		    (max 0 (- vmin cvpos))
		    (min cwidth (- hmax chpos))
		    (min cheight (- vmax cvpos))))))
     zone)))

;;; The visible zones that were marked after they had been laid out.
(defvar *late-zones*)

;;; This is called before ZONE is looked at, so that it is marked again if
;;; anything changes from then on.
(defun start-looking-at (zone placed-p)
  (when (has-marks-p zone)
    (when (marked-p zone +new-zone+)
      (when (and placed-p (marked-p zone +layout-needed+))
	(push zone *late-zones*))
      (unmark zone +look-changed+))
    (forget-listed-children zone)))

;;; True while a skeleton is made that no window is going to have.
(defvar *marks-stay-p* nil)

;;; The same, but return the listed children, which must be looked at next.
(defun start-building (zone placed-p)
  (cond ((or *marks-stay-p* (not (has-marks-p zone)))
	 '())
	(t
	 (when (marked-p zone +new-zone+)
	   (when (and placed-p (marked-p zone +layout-needed+))
	     (push zone *late-zones*))
	   (unmark zone +look-changed+))
	 (take-listed-children zone))))

;;; Call FUNCTION, which looks at every visible zone, and return what it
;;; returns.
(defun call-looking-at-zones (function)
  (let ((*late-zones* '()))
    (multiple-value-prog1 (funcall function)
      ;; A zone can have got a class without marks since then.
      (loop for zone in *late-zones*
	    do (when (has-marks-p zone)
		 (mark zone +layout-needed+))))))

(defun leads-to-asking-p (skeleton)
  (or (skeleton-asked-p skeleton)
      (not (null (skeleton-asked-children skeleton)))
      (eq (skeleton-kind skeleton) :unknown)))

(defun collect-asked-children (skeleton)
  (let ((asked-children (remove-if-not #'leads-to-asking-p
				       (skeleton-children skeleton))))
    (unless (and (null asked-children)
		 (null (skeleton-asked-children skeleton)))
      (setf (skeleton-asked-children skeleton) asked-children))))

;;; Return true if ZONE must be asked each time whether it has changed, and as a
;;; second value false if some child of it can not tell it about a change.
(defun find-whether-asked (zone)
  (multiple-value-bind (noted-p connected-p)
      (if (typep zone 'clim3-ext:compound-mixin)
	  (children-noted-p zone)
	  (values t t))
    (values (not (and noted-p (clim3-ext:changes-noted-p zone)))
	    connected-p)))

;;; Find out whether the zone of SKELETON must be asked each time whether it
;;; has changed, and which of its children lead to such a zone.  This has been
;;; done for the children.  A child of a kind that nobody knows also counts,
;;; because it is painted together with a difference elsewhere.
;;;
;;; Return false if the zone, or a child of it, has a change that its parent
;;; does not hear about.
;;;
;;; Most nodes already have the right answer.  They are not written to,
;;; because the garbage collector looks at everything that was modified.
(defun examine-node (skeleton)
  (count-work counters-zones-examined)
  (let ((zone (skeleton-zone skeleton)))
    (multiple-value-bind (asked-p connected-p) (find-whether-asked zone)
      (unless (eq asked-p (skeleton-asked-p skeleton))
	(setf (skeleton-asked-p skeleton) asked-p))
      (collect-asked-children skeleton)
      (and connected-p (has-marks-p zone)))))

;;; Do this for every node in SKELETON.  Return false if a window without
;;; marks can have changed.  This takes a while, so it is not done before the
;;; next update needs it.
(defun find-zones-to-ask (skeleton)
  (and (every #'find-zones-to-ask (skeleton-children skeleton))
       (examine-node skeleton)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Making a skeleton.
;;;
;;; When the marks of a window can be believed, then a node of the skeleton
;;; before is kept if its zone has the same place, is not marked, and need not
;;; be asked.  Below such a zone, only the children that are listed or that
;;; lead to a zone to ask are looked at.
;;;
;;; When a child of a kept node gets another node, then the element in the
;;; list of children is replaced, and the difference is noted at once, because
;;; the old skeleton is not there any more for being compared.  But a zone that
;;; paints something around its children is painted entirely when one of them
;;; is different.  Its node is copied, so that this is seen further up.

(defstruct (update-round (:copier nil) (:conc-name round-)
			 (:constructor make-round ()))
  ;; Pairs of an old node and the new one for the same zone.
  (replacements '())
  ;; The new nodes for zones that had none.
  (new-nodes '())
  ;; How many zones are being looked at.  If this is not 0 at the end, then
  ;; something has transferred control out of the middle, and nobody knows what
  ;; is missing, even if a zone further up has caught that.
  (depth 0 :type fixnum)
  (damage '())
  ;; What is different, as pairs of nodes.
  (reports '())
  (difference-p nil)
  ;; False if some new node is for a zone whose parent does not hear about its
  ;; changes.
  (connected-p t))

;;; The UPDATE-ROUND while nodes are kept, or NIL if every node is made again.
(defvar *round* nil)

;;; True if some zone around the current one paints something itself.
(defvar *below-unit-p* nil)

(defun note-examined (skeleton)
  (unless (examine-node skeleton)
    (setf (round-connected-p *round*) nil)))

;;; A zone that had no node gets SKELETON at once.  The others keep the old one
;;; until the end of the round.
(defun note-new-node (skeleton old)
  (unless (null *round*)
    (adopt-children skeleton)
    (note-examined skeleton)
    (cond ((null old)
	   (push skeleton (round-new-nodes *round*))
	   (give-node skeleton))
	  (t
	   (setf (skeleton-parent old) skeleton)
	   (push (cons old skeleton) (round-replacements *round*)))))
  skeleton)

(defun current-area (zone hmin vmin hmax vmax)
  (if (and (not *fractional-p*)
	   (eql hmin 0) (eql vmin 0)
	   (eql hmax (clim3:width zone)) (eql vmax (clim3:height zone)))
      nil
      (list hmin vmin hmax vmax *fractional-p*)))

(defun make-node (zone children placed-p thin-p area)
  (count-work counters-nodes-built)
  (make-skeleton
   :zone zone
   :hpos (clim3:hpos zone)
   :vpos (clim3:vpos zone)
   :width (clim3:width zone)
   :height (clim3:height zone)
   :scale (clim3-ext:scale zone)
   :child-scale (clim3-ext:child-scale zone)
   :appearance (clim3-ext:appearance zone)
   :kind (clim3-paint:zone-kind zone)
   :thin-p thin-p
   :place (if placed-p (current-place) nil)
   :children children
   :area area
   :life *life*))

;;; A node that differs from SKELETON only in its children.
(defun copy-node (skeleton children)
  (count-work counters-nodes-built)
  (make-skeleton
   :zone (skeleton-zone skeleton)
   :hpos (skeleton-hpos skeleton)
   :vpos (skeleton-vpos skeleton)
   :width (skeleton-width skeleton)
   :height (skeleton-height skeleton)
   :scale (skeleton-scale skeleton)
   :child-scale (skeleton-child-scale skeleton)
   :appearance (skeleton-appearance skeleton)
   :kind (skeleton-kind skeleton)
   :thin-p (skeleton-thin-p skeleton)
   :place (skeleton-place skeleton)
   :children children
   :area (skeleton-area skeleton)
   :life (skeleton-life skeleton)))

;;; Return the node of CHILD, which is visible in the zone that the dynamic
;;; environment is for, and whose kind is PARENT-KIND.  The other parameters
;;; are as for BUILD-VISIBLE-HIERARCHY.
(defun build-child (child parent-kind hmin vmin hmax vmax placed-p)
  (let ((*below-unit-p* (or *below-unit-p*
			    (not (eq parent-kind :transparent))))
	(skeleton nil)
	(thin-p (and placed-p
		     (< clim3-ext:*scale* 1)
		     (clim3-paint:thin-p child))))
    (when placed-p
      (clim3:with-zone child
	(setf skeleton (build-visible-hierarchy
			child hmin vmin hmax vmax
			:thin-p thin-p))))
    (or skeleton
	(build-visible-hierarchy
	 child hmin vmin hmax vmax
	 :placed-p nil :thin-p thin-p))))

;;; The zones in LISTED-CHILDREN, which have been taken from their parent, have
;;; been looked at if they are visible.  The others must not have a list
;;; without being listed.  Whichever zone was marked again meanwhile is listed.
(defun forget-remaining-lists (listed-children)
  (dolist (child listed-children)
    (unless (or (not (has-marks-p child)) (marked-p child +listed+))
      (forget-listed-children child))))

;;; Evaluate BODY, which looks at those of LISTED-CHILDREN that are visible.
(defmacro going-on-with ((listed-children) &body body)
  (let ((function (gensym)))
    `(flet ((,function () ,@body))
       (if (null ,listed-children)
	   (,function)
	   (unwind-protect (,function)
	     (forget-remaining-lists ,listed-children))))))

;;; The zone is asked last, because that takes the most time.
(defun same-node-p (skeleton zone children thin-p area)
  (and (eq (skeleton-thin-p skeleton) thin-p)
       (equal (skeleton-area skeleton) area)
       (= (length children) (length (skeleton-children skeleton)))
       (every #'eq children (skeleton-children skeleton))
       (null (different-aspect skeleton zone))))

(defun build-node (zone old same-place-p
		   hmin vmin hmax vmax placed-p thin-p area)
  (let ((children '())
	(kind (clim3-paint:zone-kind zone)))
    (flet ((build (child hmin vmin hmax vmax)
	     (push (build-child child kind hmin vmin hmax vmax placed-p)
		   children)))
      (declare (dynamic-extent #'build))
      (map-over-visible-children #'build zone hmin vmin hmax vmax))
    (setf children (nreverse children))
    (cond ((and same-place-p
		(same-node-p old zone children thin-p area))
	   (note-examined old)
	   old)
	  (t
	   (note-new-node (make-node zone children placed-p thin-p area)
			  old)))))

;;; Return a list of the arguments for BUILD-CHILD for those of CHILDREN that
;;; are visible in the zone of SKELETON, and as a second value true if other
;;; children are visible than before.
(defun find-children-to-enter (skeleton children hmin vmin hmax vmax)
  (let ((visible '()))
    (call-for-visible-children
     (lambda (child &rest area)
       (push (cons child area) visible))
     (skeleton-zone skeleton) hmin vmin hmax vmax
     (lambda (function zone)
       (declare (ignore zone))
       (mapc function children)))
    (values visible
	    (loop for child in children
		    thereis (not (eq (null (current-node child *life*))
				     (null (assoc child visible :test #'eq))))))))

;;; A zone that was asked for something has moved others, or has updated this
;;; very window, so that the old nodes are not what they were.  The next round
;;; makes every node without them.
(defun abandon-round ()
  (throw 'abandoned nil))

;;; Return the node for the zone of SKELETON after the nodes of some of its
;;; children have been made again.  PAIRS contains the old and the new ones.
(defun replace-children (skeleton pairs)
  (cond ((null pairs)
	 skeleton)
	((and (eq (skeleton-kind skeleton) :transparent)
	      (not *below-unit-p*))
	 (loop for (old . new) in pairs
	       for place = (member old (skeleton-children skeleton) :test #'eq)
	       do (when (null place)
		    (abandon-round))
		  (note-difference old new)
		  (setf (car place) new)
		  (setf (skeleton-parent new) skeleton))
	 skeleton)
	(t
	 (note-new-node
	  (copy-node skeleton
		     (loop for child in (skeleton-children skeleton)
			   collect (let ((pair (assoc child pairs :test #'eq)))
				     (if (null pair) child (cdr pair)))))
	  skeleton))))

;;; The zone of SKELETON is the same as before, and some of its children have
;;; been looked at.
(defun examine-kept-node (skeleton listed-children)
  (unless (or (skeleton-asked-p skeleton)
	      (every #'clim3-ext:child-noted-p listed-children))
    (setf (skeleton-asked-p skeleton) t))
  (let ((asked-children (remove-if-not #'leads-to-asking-p
				       (skeleton-children skeleton)))
	(old-children (skeleton-asked-children skeleton)))
    (unless (and (= (length asked-children) (length old-children))
		 (every #'eq asked-children old-children))
      (setf (skeleton-asked-children skeleton) asked-children))))

;;; For more children than this, it is faster to look at every child than to
;;; search for some of them.
(defparameter *maximum-children-to-enter* 128)

(defun too-many-to-enter-p (children)
  (not (null (nthcdr *maximum-children-to-enter* children))))

;;; Return a function that says whether a zone is in ZONES.  A table is slower
;;; for a few of them.
(defun membership-test (zones)
  (if (null (nthcdr 8 zones))
      (lambda (zone) (member zone zones :test #'eq))
      (let ((table (make-hash-table :test #'eq)))
	(dolist (zone zones)
	  (setf (gethash zone table) t))
	(lambda (zone) (gethash zone table)))))

;;; Return CHILDREN, which are children of ZONE, in the order of
;;; MAP-OVER-CHILDREN.  The layout of a zone can read what that of an earlier
;;; one has set, and nobody marks it then.  The node of ZONE does not help,
;;; because its children are in the order of their depths.
(defun in-order-of-children (children zone)
  (if (null (rest children))
      children
      (let ((wanted-p (membership-test children))
	    (count (length children))
	    (found '()))
	(declare (type function wanted-p))
	(block nil
	  (clim3-ext:map-over-children
	   (lambda (child)
	     (when (funcall wanted-p child)
	       (push child found)
	       (when (zerop (decf count))
		 (return))))
	   zone))
	(nreverse found))))

;;; Return the children of ZONE, which has NODE and is where it was, in which
;;; something has to be laid out, or as a second value true if every child must
;;; be looked at.
(defun find-children-to-lay-out (node zone)
  (let ((listed-children (listed-children zone))
	(asked-children (skeleton-asked-children node)))
    (if (or (too-many-to-enter-p listed-children)
	    (too-many-to-enter-p asked-children))
	(values '() t)
	(in-order-of-children
	 (union listed-children (mapcar #'skeleton-zone asked-children)
		:test #'eq)
	 zone))))

;;; Return true if ZONE must be asked, whatever its node says.  The answer can
;;; change when ZONE is marked.  Whoever lays out the window between two updates,
;;; for instance for an image, only leaves the mark for the look.
(defun asked-now-p (zone node)
  (or (skeleton-asked-p node)
      (and (marked-p zone +look-changed+)
	   (values (find-whether-asked zone)))))

;;; Lay out those of ZONE and the visible zones below it that are marked, that
;;; must be asked, or that have no node, because they were not visible or have
;;; been interrupted.  A child of any other zone can only have come into view
;;; if the place of that zone is different.  The lists stay as they are, because
;;; whoever makes the nodes needs them.
(defun lay-out-changed-zones (zone)
  (let* ((node (current-node zone *life*))
	 (due-p (or (null node)
		    (marked-p zone +layout-needed+)
		    (asked-now-p zone node))))
    (when due-p
      (lay-out-zone zone))
    (multiple-value-bind (children all-p)
	(if (or due-p (not (same-as-current-place-p (skeleton-place node))))
	    (values '() t)
	    (find-children-to-lay-out node zone))
      (if all-p
	  (map-over-children-in-place #'lay-out-changed-zones zone)
	  (dolist (child children)
	    ;; The layout of another one can have moved it.
	    (when (eq (clim3-ext:parent child) zone)
	      (clim3:with-zone child
		(lay-out-changed-zones child))))))))

;;; Return the node for ZONE, which is the same as when SKELETON was made, or
;;; NIL if every child must be looked at.
(defun keep-node (skeleton zone listed-children hmin vmin hmax vmax placed-p)
  (let ((asked-children (skeleton-asked-children skeleton)))
    (cond ((and (null listed-children) (null asked-children))
	   skeleton)
	  ((or (too-many-to-enter-p listed-children)
	       (too-many-to-enter-p asked-children))
	   nil)
	  (t
	   (enter-children skeleton zone listed-children
			   hmin vmin hmax vmax placed-p)))))

;;; The same, when some children must be looked at.
(defun enter-children (skeleton zone listed-children
		       hmin vmin hmax vmax placed-p)
  (multiple-value-bind (visible others-visible-p)
      (find-children-to-enter
       skeleton
       (union listed-children
	      (mapcar #'skeleton-zone (skeleton-asked-children skeleton))
	      :test #'eq)
       hmin vmin hmax vmax)
    (if others-visible-p
	nil
	(let ((pairs '()))
	  (call-for-visible-children
	   (lambda (child &rest area)
	     (let ((old (current-node child *life*))
		   (new (destructuring-bind (hmin vmin hmax vmax) area
			  (build-child child (skeleton-kind skeleton)
				       hmin vmin hmax vmax placed-p))))
	       (unless (eq old new)
		 (push (cons old new) pairs))))
	   zone hmin vmin hmax vmax
	   (lambda (function zone)
	     (declare (ignore zone))
	     (mapc function (mapcar #'first visible))))
	  (let ((node (replace-children skeleton pairs)))
	    (when (eq node skeleton)
	      (examine-kept-node node listed-children))
	    node)))))

;;; Make the node of ZONE and those below it without looking at any other.
(defun build-hierarchy-anew (zone hmin vmin hmax vmax placed-p thin-p)
  (unless *marks-stay-p*
    (start-looking-at zone placed-p))
  (let ((children '()))
    (map-over-visible-children
     (lambda (child hmin vmin hmax vmax)
       (push (build-child child :transparent hmin vmin hmax vmax placed-p)
	     children))
     zone hmin vmin hmax vmax)
    (make-node zone (nreverse children) placed-p thin-p
	       (current-area zone hmin vmin hmax vmax))))

(defun build-or-keep-hierarchy (zone hmin vmin hmax vmax placed-p thin-p)
  (let* ((old (current-node zone *life*))
	 (area (current-area zone hmin vmin hmax vmax))
	 (marked-p (and (not (null old)) (marked-p zone +new-zone+)))
	 (same-place-p (and (not (null old))
			    (if placed-p
				(same-as-current-place-p (skeleton-place old))
				(null (skeleton-place old)))))
	 (kept-p (and same-place-p
		      (not marked-p)
		      (not (skeleton-asked-p old))
		      (eq (skeleton-thin-p old) thin-p)
		      (equal (skeleton-area old) area)))
	 (listed-children (start-building zone placed-p)))
    (incf (round-depth *round*))
    (multiple-value-prog1
	(going-on-with (listed-children)
	  (or (and kept-p
		   (keep-node old zone listed-children
			      hmin vmin hmax vmax placed-p))
	      (build-node zone old same-place-p
			  hmin vmin hmax vmax placed-p thin-p area)))
      (decf (round-depth *round*)))))

;;; The parameters HMIN, VMIN, HMAX, and VMAX are in the coordinate
;;; system of ZONE, and they are inside ZONE.  This function is called in
;;; the same dynamic environment as PAINT, unless PLACED-P is false, in
;;; which case nothing of ZONE is painted.
(defun build-visible-hierarchy
    (zone hmin vmin hmax vmax &key (placed-p t) thin-p)
  (if (null *round*)
      (build-hierarchy-anew zone hmin vmin hmax vmax placed-p thin-p)
      (build-or-keep-hierarchy zone hmin vmin hmax vmax placed-p thin-p)))

;;; At the end of a round, each zone in a new node gets that one.  A zone that
;;; is not visible any more is somewhere below an old node that was replaced.
(defun finish-round (round)
  (loop for (nil . new) in (round-replacements round)
	do (give-node new))
  (loop for (old) in (round-replacements round)
	do (mapc #'drop-node (skeleton-children old)))
  (loop for (old) in (round-replacements round)
	do (setf (skeleton-parent old) nil)))

;;; ROUND, which began with SKELETON, has been interrupted.  The nodes that were
;;; already replaced may not be in SKELETON any more.  Zones that had no node
;;; can be below the new ones.
(defun give-up-round (round skeleton)
  (take-nodes skeleton)
  (loop for (old) in (round-replacements round)
	do (take-nodes old))
  (loop for new in (round-new-nodes round)
	for zone = (skeleton-zone new)
	do (when (and (has-marks-p zone) (eq (node zone) new))
	     (setf (node zone) nil))))

;;; Something above SKELETON was replaced.  Unless SKELETON is still on display,
;;; or was replaced itself, so that FINISH-ROUND takes care of its children,
;;; the zones in it are not visible any more.  Some of them can be somewhere
;;; else with the same node.
(defun drop-node (skeleton)
  (unless (or (alive-p skeleton) (replaced-p skeleton))
    (let ((zone (skeleton-zone skeleton)))
      (when (and (has-marks-p zone) (eq (node zone) skeleton))
	(setf (node zone) nil)))
    (mapc #'drop-node (skeleton-children skeleton))
    (setf (skeleton-parent skeleton) nil)))

(defun same-place-and-look-p (skeleton zone)
  (null (different-aspect skeleton zone)))

;;; This much can be found out without calling anything that an application
;;; has a reason to have a method on.
(defun different-place (skeleton zone)
  (cond ((not (and (= (skeleton-hpos skeleton) (clim3:hpos zone))
		   (= (skeleton-vpos skeleton) (clim3:vpos zone))))
	 :place)
	((not (and (= (skeleton-width skeleton) (clim3:width zone))
		   (= (skeleton-height skeleton) (clim3:height zone))))
	 :size)
	(t
	 nil)))

;;; Return NIL if ZONE is where and what SKELETON says, apart from its
;;; children, and otherwise the name of what is different.
(defun different-aspect (skeleton zone)
  (cond ((different-place skeleton zone))
	((not (and (= (skeleton-scale skeleton) (clim3-ext:scale zone))
		   (= (skeleton-child-scale skeleton)
		      (clim3-ext:child-scale zone))))
	 :scale)
	((not (equal (skeleton-appearance skeleton)
		     (clim3-ext:appearance zone)))
	 :appearance)
	((not (eq (skeleton-kind skeleton) (clim3-paint:zone-kind zone)))
	 :kind)
	(t
	 nil)))

(defun visible-hierarchy-unchanged-p (skeleton zone hmin vmin hmax vmax)
  (count-work counters-nodes-compared)
  (and (eq (skeleton-zone skeleton) zone)
       (in-place-of (skeleton)
	 (start-looking-at zone (not (null (skeleton-place skeleton))))
	 (and (same-place-and-look-p skeleton zone)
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
		(null children))))))

;;; Return true if the visible children of the zone of SKELETON are still
;;; the same ones.
(defun same-visible-children-p (skeleton)
  (destructuring-bind (hmin vmin hmax vmax *fractional-p*)
      (or (skeleton-area skeleton)
	  (list 0 0 (skeleton-width skeleton) (skeleton-height skeleton) nil))
    (let ((children (skeleton-children skeleton)))
      (map-over-visible-children
       (lambda (child hmin vmin hmax vmax)
	 (declare (ignore hmin vmin hmax vmax))
	 (unless (and (not (null children))
		      (eq (skeleton-zone (pop children)) child))
	   (return-from same-visible-children-p nil)))
       (skeleton-zone skeleton) hmin vmin hmax vmax)
      (null children))))

;;; Ask the zone of SKELETON whether it has changed since SKELETON was made,
;;; and return true if it has not.  Whatever its layout does to its children
;;; is marked.
(defun ask-zone (skeleton)
  (count-work counters-nodes-compared)
  (let ((zone (skeleton-zone skeleton)))
    (when (typep zone 'clim3-ext:compound-mixin)
      (unless (null (skeleton-place skeleton))
	(count-work counters-layouts)
	(clim3-ext:impose-child-layouts zone)))
    (and (same-place-and-look-p skeleton zone)
	 (same-visible-children-p skeleton))))

;;; Ask every zone in SKELETON for which that is necessary, from the outside
;;; in and in the environment that it is painted in.  Return true if none
;;; of them has changed.
(defun ask-zones (skeleton)
  (or (not (or (skeleton-asked-p skeleton)
	       (skeleton-asked-children skeleton)))
      (in-place-of (skeleton)
	(and (or (not (skeleton-asked-p skeleton))
		 (ask-zone skeleton))
	     (every #'ask-zones (skeleton-asked-children skeleton))))))

;;; The window that is being checked, its hierarchy, and what
;;; COUNT-DISTURBANCES returned when that began.
(defvar *checked-entry*)
(defvar *checked-skeleton*)
(defvar *disturbances-before*)

;;; Something is not as it should be.  Zones are asked in order to find that
;;; out, and if one of them has changed something, then the check proves
;;; nothing, and there is another update.
(defun complain (condition &rest arguments)
  (when (or (changed-p (zone *checked-entry*)) (check-disturbed-p))
    (throw 'changed-meanwhile nil))
  (apply #'error condition arguments))

;;; Signal an error if ZONE or some visible zone below it is not what
;;; SKELETON says, although no zone is marked.
(defun check-nothing-changed (skeleton &rest arguments)
  (in-place-of (skeleton)
    (apply #'check-node skeleton arguments)))

(defun check-node (skeleton zone hmin vmin hmax vmax)
  (flet ((complain (zone aspect)
	   (complain 'clim3-ext:change-not-noted :zone zone :aspect aspect)))
    ;; Whatever has been asked until now can have changed something.
    (when (or (changed-p (zone *checked-entry*)) (check-disturbed-p))
      (throw 'changed-meanwhile nil))
    (let ((aspect (different-aspect skeleton zone))
	  (children (skeleton-children skeleton)))
      (cond ((null aspect)
	     nil)
	    ((skeleton-asked-p skeleton)
	     (complain zone aspect))
	    (t
	     ;; Not even a zone that changes something when it is asked has
	     ;; a reason to be different.
	     (error 'clim3-ext:change-not-noted :zone zone :aspect aspect)))
      (map-over-visible-children
       (lambda (child hmin vmin hmax vmax)
	 (cond ((or (null children)
		    (not (eq (skeleton-zone (first children)) child)))
		(complain zone :children))
	       ((not (eq (clim3-ext:parent child) zone))
		(complain child :parent))
	       (t
		(check-nothing-changed (pop children) child
				       hmin vmin hmax vmax))))
       zone hmin vmin hmax vmax)
      (unless (null children)
	(complain zone :children)))))

;;; Return some zone in SKELETON that has to be laid out, or NIL.
(defun layout-due-p (skeleton)
  (let ((zone (skeleton-zone skeleton)))
    (cond ((null (skeleton-place skeleton))
	   nil)
	  ((and (has-marks-p zone) (marked-p zone +layout-needed+))
	   zone)
	  (t
	   (some #'layout-due-p (skeleton-children skeleton))))))

;;; Signal an error if the layout of some zone below SKELETON is still due.
;;; It can give the same places by chance, so CHECK-PLACES does not find it.
(defun check-nothing-due (skeleton)
  (let ((zone (layout-due-p skeleton)))
    (unless (null zone)
      (complain "The zone ~s has not been laid out." zone))))

;;; Signal an error if ASPECT, which is what the layout has just changed about
;;; ZONE, is not NIL.  ZONE is marked in any case, because the layout has moved
;;; it.  But if some zone has to be laid out again, then something was changed
;;; that has already been looked at.
(defun check-not-moved (zone aspect)
  (unless (null aspect)
    (when (or (check-disturbed-p) (layout-due-p *checked-skeleton*))
      (throw 'changed-meanwhile nil))
    (error 'clim3-ext:change-not-noted :zone zone :aspect aspect)))

;;; Signal an error if some zone below SKELETON is not where it was.
(defun check-places (skeleton)
  (let ((zone (skeleton-zone skeleton)))
    (check-not-moved zone (different-place skeleton zone)))
  (mapc #'check-places (skeleton-children skeleton)))

;;; Return a list with each child of each visible zone below SKELETON, and with
;;; its place and its size.
;;;
;;; The layout of a visible zone has to place all its children, also those that
;;; can not be seen, because it is not called again when one of them comes into
;;; view.  A child that is not visible is not laid out itself, so what is in it
;;; can be anywhere, and it does not count.
(defun places-of-children (skeleton)
  (let ((places '()))
    (labels ((aux (skeleton)
	       (unless (null (skeleton-place skeleton))
		 (clim3-ext:map-over-children
		  (lambda (child)
		    (push (list child (clim3:hpos child) (clim3:vpos child)
				(clim3:width child) (clim3:height child))
			  places))
		  (skeleton-zone skeleton))
		 (mapc #'aux (skeleton-children skeleton)))))
      (aux skeleton))
    places))

;;; Signal an error if some zone in PLACES is somewhere else now.
(defun check-places-of-children (places)
  (loop for (zone hpos vpos width height) in places
	do (check-not-moved
	    zone
	    (cond ((not (and (eql hpos (clim3:hpos zone))
			     (eql vpos (clim3:vpos zone))))
		   :place)
		  ((not (and (eql width (clim3:width zone))
			     (eql height (clim3:height zone))))
		   :size)
		  (t
		   nil)))))

;;; The number of times that something has said that a zone below SKELETON
;;; looks different.
(defun sum-of-revisions (skeleton)
  (let ((zone (skeleton-zone skeleton)))
    (+ (if (has-marks-p zone) (revision zone) 0)
       (loop for child in (skeleton-children skeleton)
	     sum (sum-of-revisions child)))))

;;; Return the zones of the visible children of ZONE, which has SKELETON.
(defun visible-children-now (skeleton zone)
  (destructuring-bind (hmin vmin hmax vmax *fractional-p*)
      (or (skeleton-area skeleton)
	  (list 0 0 (clim3:width zone) (clim3:height zone) nil))
    (let ((children '()))
      (map-over-visible-children (lambda (child &rest area)
				   (declare (ignore area))
				   (push child children))
				 zone hmin vmin hmax vmax)
      (nreverse children))))

;;; Return true if ZONE has the same visible children as in SKELETON, in the
;;; same order, and no other child has a mark that somebody else needs.
(defun same-children-now-p (skeleton zone)
  (let ((children (mapcar #'skeleton-zone (skeleton-children skeleton))))
    (and (equal children (visible-children-now skeleton zone))
	 (null (set-difference (listed-children zone) children :test #'eq)))))

;;; Return true if each marked zone below SKELETON is and looks as before.
;;; A layout can move a zone away and back again.
(defun marked-in-vain-p (skeleton)
  (let ((zone (skeleton-zone skeleton)))
    (in-place-of (skeleton)
      ;; ZONE had marks when SKELETON was made.
      (and (has-marks-p zone)
	   (or (not (changed-p zone))
	       (and (not (marked-p zone +layout-needed+))
		    (same-place-and-look-p skeleton zone)
		    (same-children-now-p skeleton zone)))
	   (every #'marked-in-vain-p (skeleton-children skeleton))))))

(defun remove-marks (skeleton)
  (let ((zone (skeleton-zone skeleton)))
    (unmark zone +new-zone+)
    (when (has-marks-p zone)
      (forget-listed-children zone)))
  (mapc #'remove-marks (skeleton-children skeleton)))

;;; Call FUNCTION, which lays out zones below SKELETON.  Remove the marks
;;; that this has left if nothing has changed.  An update from inside of
;;; FUNCTION can have put another skeleton on display, and then SKELETON does
;;; not tell what has changed.
(defun call-without-vain-marks (function skeleton)
  (let ((revisions (sum-of-revisions skeleton)))
    (multiple-value-prog1 (funcall function)
      (when (and (eq (hierarchy *checked-entry*) skeleton)
		 (= revisions (sum-of-revisions skeleton))
		 (marked-in-vain-p skeleton))
	(remove-marks skeleton)))))

;;; Signal an error if some node below SKELETON is not what it is in NEW,
;;; which was just made for the same zones.
(defun check-same-nodes (skeleton new)
  (loop for reader in (list #'skeleton-zone #'skeleton-hpos #'skeleton-vpos
			    #'skeleton-width #'skeleton-height
			    #'skeleton-scale #'skeleton-child-scale
			    #'skeleton-appearance #'skeleton-kind
			    #'skeleton-thin-p #'skeleton-place #'skeleton-area)
	do (unless (equal (funcall reader skeleton) (funcall reader new))
	     (complain "~s of the node of ~s is ~s and not ~s."
		    reader (skeleton-zone skeleton)
		    (funcall reader skeleton) (funcall reader new))))
  (unless (= (length (skeleton-children skeleton))
	     (length (skeleton-children new)))
    (complain "The node of ~s has other children." (skeleton-zone skeleton)))
  (mapc #'check-same-nodes
	(skeleton-children skeleton) (skeleton-children new)))

;;; Signal an error if some zone below SKELETON must be asked according to
;;; NEW and will not be.  To ask too many zones only takes time.
(defun check-asked-nodes (skeleton new)
  (when (and (skeleton-asked-p new) (not (skeleton-asked-p skeleton)))
    (complain "The zone ~s is not asked." (skeleton-zone new)))
  (loop for new-child in (skeleton-asked-children new)
	for child = (find (skeleton-zone new-child)
			  (skeleton-asked-children skeleton)
			  :key #'skeleton-zone :test #'eq)
	do (when (or (null child)
		     (not (member child (skeleton-children skeleton)
				  :test #'eq)))
	     (complain "The zone ~s is not reached for asking."
		       (skeleton-zone new-child)))
	   (check-asked-nodes child new-child)))

;;; Signal an error if a node that is not on display would be asked.
(defun check-asked-children (skeleton)
  (dolist (child (skeleton-asked-children skeleton))
    (unless (member child (skeleton-children skeleton) :test #'eq)
      (error "The zone ~s is asked and not visible." (skeleton-zone child)))
    (check-asked-children child)))

(defun damaged-p (hpos vpos region)
  (loop for (hstart vstart hend vend) in region
	  thereis (and (<= hstart hpos) (< hpos hend)
		       (<= vstart vpos) (< vpos vend))))

;;; Return the nodes of the zones that can look different although nobody
;;; knows.  They are painted together with a difference elsewhere.
(defun unknown-nodes (skeleton &optional (children #'skeleton-children))
  (if (and (eq (skeleton-kind skeleton) :unknown)
	   (not (null (skeleton-place skeleton))))
      (list skeleton)
      (loop for child in (funcall children skeleton)
	    nconc (unknown-nodes child children))))

(defun unknown-areas (skeleton)
  (mapcar #'painted-area (unknown-nodes skeleton)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Comparing two skeletons.
;;;
;;; The DAMAGE is a region that contains every pixel that can be different
;;; when what the new skeleton stands for is painted instead of what the
;;; old one stands for.  A zone never paints outside its place, so the
;;; places where a zone was and where it is now are enough, whatever it
;;; paints.

;;; Return true if a zone that paints something itself paints the same
;;; pixels again, provided that this is also true of its children.
(defun same-look-p (old new)
  (and (eq (skeleton-kind old) :known)
       (eq (skeleton-kind new) :known)
       (equal (skeleton-place old) (skeleton-place new))
       (= (skeleton-width old) (skeleton-width new))
       (= (skeleton-height old) (skeleton-height new))
       (equal (skeleton-appearance old) (skeleton-appearance new))))

;;; Return true if nothing at all is different in two hierarchies.  Unless
;;; UNKNOWN-P is true, a zone that nobody knows enough about is different.
(defun same-hierarchy-p (old new &optional unknown-p)
  (when (and (eq old new)
	     (or unknown-p (not (leads-to-asking-p new))))
    (return-from same-hierarchy-p t))
  (count-work counters-nodes-compared)
  (and (eq (skeleton-zone old) (skeleton-zone new))
       (= (skeleton-hpos old) (skeleton-hpos new))
       (= (skeleton-vpos old) (skeleton-vpos new))
       (eq (skeleton-thin-p old) (skeleton-thin-p new))
       (eq (skeleton-kind old) (skeleton-kind new))
       (or unknown-p (not (eq (skeleton-kind new) :unknown)))
       (= (skeleton-width old) (skeleton-width new))
       (= (skeleton-height old) (skeleton-height new))
       (equal (skeleton-place old) (skeleton-place new))
       (equal (skeleton-appearance old) (skeleton-appearance new))
       (same-children-p old new unknown-p)))

(defun same-children-p (old new &optional unknown-p)
  (let ((old-children (skeleton-children old))
	(new-children (skeleton-children new)))
    (and (= (length old-children) (length new-children))
	 (every (lambda (old new)
		  (same-hierarchy-p old new unknown-p))
		old-children new-children))))

;;; True if something is different, and false if there are only zones that
;;; nobody knows enough about.  Those are painted together with a
;;; difference elsewhere, but they are not a reason to paint.
(defvar *difference-p*)

;;; Call FUNCTION with each node in SKELETON that paints something itself, but
;;; not with those below such a node.
(defun map-over-units (function skeleton)
  (unless (null (skeleton-place skeleton))
    (if (eq (skeleton-kind skeleton) :transparent)
	(loop for child in (skeleton-children skeleton)
	      do (map-over-units function child))
	(funcall function skeleton))))

;;; The functions below call FUNCTION with a node from before and with a new
;;; one for the same zone, either of which can be NIL.  Everything that is
;;; different is in the areas that these nodes paint.

(defun report-old (function skeleton)
  (map-over-units (lambda (unit) (funcall function unit nil)) skeleton))

(defun report-new (function skeleton)
  (map-over-units (lambda (unit) (funcall function nil unit)) skeleton))

(defun unit-p (skeleton)
  (and (not (eq (skeleton-kind skeleton) :transparent))
       (not (null (skeleton-place skeleton)))))

;;; The zones in SKELETON are painted in another order than before.  If they are
;;; also different in another way, then there is a second report for that.
(defun report-order (function skeleton)
  (map-over-units (lambda (unit) (funcall function unit unit)) skeleton))

;;; OLD and NEW are for the same zone.
(defun map-over-differences (function old new)
  (unless (eq old new)
    (map-over-other-differences function old new)))

(defun map-over-other-differences (function old new)
  (count-work counters-nodes-compared)
  (cond ((and (eq (skeleton-kind old) :transparent)
	      (eq (skeleton-kind new) :transparent))
	 (map-over-child-differences function old new))
	;; A zone that paints something and also has children can paint
	;; anything that depends on them.
	((not (and (same-look-p old new)
		   (same-children-p old new)))
	 (unless (or *difference-p* (same-hierarchy-p old new t))
	   (setf *difference-p* t))
	 (cond ((and (unit-p old) (unit-p new))
		(funcall function old new))
	       (t
		(report-old function old)
		(report-new function new))))))

;;; When two children have changed places in the order from top to bottom,
;;; then this can only be seen where both of them are, so it is enough to
;;; treat one of them as different.
(defun map-over-child-differences (function old new)
  (let ((old-children (skeleton-children old))
	(new-children (skeleton-children new)))
    (flet ((compare (old new moved-p)
	     (map-over-differences function old new)
	     (when (or moved-p
		       (not (eq (skeleton-thin-p old) (skeleton-thin-p new))))
	       (setf *difference-p* t)
	       (report-order function new))))
      (loop until (or (null old-children)
		      (null new-children)
		      (not (eq (skeleton-zone (first old-children))
			       (skeleton-zone (first new-children)))))
	    do (compare (pop old-children) (pop new-children) nil))
      (unless (and (null old-children) (null new-children))
	(setf *difference-p* t)
	(let ((table (make-hash-table :test #'eq))
	      (last-index -1))
	  (loop for child in old-children
		for index from 0
		do (setf (gethash (skeleton-zone child) table)
			 (cons index child)))
	  (loop for child in new-children
		for (index . old-child) = (gethash (skeleton-zone child) table)
		do (cond ((null index)
			  (report-new function child))
			 (t
			  (remhash (skeleton-zone child) table)
			  (compare old-child child (< index last-index))
			  (setf last-index (max index last-index)))))
	  (loop for (nil . child) being the hash-values of table
		do (report-old function child)))))))

;;; Return a region that contains REGION and what a report is about.
(defun add-report (old new region)
  (unless (null old)
    (setf region (add-area (painted-area old) region)))
  (unless (or (null new) (eq new old))
    (setf region (add-area (painted-area new) region)))
  region)

;;; OLD was replaced by NEW, and nothing around it is different.
(defun note-difference (old new)
  (let ((*difference-p* nil))
    (flet ((note (old new)
	     (push (cons old new) (round-reports *round*))
	     (setf (round-damage *round*)
		   (add-report old new (round-damage *round*)))))
      (map-over-differences #'note old new)
      (unless (eq (skeleton-thin-p old) (skeleton-thin-p new))
	(setf *difference-p* t)
	(report-order #'note new)))
    (when *difference-p*
      (setf (round-difference-p *round*) t))))

;;; Return a region that contains all differences between the skeleton before
;;; the current round and NEW, and as a second value a list of what is
;;; different, as pairs of nodes.  OLD is the node of the root before.
(defun damage-of-round (old new)
  (unless (eq old new)
    (note-difference old new))
  (if (round-difference-p *round*)
      (let ((region (round-damage *round*))
	    (reports (round-reports *round*)))
	(dolist (node (unknown-nodes new #'skeleton-asked-children))
	  (push (cons node node) reports)
	  (setf region (add-area (painted-area node) region)))
	(values region reports))
      (values '() '())))

;;; The same for two skeletons that were made independently of each other.
(defun find-damage (old new)
  (let ((region '())
	(reports '())
	(*difference-p* nil))
    (map-over-differences (lambda (old new)
			    (push (cons old new) reports)
			    (setf region (add-report old new region)))
			  old new)
    (if *difference-p*
	(values region reports)
	(values '() '()))))
