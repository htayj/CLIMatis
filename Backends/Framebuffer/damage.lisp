(cl:in-package #:clim3-framebuffer)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; What the look of a zone can be concluded from.
;;;
;;; The KIND of a zone is one of the following:
;;;
;;;   :TRANSPARENT   It paints nothing, except for its children.
;;;   :KNOWN         It looks the same as long as it has the same place,
;;;                  size, appearance, and children.
;;;   :UNKNOWN       It paints something, and no method on APPEARANCE
;;;                  answers for it.  It can look different at any time.
;;;
;;; A method on APPEARANCE answers for the methods on PAINT that are
;;; specialized to the same class or to a superclass, but not for one that
;;; a subclass has, because that one can paint what the method does not
;;; know about.

;;; The classes with a method on PAINT that paints nothing itself.
(defparameter *transparent-classes*
  '(clim3:input clim3-ext:compound-mixin))

;;; Return the position in PRECEDENCE-LIST of the most specific class that
;;; one of the methods of GENERIC-FUNCTION is for, other than those with a
;;; name in IGNORED-CLASSES, or NIL if there is none.  The second value is
;;; false if some method is not for a class.
(defun most-specific-method-position
    (generic-function class precedence-list ignored-classes)
  (multiple-value-bind (methods certain-p)
      (sb-mop:compute-applicable-methods-using-classes
       generic-function (list class))
    (values (loop for method in methods
		  for specializer = (first (sb-mop:method-specializers method))
		  unless (or (not (typep specializer 'class))
			     (member (class-name specializer) ignored-classes))
		    minimize (position specializer precedence-list)
		      into result
		    and count t into count
		  finally (return (if (zerop count) nil result)))
	    certain-p)))

(defun compute-kind (class precedence-list)
  (multiple-value-bind (paint-position paint-certain-p)
      (most-specific-method-position #'clim3-ext:paint class precedence-list
				     *transparent-classes*)
    (multiple-value-bind (appearance-position appearance-certain-p)
	(most-specific-method-position #'clim3-ext:appearance
				       class precedence-list
				       '(t clim3-ext:update-mixin))
      (cond ((not (and paint-certain-p appearance-certain-p))
	     :unknown)
	    ((null paint-position)
	     (if (null appearance-position) :transparent :known))
	    ((and (not (null appearance-position))
		  (<= appearance-position paint-position))
	     :known)
	    (t
	     :unknown)))))

;;; Maps a class to a CONS of its class precedence list and of the kind of
;;; its instances.  The list is another one when some superclass has been
;;; redefined.
(defvar *kinds* (make-hash-table :test #'eq :synchronized t))

(defun zone-kind (zone)
  (let* ((class (class-of zone))
	 (precedence-list (sb-mop:class-precedence-list class))
	 (entry (gethash class *kinds*)))
    (if (and (not (null entry)) (eq (car entry) precedence-list))
	(cdr entry)
	(let ((kind (compute-kind class precedence-list)))
	  (setf (gethash class *kinds*) (cons precedence-list kind))
	  kind))))

(defun forget-kinds ()
  (clrhash *kinds*))

(pushnew 'forget-kinds clim3-zone::*forgetting-functions*)

(defclass method-watcher () ())

(defmethod sb-mop:update-dependent
    (generic-function (dependent method-watcher) &rest arguments)
  (declare (ignore generic-function arguments))
  (forget-kinds))

(defvar *method-watcher*
  (let ((watcher (make-instance 'method-watcher)))
    (sb-mop:add-dependent #'clim3-ext:paint watcher)
    (sb-mop:add-dependent #'clim3-ext:appearance watcher)
    watcher))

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
  hpos vpos width height scale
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
  ;; The arguments that MAP-OVER-VISIBLE-CHILDREN had after the zone, and
  ;; the value of *FRACTIONAL-P*, or NIL if that is the entire zone, as it is
  ;; for most of them, and false.
  area
  ;; True if the zone must be asked each time whether it has changed.
  ;; FIND-ZONES-TO-ASK sets this and the next one.
  (asked-p nil)
  ;; Those of CHILDREN that are such zones or contain one.
  (asked-children '()))

(defun current-place ()
  (list *hstart* *vstart* *hend* *vend*
	*hpos* *vpos* clim3-ext:*scale*
	*exact-hstart* *exact-vstart* *exact-hend* *exact-vend*))

(defmacro with-place ((place) &body body)
  `(destructuring-bind (*hstart* *vstart* *hend* *vend*
			*hpos* *vpos* clim3-ext:*scale*
			*exact-hstart* *exact-vstart* *exact-hend* *exact-vend*)
       ,place
     ,@body))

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
  (let* ((factor (clim3-ext:child-scale zone))
	 (scale (* (clim3-ext:scale zone) factor))
	 (*fractional-p* (or *fractional-p* (not (integerp scale))))
	 (margin (visible-margin scale)))
    (unless (= factor 1)
      (setf hmin (floor hmin factor)
	    vmin (floor vmin factor)
	    hmax (ceiling hmax factor)
	    vmax (ceiling vmax factor)))
    (clim3-ext:map-over-children-top-to-bottom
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

;;; Call FUNCTION, which looks at every visible zone, and return what it
;;; returns.
(defun call-looking-at-zones (function)
  (let ((*late-zones* '()))
    (multiple-value-prog1 (funcall function)
      (loop for zone in *late-zones*
	    do (mark zone +layout-needed+)))))

;;; Find out which zones in SKELETON must be asked each time whether they
;;; have changed.  Return false if some zone has a change that its parent
;;; does not hear about, so that a window without marks can have changed.
;;; This takes a while, so it is not done before nothing is marked for the
;;; first time.
;;;
;;; Most nodes already have the right answer.  They are not written to,
;;; because the garbage collector looks at everything that was modified.
(defun find-zones-to-ask (skeleton)
  (let ((zone (skeleton-zone skeleton))
	(asked-children '()))
    (multiple-value-bind (noted-p connected-p)
	(if (typep zone 'clim3-ext:compound-mixin)
	    (children-noted-p zone)
	    (values t t))
      (let ((asked-p (not (and noted-p (clim3-ext:changes-noted-p zone)))))
	(unless (eq asked-p (skeleton-asked-p skeleton))
	  (setf (skeleton-asked-p skeleton) asked-p)))
      (when (and connected-p (has-marks-p zone))
	(dolist (child (skeleton-children skeleton))
	  (unless (find-zones-to-ask child)
	    (return-from find-zones-to-ask nil))
	  (when (or (skeleton-asked-p child)
		    (not (null (skeleton-asked-children child))))
	    (push child asked-children)))
	(unless (and (null asked-children)
		     (null (skeleton-asked-children skeleton)))
	  (setf (skeleton-asked-children skeleton) (nreverse asked-children)))
	t))))

;;; The parameters HMIN, VMIN, HMAX, and VMAX are in the coordinate
;;; system of ZONE, and they are inside ZONE.  This function is called in
;;; the same dynamic environment as PAINT, unless PLACED-P is false, in
;;; which case nothing of ZONE is painted.
(defun build-visible-hierarchy
    (zone hmin vmin hmax vmax &key (placed-p t) thin-p)
  (count-work counters-nodes-built)
  (start-looking-at zone placed-p)
  (let ((children '()))
    (map-over-visible-children
     (lambda (child hmin vmin hmax vmax)
       (let ((skeleton nil)
	     (thin-p (and placed-p
			  (< clim3-ext:*scale* 1)
			  (clim3-paint:thin-p child))))
	 (when placed-p
	   (clim3:with-zone child
	     (setf skeleton (build-visible-hierarchy
			     child hmin vmin hmax vmax :thin-p thin-p))))
	 (push (or skeleton
		   (build-visible-hierarchy
		    child hmin vmin hmax vmax :placed-p nil :thin-p thin-p))
	       children)))
     zone hmin vmin hmax vmax)
    (make-skeleton
     :zone zone
     :hpos (clim3:hpos zone)
     :vpos (clim3:vpos zone)
     :width (clim3:width zone)
     :height (clim3:height zone)
     :scale (clim3-ext:scale zone)
     :appearance (clim3-ext:appearance zone)
     :kind (zone-kind zone)
     :thin-p thin-p
     :place (if placed-p (current-place) nil)
     :children (nreverse children)
     :area (if (and (not *fractional-p*)
		    (eql hmin 0) (eql vmin 0)
		    (eql hmax (clim3:width zone)) (eql vmax (clim3:height zone)))
	       nil
	       (list hmin vmin hmax vmax *fractional-p*)))))

(defun same-place-and-look-p (skeleton zone)
  (null (different-aspect skeleton zone)))

;;; Return NIL if ZONE is where and what SKELETON says, apart from its
;;; children, and otherwise the name of what is different.
(defun different-aspect (skeleton zone)
  (cond ((not (and (= (skeleton-hpos skeleton) (clim3:hpos zone))
		   (= (skeleton-vpos skeleton) (clim3:vpos zone))))
	 :place)
	((not (and (= (skeleton-width skeleton) (clim3:width zone))
		   (= (skeleton-height skeleton) (clim3:height zone))))
	 :size)
	((not (= (skeleton-scale skeleton) (clim3-ext:scale zone)))
	 :scale)
	((not (equal (skeleton-appearance skeleton)
		     (clim3-ext:appearance zone)))
	 :appearance)
	(t
	 nil)))

(defun visible-hierarchy-unchanged-p (skeleton zone hmin vmin hmax vmax)
  (count-work counters-nodes-compared)
  (and (eq (skeleton-zone skeleton) zone)
       (progn
	 (start-looking-at zone (not (null (skeleton-place skeleton))))
	 (same-place-and-look-p skeleton zone))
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
  (flet ((ask ()
	   (and (or (not (skeleton-asked-p skeleton))
		    (ask-zone skeleton))
		(every #'ask-zones (skeleton-asked-children skeleton)))))
    (cond ((not (or (skeleton-asked-p skeleton)
		    (skeleton-asked-children skeleton)))
	   t)
	  ((null (skeleton-place skeleton))
	   (ask))
	  (t
	   (with-place ((skeleton-place skeleton))
	     (ask))))))

;;; Signal an error if ZONE or some visible zone below it is not what
;;; SKELETON says, although no zone is marked.
(defun check-nothing-changed (skeleton zone hmin vmin hmax vmax)
  (flet ((complain (zone aspect)
	   (error 'clim3-ext:change-not-noted :zone zone :aspect aspect)))
    (let ((aspect (different-aspect skeleton zone))
	  (children (skeleton-children skeleton)))
      (unless (null aspect)
	(complain zone aspect))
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
  (count-work counters-nodes-compared)
  (and (eq (skeleton-zone old) (skeleton-zone new))
       (= (skeleton-hpos old) (skeleton-hpos new))
       (= (skeleton-vpos old) (skeleton-vpos new))
       (eq (skeleton-thin-p old) (skeleton-thin-p new))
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

;;; Call FUNCTION with areas that contain everything that is painted for
;;; SKELETON.
(defun map-over-painted-areas (function skeleton)
  (unless (null (skeleton-place skeleton))
    (if (eq (skeleton-kind skeleton) :transparent)
	(loop for child in (skeleton-children skeleton)
	      do (map-over-painted-areas function child))
	(funcall function (painted-area skeleton)))))

;;; Call FUNCTION with areas that contain every difference between OLD and
;;; NEW, which are for the same zone.
(defun map-over-differences (function old new)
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
	 (map-over-painted-areas function old)
	 (map-over-painted-areas function new))))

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
	       (map-over-painted-areas function new))))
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
			  (map-over-painted-areas function child))
			 (t
			  (remhash (skeleton-zone child) table)
			  (compare old-child child (< index last-index))
			  (setf last-index (max index last-index)))))
	  (loop for (nil . child) being the hash-values of table
		do (map-over-painted-areas function child)))))))

(defun find-damage (old new)
  (let ((region '())
	(*difference-p* nil))
    (map-over-differences (lambda (area)
			    (setf region (add-area area region)))
			  old new)
    (if *difference-p* region '())))
