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

(defclass method-watcher () ())

(defmethod sb-mop:update-dependent
    (generic-function (dependent method-watcher) &rest arguments)
  (declare (ignore generic-function arguments))
  (clrhash *kinds*))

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
  (children '()))

(defun current-place ()
  (list *hstart* *vstart* *hend* *vend*
	*hpos* *vpos* clim3-ext:*scale*
	*exact-hstart* *exact-vstart* *exact-hend* *exact-vend*))

(defun skeleton-area (skeleton)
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

;;; The parameters HMIN, VMIN, HMAX, and VMAX are in the coordinate
;;; system of ZONE, and they are inside ZONE.  This function is called in
;;; the same dynamic environment as PAINT, unless PLACED-P is false, in
;;; which case nothing of ZONE is painted.
(defun build-visible-hierarchy
    (zone hmin vmin hmax vmax &key (placed-p t) thin-p)
  (count-work counters-nodes-built)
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
     :children (nreverse children))))

(defun visible-hierarchy-unchanged-p (skeleton zone hmin vmin hmax vmax)
  (count-work counters-nodes-compared)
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

;;; Return true if nothing at all is different in two hierarchies.
(defun same-hierarchy-p (old new)
  (count-work counters-nodes-compared)
  (and (eq (skeleton-zone old) (skeleton-zone new))
       (= (skeleton-hpos old) (skeleton-hpos new))
       (= (skeleton-vpos old) (skeleton-vpos new))
       (eq (skeleton-thin-p old) (skeleton-thin-p new))
       (not (eq (skeleton-kind new) :unknown))
       (= (skeleton-width old) (skeleton-width new))
       (= (skeleton-height old) (skeleton-height new))
       (equal (skeleton-place old) (skeleton-place new))
       (equal (skeleton-appearance old) (skeleton-appearance new))
       (same-children-p old new)))

(defun same-children-p (old new)
  (let ((old-children (skeleton-children old))
	(new-children (skeleton-children new)))
    (and (= (length old-children) (length new-children))
	 (every #'same-hierarchy-p old-children new-children))))

;;; Call FUNCTION with areas that contain everything that is painted for
;;; SKELETON.
(defun map-over-painted-areas (function skeleton)
  (unless (null (skeleton-place skeleton))
    (if (eq (skeleton-kind skeleton) :transparent)
	(loop for child in (skeleton-children skeleton)
	      do (map-over-painted-areas function child))
	(funcall function (skeleton-area skeleton)))))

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
	       (map-over-painted-areas function new))))
      (loop until (or (null old-children)
		      (null new-children)
		      (not (eq (skeleton-zone (first old-children))
			       (skeleton-zone (first new-children)))))
	    do (compare (pop old-children) (pop new-children) nil))
      (unless (and (null old-children) (null new-children))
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
  (let ((region '()))
    (map-over-differences (lambda (area)
			    (setf region (add-area area region)))
			  old new)
    region))
