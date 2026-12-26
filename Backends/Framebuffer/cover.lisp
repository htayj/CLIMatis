(cl:in-package #:clim3-framebuffer)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Leaving out what is hidden.
;;;
;;; The REGION is the part of the clipping region that is damaged.  When
;;; some zone paints all of it with a solid color, then nothing that is
;;; painted before that zone can be seen.
;;;
;;; The WAY of a zone to such a zone is one of the following:
;;;
;;;   :ASKED     COVERS-P answers for what the zone paints.
;;;   :CHILDREN  The zone paints its children and nothing else, so one of
;;;              them can hide what is behind the zone.
;;;   :OWN       The zone has children and paints something itself.  Nobody
;;;              knows when it paints the children, if it does.
;;;   :NONE      There is none.

(defun compute-way (class precedence-list)
  (multiple-value-bind (paint-position paint-certain-p)
      (clim3-paint:most-specific-method-position
       #'clim3-ext:paint class precedence-list
       clim3-paint:*transparent-classes*)
    (multiple-value-bind (covers-position covers-certain-p)
	(clim3-paint:most-specific-method-position
	 #'clim3-ext:covers-p class precedence-list '(t))
      (cond ((and paint-certain-p covers-certain-p
		  (not (null paint-position))
		  (not (null covers-position))
		  (<= covers-position paint-position))
	     :asked)
	    ((not (member (find-class 'clim3-ext:compound-mixin)
			  precedence-list))
	     :none)
	    ((and paint-certain-p (null paint-position))
	     :children)
	    (t
	     :own)))))

;;; Like *KINDS*, for ways.
(defvar *ways* (make-hash-table :test #'eq :synchronized t))

(defun zone-way (zone)
  (let* ((class (class-of zone))
	 (precedence-list (sb-mop:class-precedence-list class))
	 (entry (gethash class *ways*)))
    (if (and (not (null entry)) (eq (car entry) precedence-list))
	(cdr entry)
	(let ((way (compute-way class precedence-list)))
	  (setf (gethash class *ways*) (cons precedence-list way))
	  way))))

(defun forget-ways ()
  (clrhash *ways*))

(pushnew 'forget-ways clim3-zone::*forgetting-functions*)

(defclass way-watcher () ())

(defmethod sb-mop:update-dependent
    (generic-function (dependent way-watcher) &rest arguments)
  (declare (ignore generic-function arguments))
  (forget-ways))

(defvar *way-watcher*
  (let ((watcher (make-instance 'way-watcher)))
    (sb-mop:add-dependent #'clim3-ext:paint watcher)
    (sb-mop:add-dependent #'clim3-ext:covers-p watcher)
    watcher))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Searching.

;;; The result of a search in a hierarchy, for one region.
(defstruct (cover (:copier nil))
  hstart vstart hend vend
  ;; The zones from the one where the search began to the topmost zone that
  ;; paints the entire region, or NIL if there is none.
  (path '())
  ;; The zones that contain the region and the children of which have not
  ;; been searched.
  (unsearched '()))

;;; The result of the most recent search around the zone being painted.
(defvar *cover* nil)

;;; When this is true, everything is painted, whether or not it is hidden.
;;; The pixels are the same, unless some method on COVERS-P is wrong, so this
;;; is for finding errors and for comparing times.
(defparameter *hidden-zones-painted-p* nil)

(defun extent-contains-p (position size scale start end)
  (and (<= (edge position) start)
       (>= (edge (+ position (* scale size))) end)))

;;; HPOS and VPOS are the exact position in pixels of the origin of the
;;; coordinate system of ZONE, and SCALE is the one that its children have.
(defun path-below (cover zone hpos vpos scale)
  (let ((path '()))
    (clim3-ext:map-over-children-bottom-to-top
     (lambda (child)
       (let ((child-hpos (+ hpos (* scale (clim3:hpos child))))
	     (child-vpos (+ vpos (* scale (clim3:vpos child)))))
	 (when (and (extent-contains-p child-vpos (clim3:height child) scale
				       (cover-vstart cover) (cover-vend cover))
		    (extent-contains-p child-hpos (clim3:width child) scale
				       (cover-hstart cover) (cover-hend cover)))
	   (let ((new-path (path-from cover child child-hpos child-vpos scale)))
	     (unless (null new-path)
	       (setf path new-path))))))
     zone)
    path))

;;; ZONE contains the region.  SCALE is the one that it has itself.
(defun path-from (cover zone hpos vpos scale)
  (ecase (zone-way zone)
    (:asked
     (when (typep zone 'clim3-ext:compound-mixin)
       (push zone (cover-unsearched cover)))
     (if (clim3-ext:covers-p zone) (list zone) '()))
    (:children
     (let ((path (path-below cover zone hpos vpos
			     (* scale (clim3-ext:child-scale zone)))))
       (if (null path) '() (cons zone path))))
    (:own
     (push zone (cover-unsearched cover))
     '())
    (:none
     '())))

;;; Return a cover for the damaged area.
(defun find-cover-of-root (zone)
  (let ((cover (make-cover :hstart *damage-hstart* :vstart *damage-vstart*
			   :hend *damage-hend* :vend *damage-vend*))
	(scale (clim3-ext:scale zone)))
    (when (and (not *hidden-zones-painted-p*)
	       (extent-contains-p 0 (clim3:width zone) scale
				  *damage-hstart* *damage-hend*)
	       (extent-contains-p 0 (clim3:height zone) scale
				  *damage-vstart* *damage-vend*))
      (setf (cover-path cover) (path-from cover zone 0 0 scale)))
    cover))

;;; Return true if the search that led to COVER has been in ZONE, which is
;;; being painted, provided that the region is the same.
(defun searched-p (cover zone hstart vstart hend vend)
  (and (not (null cover))
       (= hstart (cover-hstart cover))
       (= vstart (cover-vstart cover))
       (= hend (cover-hend cover))
       (= vend (cover-vend cover))
       (not (member zone (cover-unsearched cover) :test #'eq))))

;;; Every zone that is painted for the same region as the zone around it has
;;; been searched together with it, so no zone is searched twice.
(defmethod clim3-paint:call-with-lowest-child
    ((port framebuffer-port) function zone)
  (if *hidden-zones-painted-p*
      (funcall function nil)
      (with-damaged-region (hstart vstart hend vend)
	(if (searched-p *cover* zone hstart vstart hend vend)
	    (funcall function
		     (second (member zone (cover-path *cover*) :test #'eq)))
	    (let ((cover (make-cover :hstart hstart :vstart vstart
				     :hend hend :vend vend)))
	      (setf (cover-path cover)
		    (path-below cover zone *hpos* *vpos* clim3-ext:*scale*))
	      (let ((*cover* cover))
		(funcall function (first (cover-path cover)))))))))
