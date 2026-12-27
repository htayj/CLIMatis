(cl:in-package #:clim3-framebuffer)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Regions.
;;;
;;; An AREA is a rectangle of pixels.  It is a list of four integers: the
;;; horizontal and the vertical position of its first pixel, and those of
;;; the first pixel after it.  A REGION is a short list of areas.  They
;;; can overlap, and together they can contain more than what was added to
;;; the region, but never less.

(defparameter *maximum-area-count* 8)

;;; Evaluate BODY with the variables bound to the edges of AREA, which can have
;;; more elements than that, like the place of a node.  This is faster than
;;; DESTRUCTURING-BIND.
(defmacro with-edges (((hstart vstart hend vend) area) &body body)
  (let ((rest (gensym)))
    `(let* ((,rest ,area)
	    (,hstart (pop ,rest))
	    (,vstart (pop ,rest))
	    (,hend (pop ,rest))
	    (,vend (pop ,rest)))
       (declare (type fixnum ,hstart ,vstart ,hend ,vend))
       ,@body)))

(defun area-empty-p (area)
  (with-edges ((hstart vstart hend vend) area)
    (or (>= hstart hend) (>= vstart vend))))

(defun area-size (area)
  (destructuring-bind (hstart vstart hend vend) area
    (* (- hend hstart) (- vend vstart))))

;;; Return the smallest area that contains both AREA1 and AREA2.
(defun join-areas (area1 area2)
  (with-edges ((hstart1 vstart1 hend1 vend1) area1)
    (with-edges ((hstart2 vstart2 hend2 vend2) area2)
      (list (min hstart1 hstart2) (min vstart1 vstart2)
	    (max hend1 hend2) (max vend1 vend2)))))

;;; Return the number of pixels that have to be painted in addition when
;;; two areas are joined.  It is negative if they overlap a lot.
(defun joining-cost (area1 area2)
  (destructuring-bind (hstart1 vstart1 hend1 vend1) area1
    (declare (type fixnum hstart1 vstart1 hend1 vend1))
    (destructuring-bind (hstart2 vstart2 hend2 vend2) area2
      (declare (type fixnum hstart2 vstart2 hend2 vend2))
      (- (* (- (max hend1 hend2) (min hstart1 hstart2))
	    (- (max vend1 vend2) (min vstart1 vstart2)))
	 (* (- hend1 hstart1) (- vend1 vstart1))
	 (* (- hend2 hstart2) (- vend2 vstart2))))))

(defun join-cheapest-pair (region)
  (let ((best nil)
	(best-cost nil))
    (loop for (area1 . others) on region
	  do (loop for area2 in others
		   for cost = (joining-cost area1 area2)
		   do (when (or (null best) (< cost best-cost))
			(setf best (cons area1 area2)
			      best-cost cost))))
    (destructuring-bind (area1 . area2) best
      (add-area (join-areas area1 area2)
		(remove area1 (remove area2 region :test #'eq) :test #'eq)))))

;;; Return a region that contains AREA and REGION.
(defun add-area (area region)
  (if (area-empty-p area)
      region
      (let ((other (find-if (lambda (other)
			      (<= (joining-cost area other) 0))
			    region)))
	(cond ((not (null other))
	       (add-area (join-areas area other)
			 (remove other region :test #'eq)))
	      ((< (length region) *maximum-area-count*)
	       (cons area region))
	      (t
	       (join-cheapest-pair (cons area region)))))))
