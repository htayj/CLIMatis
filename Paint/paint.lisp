(cl:in-package #:clim3-paint)

(defgeneric clim3-ext:paint (zone))

;;; Return an object that represents everything, other than its size
;;; and its children, that determines what ZONE looks like.  A port
;;; that does not paint a zone again unless it has changed compares
;;; the return values of two calls to this function using EQUAL.
;;;
;;; A zone class with its own method on PAINT should have a method on this
;;; function as well, even if nothing that it paints can change.  Without
;;; one, a port can not know whether an instance looks the same, and it
;;; paints all of it again each time that something else in the window has
;;; changed.  A method that is only inherited does not count.
(defgeneric clim3-ext:appearance (zone)
  (:method (zone)
    (declare (ignore zone))
    nil))

(setf clim3-zone::*display-functions*
      (list* #'clim3-ext:paint #'clim3-ext:appearance
	     clim3-zone::*display-functions*))

(defmethod clim3-ext:paint ((zone clim3:input))
  nil)

;;; Return true if ZONE paints every pixel that belongs to it in a way that
;;; does not depend on what was there before.  Then a port need not paint
;;; what is behind it.
;;;
;;; This is asked at any time, not only while ZONE is painted.  When the
;;; answer changes, the return value of APPEARANCE must change as well.  A
;;; method answers for the methods on PAINT that are specialized to the same
;;; class or to a superclass, but not for one that a subclass has.
(defgeneric clim3-ext:covers-p (zone)
  (:method (zone)
    (declare (ignore zone))
    nil))

;;; Return true if the pixels that ZONE paints do not depend on where it is, as
;;; long as it is moved by an entire number of pixels.  Then a port can move
;;; them together with ZONE.  The children of ZONE are asked by themselves.
;;;
;;; What COVERS-P says about APPEARANCE and about subclasses holds here, too.
;;;
;;; The value :CLIPPED means that the pixels also do not depend on how much of
;;; ZONE is inside the clipping region.  This is only for our own classes.
(defgeneric clim3-ext:looks-the-same-anywhere-p (zone)
  (:method (zone)
    (declare (ignore zone))
    nil))

;;; Return a part of ZONE in which it does the same to every pixel or nothing
;;; at all, as a list of the left, top, right, and bottom edges in the
;;; coordinate system of ZONE, or NIL if there is none.  The same rules hold.
(defgeneric even-part (zone)
  (:method (zone)
    (declare (ignore zone))
    nil))

(defun entire-part (zone)
  (list 0 0 (clim3:width zone) (clim3:height zone)))

;;; Call FUNCTION with the lowest child of ZONE that must be painted, because
;;; it hides all those that are painted before it, or with NIL if every child
;;; must be painted.
;;; This is called in the same dynamic environment as PAINT, and FUNCTION
;;; paints the children.
(defgeneric call-with-lowest-child (port function zone)
  (:method (port function zone)
    (declare (ignore port zone))
    (funcall function nil)))

;;; Return true if ZONE gets a pixel that its size does not give it.
(defun thin-p (zone)
  (let ((size (min (clim3:width zone) (clim3:height zone))))
    (and (plusp size) (< (* clim3-ext:*scale* size) 1))))

;;; The children that are thinner than a pixel share it with a neighbor.
;;; They come last, unless the depths say otherwise, so that they are not
;;; painted over.
(defmethod clim3-ext:paint ((zone clim3-ext:compound-mixin))
  (call-with-lowest-child
   clim3:*port*
   (lambda (lowest-child)
     (let ((later-p (and (< clim3-ext:*scale* 1)
			 (typep zone 'clim3-ext:child-depth-insignificant-mixin)))
	   (hidden-p (not (null lowest-child)))
	   (thin-children '()))
       (flet ((paint-child (child)
		(clim3:with-zone child
		  (clim3-ext:paint child))))
	 (clim3-ext:map-over-children-bottom-to-top
	  (lambda (child)
	    (when (eq child lowest-child)
	      (setf hidden-p nil))
	    (cond ((and later-p (thin-p child))
		   (push child thin-children))
		  ((not hidden-p)
		   (paint-child child))))
	  zone)
	 (mapc #'paint-child (nreverse thin-children)))))
   zone))
