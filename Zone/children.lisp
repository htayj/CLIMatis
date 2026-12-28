(in-package #:clim3-zone)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function CHILDREN.
;;;
;;; This generic function returns the children of a compound zone.
;;; The representation of the return value depends on the subclass of
;;; COMPOUND-ZONE.  It could be a list, a vector, a 2-D array, or
;;; something else.  

(defgeneric clim3:children (zone))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function (SETF CHILDREN)
;;;
;;; This generic function sets the children of a compound zone.  The
;;; acceptable representation of the children depends on the subclass
;;; of SEVERAL-CHILDREN-MIXIN.  It could be a list, a vector, a 2-D
;;; array, or something else.  However, the representation is
;;; consistent with what is returned by the CHILDREN generic function,
;;; so that if a list is returned by that generic function, then a
;;; list is acceptable to this one too.  In particular, it is
;;; acceptable to call this function with the exact same value as was
;;; return by a call to CHILDREN.
;;;
;;; There are :around methods on this function (see below).  One is
;;; specialized for AT-MOST-ONE-CHILD-MIXIN, and the other for
;;; SEVERAL-CHILDREN-MIXIN, both subclasses of COMPOUND-ZONE.  These
;;; :around methods always call the primary methods, but they also do
;;; some extra work such as error checking, setting the parent of
;;; every new child, removing the parent of every removed child, and
;;; client notification.  The :around method calls CHILDREN, which has
;;; as a consequence that in order to use (SETF CHILDREN) the
;;; corresponding slot must be bound.

(defgeneric (setf clim3:children) (new-children compound-zone))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function CHILD.

(defgeneric clim3:child (zone))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function (SETF CHILD).

(defgeneric (setf clim3:child) (new-child zone))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function MAP-OVER-CHILDREN.
;;;
;;; The first argument is a function of a single argument.  The second
;;; argument is a zone.  This function calls the function given as the
;;; first argument on each child of the zone given as a second argument.  
;;;

(defgeneric clim3-ext:map-over-children (function zone))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class ATOMIC-MIXIN
;;;

(defclass clim3-ext:atomic-mixin (clim3-ext:child-depth-insignificant-mixin) ())

(defmethod clim3:children ((zone clim3-ext:atomic-mixin))
  '())

(defmethod clim3:child ((zone clim3-ext:atomic-mixin))
  nil)

(defmethod (setf clim3:children) (new-children (zone clim3-ext:atomic-mixin))
  (declare (ignore new-children))
  (error "can't set the children of an atomic zone"))

(defmethod clim3-ext:map-over-children (function (zone clim3-ext:atomic-mixin))
  (declare (ignore function))
  nil)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class COMPOUND-MIXIN.

(defclass clim3-ext:compound-mixin ()
  ())

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class SIMPLE-CHILDREN-MIXIN.

(defclass clim3-ext:simple-children-mixin (clim3-ext:compound-mixin)
  ((%children :initform '() :initarg :children :accessor clim3:children)))

;;; Signal an error if NEW-CHILDREN can not become the children of ZONE,
;;; either because the representation is wrong, or because some zone
;;; would then have more than one parent or more than one place.
(defgeneric check-new-children (new-children zone)
  (:method (new-children (zone clim3-ext:simple-children-mixin))
    (declare (ignore new-children))
    nil))

(defun check-new-child (child zone)
  (unless (clim3:zone-p child)
    (error "A new child must be a zone: ~s" child))
  (unless (or (null (clim3-ext:parent child))
	      (eq (clim3-ext:parent child) zone))
    (error "Attempt to connect the zone ~s, which is already connected." child)))

(defmethod (setf clim3:children) :before
    (new-children (zone clim3-ext:simple-children-mixin))
  (check-new-children new-children zone))

;;; A zone that is just being given the children that it already has, or NIL.
(defvar *zone-with-same-children* nil)

;;; Return true if NEW-CHILDREN, which nobody has checked yet, are certainly the
;;; children that ZONE has.  That is known only of a single child or none.  The
;;; list or the array that ZONE has can have been modified meanwhile, so that
;;; even an equal one can be new.  A child that has been detached can have
;;; changed without ZONE being told.
(defun certainly-same-children-p (new-children zone)
  (and (eq new-children (slot-value zone '%children))
       (or (null new-children)
	   (and (clim3:zone-p new-children)
		(eq (clim3-ext:parent new-children) zone)))))

(defmethod initialize-instance :after ((zone clim3-ext:simple-children-mixin) &key)
  (let ((children (clim3:children zone)))
    (unless (null children)
      (check-new-children children zone)
      (clim3-ext:map-over-children
       (lambda (child) (setf (clim3-ext:parent child) zone))
       zone))))

;;; CHILD is no longer a child of ZONE.  An update can already have given
;;; it another parent.
(defun release-child (child zone)
  (when (eq (clim3-ext:parent child) zone)
    (setf (clim3-ext:parent child) nil)))

;;; NEW-ITEMS can also contain things other than children.  Index the
;;; successors once instead of searching them again for each old child.
(defun release-removed-children (zone old-children new-items)
  (unless (null old-children)
    (let ((staying (make-hash-table :test #'eq :size (length old-children))))
      (map nil (lambda (item)
		 (when (clim3:zone-p item)
		   (setf (gethash item staying) t)))
	   new-items)
      (dolist (child old-children)
	(unless (gethash child staying)
	  (release-child child zone))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class AT-MOST-ONE-CHILD-MIXIN.
;;;

(defclass clim3-ext:at-most-one-child-mixin (clim3-ext:simple-children-mixin)
  ((%children :initarg :child)
   ;; What MEMO-ZONE remembers between two updates of the child.
   (%memo :initform nil :accessor memo)))

(defmethod clim3:child ((zone clim3-ext:at-most-one-child-mixin))
  (clim3:children zone))

(defmethod (setf clim3:child)
    (new-child (zone clim3-ext:at-most-one-child-mixin))
  (setf (clim3:children zone) new-child))

(defmethod (setf clim3:child) :around
    (new-child (zone clim3-ext:at-most-one-child-mixin))
  (let ((*zone-with-same-children*
	  (if (certainly-same-children-p new-child zone) zone nil)))
    (call-next-method)))

(defmethod (setf clim3:children) :around
    (new-child (zone clim3-ext:at-most-one-child-mixin))
  (declare (ignore new-child))
  (let ((child-before (clim3:children zone))
	(clim3-ext:*critical-sections* (1+ clim3-ext:*critical-sections*)))
    (call-next-method)
    (let ((child-after (clim3:children zone)))
      (unless (eq child-before child-after)
	(unless (null child-before)
	  (release-child child-before zone))
	(unless (null child-after)
	  (setf (clim3-ext:parent child-after) zone)))))
  new-child)

(defmethod check-new-children
    (new-child (zone clim3-ext:at-most-one-child-mixin))
  (unless (null new-child)
    (check-new-child new-child zone)))

(defmethod clim3-ext:map-over-children
    (function (zone clim3-ext:at-most-one-child-mixin))
  (let ((child (clim3:children zone)))
    (unless (null child)
      (funcall function child))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class SEVERAL-CHILDREN-MIXIN.
;;;

(defclass clim3-ext:several-children-mixin (clim3-ext:simple-children-mixin) ())

;;; Only the zones that come or go are told, so that a zone that stays
;;; keeps everything that depends on its parent.
(defmethod (setf clim3:children) :around
    (new-children (zone clim3-ext:several-children-mixin))
  (let ((old-children '())
	(staying (make-hash-table :test #'eq))
	(clim3-ext:*critical-sections* (1+ clim3-ext:*critical-sections*)))
    (clim3-ext:map-over-children
     (lambda (child) (push child old-children)) zone)
    (call-next-method)
    (clim3-ext:map-over-children
     (lambda (child) (setf (gethash child staying) t)) zone)
    (loop for child in old-children
	  do (unless (gethash child staying)
	       (release-child child zone)))
    (clim3-ext:map-over-children
     (lambda (child)
       (unless (eq (clim3-ext:parent child) zone)
	 (setf (clim3-ext:parent child) zone)))
     zone))
  new-children)

;;; Return a function that checks one new child of ZONE at a time, and
;;; that also signals an error if it is called twice with the same zone.
(defun make-child-checker (zone)
  (let ((seen (make-hash-table :test #'eq)))
    (lambda (child)
      (check-new-child child zone)
      (when (gethash child seen)
	(error "The zone ~s occurs more than once among the new children." child))
      (setf (gethash child seen) t))))

;;; Signal an error unless the elements of the list ZONES are different
;;; zones without a parent.  A function that puts several zones into
;;; containers of their own calls this one first, so that either all of
;;; them get a parent or none.
(defun clim3-ext:check-unconnected (zones)
  (mapc (make-child-checker nil) zones))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class LIST-CHILDREN-MIXIN.
;;;

(defclass clim3-ext:list-children-mixin (clim3-ext:several-children-mixin) ())

(defmethod clim3-ext:map-over-children
    (function (zone clim3-ext:list-children-mixin))
  (mapc function (clim3:children zone)))

(defmethod check-new-children
    (new-children (zone clim3-ext:list-children-mixin))
  (unless (listp new-children)
    (error "The new children must be a list: ~s" new-children))
  (mapc (make-child-checker zone) new-children))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class VECTOR-CHILDREN-MIXIN.
;;;

(defclass clim3-ext:vector-children-mixin (clim3-ext:several-children-mixin) ())

(defmethod clim3-ext:map-over-children
    (function (zone clim3-ext:vector-children-mixin))
  (map nil function (clim3:children zone)))

(defmethod check-new-children
    (new-children (zone clim3-ext:vector-children-mixin))
  (unless (vectorp new-children)
    (error "The new children must be a vector: ~s" new-children))
  (map nil (make-child-checker zone) new-children))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class MATRIX-CHILDREN-MIXIN.
;;;

(defclass clim3-ext:matrix-children-mixin (clim3-ext:several-children-mixin) ())

(defmethod clim3-ext:map-over-children
    (function (zone clim3-ext:matrix-children-mixin))
  (let ((children (clim3:children zone)))
    (loop for r from 0 below (array-dimension children 0)
	  do (loop for c from 0 below (array-dimension children 1)
		   do (funcall function (aref children r c))))))

(defmethod check-new-children
    (new-children (zone clim3-ext:matrix-children-mixin))
  (unless (and (arrayp new-children)
	       (= (array-rank new-children) 2))
    (error "The new children must be an array of rank 2: ~s" new-children))
  (loop with check = (make-child-checker zone)
	for index from 0 below (array-total-size new-children)
	do (funcall check (row-major-aref new-children index))))
