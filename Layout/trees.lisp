(cl:in-package #:clim3-layout)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Classes VERTICAL-MIXIN and HORIZONTAL-MIXIN.
;;;
;;; The AXIS of a tree is the dimension in which its children follow
;;; each other.  A tree and all of its nodes have the same axis.

(defgeneric axis (zone))

(defclass vertical-mixin () ())

(defmethod axis ((zone vertical-mixin))
  :vertical)

(defclass horizontal-mixin () ())

(defmethod axis ((zone horizontal-mixin))
  :horizontal)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class TREE.
;;;
;;; A tree can have no children or a single child. 

(defclass tree (clim3:standard-zone
		clim3-ext:compound-mixin
		clim3-ext:child-depth-insignificant-mixin
		clim3-ext:changing-child-hsprawl-changes-hsprawl-mixin
		clim3-ext:changing-child-vsprawl-changes-vsprawl-mixin
		2-3-tree:tree)
  ())

(defmethod clim3-ext:map-over-children (function (zone tree))
  (unless (null (2-3-tree:root zone))
    (funcall function (2-3-tree:root zone))))

(defmethod clim3-ext:compute-vsprawl ((zone tree))
  (let ((root (2-3-tree:root zone)))
    (if (null root)
	(setf (clim3-ext:vsprawl zone)
	      (clim3-sprawl:sprawl 0 0 nil))
	(progn (clim3-ext:ensure-vsprawl-valid root)
	       (setf (clim3-ext:vsprawl zone)
		     (clim3:vsprawl root))))))
				      
(defmethod clim3-ext:compute-hsprawl ((zone tree))
  (let ((root (2-3-tree:root zone)))
    (if (null root)
	(setf (clim3-ext:hsprawl zone)
	      (clim3-sprawl:sprawl 0 0 nil))
	(progn (clim3-ext:ensure-hsprawl-valid root)
	       (setf (clim3-ext:hsprawl zone)
		     (clim3:hsprawl root))))))

;;; Each zone in a horizontal tree gets its natural width.
(defmethod clim3-ext:compute-height-depends-on-width-p ((zone tree))
  (and (eq (axis zone) :vertical) (call-next-method)))

(defmethod clim3-ext:compute-vsprawl-for-width ((zone tree) width)
  (clim3-ext:vsprawl-for-width (2-3-tree:root zone) width))

(defmethod clim3-ext:impose-child-layouts ((zone tree))
  (let ((root (2-3-tree:root zone))
	(width (clim3:width zone))
	(height (clim3:height zone)))
    (unless (null root)
      (clim3-ext:ensure-hsprawl-valid root)
      (clim3-ext:vsprawl-for-width root width)
      (setf (clim3-ext:hpos root) 0)
      (setf (clim3-ext:vpos root) 0)
      (clim3-ext:impose-size root width height))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class NODE.
;;;
;;; This is the base class of all the node classes: LEAF, 2-NODE, and
;;; 3-NODE.

(defclass node (clim3:standard-zone
		clim3-ext:compound-mixin
		clim3-ext:changing-child-hsprawl-changes-hsprawl-mixin
		clim3-ext:changing-child-vsprawl-changes-vsprawl-mixin
		clim3-ext:child-depth-insignificant-mixin)

  ())

(defmethod clim3-ext:compute-height-depends-on-width-p ((zone node))
  (and (eq (axis zone) :vertical) (call-next-method)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class LEAF.

(defclass leaf (node 2-3-tree:leaf)
  ())

(defmethod clim3-ext:map-over-children (function (zone leaf))
  (funcall function (2-3-tree:item zone)))

(defmethod clim3-ext:compute-vsprawl ((zone leaf))
  (let ((item (2-3-tree:item zone)))
    (clim3-ext:ensure-vsprawl-valid item)
    (setf (clim3-ext:vsprawl zone)
	  (clim3:vsprawl item))))
				      
(defmethod clim3-ext:compute-hsprawl ((zone leaf))
  (let ((item (2-3-tree:item zone)))
    (clim3-ext:ensure-hsprawl-valid item)
    (setf (clim3-ext:hsprawl zone)
	  (clim3:hsprawl item))))

(defmethod clim3-ext:compute-vsprawl-for-width ((zone leaf) width)
  (clim3-ext:vsprawl-for-width (2-3-tree:item zone) width))

;;; The item has its natural size along the axis.  Across the axis, it
;;; fills the tree, but it is never made smaller than its natural size,
;;; unless it can then become higher.
(defmethod clim3-ext:impose-child-layouts ((zone leaf))
  (let ((child (2-3-tree:item zone))
	(width (clim3:width zone))
	(height (clim3:height zone)))
    (clim3-ext:ensure-hsprawl-valid child)
    (setf (clim3-ext:hpos child) 0)
    (setf (clim3-ext:vpos child) 0)
    (if (clim3-ext:height-depends-on-width-p zone)
	(clim3-ext:impose-size child width (height-for-width child width))
	(multiple-value-bind (natural-width natural-height)
	    (progn (clim3-ext:ensure-vsprawl-valid child)
		   (clim3:natural-size child))
	  (ecase (axis zone)
	    (:vertical
	     (clim3-ext:impose-size
	      child (max natural-width width) natural-height))
	    (:horizontal
	     (clim3-ext:impose-size
	      child natural-width (max natural-height height))))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class INNER-NODE.
;;;
;;; This is the base class of the nodes that have other nodes as
;;; children.

(defclass inner-node (node)
  ())

(defun node-children (zone)
  (let ((children '()))
    (clim3-ext:map-over-children (lambda (child) (push child children)) zone)
    (nreverse children)))

;;; Combine SPRAWLS, which belong to the children of ZONE and to
;;; DIMENSION.
(defun combine-node-sprawls (zone dimension sprawls)
  (if (eq dimension (axis zone))
      (clim3-sprawl:combine-in-series sprawls)
      (clim3-sprawl:combine-by-maximum sprawls)))

(defmethod clim3-ext:compute-hsprawl ((zone inner-node))
  (clim3-ext:map-over-children #'clim3-ext:ensure-hsprawl-valid zone)
  (setf (clim3-ext:hsprawl zone)
	(combine-node-sprawls
	 zone :horizontal (mapcar #'clim3:hsprawl (node-children zone)))))

(defmethod clim3-ext:compute-vsprawl ((zone inner-node))
  (clim3-ext:map-over-children #'clim3-ext:ensure-vsprawl-valid zone)
  (setf (clim3-ext:vsprawl zone)
	(combine-node-sprawls
	 zone :vertical (mapcar #'clim3:vsprawl (node-children zone)))))

(defmethod clim3-ext:compute-vsprawl-for-width ((zone inner-node) width)
  (clim3-sprawl:combine-in-series
   (vsprawls-for-width (node-children zone) width)))

;;; Each child gets the size of ZONE across the axis, so that the size
;;; of the tree reaches the leaves.
(defmethod clim3-ext:impose-child-layouts ((zone inner-node))
  (let ((position 0))
    (clim3-ext:map-over-children
     (lambda (child)
       (clim3-ext:ensure-hsprawl-valid child)
       (ecase (axis zone)
	 (:vertical
	  (let* ((width (clim3:width zone))
		 (height (height-for-width child width)))
	    (setf (clim3-ext:hpos child) 0)
	    (setf (clim3-ext:vpos child) position)
	    (clim3-ext:impose-size child width height)
	    (incf position height)))
	 (:horizontal
	  (clim3-ext:ensure-vsprawl-valid child)
	  (let ((width (clim3:natural-size child)))
	    (setf (clim3-ext:hpos child) position)
	    (setf (clim3-ext:vpos child) 0)
	    (clim3-ext:impose-size child width (clim3:height zone))
	    (incf position width)))))
     zone)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class 2-NODE.

(defclass 2-node (inner-node 2-3-tree:2-node)
  ())

(defmethod clim3-ext:map-over-children (function (zone 2-node))
  (funcall function (2-3-tree:left zone))
  (funcall function (2-3-tree:right zone)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class 3-NODE.

(defclass 3-node (inner-node 2-3-tree:3-node)
  ())

(defmethod clim3-ext:map-over-children (function (zone 3-node))
  (funcall function (2-3-tree:left zone))
  (funcall function (2-3-tree:middle zone))
  (funcall function (2-3-tree:right zone)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; These :BEFORE methods on the 2-3-tree generic functions for
;;; modifying the children of the tree and the nodes make sure that
;;; the parent of the child is assigned correctly.

(defmethod (setf 2-3-tree:root) :before ((new-root null) (tree tree))
  (let ((old-root (2-3-tree:root tree)))
    (unless (null old-root)
      (setf (clim3-ext:parent old-root) nil))))

(defmethod (setf 2-3-tree:root) :before ((new-root node) (tree tree))
  (assert (null (clim3-ext:parent new-root)))
  (setf (clim3-ext:parent new-root) tree))

(defmethod (setf 2-3-tree:item) :before (zone (leaf leaf))
  (assert (null (clim3-ext:parent zone)))
  (setf (clim3-ext:parent zone) leaf))

(defmethod (setf 2-3-tree:left) :before ((new-left null) (node node))
  (let ((old-left (2-3-tree:left node)))
    (unless (null old-left)
      (setf (clim3-ext:parent old-left) nil))))

(defmethod (setf 2-3-tree:left) :before ((new-left node) (node node))
  (assert (null (clim3-ext:parent new-left)))
  (setf (clim3-ext:parent new-left) node))

(defmethod (setf 2-3-tree:middle) :before ((new-middle null) (node node))
  (let ((old-middle (2-3-tree:middle node)))
    (unless (null old-middle)
      (setf (clim3-ext:parent old-middle) nil))))

(defmethod (setf 2-3-tree:middle) :before ((new-middle node) (node node))
  (assert (null (clim3-ext:parent new-middle)))
  (setf (clim3-ext:parent new-middle) node))

(defmethod (setf 2-3-tree:right) :before ((new-right null) (node node))
  (let ((old-right (2-3-tree:right node)))
    (unless (null old-right)
      (setf (clim3-ext:parent old-right) nil))))

(defmethod (setf 2-3-tree:right) :before ((new-right node) (node node))
  (assert (null (clim3-ext:parent new-right)))
  (setf (clim3-ext:parent new-right) node))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; These :AFTER methods on the same functions invalidate the sprawls
;;; of the tree or the node, and of the zones that contain it.  A node
;;; that is modified by an insertion or a deletion is detached from
;;; its parent meanwhile, but then the parent is modified as well when
;;; the node is attached again.

(defun invalidate-sprawls (zone)
  (setf (clim3:hsprawl zone) nil)
  (setf (clim3:vsprawl zone) nil))

(defmethod (setf 2-3-tree:root) :after (new-root (tree tree))
  (declare (ignore new-root))
  (invalidate-sprawls tree))

(defmethod (setf 2-3-tree:item) :after (new-item (leaf leaf))
  (declare (ignore new-item))
  (invalidate-sprawls leaf))

(defmethod (setf 2-3-tree:left) :after (new-left (node node))
  (declare (ignore new-left))
  (invalidate-sprawls node))

(defmethod (setf 2-3-tree:middle) :after (new-middle (node node))
  (declare (ignore new-middle))
  (invalidate-sprawls node))

(defmethod (setf 2-3-tree:right) :after (new-right (node node))
  (declare (ignore new-right))
  (invalidate-sprawls node))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class VTREE and the classes of its nodes.

(defclass vleaf (vertical-mixin leaf) ())

(defclass v2-node (vertical-mixin 2-node) ())

(defclass v3-node (vertical-mixin 3-node) ())

(defclass clim3:vtree (vertical-mixin tree) ())

(defmethod 2-3-tree:leaf-class ((tree clim3:vtree))
  'vleaf)

(defmethod 2-3-tree:2-node-class ((tree clim3:vtree))
  'v2-node)

(defmethod 2-3-tree:3-node-class ((tree clim3:vtree))
  'v3-node)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class HTREE and the classes of its nodes.

(defclass hleaf (horizontal-mixin leaf) ())

(defclass h2-node (horizontal-mixin 2-node) ())

(defclass h3-node (horizontal-mixin 3-node) ())

(defclass clim3:htree (horizontal-mixin tree) ())

(defmethod 2-3-tree:leaf-class ((tree clim3:htree))
  'hleaf)

(defmethod 2-3-tree:2-node-class ((tree clim3:htree))
  'h2-node)

(defmethod 2-3-tree:3-node-class ((tree clim3:htree))
  'h3-node)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Operations

(defgeneric clim3:insert-zone (tree zone position))

(defgeneric clim3:delete-zone (tree position))

(defgeneric clim3:zone-count (tree))

(defgeneric clim3:find-zone (tree position))

(defgeneric clim3:offset (zone))

;;; Return the position of ZONE in the innermost tree that contains it, so
;;; that FIND-ZONE returns ZONE if it is given that position.
(defun clim3:zone-index (zone)
  (loop with index = 0
	for child = zone then parent
	for parent = (clim3-ext:parent child)
	until (typep parent 'tree)
	do (when (null parent)
	     (error "The zone ~s is not in any tree." zone))
	   (block siblings
	     (clim3-ext:map-over-children
	      (lambda (sibling)
		(when (eq sibling child)
		  (return-from siblings))
		(incf index (2-3-tree:size sibling)))
	      parent))
	finally (return index)))

;;; An insertion takes the tree apart, so we must check ZONE first.  The
;;; 2-3-tree checks the position before it changes anything.
(defmethod clim3:insert-zone ((tree tree) zone position)
  (unless (clim3:zone-p zone)
    (error "A new child must be a zone: ~s" zone))
  (unless (null (clim3-ext:parent zone))
    (error "Attempt to connect the zone ~s, which is already connected." zone))
  (2-3-tree:insert tree zone position))

(defmethod clim3:delete-zone ((tree tree) position)
  (let* ((zone (2-3-tree:find tree position))
	 (leaf (clim3-ext:parent zone))
	 (mine-p (contains-node-p tree leaf)))
    (2-3-tree:delete tree position)
    (when mine-p
      (setf (clim3-ext:parent zone) nil))))

;;; Return true if NODE is a node of TREE.
(defun contains-node-p (tree node)
  (loop for zone = node then (clim3-ext:parent zone)
	while (typep zone 'node)
	finally (return (eq zone tree))))

(defmethod clim3:zone-count ((tree tree))
  (2-3-tree:size tree))

(defmethod clim3:find-zone ((tree tree) position)
  (2-3-tree:find tree position))

;;; A port only lays out the zones that are visible, but the offset is
;;; typically wanted for a zone that is about to be scrolled into
;;; view.  For that reason, we lay out every zone on the path from the
;;; tree to ZONE before we look at the positions.  The offset is along
;;; the axis of the innermost tree that contains ZONE.
(defmethod clim3:offset (zone)
  (let* ((path (list zone))
	 (tree (loop for z = (clim3-ext:parent zone) then (clim3-ext:parent z)
		     until (typep z 'tree)
		     do (push z path)
		     finally (return z))))
    (loop for z in path
	  do (clim3-ext:impose-child-layouts (clim3-ext:parent z))
	  sum (ecase (axis tree)
		(:vertical (clim3:vpos z))
		(:horizontal (clim3:hpos z))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Functions VTREE and HTREE (constructors).

(defun clim3:vtree ()
  (make-instance 'clim3:vtree))

(defun clim3:htree ()
  (make-instance 'clim3:htree))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Updating a tree.  The zones that have been inserted are its children as
;;; far as the client is concerned, and the nodes are not.

(defmethod clim3-ext:slot-roles append ((zone tree))
  '((2-3-tree::%root :derived)))

(defmethod clim3-ext:positions-described-p ((zone tree))
  nil)

(defmethod clim3-ext:described-children ((zone tree))
  (let ((zones '()))
    (labels ((traverse (zone)
	       (if (typep zone 'leaf)
		   (push (2-3-tree:item zone) zones)
		   (clim3-ext:map-over-children #'traverse zone))))
      (clim3-ext:map-over-children #'traverse zone))
    (nreverse zones)))

;;; Return true if those of ZONES that have a place in POSITIONS are
;;; already in the right order.
(defun in-order-p (zones positions)
  (loop with previous = -1
	for zone in zones
	for position = (gethash zone positions)
	always (or (null position)
		   (and (< previous position)
			(setf previous position)))))

;;; Make ZONES, some of which can already be there, what TREE contains.
;;; Zones that stay are left alone, unless the order changes.
(defun clim3-ext:set-tree-zones (tree zones)
  (let ((positions (make-hash-table :test #'eq))
	(before (clim3-ext:described-children tree)))
    (loop for zone in zones
	  for position from 0
	  do (setf (gethash zone positions) position))
    (let* ((in-order-p (in-order-p before positions))
	   (remaining
	     (loop for zone in before
		   for stays-p = (and in-order-p (gethash zone positions))
		   when stays-p
		     collect zone)))
      (cond ((null remaining)
	     (loop for zone in before
		   do (when (contains-node-p tree (clim3-ext:parent zone))
			(setf (clim3-ext:parent zone) nil)))
	     (setf (2-3-tree:root tree) nil))
	    (t
	     (loop for zone in (reverse before)
		   for index downfrom (1- (length before))
		   do (when (null (gethash zone positions))
			(clim3:delete-zone tree index)))))
      (loop for zone in zones
	    for index from 0
	    do (cond ((eq zone (first remaining))
		      (pop remaining))
		     (t
		      (clim3:insert-zone tree zone index)))))))

(defmethod clim3-ext:install-children ((zone tree) new)
  (clim3-ext:set-tree-zones
   zone
   (loop for child in (clim3-ext:described-children new)
	 for successor = (clim3-ext:successor child)
	 do (unless (contains-node-p zone (clim3-ext:parent successor))
	      (clim3-zone::forget-parent successor))
	 collect successor)))
