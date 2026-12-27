(cl:in-package #:clim3-graphics)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Finding the nodes of a graph.
;;;
;;; A node is known by its index.  The nodes are numbered in the order in
;;; which they are found, one level after the other.

(defstruct (node (:copier nil))
  object
  ;; The node that this one has been found from, or NIL, and the number of
  ;; steps from a root.
  finder
  level
  ;; The indices of the nodes to which there is an edge.
  (targets '())
  ;; The rest is computed by ARRANGE-NODES.
  (generation 0)
  ;; The indices of the nodes that this one is centered beside.
  (dependents '())
  (owned-p nil))

;;; Return two functions.  The first one returns the index of an object, or
;;; NIL, and the second one remembers the index of an object.
(defun make-index (test)
  (let ((name (find test '(eq eql equal equalp)
		    :test (lambda (test name)
			    (or (eq test name)
				(eq test (fdefinition name)))))))
    (if (null name)
	(let ((entries '()))
	  (values (lambda (object)
		    (cdr (assoc object entries :test test)))
		  (lambda (object index)
		    (push (cons object index) entries))))
	(let ((table (make-hash-table :test name)))
	  (values (lambda (object)
		    (values (gethash object table)))
		  (lambda (object index)
		    (setf (gethash object table) index)))))))

;;; Return true if OBJECT is the one of NODE or of a node on the way to it.
(defun ancestor-p (object node test)
  (loop for ancestor = node then (node-finder ancestor)
	until (null ancestor)
	  thereis (funcall test object (node-object ancestor))))

(defun find-nodes (roots children merge-p test max-depth)
  (let ((nodes (make-array 16 :adjustable t :fill-pointer 0)))
    (multiple-value-bind (find-index remember) (make-index test)
      (flet ((ensure-node (object finder level)
	       (or (if merge-p (funcall find-index object) nil)
		   (let ((index (vector-push-extend
				 (make-node :object object :finder finder
					    :level level)
				 nodes)))
		     (when merge-p
		       (funcall remember object index))
		     index)))
	     (leaf-p (node)
	       (or (eql (node-level node) max-depth)
		   (and (not merge-p)
			(not (null (node-finder node)))
			(ancestor-p (node-object node) (node-finder node)
				    test)))))
	(dolist (root roots)
	  (ensure-node root nil 0))
	(loop for i from 0
	      while (< i (length nodes))
	      do (let ((node (aref nodes i)))
		   (unless (leaf-p node)
		     (setf (node-targets node)
			   (remove-duplicates
			    (loop for child in (funcall children
							(node-object node))
				  collect (ensure-node
					   child node (1+ (node-level node))))
			    :from-end t)))))))
    nodes))

;;; Call FUNCTION with each node of NODES and with those of its targets that
;;; are not on a way back to the node, a node before its targets.
(defun map-over-nodes-in-order (function nodes)
  (let ((states (make-array (length nodes) :initial-element :new))
	(forward (make-array (length nodes) :initial-element '()))
	(order '())
	;; Each entry is a node and those of its targets that are left.
	(stack '()))
    (flet ((enter (i)
	     (setf (aref states i) :open)
	     (push (cons i (node-targets (aref nodes i))) stack)))
      (dotimes (root (length nodes))
	(when (eq (aref states root) :new)
	  (enter root))
	(loop until (null stack)
	      do (let* ((entry (first stack))
			(i (car entry)))
		   (if (null (cdr entry))
		       (progn (setf (aref states i) :done)
			      (push i order)
			      (pop stack))
		       (let ((target (pop (cdr entry))))
			 (unless (eq (aref states target) :open)
			   (push target (aref forward i)))
			 (when (eq (aref states target) :new)
			   (enter target))))))))
    (dolist (i order)
      (funcall function i (reverse (aref forward i))))))

;;; An edge goes from one generation to a later one, unless it closes a
;;; cycle.  Each node that is not in the first generation depends on one in
;;; the generation before.
(defun arrange-nodes (nodes)
  (map-over-nodes-in-order
   (lambda (i targets)
     (loop with next = (1+ (node-generation (aref nodes i)))
	   for target in targets
	   for node = (aref nodes target)
	   do (setf (node-generation node)
		    (max next (node-generation node)))))
   nodes)
  (map-over-nodes-in-order
   (lambda (i targets)
     (loop with node = (aref nodes i)
	   for target in targets
	   for target-node = (aref nodes target)
	   do (when (and (not (node-owned-p target-node))
			 (= (node-generation target-node)
			    (1+ (node-generation node))))
		(setf (node-owned-p target-node) t)
		(push target (node-dependents node))))
     (setf (node-dependents (aref nodes i))
	   (reverse (node-dependents (aref nodes i)))))
   nodes))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class GRAPH.
;;;
;;; A graph shows nodes, and lines from each one to its children.  A
;;; generation of nodes is beside the one before, and all of its nodes start
;;; at the same place.  A node is centered beside those that depend on it.
;;; Every node has its natural size, and so does the graph.
;;;
;;; The dimension in which the generations follow each other is called the
;;; main axis here, and the other one is the cross axis.

(defclass clim3:graph
    (clim3:standard-zone
     clim3-ext:list-children-mixin
     clim3-ext:changing-child-hsprawl-changes-hsprawl-mixin
     clim3-ext:changing-child-vsprawl-changes-vsprawl-mixin
     clim3-ext:changing-children-changes-both-sprawls-mixin
     clim3-ext:changing-child-position-not-allowed-mixin
     clim3-ext:child-depth-insignificant-mixin)
  (;; A list with an element for each child: its generation, the indices of
   ;; the nodes that it is centered beside, and those that it has edges to.
   ;; It is a list so that an update can tell whether it is different.
   (%shape :initarg :shape :reader shape)
   (%objects :initarg :objects :reader objects)
   (%test :initarg :test :reader test)
   (%orientation :initarg :orientation :reader orientation)
   (%generation-spacing :initarg :generation-spacing
			:reader generation-spacing)
   (%sibling-spacing :initarg :sibling-spacing :reader sibling-spacing)
   (%ink :initarg :ink :reader clim3:ink)
   (%line-style :initarg :line-style :reader line-style)
   ;; A vector of the edges of the last layout, each a list of the
   ;; positions of its two ends.  They are sorted by the upper end.
   (%edges :initform #() :accessor edges)))

(defun generation-count (shape)
  (reduce #'max shape :key (lambda (node) (1+ (first node)))
		      :initial-value 0))

;;; Return a list of the positions of the nodes along the main axis, and the
;;; size of the graph.  SIZES has the size of each node.
(defun main-positions (shape sizes spacing)
  (let* ((count (generation-count shape))
	 (widest (make-array count :initial-element 0))
	 (starts (make-array count)))
    (loop for (generation) in shape
	  for size in sizes
	  do (setf (aref widest generation)
		   (max size (aref widest generation))))
    (let ((position 0))
      (dotimes (generation count)
	(setf (aref starts generation) position)
	(incf position (+ (aref widest generation) spacing)))
      (values (loop for (generation) in shape
		    collect (aref starts generation))
	      (max 0 (- position spacing))))))

;;; The same along the cross axis.  Each node has a band for itself and for
;;; everything that depends on it.  The node is in the middle of its band,
;;; and so are the bands of its dependents.
(defun cross-positions (shape sizes spacing)
  (let* ((count (length shape))
	 (nodes (coerce shape 'simple-vector))
	 (sizes (coerce sizes 'simple-vector))
	 (generations (make-array (generation-count shape)
				  :initial-element '()))
	 ;; The space that the dependents of a node take.
	 (inner (make-array count :initial-element 0))
	 (bands (make-array count))
	 (positions (make-array count)))
    (loop for i from (1- count) downto 0
	  do (push i (aref generations (first (aref nodes i)))))
    (loop for generation across (reverse generations)
	  do (dolist (i generation)
	       (let ((dependents (second (aref nodes i))))
		 (unless (null dependents)
		   (setf (aref inner i)
			 (+ (loop for dependent in dependents
				  sum (aref bands dependent))
			    (* spacing (1- (length dependents)))))))
	       (setf (aref bands i) (max (aref inner i) (aref sizes i)))))
    (flet ((place (nodes start)
	     (loop for i in nodes
		   do (setf (aref positions i) start)
		      (incf start (+ (aref bands i) spacing)))
	     (- start spacing)))
      (let ((size (max 0 (place (if (zerop (length generations))
				    '()
				    (aref generations 0))
				0))))
	(loop for generation across generations
	      do (dolist (i generation)
		   (let ((start (aref positions i))
			 (band (aref bands i)))
		     (place (second (aref nodes i))
			    (+ start (floor (- band (aref inner i)) 2)))
		     (setf (aref positions i)
			   (+ start (floor (- band (aref sizes i)) 2))))))
	(values (coerce positions 'list) size)))))

(defun horizontal-positions (zone widths)
  (ecase (orientation zone)
    (:horizontal
     (main-positions (shape zone) widths (generation-spacing zone)))
    (:vertical
     (cross-positions (shape zone) widths (sibling-spacing zone)))))

(defun vertical-positions (zone heights)
  (ecase (orientation zone)
    (:horizontal
     (cross-positions (shape zone) heights (sibling-spacing zone)))
    (:vertical
     (main-positions (shape zone) heights (generation-spacing zone)))))

(defun node-widths (zone)
  (loop for child in (clim3:children zone)
	do (clim3-ext:ensure-hsprawl-valid child)
	collect (clim3-sprawl:size (clim3:hsprawl child))))

(defun node-heights (zone)
  (loop for child in (clim3:children zone)
	do (clim3-ext:ensure-vsprawl-valid child)
	collect (clim3-sprawl:size (clim3:vsprawl child))))

(defmethod clim3-ext:compute-hsprawl ((zone clim3:graph))
  (let ((width (nth-value 1 (horizontal-positions zone (node-widths zone)))))
    (setf (clim3-ext:hsprawl zone)
	  (clim3-sprawl:sprawl width width width))))

(defmethod clim3-ext:compute-vsprawl ((zone clim3:graph))
  (let ((height (nth-value 1 (vertical-positions zone (node-heights zone)))))
    (setf (clim3-ext:vsprawl zone)
	  (clim3-sprawl:sprawl height height height))))

(defmethod clim3-ext:compute-height-depends-on-width-p ((zone clim3:graph))
  nil)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The edges.

(defun edge-top (edge)
  (destructuring-bind (x1 y1 x2 y2) edge
    (declare (ignore x1 x2))
    (min y1 y2)))

(defun edge-bottom (edge)
  (destructuring-bind (x1 y1 x2 y2) edge
    (declare (ignore x1 x2))
    (max y1 y2)))

;;; Return the edge from the node PARENT to the node CHILD.
(defun edge-between (zone parent child)
  (flet ((side (node horizontal-part vertical-part)
	   (list (+ (clim3:hpos node) (* horizontal-part (clim3:width node)))
		 (+ (clim3:vpos node) (* vertical-part (clim3:height node))))))
    (ecase (orientation zone)
      (:horizontal
       (append (side parent 1 1/2) (side child 0 1/2)))
      (:vertical
       (append (side parent 1/2 1) (side child 1/2 0))))))

(defun compute-edges (zone)
  (let ((nodes (coerce (clim3:children zone) 'simple-vector)))
    (sort (coerce (loop for (nil nil targets) in (shape zone)
			for parent across nodes
			nconc (loop for target in targets
				    collect (edge-between
					     zone parent (aref nodes target))))
		  'simple-vector)
	  #'< :key #'edge-top)))

;;; The vector of the edges stays the same one as long as no edge moves.
(defmethod clim3-ext:impose-child-layouts ((zone clim3:graph))
  (let ((widths (node-widths zone))
	(heights (node-heights zone)))
    (loop for child in (clim3:children zone)
	  for hpos in (horizontal-positions zone widths)
	  for vpos in (vertical-positions zone heights)
	  for width in widths
	  for height in heights
	  do (setf (clim3-ext:hpos child) hpos)
	     (setf (clim3-ext:vpos child) vpos)
	     (clim3-ext:impose-size child width height)))
  (let ((edges (compute-edges zone)))
    (unless (equalp edges (edges zone))
      (setf (edges zone) edges))))

(defmethod clim3-ext:appearance ((zone clim3:graph))
  (list (edges zone) (clim3-color:ink-appearance (clim3:ink zone))
	(line-style zone) clim3-rendering:*line-alignment*))

(defmethod clim3-ext:looks-the-same-anywhere-p ((zone clim3:graph))
  t)

;;; Return a list of those of EDGES with ink that can be painted right now.
(defun edges-to-paint (edges thickness)
  (if (clim3-ext:paints-pixels-p clim3:*port*)
      (multiple-value-bind (first-row end-row)
	  (clim3-port:painted-rows clim3:*port*)
	(flet ((unit (row)
		 (/ (- row clim3-port:*vpos*) clim3-ext:*scale*)))
	  ;; Aligning a line to the pixels can move it by one of them.
	  (let* ((margin (+ thickness (/ 2 clim3-ext:*scale*)))
		 (top (- (unit first-row) margin))
		 (bottom (+ (unit end-row) margin))
		 (low 0)
		 (high (length edges)))
	    (loop while (< low high)
		  do (let ((middle (floor (+ low high) 2)))
		       (if (< (edge-top (aref edges middle)) bottom)
			   (setf low (1+ middle))
			   (setf high middle))))
	    (loop for i from 0 below low
		  for edge = (aref edges i)
		  when (> (edge-bottom edge) top)
		    collect edge))))
      (coerce edges 'list)))

;;; All edges are in one path, so that a translucent ink has the same color
;;; where two of them cross.
(defun edge-path (edges)
  (clim3:make-path (loop for (x1 y1 x2 y2) in edges
			 collect `(:move ,x1 ,y1)
			 collect `(:line ,x2 ,y2))))

(defmethod clim3-ext:paint ((zone clim3:graph))
  (let* ((line-style (line-style zone))
	 (edges (edges-to-paint (edges zone) (clim3:thickness line-style))))
    (unless (null edges)
      (clim3:stroke-path (edge-path edges) (clim3:ink zone) line-style)))
  (call-next-method))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Function GRAPH (constructor).

;;; Give each of ZONES a key that is made from its object, so that a node
;;; keeps its zone in an update.  Objects that occur several times are
;;; numbered.
(defun give-keys (zones objects)
  (let ((counts (make-hash-table :test #'equal)))
    (loop for zone in zones
	  for object in objects
	  do (clim3:keyed (list object (incf (gethash object counts 0)))
			  zone))))

;;; ROOTS is a list of objects.  CHILDREN is a function of an object that
;;; returns a list of objects, and NODE is one that returns a new zone.
;;; Each is called once for each node.
;;;
;;; ORIENTATION is :HORIZONTAL if the roots are at the left, or :VERTICAL if
;;; they are at the top.  If MERGE-DUPLICATES is true, then an object that
;;; is found again is not shown again, but there is an edge to its node.
;;; Otherwise, an object that is found below itself does not have any
;;; children there.  MAX-DEPTH is the largest number of steps from a root,
;;; or NIL.
(defun clim3:graph (roots
		    &key children (node 'clim3:present)
		      (orientation :horizontal)
		      (generation-spacing 32) (sibling-spacing 8)
		      merge-duplicates (test #'eql) max-depth
		      (ink (symbol-value 'clim3:*presentation-text-color*))
		      (line-style clim3-rendering:*default-line-style*))
  (check-type roots list)
  (check-type children (or function symbol))
  (check-type node (or function symbol))
  (check-type orientation (member :horizontal :vertical))
  (check-type generation-spacing (integer 0))
  (check-type sibling-spacing (integer 0))
  (check-type test (or function symbol))
  (check-type max-depth (or null (integer 0)))
  (check-type line-style clim3:line-style)
  (let* ((nodes (find-nodes roots (or children (constantly '()))
			    (not (null merge-duplicates)) test max-depth))
	 (objects (map 'list #'node-object nodes))
	 (zones (loop for object in objects
		      collect (funcall node object))))
    (dolist (zone zones)
      (unless (clim3:zone-p zone)
	(error "A node of a graph must be a zone: ~s" zone)))
    (clim3-ext:check-unconnected zones)
    (give-keys zones objects)
    (arrange-nodes nodes)
    (make-instance 'clim3:graph
      :children zones
      :shape (loop for node across nodes
		       collect (list (node-generation node)
				     (node-dependents node)
				     (node-targets node)))
      :objects objects
      :test test
      :orientation orientation
      :generation-spacing generation-spacing
      :sibling-spacing sibling-spacing
      :ink ink
      :line-style line-style)))

;;; Return the zone of the first node of GRAPH that shows OBJECT, or NIL.
(defun clim3-ext:graph-node (graph object)
  (loop for zone in (clim3:children graph)
	for node-object in (objects graph)
	do (when (funcall (test graph) object node-object)
	     (return zone))))

(defmethod clim3-ext:slot-roles append ((zone clim3:graph))
  '((%edges :derived) (%objects :invisible) (%test :invisible)))
