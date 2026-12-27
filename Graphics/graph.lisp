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
  ;; The index of the node in the generation before that is centered beside
  ;; this one, or NIL.
  (owner nil)
  ;; The set of the numbers of the objects from a root to this node.
  (path nil)
  ;; The index of the last node that was found to have an edge to this one.
  (last-source nil))

;;; Return the name of the test if a hash table can use TEST, or NIL.
(defun hash-table-test-name (test)
  (find test '(eq eql equal equalp)
	:test (lambda (test name)
		(or (eq test name)
		    (eq test (fdefinition name))))))

;;; Return two functions.  The first one returns the index of an object, or
;;; NIL, and the second one remembers the index of an object.
(defun make-index (test)
  (let ((name (hash-table-test-name test)))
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

;;; A set of integers that are not negative is a binary tree, in which the
;;; bits of an integer lead to its place.  It is not modified, so the paths
;;; to two nodes can share a part of it.  A set is NIL or a list whose first
;;; element is true if it contains 0, and whose rest are the sets for the
;;; even and for the odd integers above it.
(defun set-member-p (integer set)
  (cond ((null set) nil)
	((zerop integer) (first set))
	(t (set-member-p (ash integer -1)
			 (if (evenp integer) (second set) (third set))))))

(defun set-with (integer set)
  (destructuring-bind (&optional zero-p even odd) set
    (cond ((zerop integer) (list t even odd))
	  ((evenp integer)
	   (list zero-p (set-with (ash integer -1) even) odd))
	  (t
	   (list zero-p even (set-with (ash integer -1) odd))))))

;;; Return a function that returns true if the object of a node is also the
;;; one of a node on the way to it.  It must be called for each node after it
;;; was called for the one before on that way.
(defun make-repetition-finder (test)
  (if (null (hash-table-test-name test))
      (lambda (node)
	(loop for ancestor = (node-finder node) then (node-finder ancestor)
	      until (null ancestor)
		thereis (funcall test (node-object node)
				 (node-object ancestor))))
      (multiple-value-bind (find-index remember) (make-index test)
	(let ((count 0))
	  (lambda (node)
	    (let* ((object (node-object node))
		   (index (or (funcall find-index object)
			      (prog1 count
				(funcall remember object count)
				(incf count))))
		   (finder (node-finder node))
		   (path (if (null finder) nil (node-path finder))))
	      (setf (node-path node) (set-with index path))
	      (set-member-p index path)))))))

(defun find-nodes (roots children merge-p test max-depth)
  (let ((nodes (make-array 16 :adjustable t :fill-pointer 0))
	(repeated-p (if merge-p
			(constantly nil)
			(make-repetition-finder test))))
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
	       (or (funcall repeated-p node)
		   (eql (node-level node) max-depth))))
	(dolist (root roots)
	  (ensure-node root nil 0))
	(loop for i from 0
	      while (< i (length nodes))
	      do (let ((node (aref nodes i)))
		   (unless (leaf-p node)
		     (setf (node-targets node)
			   (loop for child in (funcall children
						       (node-object node))
				 for index = (ensure-node
					      child node (1+ (node-level node)))
				 for target = (aref nodes index)
				 unless (eql i (node-last-source target))
				   collect index
				 do (setf (node-last-source target) i))))))))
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
     (loop with next = (1+ (node-generation (aref nodes i)))
	   for target in targets
	   for node = (aref nodes target)
	   do (when (and (null (node-owner node))
			 (= (node-generation node) next))
		(setf (node-owner node) i))))
   nodes))

;;; Return a list with an element for each of NODES, and then one for each
;;; place where an edge passes a generation.  An element has the generation,
;;; the indices of the elements that this one is centered beside, and those
;;; of the elements that lines go to from here.  So no edge has to cross a
;;; node on its way.  An edge that leads forward has a place in each
;;; generation between those of its nodes.  One that closes a cycle also has
;;; places in these two, and they are beside the node that it leads to.  The
;;; second value is a list of the elements of the first generation in the
;;; order in which they are shown.
(defun graph-shape (nodes)
  (let ((places '())
	(next (length nodes))
	;; The steps of each node, and for each node the places in its own
	;; generation of the edges that lead back to it.
	(steps (make-array (length nodes) :initial-element '()))
	(returns (make-array (length nodes) :initial-element '())))
    (labels ((generation (i)
	       (node-generation (aref nodes i)))
	     (add-place (generation dependents target)
	       (push (list generation dependents (list target)) places)
	       (1- (incf next)))
	     (add-places-forward (i target)
	       (loop with first = next
		     with end = (generation target)
		     for generation from (1+ (generation i)) below end
		     do (if (= (1+ generation) end)
			    (add-place generation '() target)
			    (add-place generation
				       (list (1+ next)) (1+ next)))
		     finally (return first)))
	     (add-places-back (i target)
	       (loop with last = (generation i)
		     with previous = target
		     for generation from (generation target) to last
		     for place = (add-place generation
					    (if (= generation last)
						'()
						(list (1+ next)))
					    previous)
		     do (when (= previous target)
			  (push place (aref returns target)))
			(setf previous place)
		     finally (return previous)))
	     (with-returns (i)
	       (cons i (reverse (aref returns i)))))
      (dotimes (i (length nodes))
	(setf (aref steps i)
	      (loop for target in (node-targets (aref nodes i))
		    for distance = (- (generation target) (generation i))
		    collect (cond ((= distance 1) target)
				  ((plusp distance)
				   (add-places-forward i target))
				  (t
				   (add-places-back i target))))))
      (values
       (append
	(loop for i from 0 below (length nodes)
	      collect
	      (list (generation i)
		    (loop for target in (node-targets (aref nodes i))
			  for step in (aref steps i)
			  if (= step target)
			    when (eql i (node-owner (aref nodes target)))
			      append (with-returns target)
			    end
			  else
			    when (> (generation target) (generation i))
			      collect step)
		    (aref steps i)))
	(reverse places))
       (loop for i from 0 below (length nodes)
	     when (zerop (generation i))
	       append (with-returns i))))))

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

;;; What GRAPH-SHAPE returned.  The first elements of the shape are for the
;;; children.
(defclass plan ()
  ((%shape :initarg :shape :reader shape)
   (%roots :initarg :roots :reader roots)))

;;; There is nothing but lists of integers in a plan, so it can be compared
;;; however long it is.
(defmethod clim3-ext:same-value-p ((value1 plan) (value2 plan))
  (and (equal (shape value1) (shape value2))
       (equal (roots value1) (roots value2))))

(defclass clim3:graph
    (clim3:standard-zone
     clim3-ext:list-children-mixin
     clim3-ext:changing-child-hsprawl-changes-hsprawl-mixin
     clim3-ext:changing-child-vsprawl-changes-vsprawl-mixin
     clim3-ext:changing-children-changes-both-sprawls-mixin
     clim3-ext:changing-child-position-not-allowed-mixin
     clim3-ext:child-depth-insignificant-mixin)
  ((%plan :initarg :plan :reader plan)
   (%objects :initarg :objects :reader objects)
   (%test :initarg :test :reader test)
   (%orientation :initarg :orientation :reader orientation)
   (%generation-spacing :initarg :generation-spacing
			:reader generation-spacing)
   (%sibling-spacing :initarg :sibling-spacing :reader sibling-spacing)
   (%ink :initarg :ink :reader clim3:ink)
   (%line-style :initarg :line-style :reader line-style)
   ;; A vector of the edges of the last layout, sorted by their tops.
   (%edges :initform #() :accessor edges)))

(defmethod shape ((graph clim3:graph))
  (shape (plan graph)))

(defmethod roots ((graph clim3:graph))
  (roots (plan graph)))

(defun generation-count (shape)
  (reduce #'max shape :key (lambda (node) (1+ (first node)))
		      :initial-value 0))

;;; An edge that closes a cycle turns in the space behind the generation of
;;; the node that it leaves, and in the space before that of the node where
;;; it arrives.  It does so in a lane of that node, so that lines only join
;;; where they have a node in common.  Return a vector with an element for
;;; each space, the first of which is before the first generation: a list of
;;; the nodes that edges leave there, and one of those where edges arrive.
(defun find-lanes (shape node-count)
  (let ((elements (coerce shape 'simple-vector))
	(lanes (make-array (1+ (generation-count shape))))
	(known (make-array node-count :element-type 'bit :initial-element 0)))
    (flet ((generation (i)
	     (first (aref elements i))))
      (dotimes (i (length lanes))
	(setf (aref lanes i) (list '() '())))
      (dotimes (i node-count)
	(when (some (lambda (step) (<= (generation step) (generation i)))
		    (third (aref elements i)))
	  (push i (first (aref lanes (1+ (generation i)))))))
      (loop for i from node-count below (length elements)
	    for target = (first (third (aref elements i)))
	    do (when (and (< target node-count)
			  (= (generation target) (generation i))
			  (zerop (bit known target)))
		 (setf (bit known target) 1)
		 (push target (second (aref lanes (generation i)))))))
    lanes))

(defun lane-count (lanes i)
  (reduce #'+ (aref lanes i) :key #'length))

;;; An arrowhead is as long as this, and as wide.
(defun arrow-size (thickness)
  (* 6 thickness))

;;; Return the distance between two of COUNT lanes in a space, which is also
;;; the one from a lane to a generation.  SPACING is the size of a space that
;;; has enough room.
(defun lane-distance (count spacing thickness)
  (max (/ spacing (1+ count))
       (+ (arrow-size thickness) 2)))

;;; Return a list of the positions of the elements of SHAPE along the main
;;; axis, and the size of the graph.  SIZES has the size of each element.
;;; There is only space before the first generation and after the last one if
;;; there are lanes.
(defun main-positions (shape lanes sizes spacing thickness)
  (let* ((count (generation-count shape))
	 (widest (make-array count :initial-element 0))
	 (starts (make-array count))
	 (position 0))
    (loop for (generation) in shape
	  for size in sizes
	  do (setf (aref widest generation)
		   (max size (aref widest generation))))
    (flet ((add-space (i)
	     (let* ((lane-count (lane-count lanes i))
		    (distance (lane-distance lane-count spacing thickness)))
	       (incf position
		     (cond ((< 0 i count)
			    (if (zerop lane-count)
				spacing
				(ceiling (* (1+ lane-count) distance))))
			   ((zerop lane-count)
			    0)
			   (t
			    (ceiling (+ (* lane-count distance)
					(/ thickness 2)))))))))
      (add-space 0)
      (dotimes (generation count)
	(setf (aref starts generation) position)
	(incf position (aref widest generation))
	(add-space (1+ generation))))
    (values (loop for (generation) in shape
		  collect (aref starts generation))
	    position)))

;;; The same along the cross axis.  Each node has a band for itself and for
;;; everything that depends on it.  The node is in the middle of its band,
;;; and so are the bands of its dependents.
;;; ROOTS are the elements of the first generation in their order.  The
;;; first NODE-COUNT elements are for nodes, and only these have to be at
;;; integer positions.  A line that has nothing beside it stays straight.
;;; LEAST-BANDS is a vector of the smallest band of each element, and is
;;; modified.
(defun cross-positions (shape node-count roots sizes least-bands spacing)
  (let* ((count (length shape))
	 (nodes (coerce shape 'simple-vector))
	 (sizes (coerce sizes 'simple-vector))
	 (generations (make-array (generation-count shape)
				  :initial-element '()))
	 ;; The space that the dependents of a node take.
	 (inner (make-array count :initial-element 0))
	 (bands least-bands)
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
	       (setf (aref bands i)
		     (max (aref inner i) (aref sizes i) (aref bands i)))))
    (flet ((place (nodes start)
	     (loop for i in nodes
		   do (setf (aref positions i) start)
		      (incf start (+ (aref bands i) spacing)))
	     (- start spacing)))
      (let ((size (max 0 (place roots 0))))
	(loop for generation across generations
	      do (dolist (i generation)
		   (let* ((start (aref positions i))
			  (band (aref bands i))
			  (dependents (second (aref nodes i)))
			  (space (/ (- band (aref inner i)) 2)))
		     (place dependents
			    (+ start
			       (if (some (lambda (i) (< i node-count))
					 dependents)
				   (floor space)
				   space)))
		     (setf (aref positions i)
			   (+ start (floor (- band (aref sizes i)) 2))))))
	(values (coerce positions 'list) size)))))

;;; The space for an edge that passes a generation.
(defun place-size (zone)
  (values (ceiling (clim3:thickness (line-style zone)))))

;;; Return a new vector of the smallest band of each element of SHAPE.  A node where
;;; an edge arrives that closes a cycle has room for the arrowhead, also if
;;; the node is not exactly in the middle.
(defun least-bands (shape lanes thickness)
  (let ((bands (make-array (length shape) :initial-element 0)))
    (loop for (nil nodes) across lanes
	  do (dolist (i nodes)
	       (setf (aref bands i) (+ (arrow-size thickness) 2))))
    bands))

;;; Return the positions of the children and then those of the other places,
;;; and the size of the graph.  SIZES has the size of each child.
(defun positions-along (zone axis sizes)
  (let* ((shape (shape zone))
	 (lanes (find-lanes shape (length sizes)))
	 (thickness (clim3:thickness (line-style zone))))
    (flet ((all-sizes (size)
	     (append sizes (make-list (- (length shape) (length sizes))
				      :initial-element size))))
      (if (eq axis (orientation zone))
	  (main-positions shape lanes (all-sizes 0)
			  (generation-spacing zone) thickness)
	  (cross-positions shape (length sizes) (roots zone)
			   (all-sizes (place-size zone))
			   (least-bands shape lanes thickness)
			   (sibling-spacing zone))))))

(defun horizontal-positions (zone widths)
  (positions-along zone :horizontal widths))

(defun vertical-positions (zone heights)
  (positions-along zone :vertical heights))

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

;;; POINTS is a list of the positions X1 Y1 X2 Y2... of the ends and of the
;;; bends between them.  BACK-P is true if the edge closes a cycle, which the
;;; positions do not always show.
(defstruct (edge (:copier nil))
  points
  back-p)

(defun edge-top (edge)
  (loop for (nil y) on (edge-points edge) by #'cddr
	minimize y))

(defun edge-bottom (edge)
  (loop for (nil y) on (edge-points edge) by #'cddr
	maximize y))

;;; Return a vector of all edges.  MAIN and CROSS have the positions and the
;;; sizes of the elements of the shape of ZONE along the two axes.
;;;
;;; Nodes of the same generation can have different sizes, so an edge leaves
;;; its generation at a right angle, and only has another direction between
;;; two generations.  Every edge begins at the far side of a node and ends at
;;; the near side of one.  An edge that closes a cycle turns in a lane of the
;;; first node, goes back through its places, and turns in a lane of the
;;; second node.
(defun compute-edges (zone main main-sizes cross cross-sizes)
  (let* ((shape (coerce (shape zone) 'simple-vector))
	 (node-count (length (clim3:children zone)))
	 (leaving (make-array node-count))
	 (arriving (make-array node-count))
	 (ends (make-array (generation-count (shape zone))
			   :initial-element 0)))
    (labels ((generation (i) (first (aref shape i)))
	     (start (i) (aref main i))
	     (end (i) (+ (aref main i) (aref main-sizes i)))
	     (generation-end (i) (aref ends (generation i)))
	     (middle (i) (+ (aref cross i) (/ (aref cross-sizes i) 2)))
	     (point (main cross)
	       (ecase (orientation zone)
		 (:horizontal (list main cross))
		 (:vertical (list cross main))))
	     (forward-p (i step)
	       (> (generation step) (generation i)))
	     (points (i step)
	       (let ((points (list (point (end i) (middle i)))))
		 (flet ((add (main cross)
			  (let ((point (point main cross)))
			    (unless (equal point (first points))
			      (push point points))))
			(next (step)
			  (first (third (aref shape step)))))
		   (cond ((forward-p i step)
			  (add (generation-end i) (middle i))
			  (loop until (< step node-count)
				do (add (start step) (middle step))
				   (add (generation-end step) (middle step))
				   (setf step (next step))))
			 (t
			  (let ((turn (aref leaving i)))
			    (add turn (middle i))
			    (add turn (middle step)))
			  (loop until (< (next step) node-count)
				do (setf step (next step)))
			  (let ((turn (aref arriving (next step))))
			    (add turn (middle step))
			    (setf step (next step))
			    (add turn (middle step)))))
		   (add (start step) (middle step)))
		 (loop for point in (nreverse points)
		       append point)))
	     ;; What is farther down is closer to its generation, because most
	     ;; edges go back below the nodes.
	     (from-below (nodes)
	       (sort (copy-list nodes) #'> :key #'middle))
	     (set-lanes (nodes-to-leave nodes-to-arrive)
	       (let ((distance (lane-distance (+ (length nodes-to-leave)
						 (length nodes-to-arrive))
					      (generation-spacing zone)
					      (clim3:thickness
					       (line-style zone)))))
		 (loop for i in (from-below nodes-to-leave)
		       for lane from 1
		       do (setf (aref leaving i)
				(+ (generation-end i) (* lane distance))))
		 (loop for i in (from-below nodes-to-arrive)
		       for lane from 1
		       do (setf (aref arriving i)
				(- (start i) (* lane distance)))))))
      (dotimes (i node-count)
	(setf (aref ends (generation i))
	      (max (end i) (aref ends (generation i)))))
      (loop for (nodes-to-leave nodes-to-arrive)
	      across (find-lanes (shape zone) node-count)
	    do (set-lanes nodes-to-leave nodes-to-arrive))
      (sort (coerce (loop for i below node-count
			  nconc (loop for step in (third (aref shape i))
				      collect (make-edge
					       :points (points i step)
					       :back-p (not (forward-p i step)))))
		    'simple-vector)
	    #'< :key #'edge-top))))

;;; The vector of the edges stays the same one as long as no edge moves.
(defmethod clim3-ext:impose-child-layouts ((zone clim3:graph))
  (let* ((widths (node-widths zone))
	 (heights (node-heights zone))
	 (hpositions (horizontal-positions zone widths))
	 (vpositions (vertical-positions zone heights)))
    (loop for child in (clim3:children zone)
	  for hpos in hpositions
	  for vpos in vpositions
	  for width in widths
	  for height in heights
	  do (setf (clim3-ext:hpos child) hpos)
	     (setf (clim3-ext:vpos child) vpos)
	     (clim3-ext:impose-size child width height))
    (flet ((elements (list size)
	     (replace (make-array (length (shape zone)) :initial-element size)
		      list)))
      (let ((edges (if (eq (orientation zone) :horizontal)
		       (compute-edges zone
				      (elements hpositions 0)
				      (elements widths 0)
				      (elements vpositions 0)
				      (elements heights (place-size zone)))
		       (compute-edges zone
				      (elements vpositions 0)
				      (elements heights 0)
				      (elements hpositions 0)
				      (elements widths (place-size zone))))))
	(unless (equalp edges (edges zone))
	  (setf (edges zone) edges))))))

(defmethod clim3-ext:appearance ((zone clim3:graph))
  (list (edges zone) (orientation zone)
	(clim3-color:ink-appearance (clim3:ink zone))
	(clim3-ext:line-style-components (line-style zone))
	clim3-rendering:*line-alignment*))

(defmethod clim3-ext:looks-the-same-anywhere-p ((zone clim3:graph))
  t)

;;; Return a list of those of EDGES with ink that can be painted right now.
;;; The ink is never farther from an edge than THICKNESS.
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
;;; where two of them cross.  An edge with an arrowhead ends where that
;;; begins.
(defun edge-path (edges orientation arrow-size)
  (clim3:make-path
   (loop for edge in edges
	 for short-p = (edge-back-p edge)
	 nconc (loop for (x y . more) on (edge-points edge) by #'cddr
		     for operator = :move then :line
		     collect (cond ((or more (not short-p))
				    (list operator x y))
				   ((eq orientation :horizontal)
				    (list operator (- x arrow-size) y))
				   (t
				    (list operator x (- y arrow-size))))))))

;;; Return a path with the arrowheads of EDGES, or NIL.  Edges that arrive at
;;; the same node have only one.
(defun arrowheads-path (edges orientation arrow-size)
  (let ((half (/ arrow-size 2))
	(tips (remove-duplicates
	       (loop for edge in edges
		     when (edge-back-p edge)
		       collect (last (edge-points edge) 2))
	       :test #'equal)))
    (if (null tips)
	nil
	(clim3:make-path
	 (loop for (x y) in tips
	       append (if (eq orientation :horizontal)
			  `((:move ,x ,y)
			    (:line ,(- x arrow-size) ,(+ y half))
			    (:line ,(- x arrow-size) ,(- y half))
			    (:close))
			  `((:move ,x ,y)
			    (:line ,(- x half) ,(- y arrow-size))
			    (:line ,(+ x half) ,(- y arrow-size))
			    (:close))))))))

(defmethod clim3-ext:paint ((zone clim3:graph))
  (let* ((line-style (line-style zone))
	 (orientation (orientation zone))
	 (arrow-size (arrow-size (clim3:thickness line-style)))
	 (edges (edges-to-paint (edges zone) arrow-size)))
    (unless (null edges)
      (clim3:stroke-path (edge-path edges orientation arrow-size)
			 (clim3:ink zone) line-style)
      (let ((arrows (arrowheads-path edges orientation arrow-size)))
	(unless (null arrows)
	  (clim3:fill-path arrows (clim3:ink zone))))))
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
;;; returns a list of objects, and NODE is one that returns a new zone, which
;;; must be a standard zone.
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
  (check-type node (and (or function symbol) (not null)))
  (check-type orientation (member :horizontal :vertical))
  (check-type generation-spacing (integer 0))
  (check-type sibling-spacing (integer 0))
  (check-type test (and (or function symbol) (not null)))
  (check-type max-depth (or null (integer 0)))
  (check-type ink clim3:ink)
  (check-type line-style clim3:line-style)
  (let* ((nodes (find-nodes roots (or children (constantly '()))
			    (not (null merge-duplicates)) test max-depth))
	 (objects (map 'list #'node-object nodes))
	 (zones (loop for object in objects
		      collect (funcall node object))))
    (dolist (zone zones)
      (unless (typep zone 'clim3:standard-zone)
	(error "A node of a graph must be a standard zone: ~s" zone)))
    (clim3-ext:check-unconnected zones)
    (give-keys zones objects)
    (arrange-nodes nodes)
    (multiple-value-bind (shape roots) (graph-shape nodes)
      (make-instance 'clim3:graph
	:children zones
	:plan (make-instance 'plan :shape shape :roots roots)
	:objects objects
	:test test
	:orientation orientation
	:generation-spacing generation-spacing
	:sibling-spacing sibling-spacing
	:ink ink
	:line-style line-style))))

;;; Return the zone of the first node of GRAPH that shows OBJECT, or NIL.
(defun clim3-ext:graph-node (graph object)
  (loop for zone in (clim3:children graph)
	for node-object in (objects graph)
	do (when (funcall (test graph) object node-object)
	     (return zone))))

(defmethod clim3-ext:slot-roles append ((zone clim3:graph))
  '((%edges :derived) (%objects :invisible) (%test :invisible)))
