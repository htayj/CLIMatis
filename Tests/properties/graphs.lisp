;;;; Graphs of the integers below *GRAPH-SIZE*. A descriptor of the children is a list of
;;;; pairs (PARENT CHILD), so there can be cycles and objects with several parents.

(cl:in-package #:clim3-properties)

(defparameter *graph-size* 6)

(defun gen-graph-pairs ()
  (generator (list (tuple (gen-integer-in 0 (1- *graph-size*))
                          (gen-integer-in 0 (1- *graph-size*)))
                   :max-length 9)))

(defun children-in-pairs (pairs)
  (lambda (object)
    (loop for (parent child) in pairs
          when (= parent object)
            collect child)))

(defun gen-graph-sizes ()
  "The size of the node of each object."
  (flet ((size () (generator (tuple (gen-integer-in 0 30) (gen-integer-in 0 20)))))
    (generator (tuple (size) (size) (size) (size) (size) (size)))))

(defun graph-node-maker (sizes)
  (lambda (object)
    (destructuring-bind (width height) (elt sizes object)
      (clim3:brick width height (clim3:opaque (aref *zone-colors* (mod object 6)))))))

(defun call-with-graph-window (graph function)
  (call-with-damage-window
   (clim3:bboard* graph) 400 300 1
   (lambda (entry)
     (clim3-framebuffer:update-entry entry)
     (funcall function entry))))

(defun node-rectangle (zone)
  (list (clim3:hpos zone) (clim3:vpos zone)
        (+ (clim3:hpos zone) (clim3:width zone))
        (+ (clim3:vpos zone) (clim3:height zone))))

;;; Without merging, a graph is a tree: (OBJECT . TREES).

(defun reference-tree (object children ancestors depth max-depth)
  (cons object
        (if (or (member object ancestors) (eql depth max-depth))
            '()
            (loop for child in (funcall children object)
                  collect (reference-tree child children (cons object ancestors)
                                          (1+ depth) max-depth)))))

(defun reference-band (tree cross-size spacing)
  (max (funcall cross-size (first tree))
       (sum-with-spacing (loop for child in (rest tree)
                               collect (reference-band child cross-size spacing))
                         spacing)))

(defun reference-places (trees depth start cross-size spacing)
  "A list of (OBJECT DEPTH CROSS-POSITION) for the nodes, a node before its children."
  (loop for tree in trees
        for band = (reference-band tree cross-size spacing)
        for inner = (sum-with-spacing (loop for child in (rest tree)
                                            collect (reference-band child cross-size spacing))
                                      spacing)
        collect (list (first tree) depth
                      (+ start (floor (- band (funcall cross-size (first tree))) 2)))
        append (reference-places (rest tree) (1+ depth) (+ start (floor (- band inner) 2))
                                 cross-size spacing)
        do (incf start (+ band spacing))))

(defproperty graphs.a-tree-is-where-a-reference-puts-it
    ((pairs (gen-graph-pairs)) (sizes (gen-graph-sizes))
     (roots (list (gen-integer-in 0 (1- *graph-size*)) :max-length 2))
     (orientation (gen-member :horizontal :vertical))
     (generation-spacing (gen-integer-in 0 30)) (sibling-spacing (gen-integer-in 0 9))
     (max-depth (gen-member 0 1 2 3 4)))
    (:suite :clim3.properties.graphs)
  (let* ((children (children-in-pairs pairs))
         (graph (clim3:graph roots :children children :node (graph-node-maker sizes)
                                   :orientation orientation
                                   :generation-spacing generation-spacing
                                   :sibling-spacing sibling-spacing :max-depth max-depth))
         (horizontal-p (eq orientation :horizontal))
         (places (reference-places
                  (loop for root in roots
                        collect (reference-tree root children '() 0 max-depth))
                  0 0
                  (lambda (object)
                    (funcall (if horizontal-p #'second #'first) (elt sizes object)))
                  sibling-spacing))
         (widest (loop for depth from 0 to max-depth
                       for sizes-there = (loop for (object there) in places
                                               when (= there depth)
                                                 collect (funcall
                                                          (if horizontal-p #'first #'second)
                                                          (elt sizes object)))
                       while sizes-there
                       collect (reduce #'max sizes-there)))
         (starts (running-positions widest generation-spacing)))
    (classify (cond ((null places) :empty) ((rest widest) :several-generations) (t :one)))
    (call-with-graph-window
     graph
     (lambda (entry)
       (declare (ignore entry))
       ;; A graph without an area is not laid out by the port.
       (clim3-ext:impose-child-layouts graph)
       (flet ((sorted (rectangles)
                (sort rectangles #'string< :key #'princ-to-string)))
         (holds (equal
                 (sorted (mapcar #'node-rectangle (clim3:children graph)))
                 (sorted (loop for (object depth cross) in places
                               for main = (elt starts depth)
                               for (width height) = (elt sizes object)
                               for (hpos vpos) = (if horizontal-p
                                                     (list main cross)
                                                     (list cross main))
                               collect (list hpos vpos (+ hpos width) (+ vpos height)))))))
       (holds (= (if horizontal-p (clim3:width graph) (clim3:height graph))
                 (if widest (sum-with-spacing widest generation-spacing) 0)))))))

(defun reached-objects (roots children max-depth)
  "The objects that are not more than MAX-DEPTH steps away from ROOTS, and those that are
less than that many steps away. If it is NIL, any number of steps is allowed."
  (loop with reached = (remove-duplicates roots)
        with inside = '()
        for depth from 0
        until (or (eql depth max-depth)
                  (and (null max-depth) (= (length inside) (length reached))))
        do (setf inside reached
                 reached (remove-duplicates
                          (append reached (loop for object in reached
                                                append (funcall children object)))))
        finally (return (values reached inside))))

(defun edge-key (edge)
  (princ-to-string edge))

(defun graph-edges (graph)
  "A list of the positions of each edge."
  (map 'list #'clim3-graphics::edge-points (clim3-graphics::edges graph)))

(defun edge-ends (edge)
  (append (subseq edge 0 2) (last edge 2)))

(defun line-touches-p (x1 y1 x2 y2 rectangle)
  "True if the line has a point in RECTANGLE or on its border."
  (destructuring-bind (left top right bottom) rectangle
    (let ((from 0) (to 1))
      (loop for (start end low high) in (list (list x1 x2 left right) (list y1 y2 top bottom))
            for distance = (- end start)
            do (if (zerop distance)
                   (unless (<= low start high)
                     (return-from line-touches-p nil))
                   (let ((a (/ (- low start) distance)) (b (/ (- high start) distance)))
                     (setf from (max from (min a b))
                           to (min to (max a b))))))
      (<= from to))))

(defproperty graphs.no-edge-touches-another-node
    ((pairs (gen-graph-pairs)) (sizes (gen-graph-sizes))
     (roots (list (gen-integer-in 0 (1- *graph-size*)) :max-length 3))
     (orientation (gen-member :horizontal :vertical)) (merge-p (boolean))
     (thickness (gen-integer-in 1 4)) (spacing (gen-integer-in 1 12)))
    (:suite :clim3.properties.graphs)
  "An edge that does not go to the next generation has places that are as wide as its line.
No line leaves the graph."
  (let* ((sizes (loop for (width height) in sizes collect (list (1+ width) (1+ height))))
         (horizontal-p (eq orientation :horizontal))
         (graph (clim3:graph roots :children (children-in-pairs pairs)
                                   :node (graph-node-maker sizes) :orientation orientation
                                   :merge-duplicates merge-p :max-depth 4
                                   :generation-spacing spacing
                                   :sibling-spacing (+ thickness spacing)
                                   :line-style (clim3:line-style :thickness thickness)))
         (bends 0) (cycles 0))
    (call-with-graph-window
     graph
     (lambda (entry)
       (declare (ignore entry))
       (let ((rectangles (mapcar #'node-rectangle (clim3:children graph))))
         (loop for drawn across (clim3-graphics::edges graph)
               for edge = (clim3-graphics::edge-points drawn)
               for (x1 y1 x2 y2) = (edge-ends edge)
               for back-p = (clim3-graphics::edge-back-p drawn)
               do (loop for (x y) on edge by #'cddr
                        do (holds (<= 0 x (clim3:width graph)))
                           (holds (<= 0 y (clim3:height graph))))
                  (cond (back-p (incf cycles))
                        ((> (length edge) 4) (incf bends)))
                  (dolist (rectangle rectangles)
                    (destructuring-bind (left top right bottom) rectangle
                      (unless (or (equal (if horizontal-p
                                             (list right (/ (+ top bottom) 2))
                                             (list (/ (+ left right) 2) bottom))
                                         (list x1 y1))
                                  (equal (if horizontal-p
                                             (list left (/ (+ top bottom) 2))
                                             (list (/ (+ left right) 2) top))
                                         (list x2 y2)))
                        (let ((area (if horizontal-p
                                        (list left (- top (/ thickness 2))
                                              right (+ bottom (/ thickness 2)))
                                        (list (- left (/ thickness 2)) top
                                              (+ right (/ thickness 2)) bottom))))
                          (loop for (x y next-x next-y) on edge by #'cddr
                                until (null next-x)
                                do (holds (not (line-touches-p x y next-x next-y
                                                               area))))))))))
       (classify (cond ((plusp cycles) :cycle) ((plusp bends) :bends) (t :straight)))))))

(defun edge-lines (edge)
  (loop for (x y next-x next-y) on edge by #'cddr
        until (null next-x)
        collect (list x y next-x next-y)))

(defun on-line-p (x y line)
  "True if the point is on LINE, which is horizontal or vertical."
  (destructuring-bind (x1 y1 x2 y2) line
    (and (or (= x1 x2) (= y1 y2))
         (<= (min x1 x2) x (max x1 x2))
         (<= (min y1 y2) y (max y1 y2)))))

(defproperty graphs.lines-join-only-at-a-common-node
    ((pairs (gen-graph-pairs)) (sizes (gen-graph-sizes))
     (roots (list (gen-integer-in 0 (1- *graph-size*)) :min-length 1 :max-length 3))
     (orientation (gen-member :horizontal :vertical)) (thickness (gen-integer-in 1 3))
     (spacing (gen-integer-in 1 40)))
    (:suite :clim3.properties.graphs)
  "No end or bend of an edge is on a horizontal or vertical line of another one, unless they
leave the same node or arrive at the same one. There is space for the arrowheads."
  (let* ((sizes (loop for (width height) in sizes collect (list (1+ width) (1+ height))))
         (horizontal-p (eq orientation :horizontal))
         (graph (clim3:graph roots :children (children-in-pairs pairs)
                                   :node (graph-node-maker sizes) :orientation orientation
                                   :merge-duplicates t :generation-spacing spacing
                                   :line-style (clim3:line-style :thickness thickness)))
         (cycles 0))
    (call-with-graph-window
     graph
     (lambda (entry)
       (declare (ignore entry))
       (let ((edges (graph-edges graph)))
         (dolist (edge edges)
           (destructuring-bind (x1 y1 x2 y2) (edge-ends edge)
             (when (if horizontal-p (<= x2 x1) (<= y2 y1))
               (incf cycles)
               (destructuring-bind (x y) (subseq (last edge 4) 0 2)
                 (holds (< (* 6 thickness) (if horizontal-p (- x2 x) (- y2 y))))))
             (dolist (other (remove edge edges))
               (unless (or (equal (list x1 y1) (subseq other 0 2))
                           (equal (list x2 y2) (last other 2)))
                 (loop for (x y) on edge by #'cddr
                       do (dolist (line (edge-lines other))
                            (holds (not (on-line-p x y line)))))))))
         (classify (if (plusp cycles) (if (> cycles 1) :cycles :cycle) :forward)))))))

(defproperty graphs.a-line-with-nothing-beside-it-is-straight
    ((sizes (gen-graph-sizes)) (thickness (gen-integer-in 1 4)))
    (:suite :clim3.properties.graphs)
  "The node 2 has an edge that passes the generation of 3, and nothing else. A node that is
not as high as the line is thick can be half a unit beside the line."
  (let ((graph (clim3:graph '(0) :children (children-in-pairs
                                            '((0 1) (0 2) (1 3) (3 4) (2 4)))
                                 :node (graph-node-maker
                                        (loop for (width height) in sizes
                                              collect (list width (max height thickness))))
                                 :merge-duplicates t
                                 :line-style (clim3:line-style :thickness thickness))))
    (call-with-graph-window
     graph
     (lambda (entry)
       (declare (ignore entry))
       (clim3-ext:impose-child-layouts graph)
       (destructuring-bind (left top right bottom)
           (node-rectangle (clim3-ext:graph-node graph 2))
         (declare (ignore left))
         (let ((edge (find (list right (/ (+ top bottom) 2)) (graph-edges graph)
                           :key (lambda (edge) (subseq edge 0 2)) :test #'equal)))
           (holds (<= 6 (length edge)))
           (loop for (nil y) on (butlast edge 2) by #'cddr
                 do (holds (= y (second edge))))))))))

(defproperty graphs.places-are-as-many-as-generations-that-are-skipped
    ((pairs (gen-graph-pairs)) (roots (list (gen-integer-in 0 (1- *graph-size*)) :max-length 3)))
    (:suite :clim3.properties.graphs)
  (let* ((graph (clim3:graph roots :children (children-in-pairs pairs)
                                   :node (lambda (object)
                                           (declare (ignore object))
                                           (clim3:brick 5 5))
                                   :merge-duplicates t))
         (objects (clim3-graphics::objects graph))
         (shape (clim3-graphics::shape graph)))
    (flet ((generation (object)
             (first (elt shape (position object objects)))))
      (holds (= (length shape)
                (+ (length objects)
                   (loop for (parent child) in (remove-duplicates pairs :test #'equal)
                         when (member parent objects)
                           sum (let ((distance (- (generation child) (generation parent))))
                                 (if (plusp distance) (1- distance) (- 1 distance))))))))))

(defproperty graphs.any-test-finds-the-same-nodes
    ((pairs (gen-graph-pairs)) (merge-p (gen-boolean))
     (roots (list (gen-integer-in 0 (1- *graph-size*)) :max-length 3))
     (max-depth (gen-integer-in 0 4)))
    (:suite :clim3.properties.graphs)
  "A hash table can not use the last test."
  (flet ((plan-for (test)
           (let ((graph (clim3:graph roots :children (children-in-pairs pairs)
                                           :node (lambda (object)
                                                   (declare (ignore object))
                                                   (clim3:brick 5 5))
                                           :merge-duplicates merge-p :max-depth max-depth
                                           :test test)))
             (list (clim3-graphics::objects graph) (clim3-graphics::shape graph)))))
    (let ((plan (plan-for #'eql)))
      (holds (equal plan (plan-for 'equal)))
      (holds (equal plan (plan-for (lambda (a b) (= a b))))))))

(defun graph-with-many-nodes (count)
  "Half of the nodes are below each other, and the others beside each other."
  (clim3:graph '(0) :children (lambda (number)
                                (cond ((zerop number)
                                       (cons 1 (loop for i from count below (* 2 count)
                                                     collect i)))
                                      ((< number (1- count)) (list (1+ number)))
                                      (t '())))
                    :node (lambda (number)
                            (declare (ignore number))
                            (clim3:brick 2 2))))

(defun check-same-graph (count)
  (with-update-window (holder entry)
    (clim3:update holder (graph-with-many-nodes count))
    (dotimes (i 2)
      (clim3-framebuffer:update-entry entry))
    (clim3:update holder (graph-with-many-nodes count))
    (let ((work (work-of-an-update entry)))
      (holds (zerop (getf work :zones-painted)) "~S" work)
      (holds (zerop (getf work :layouts)) "~S" work))
    (clim3:update holder (graph-with-many-nodes (1+ count)))
    (holds (plusp (getf (work-of-an-update entry) :zones-painted)))))

(defproperty graphs.a-graph-that-is-the-same-is-not-changed ((count (gen-integer-in 2 20)))
    (:suite :clim3.properties.graphs)
  (check-same-graph count))

(5am:test (graphs.a-large-graph-that-is-the-same-is-not-changed
           :suite :clim3.properties.graphs)
  (flet ((same-p (count1 count2)
           (clim3-ext:same-value-p (clim3-graphics::plan (graph-with-many-nodes count1))
                                   (clim3-graphics::plan (graph-with-many-nodes count2)))))
    (5am:is-true (same-p 1500 1500))
    (5am:is (null (same-p 1500 1501))))
  (5am:finishes (check-same-graph 400)))

(defclass zone-without-a-key (clim3:zone clim3-ext:parent-mixin) ())

(5am:test (graphs.arguments-are-checked :suite :clim3.properties.graphs)
  (dolist (arguments '((:ink nil) (:ink :red) (:test nil) (:node nil)
                       (:test nil :merge-duplicates t)))
    (dolist (roots '(() (0) (0 1)))
      (5am:signals type-error (apply #'clim3:graph roots arguments))))
  (5am:signals error
    (clim3:graph '(0) :node (lambda (object)
                              (declare (ignore object))
                              (make-instance 'zone-without-a-key)))))

(defproperty graphs.merged-objects-have-one-node-each
    ((pairs (gen-graph-pairs)) (sizes (gen-graph-sizes))
     (roots (list (gen-integer-in 0 (1- *graph-size*)) :max-length 3))
     (orientation (gen-member :horizontal :vertical))
     (max-depth (gen-member nil 0 1 2 3)) (spacing (gen-member 0 1 10)))
    (:suite :clim3.properties.graphs)
  "Nodes do not overlap, edges end at the sides of their nodes, and unless there is a
cycle, they lead forward."
  (let* ((children (children-in-pairs pairs))
         (asked '())
         (horizontal-p (eq orientation :horizontal))
         (sizes (loop for (width height) in sizes collect (list (1+ width) (1+ height))))
         (graph (clim3:graph roots
                             :children (lambda (object)
                                         (push object asked)
                                         (funcall children object))
                             :node (graph-node-maker sizes)
                             :orientation orientation :merge-duplicates t
                             :generation-spacing spacing :max-depth max-depth)))
    (holds (= (length asked) (length (remove-duplicates asked))))
    (multiple-value-bind (reached inside) (reached-objects roots children max-depth)
      (holds (null (set-exclusive-or reached (clim3-graphics::objects graph))))
      (holds (null (set-exclusive-or asked inside)))
      (dotimes (object *graph-size*)
        (holds (eq (not (null (member object reached)))
                   (not (null (clim3-ext:graph-node graph object))))))
      (call-with-graph-window
       graph
       (lambda (entry)
         (declare (ignore entry))
         (flet ((generation (object)
                  (first (elt (clim3-graphics::shape graph)
                              (position object (clim3-graphics::objects graph))))))
           (loop for (zone . rest) on (clim3:children graph)
                 for (left top right bottom) = (node-rectangle zone)
                 do (holds (<= 0 left right (clim3:width graph)))
                    (holds (<= 0 top bottom (clim3:height graph)))
                    (dolist (other rest)
                      (destructuring-bind (other-left other-top other-right other-bottom)
                          (node-rectangle other)
                        (holds (or (<= right other-left) (<= other-right left)
                                   (<= bottom other-top) (<= other-bottom top))))))
           (let ((expected
                   (loop for (parent child) in (remove-duplicates pairs :test #'equal)
                         when (member parent inside)
                           collect (destructuring-bind
                                       ((left top right bottom)
                                        (child-left child-top child-right child-bottom))
                                       (list (node-rectangle (clim3-ext:graph-node graph parent))
                                             (node-rectangle (clim3-ext:graph-node graph child)))
                                     ;; Where an edge leaves and arrives says whether it
                                     ;; closes a cycle.
                                     (holds (eq (> (generation child) (generation parent))
                                                (if horizontal-p
                                                    (<= right child-left)
                                                    (<= bottom child-top))))
                                     (when (acyclic-p reached children)
                                       (holds (if horizontal-p
                                                  (<= (+ right spacing) child-left)
                                                  (<= (+ bottom spacing) child-top))))
                                     (cons
                                      (<= (generation child) (generation parent))
                                      (if horizontal-p
                                          (list right (/ (+ top bottom) 2)
                                                child-left (/ (+ child-top child-bottom) 2))
                                          (list (/ (+ left right) 2) bottom
                                                (/ (+ child-left child-right) 2)
                                                child-top)))))))
             (holds (equal (sort (copy-list expected) #'string< :key #'edge-key)
                           (sort (loop for edge across (clim3-graphics::edges graph)
                                       collect (cons (clim3-graphics::edge-back-p edge)
                                                     (edge-ends (clim3-graphics::edge-points
                                                                 edge))))
                                 #'string< :key #'edge-key))))
           (let ((edges (clim3-graphics::edges graph)))
             (clim3-ext:impose-child-layouts graph)
             (holds (eq edges (clim3-graphics::edges graph))))))))))

(defun acyclic-p (objects children)
  (loop for object in objects
        never (member object (reached-objects (funcall children object) children nil))))

(defproperty graphs.arrowheads-have-room
    ((pairs (gen-graph-pairs)) (sizes (gen-graph-sizes))
     (orientation (gen-member :horizontal :vertical)) (thickness (gen-integer-in 1 4))
     (spacing (gen-integer-in 0 12)) (sibling-spacing (gen-integer-in 0 12)))
    (:suite :clim3.properties.graphs)
  "An arrowhead is inside the graph and does not cover any node, however small the node is
that it leads to."
  (let* ((horizontal-p (eq orientation :horizontal))
         (graph (clim3:graph '(0 1) :children (children-in-pairs pairs)
                                    :node (graph-node-maker sizes) :orientation orientation
                                    :merge-duplicates t :generation-spacing spacing
                                    :sibling-spacing sibling-spacing
                                    :line-style (clim3:line-style :thickness thickness)))
         (size (* 6 thickness)) (half (/ size 2)) (heads 0))
    (call-with-graph-window
     graph
     (lambda (entry)
       (declare (ignore entry))
       (loop for edge across (clim3-graphics::edges graph)
             for (x y) = (last (clim3-graphics::edge-points edge) 2)
             for (left top right bottom) = (if horizontal-p
                                               (list (- x size) (- y half) x (+ y half))
                                               (list (- x half) (- y size) (+ x half) y))
             do (when (clim3-graphics::edge-back-p edge)
                  (incf heads)
                  (holds (<= 0 left right (clim3:width graph)))
                  (holds (<= 0 top bottom (clim3:height graph)))
                  (dolist (zone (clim3:children graph))
                    (destructuring-bind (node-left node-top node-right node-bottom)
                        (node-rectangle zone)
                      (holds (or (<= right node-left) (<= node-right left)
                                 (<= bottom node-top) (<= node-bottom top)))))))
       (classify (if (plusp heads) :arrowheads :none))))))

(defclass changing-line-style (clim3:line-style)
  ((%now :initform 1 :accessor thickness-now)))

(defmethod clim3:thickness ((line-style changing-line-style))
  (thickness-now line-style))

(5am:test (graphs.a-line-style-can-change :suite :clim3.properties.graphs)
  (let* ((style (make-instance 'changing-line-style
                  :dashes '() :dash-phase 0 :joint :miter :cap :butt))
         (graph (clim3:graph '(0) :children (children-in-pairs '((0 1)))
                                  :node (lambda (object)
                                          (declare (ignore object))
                                          (clim3:brick 20 20))
                                  :line-style style)))
    (call-with-graph-window
     graph
     (lambda (entry)
       (let ((before (copy-pixels entry)))
         (setf (thickness-now style) 4)
         (clim3-framebuffer:update-entry entry)
         (5am:is (not (null (first-difference before (copy-pixels entry))))))))))

(5am:test (figures.a-line-style-can-change :suite :clim3.properties.figures)
  "A filled figure does not need a line style."
  (let ((style (make-instance 'changing-line-style
                 :dashes '() :dash-phase 0 :joint :miter :cap :butt)))
    (flet ((figure (&rest arguments)
             (apply #'make-instance 'clim3:figure :path (clim3:line-path 10 20 50 20)
                                                  :bounds '(0 0 60 40) arguments)))
      (call-with-damage-window
       (clim3:bboard* (figure :filled nil :line-style style) (figure :line-style nil))
       60 40 1
       (lambda (entry)
         (clim3-framebuffer:update-entry entry)
         (let ((before (copy-pixels entry)))
           (setf (thickness-now style) 4)
           (clim3-framebuffer:update-entry entry)
           (5am:is (not (null (first-difference before (copy-pixels entry)))))))))))

(defun arrowhead (x y size orientation graph)
  "A zone below the nodes that shows an arrowhead with its tip at a point of GRAPH."
  (let* ((half (/ size 2))
         (zone (make-instance 'clim3:figure
                 :path (clim3:polygon-path
                        (if (eq orientation :horizontal)
                            (list (cons x y) (cons (- x size) (+ y half))
                                  (cons (- x size) (- y half)))
                            (list (cons x y) (cons (- x half) (- y size))
                                  (cons (+ x half) (- y size)))))
                 :ink (aref *zone-colors* 3)
                 :bounds (list 0 0 (clim3:width graph) (clim3:height graph)))))
    (setf (clim3:depth zone) 1/2)
    zone))

(defproperty graphs.pixels-are-lines-and-nodes
    ((pairs (gen-graph-pairs)) (sizes (gen-graph-sizes))
     (orientation (gen-member :horizontal :vertical))
     (thickness (gen-integer-in 1 4)) (scale (gen-member 1 2 3/2))
     (spacing (gen-member 0 32))
     (scrolled (list (gen-integer-in 0 60) :max-length 3)))
    (:suite :clim3.properties.graphs :cost :heavy)
  "Also when only the rows that are scrolled into view are painted. Lines are clipped at
the edges of the graph, and so is the reference."
  (let* ((style (clim3:line-style :thickness thickness))
         (graph (clim3:graph '(0 1) :children (children-in-pairs pairs)
                                    :node (graph-node-maker sizes)
                                    :orientation orientation :merge-duplicates t
                                    :generation-spacing spacing
                                    :ink (aref *zone-colors* 3) :line-style style))
         (scroll (clim3:scroll graph))
         (size (list (* scale 120) (* scale 60))))
    (call-with-damage-window
     scroll (first size) (second size) scale
     (lambda (entry)
       (clim3-framebuffer:update-entry entry)
       (dolist (position (cons 0 scrolled))
         (clim3:scroll-to scroll 0 position)
         (clim3-framebuffer:update-entry entry)
         (let* ((vpos (clim3:vpos graph))
                (arrow (* 6 thickness))
                (tips '())
                (path (clim3:make-path
                       (loop for drawn across (clim3-graphics::edges graph)
                             for edge = (clim3-graphics::edge-points drawn)
                             for back-p = (clim3-graphics::edge-back-p drawn)
                             for (x2 y2) = (last edge 2)
                             for points = (loop for (x y) on edge by #'cddr
                                                collect (list x y))
                             do (cond ((and back-p (eq orientation :horizontal))
                                       (pushnew (list x2 y2) tips :test #'equal)
                                       (decf (first (first (last points))) arrow))
                                      (back-p
                                       (pushnew (list x2 y2) tips :test #'equal)
                                       (decf (second (first (last points))) arrow)))
                             collect (cons :move (first points))
                             append (loop for point in (rest points)
                                          collect (cons :line point)))))
                (bricks (loop for zone in (clim3:children graph)
                              for object in (clim3-graphics::objects graph)
                              for brick = (funcall (graph-node-maker sizes) object)
                              do (setf (clim3:hpos brick) (clim3:hpos zone)
                                       (clim3:vpos brick) (clim3:vpos zone)
                                       (clim3:depth brick) 0)
                              collect brick))
                ;; A figure of its own size would clip lines that are aligned at
                ;; another scale than 1.
                (figure (make-instance 'clim3:figure
                          :path path :filled nil :ink (aref *zone-colors* 3)
                          :line-style style
                          :bounds (list 0 0 (clim3:width graph) (clim3:height graph))))
                (area (clim3:brick (clim3:width graph) (clim3:height graph)
                                   (clim3:bboard
                                    (append
                                     (if (plusp (length (clim3-graphics::edges graph)))
                                         (list figure)
                                         '())
                                     (loop for (x y) in tips
                                           collect (arrowhead x y arrow orientation graph))
                                     bricks)))))
           (setf (clim3:depth figure) 1
                 (clim3:vpos area) vpos)
           (call-with-damage-window
            (clim3:bboard* area)
            (first size) (second size) scale
            (lambda (reference)
              (clim3-framebuffer:update-entry reference)
              (holds (null (first-difference (copy-pixels entry)
                                             (copy-pixels reference))))))))))))

(defproperty graphs.wrong-arguments-are-refused
    ((arguments (gen-member '(:orientation :up) '(:generation-spacing -1)
                            '(:sibling-spacing 1/2) '(:max-depth -1) '(:line-style 3))))
    (:suite :clim3.properties.graphs)
  (holds (handler-case (apply #'clim3:graph '(0) :node (constantly (clim3:brick 5 5))
                              arguments)
           (type-error () t)))
  (dolist (node (list (constantly 5) (let ((zone (clim3:brick 5 5)))
                                       (clim3:wrap zone)
                                       (constantly zone))))
    (holds (handler-case (progn (clim3:graph '(0) :node node) nil)
             (error () t)))))
