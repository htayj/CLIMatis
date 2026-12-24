(cl:in-package #:clim3-properties)

;;; A sprawl descriptor is (:sprawl min extra stretch), where the preferred size
;;; is min + extra and the maximum size is that plus stretch, or NIL.

(define-descriptor :sprawl (min extra stretch)
  :valid (and (typep min '(integer 0)) (typep extra '(integer 0))
              (typep stretch '(or null (integer 0))))
  :realize (clim3-sprawl:sprawl min (+ min extra)
                                (and stretch (+ min extra stretch))))

(defun gen-sprawl-size ()
  (generator (frequency (1 (gen-member 0)) (2 (gen-integer-in 0 100)))))

(define-generator gen-sprawl () #'valid-descriptor-p
  (tuple :sprawl (gen-sprawl-size) (gen-sprawl-size)
         (frequency (1 (gen-member nil)) (3 (gen-sprawl-size)))))

(defun sprawl-ordered-p (sprawl)
  (let ((min (clim3-sprawl:min-size sprawl))
        (size (clim3-sprawl:size sprawl))
        (max (clim3-sprawl:max-size sprawl)))
    (and (<= 0 min size) (or (null max) (<= size max)))))

(defun sprawl-values (sprawl)
  (list (clim3-sprawl:min-size sprawl) (clim3-sprawl:size sprawl)
        (clim3-sprawl:max-size sprawl)))

(defproperty sprawl.combinations-are-ordered
    ((sprawls (list (gen-sprawl))))
    (:suite :clim3.properties.sprawl)
  (let ((sprawls (mapcar #'realize sprawls)))
    (holds (sprawl-ordered-p (clim3-sprawl:combine-in-series sprawls)))
    (holds (sprawl-ordered-p (clim3-sprawl:combine-in-parallel sprawls)))
    (holds (sprawl-ordered-p (clim3-sprawl:combine-by-maximum sprawls)))))

(defproperty sprawl.nothing-is-smaller-than-it-can-be
    ((sprawls (list (gen-sprawl))))
    (:suite :clim3.properties.sprawl)
  (let* ((sprawls (mapcar #'realize sprawls))
         (combined (clim3-sprawl:combine-in-parallel sprawls))
         (maxima (remove nil (mapcar #'clim3-sprawl:max-size sprawls))))
    (holds (= (clim3-sprawl:min-size combined)
              (reduce #'max sprawls :key #'clim3-sprawl:min-size :initial-value 0)))
    ;; Something is only larger than it wants to be if that can not be avoided.
    (holds (equal (clim3-sprawl:max-size combined)
                  (and maxima (max (reduce #'min maxima)
                                   (clim3-sprawl:min-size combined)))))))

(defproperty sprawl.sizes-fill-the-space
    ((sprawls (list (gen-sprawl)))
     (size (gen-integer-in 0 2000)))
    (:suite :clim3.properties.sprawl)
  (let* ((sprawls (mapcar #'realize sprawls))
         (sizes (clim3-sprawl:sizes-in-series sprawls size)))
    (holds (= (length sizes) (length sprawls)))
    (holds (every (lambda (size) (typep size '(integer 0))) sizes))
    (when sprawls
      (holds (= (reduce #'+ sizes) size)))))

(defproperty sprawl.sizes-respect-the-limits
    ((sprawls (list (gen-sprawl)))
     (position (gen-integer-in 0 100)))
    (:suite :clim3.properties.sprawl)
  (let* ((sprawls (mapcar #'realize sprawls))
         (combined (clim3-sprawl:combine-in-series sprawls))
         (min (clim3-sprawl:min-size combined))
         (max (or (clim3-sprawl:max-size combined) (+ 500 (clim3-sprawl:size combined))))
         (size (+ min (round (* position (- max min)) 100))))
    (classify (cond ((= size min) :min) ((= size max) :max) (t :between)))
    (loop for sprawl in sprawls
          for assigned in (clim3-sprawl:sizes-in-series sprawls size)
          do (holds (<= (clim3-sprawl:min-size sprawl) assigned))
             (holds (or (null (clim3-sprawl:max-size sprawl))
                        (<= assigned (clim3-sprawl:max-size sprawl)))))))

;;; A tree of zones, vertical or horizontal.  ALONG is the dimension in which the
;;; rows follow each other and ACROSS is the other one.

(defun make-tree (axis)
  (ecase axis (:vertical (clim3:vtree)) (:horizontal (clim3:htree))))

(defun across-along (axis horizontal vertical)
  (ecase axis
    (:vertical (values horizontal vertical))
    (:horizontal (values vertical horizontal))))

(defun zone-size (axis zone)
  (across-along axis (clim3:width zone) (clim3:height zone)))

(defun zone-natural-size (axis zone)
  (clim3-ext:ensure-hsprawl-valid zone)
  (clim3-ext:ensure-vsprawl-valid zone)
  (multiple-value-call #'across-along axis (clim3:natural-size zone)))

(defun tree-brick (axis across along)
  (multiple-value-call #'clim3:brick (across-along axis across along)))

(defun insert-at (list index element)
  (append (subseq list 0 index) (list element) (nthcdr index list)))

(defproperty sprawl.tree-offsets
    ((axis (gen-member :vertical :horizontal))
     (sizes (list (tuple (gen-integer-in 0 20) (gen-natural))))
     (scrolled (gen-integer-in -20 20)))
    (:suite :clim3.properties.sprawl)
  (let ((tree (make-tree axis))
        (model '()))
    (loop for (size position) in sizes
          for index = (mod position (1+ (length model)))
          for zone = (tree-brick axis 5 size)
          do (clim3:insert-zone tree zone index)
             (setf model (insert-at model index zone)))
    (holds (= (clim3:zone-count tree) (length model)))
    (let ((port (make-instance 'test-port))
          (top (clim3:bboard* tree)))
      (setf (clim3:vpos tree) scrolled
            (clim3:hpos tree) scrolled)
      (clim3:connect top port)
      (loop with before = 0
            for zone in model
            for index from 0
            do (holds (eq (clim3:find-zone tree index) zone))
               (holds (= (clim3:offset zone) before))
               (incf before (nth-value 1 (zone-size axis zone))))
      (clim3:disconnect top port))))

;;; The same after changes to a tree that has already been laid out.  An
;;; operation inserts a zone, deletes one, or changes the size of one.

(defproperty sprawl.tree-offsets-after-changes
    ((axis (gen-member :vertical :horizontal))
     (sizes (list (gen-integer-in 0 20)))
     (operations (list (tuple (gen-member :insert :delete :change)
                              (gen-integer-in 0 20) (gen-natural)))))
    (:suite :clim3.properties.sprawl)
  (let* ((tree (make-tree axis))
         (model '())
         (port (make-instance 'test-port))
         (top (clim3:wrap tree)))
    (flet ((insert (size index)
             (let ((zone (clim3:brick size size)))
               (clim3:insert-zone tree zone index)
               (setf model (insert-at model index (cons zone size)))))
           (check ()
             (multiple-value-bind (across along) (zone-natural-size axis top)
               (holds (= across (reduce #'max model :key #'cdr :initial-value 0)))
               (holds (= along (reduce #'+ model :key #'cdr))))
             (loop with before = 0
                   for (zone . size) in model
                   do (holds (= (clim3:offset zone) before))
                      (incf before size))))
      (loop for size in sizes
            do (insert size (length model)))
      (clim3:connect top port)
      (check)
      (loop for (operation size position) in operations
            do (cond ((eq operation :insert)
                      (insert size (mod position (1+ (length model)))))
                     ((null model))
                     ((eq operation :delete)
                      (let ((index (mod position (length model))))
                        (clim3:delete-zone tree index)
                        (setf model (append (subseq model 0 index)
                                            (nthcdr (1+ index) model)))))
                     (t
                      (let ((entry (nth (mod position (length model)) model))
                            (sprawl (clim3-sprawl:sprawl size size size)))
                        (setf (clim3:hsprawl (car entry)) sprawl
                              (clim3:vsprawl (car entry)) sprawl
                              (cdr entry) size))))
               (check))
      (clim3:disconnect top port))))

;;; Whatever size is imposed on a tree, each row gets its natural size along the
;;; axis, and the larger of its natural size and that of the tree across it.  The
;;; sprawls of the tree are the sum along the axis and the maximum across it.

(defun lay-out-below (zone)
  (when (typep zone 'clim3-ext:compound-mixin)
    (clim3-ext:impose-child-layouts zone)
    (clim3-ext:map-over-children #'lay-out-below zone)))

(defun sprawl-maximum (sprawls)
  (list (reduce #'max sprawls :key #'clim3-sprawl:min-size)
        (reduce #'max sprawls :key #'clim3-sprawl:size)
        (and (notany #'null (mapcar #'clim3-sprawl:max-size sprawls))
             (reduce #'max sprawls :key #'clim3-sprawl:max-size))))

(defun make-row (axis across along)
  (multiple-value-bind (hsprawl vsprawl) (across-along axis across along)
    (make-instance 'clim3:frame :hsprawl hsprawl :vsprawl vsprawl)))

(defproperty sprawl.tree-rows-fill-the-tree
    ((axis (gen-member :vertical :horizontal))
     (rows (list (tuple (gen-sprawl) (gen-sprawl))))
     (across (gen-integer-in 0 250))
     (along (gen-integer-in 0 250)))
    (:suite :clim3.properties.sprawl)
  (when (null rows)
    (discard))
  (let* ((tree (make-tree axis))
         (sprawls (loop for row in rows collect (mapcar #'realize row)))
         (zones (loop for (across-sprawl along-sprawl) in sprawls
                      collect (make-row axis across-sprawl along-sprawl))))
    (loop for zone in zones
          for position from 0
          do (clim3:insert-zone tree zone position))
    (zone-natural-size axis tree)
    (multiple-value-bind (across-sprawl along-sprawl)
        (across-along axis (clim3:hsprawl tree) (clim3:vsprawl tree))
      (holds (equal (sprawl-values across-sprawl)
                    (sprawl-maximum (mapcar #'first sprawls))))
      (holds (equal (sprawl-values along-sprawl)
                    (sprawl-values
                     (clim3-sprawl:combine-in-series (mapcar #'second sprawls))))))
    (multiple-value-call #'clim3-ext:impose-size
      tree (across-along axis across along))
    (lay-out-below tree)
    (loop for zone in zones
          for row in sprawls
          for (row-across row-along) = (mapcar #'clim3-sprawl:size row)
          do (holds (equal (multiple-value-list (zone-size axis zone))
                           (list (max across row-across) row-along))))))
