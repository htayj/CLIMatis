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

(defproperty sprawl.combinations-are-ordered
    ((sprawls (list (gen-sprawl))))
    (:suite :clim3.properties.sprawl)
  (let ((sprawls (mapcar #'realize sprawls)))
    (holds (sprawl-ordered-p (clim3-sprawl:combine-in-series sprawls)))
    (holds (sprawl-ordered-p (clim3-sprawl:combine-in-parallel sprawls)))))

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

;;; A vertical tree of zones, OFFSET against the sum of the heights above.

(defproperty sprawl.tree-offsets
    ((heights (list (tuple (gen-integer-in 0 20) (gen-natural))))
     (vpos (gen-integer-in -20 20)))
    (:suite :clim3.properties.sprawl)
  (let ((tree (clim3:vtree))
        (model '()))
    (loop for (height position) in heights
          for index = (mod position (1+ (length model)))
          for zone = (clim3:brick 5 height)
          do (clim3:insert-zone tree zone index)
             (setf model (append (subseq model 0 index) (list zone)
                                 (nthcdr index model))))
    (holds (= (clim3:zone-count tree) (length model)))
    (let ((port (make-instance 'test-port))
          (top (clim3:bboard* tree)))
      (setf (clim3:vpos tree) vpos)
      (clim3:connect top port)
      (loop with above = 0
            for zone in model
            for index from 0
            do (holds (eq (clim3:find-zone tree index) zone))
               (holds (= (clim3:offset zone) above))
               (incf above (clim3:height zone)))
      (clim3:disconnect top port))))

;;; The same after changes to a tree that has already been laid out.  An
;;; operation inserts a zone, deletes one, or changes the size of one.

(defproperty sprawl.tree-offsets-after-changes
    ((heights (list (gen-integer-in 0 20)))
     (operations (list (tuple (gen-member :insert :delete :change)
                              (gen-integer-in 0 20) (gen-natural)))))
    (:suite :clim3.properties.sprawl)
  (let* ((tree (clim3:vtree))
         (model '())
         (port (make-instance 'test-port))
         (top (clim3:wrap tree)))
    (flet ((insert (size index)
             (let ((zone (clim3:brick size size)))
               (clim3:insert-zone tree zone index)
               (setf model (append (subseq model 0 index)
                                   (list (cons zone size))
                                   (nthcdr index model)))))
           (check ()
             (clim3-ext:ensure-hsprawl-valid top)
             (clim3-ext:ensure-vsprawl-valid top)
             (multiple-value-bind (width height) (clim3:natural-size top)
               (holds (= width (reduce #'max model :key #'cdr :initial-value 0)))
               (holds (= height (reduce #'+ model :key #'cdr))))
             (loop with above = 0
                   for (zone . size) in model
                   do (holds (= (clim3:offset zone) above))
                      (incf above size))))
      (loop for height in heights
            do (insert height (length model)))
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
