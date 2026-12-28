(cl:in-package #:clim3-properties)

;;; A pool of zones under random changes to their children, against a model that
;;; maps the index of each container to the indices of its children. The first
;;; zones of the pool are containers, one of each kind below, and the others are
;;; leaves. A container only gets children with a larger index, so there are no
;;; cycles.
;;;
;;;   (:set container indices)      call (SETF CHILDREN), or replace the rows
;;;   (:construct kind indices)     make a container and take it apart again
;;;   (:insert tree index position)
;;;   (:delete tree position)
;;;   (:resize leaf size)

(defparameter *container-kinds* #(:hbox :vbox :pile :bboard :vtree :grid :wrap :border))

(defparameter *leaf-count* 8)

(defun pool-size ()
  (+ (length *container-kinds*) *leaf-count*))

(defun children-operation-p (operation)
  (and (consp operation)
       (member (first operation) '(:set :construct :insert :delete :resize))
       t))

(define-generator gen-children-operation () #'children-operation-p
  (frequency
   (5 (tuple :set (gen-natural) (list (gen-natural) :max-length 5)))
   (2 (tuple :construct (gen-natural) (list (gen-natural) :max-length 4)))
   (3 (tuple :insert (gen-natural) (gen-natural) (gen-natural)))
   (1 (tuple :delete (gen-natural) (gen-natural)))
   (1 (tuple :resize (gen-natural) (gen-integer-in 0 40)))))

(defun single-child-kind-p (kind)
  (member kind '(:wrap :border)))

(defun children-argument (kind zones)
  "ZONES in the representation that a container of this KIND uses."
  (cond ((single-child-kind-p kind) (first zones))
        ((eq kind :grid)
         (make-array (list 1 (length zones)) :initial-contents (list zones)))
        (t zones)))

(defun make-container (kind zones)
  (let ((children (children-argument kind zones)))
    (ecase kind
      (:hbox (clim3:hbox children))
      (:vbox (clim3:vbox children))
      (:pile (clim3:pile children))
      (:bboard (clim3:bboard children))
      (:grid (clim3:grid children))
      (:wrap (clim3:wrap children))
      (:border (clim3:border 3 children))
      (:vtree (let ((tree (clim3:vtree)))
                (loop for zone in zones
                      for position from 0
                      do (clim3:insert-zone tree zone position))
                tree)))))

(defun make-leaf (size)
  (clim3:brick size (+ size 1)))

(defun place-on-bboard (zone index)
  (setf (clim3:hpos zone) (* 2 index)
        (clim3:vpos zone) (- 10 index)))

(defun rows-of-tree (tree)
  (loop for position from 0 below (clim3:zone-count tree)
        collect (clim3:find-zone tree position)))

(defstruct (pool (:constructor %make-pool))
  zones children sizes)

(defun make-pool ()
  (%make-pool
   :zones (concatenate 'vector
                       (map 'list (lambda (kind) (make-container kind '()))
                            *container-kinds*)
                       (loop repeat *leaf-count* collect (make-leaf 5)))
   :children (make-array (length *container-kinds*) :initial-element '())
   :sizes (make-array (pool-size) :initial-element 5)))

(defun pool-parent (pool index)
  (position-if (lambda (children) (member index children)) (pool-children pool)))

(defun pool-zone (pool index)
  (aref (pool-zones pool) index))

(defun build-fresh (pool index)
  "A new hierarchy that is equal to the one below the zone at INDEX."
  (if (< index (length *container-kinds*))
      (let* ((kind (aref *container-kinds* index))
             (indices (aref (pool-children pool) index))
             (zones (loop for child in indices collect (build-fresh pool child))))
        (when (eq kind :bboard)
          (mapc #'place-on-bboard zones indices))
        (make-container kind zones))
      (make-leaf (aref (pool-sizes pool) index))))

(defun accepted-p (function)
  "True if FUNCTION returns, and false if it signals an error."
  (handler-case (progn (funcall function) t)
    (property-violation (condition) (error condition))
    (error () nil)))

(defun apply-children-operation (pool operation)
  "Apply OPERATION to the zones and to the model, and check that it is refused if
and only if a zone would get a second parent or a second place."
  (let ((container-count (length *container-kinds*)))
    (labels ((child-index (container number)
               (+ container 1 (mod number (- (pool-size) container 1))))
             (allowed-p (indices container)
               (and (= (length indices) (length (remove-duplicates indices)))
                    (every (lambda (index)
                             (member (pool-parent pool index) (list nil container)))
                           indices)))
             (zones (indices)
               (loop for index in indices collect (pool-zone pool index)))
             (check (accepted allowed)
               (classify (if allowed :allowed :refused))
               (holds (eq (and accepted t) (and allowed t)))
               allowed))
      (destructuring-bind (kind . arguments) operation
        (ecase kind
          (:set
           (let* ((container (mod (first arguments) container-count))
                  (kind (aref *container-kinds* container))
                  (indices (loop for number in (second arguments)
                                 collect (child-index container number)))
                  (indices (if (single-child-kind-p kind)
                               (subseq indices 0 (min 1 (length indices)))
                               indices)))
             (unless (eq kind :vtree)
               (when (check (accepted-p
                             (lambda ()
                               (setf (clim3:children (pool-zone pool container))
                                     (children-argument kind (zones indices)))))
                            (allowed-p indices container))
                 (setf (aref (pool-children pool) container) indices)
                 (when (eq kind :bboard)
                   (mapc #'place-on-bboard (zones indices) indices))))))
          (:construct
           (let* ((kind (aref *container-kinds* (mod (first arguments) container-count)))
                  (indices (loop for number in (second arguments)
                                 collect (child-index -1 number)))
                  (indices (if (single-child-kind-p kind)
                               (subseq indices 0 (min 1 (length indices)))
                               indices))
                  (container nil))
             (unless (eq kind :vtree)
               (when (check (accepted-p
                             (lambda ()
                               (setf container (make-container kind (zones indices)))))
                            (allowed-p indices nil))
                 (dolist (zone (zones indices))
                   (holds (eq (clim3-ext:parent zone) container)))
                 (setf (clim3:children container) (children-argument kind '()))))))
          (:insert
           (let* ((container (position :vtree *container-kinds*))
                  (tree (pool-zone pool container))
                  (index (child-index container (second arguments)))
                  (indices (aref (pool-children pool) container))
                  (position (mod (third arguments) (1+ (length indices)))))
             (when (check (accepted-p
                           (lambda ()
                             (clim3:insert-zone tree (pool-zone pool index) position)))
                          (null (pool-parent pool index)))
               (setf (aref (pool-children pool) container)
                     (append (subseq indices 0 position) (list index)
                             (nthcdr position indices))))))
          (:delete
           (let* ((container (position :vtree *container-kinds*))
                  (indices (aref (pool-children pool) container)))
             (when indices
               (let ((position (mod (second arguments) (length indices))))
                 (clim3:delete-zone (pool-zone pool container) position)
                 (setf (aref (pool-children pool) container)
                       (append (subseq indices 0 position)
                               (nthcdr (1+ position) indices)))))))
          (:resize
           (destructuring-bind (number size) arguments
             (let ((index (+ container-count (mod number *leaf-count*))))
               (setf (clim3:hsprawl (pool-zone pool index))
                     (clim3-sprawl:sprawl size size size)
                     (clim3:vsprawl (pool-zone pool index))
                     (clim3-sprawl:sprawl (1+ size) (1+ size) (1+ size))
                     (aref (pool-sizes pool) index) size)))))))))

(defun check-parents (pool)
  (labels ((check-inside (zone)
             (when (typep zone 'clim3-ext:compound-mixin)
               (clim3-ext:map-over-children
                (lambda (child)
                  (holds (eq (clim3-ext:parent child) zone))
                  (check-inside child))
                zone))))
    (loop for kind across *container-kinds*
          for index from 0
          for zone = (pool-zone pool index)
          for expected = (loop for child in (aref (pool-children pool) index)
                               collect (pool-zone pool child))
          do (check-inside zone)
             (holds (equal expected
                           (if (eq kind :vtree)
                               (rows-of-tree zone)
                               (let ((children '()))
                                 (clim3-ext:map-over-children
                                  (lambda (child) (push child children)) zone)
                                 (reverse children))))))
    (loop for zone across (pool-zones pool)
          for index from 0
          do (holds (eq (null (pool-parent pool index))
                        (null (clim3-ext:parent zone)))))))

(defun zone-sprawl-values (zone)
  (clim3-ext:ensure-hsprawl-valid zone)
  (clim3-ext:ensure-vsprawl-valid zone)
  (append (sprawl-values (clim3:hsprawl zone)) (sprawl-values (clim3:vsprawl zone))))

(defproperty children.parents-agree-with-children
    ((operations (list (gen-children-operation))))
    (:suite :clim3.properties.children)
  (let ((pool (make-pool)))
    (dolist (operation operations)
      (apply-children-operation pool operation)
      (check-parents pool))))

(defproperty children.sprawls-equal-those-of-a-new-hierarchy
    ((operations (list (gen-children-operation))))
    (:suite :clim3.properties.children)
  (let ((pool (make-pool)))
    (dolist (operation operations)
      (apply-children-operation pool operation)
      (loop for index from 0 below (length *container-kinds*)
            do (holds (equal (zone-sprawl-values (pool-zone pool index))
                             (zone-sprawl-values (build-fresh pool index))))))))

;;; A zone that counts how often its parent is set.

(defvar *parent-changes*)

(defclass parent-counting-zone (clim3:sponge) ())

(defmethod (setf clim3-ext:parent) :before (new-parent (zone parent-counting-zone))
  (declare (ignore new-parent))
  (incf *parent-changes*))

(defproperty children.staying-children-are-left-alone
    ((kind (gen-member :hbox :vbox :pile :bboard :grid :wrap))
     (before (list (gen-integer-in 0 9)))
     (after (list (gen-integer-in 0 9))))
    (:suite :clim3.properties.children)
  (let* ((*parent-changes* 0)
         (zones (coerce (loop repeat 10 collect (make-instance 'parent-counting-zone)) 'vector))
         (limit (if (single-child-kind-p kind) 1 10)))
    (flet ((choose (indices)
             (let ((indices (remove-duplicates indices)))
               (loop for index in (subseq indices 0 (min limit (length indices)))
                     collect (aref zones index)))))
      (let* ((old (choose before))
             (new (choose after))
             (container (make-container kind old)))
        (setf *parent-changes* 0)
        (setf (clim3:children container) (children-argument kind new))
        (holds (= *parent-changes* (length (set-exclusive-or old new))))))))

;;; The client of every zone of a tree is the one of the tree, and replacing a
;;; row does not touch the other rows.

(defvar *client-changes* 0)

(defmethod (setf clim3-ext:client) :before (new-client (zone clim3-ext:client-mixin))
  (declare (ignore new-client))
  (incf *client-changes*))

(defproperty children.replacing-a-row-is-cheap
    ((count (gen-integer-in 1 600))
     (positions (list (gen-natural) :max-length 5)))
    (:suite :clim3.properties.children)
  (let ((tree (clim3:vtree))
        (port (make-instance 'test-port)))
    (dotimes (position count)
      (clim3:insert-zone tree (clim3:brick 5 5) position))
    (setf (clim3-ext:parent tree) port)
    (dolist (number positions)
      (let ((position (mod number count))
            (*client-changes* 0))
        (clim3:delete-zone tree position)
        (clim3:insert-zone tree (clim3:brick 5 5) position)
        (holds (<= *client-changes* (+ 8 (* 8 (integer-length count)))))))
    (labels ((check (zone)
               (holds (eq (clim3-ext:client zone) port))
               (when (typep zone 'clim3-ext:compound-mixin)
                 (clim3-ext:map-over-children #'check zone))))
      (check tree))))

;;; A port learns about a motion zone when the client of the zone is set. The
;;; zone keeps its client while it is detached, and must still be found when it
;;; gets into a new window of the same port, either because its hierarchy is
;;; connected again or because it has moved to another one meanwhile.

(defproperty children.motion-zones-work-in-a-new-window
    ((steps (list (gen-member :reconnect :move) :max-length 6)))
    (:suite :clim3.properties.children)
  (let* ((port (make-instance 'test-port))
         (count 0)
         (zone (make-instance 'motion-probe-zone
                              :id 0
                              :handler (lambda (zone hpos vpos)
                                         (declare (ignore zone hpos vpos))
                                         (incf count))))
         (root (clim3:wrap (clim3:wrap zone))))
    (flet ((check ()
             (setf count 0)
             (clim3-framebuffer:handle-pointer-position
              (clim3-framebuffer:find-zone-entry port root) 1 1)
             (holds (= count 1))))
      (clim3:connect root port)
      (check)
      (dolist (step steps)
        (clim3:disconnect root port)
        (when (eq step :move)
          (let ((child (clim3:child root)))
            (setf (clim3:child root) nil
                  root (clim3:wrap child))))
        (clim3:connect root port)
        (check))
      (clim3:disconnect root port))))

;;; The part around the zone can be detached when the zone gets into it, and it can go from one
;;; window to another without being told anything.

(defproperty children.motion-zones-are-found-wherever-they-are
    ((steps (list (gen-member :part-to-first :part-to-second :detach-part :take :put :motion)
                  :max-length 8)))
    (:suite :clim3.properties.children)
  (let* ((port (make-instance 'test-port))
         (count 0)
         (zone (make-instance 'motion-probe-zone
                 :id 0 :handler (lambda (zone hpos vpos)
                                  (declare (ignore zone hpos vpos))
                                  (incf count))))
         (part (clim3:wrap))
         (inner (clim3:wrap part))
         (roots (list (clim3:wrap inner) (clim3:wrap)))
         (place 0))
    (dolist (root roots)
      (clim3:connect root port))
    (labels ((detach ()
               (dolist (root roots)
                 (setf (clim3:child root) nil)))
             (motions (index)
               (setf count 0)
               (clim3-framebuffer:handle-pointer-position
                (clim3-framebuffer:find-zone-entry port (elt roots index)) (incf place) 1)
               count)
             (check ()
               (loop for index from 0
                     for root in roots
                     do (holds (= (motions index)
                                  (if (and (clim3:child root) (clim3:child part)) 1 0))))))
      (dolist (step steps)
        (ecase step
          (:part-to-first (detach) (setf (clim3:child (first roots)) inner))
          (:part-to-second (detach) (setf (clim3:child (second roots)) inner))
          (:detach-part (detach))
          (:take (setf (clim3:child part) nil))
          (:put (setf (clim3:child part) zone))
          (:motion (motions 0) (motions 1))))
      (check))
    (dolist (root roots)
      (clim3:disconnect root port))))

(defproperty children.motion-handlers-are-called-in-the-order-of-before
    ((steps (list (gen-member :add :add :take :put :detach :attach :reopen) :max-length 12)))
    (:suite :clim3.properties.children)
  "The zone that the window has heard of most recently comes first."
  (let* ((port (make-instance 'test-port))
         (called '())
         (order '())
         (taken nil)
         (box (clim3:vbox '()))
         (root (clim3:wrap box))
         (place 0))
    (clim3:connect root port)
    (flet ((zones () (coerce (clim3:children box) 'list))
           (new-zone ()
             (clim3:motion (lambda (zone hpos vpos)
                             (declare (ignore hpos vpos))
                             (push zone called)))))
      (dolist (step steps)
        (ecase step
          (:add (when (clim3:child root)
                  (let ((zone (new-zone)))
                    (setf (clim3:children box) (append (zones) (list zone)))
                    (push zone order))))
          (:take (when (zones)
                   (setf taken (first (zones)))
                   (setf (clim3:children box) (rest (zones)))))
          (:put (when (and taken (clim3:child root))
                  (setf (clim3:children box) (append (zones) (list (shiftf taken nil))))))
          (:detach (setf (clim3:child root) nil))
          (:attach (setf (clim3:child root) box))
          (:reopen
           (setf (clim3:child root) box)
           (clim3:disconnect root port)
           (clim3:connect root port)
           ;; The one that is not there is told when it comes back.
           (setf order (append (reverse (zones)) (set-difference order (zones))))))
        (when (and taken (eq step :reopen))
          (setf order (remove taken order)
                taken nil))
        (setf called '())
        (clim3-framebuffer:handle-pointer-position
         (clim3-framebuffer:find-zone-entry port root) (incf place) 1)
        (holds (equal (reverse called)
                      (if (clim3:child root)
                          (remove-if-not (lambda (zone) (member zone (zones))) order)
                          '())))))
    (clim3:disconnect root port)))

(defproperty children.a-handler-can-move-other-motion-zones
    ((rules (list (tuple (gen-integer-in 0 4) (gen-integer-in 0 4)
                         (gen-member :take :other-window :to-the-end :close))
                  :max-length 6)))
    (:suite :clim3.properties.children)
  "Each zone is told at most once about a motion, and not when it is somewhere else."
  (let* ((port (make-instance 'test-port))
         (called '())
         (boxes (list (clim3:vbox '()) (clim3:vbox '())))
         (roots (mapcar #'clim3:wrap boxes))
         (zones '()))
    (flet ((carry-out (index zone)
             (push index called)
             (holds (eq (clim3-ext:root-zone zone) (first roots)))
             (holds (eq (clim3-ext:parent (first roots)) port))
             (loop for (who whom what) in rules
                   for other = (elt zones whom)
                   do (when (= who index)
                        (dolist (box boxes)
                          (setf (clim3:children box)
                                (remove other (coerce (clim3:children box) 'list))))
                        (ecase what
                          (:take nil)
                          (:close (clim3:disconnect (first roots) port))
                          ((:other-window :to-the-end)
                           (let ((box (elt boxes (if (eq what :other-window) 1 0))))
                             (setf (clim3:children box)
                                   (append (coerce (clim3:children box) 'list)
                                           (list other))))))))))
      (setf zones (loop for index below 5
                        collect (let ((index index))
                                  (clim3:motion (lambda (zone hpos vpos)
                                                  (declare (ignore hpos vpos))
                                                  (carry-out index zone))))))
      (setf (clim3:children (first boxes)) zones)
      (dolist (root roots)
        (clim3:connect root port))
      (clim3-framebuffer:handle-pointer-position
       (clim3-framebuffer:find-zone-entry port (first roots)) 1 1)
      (holds (equal called (remove-duplicates called)))
      (dolist (root roots)
        (when (clim3-ext:parent root)
          (clim3:disconnect root port))))))

(defproperty children.motion-zones-that-are-gone-are-not-listed-for-ever
    ((count (gen-integer-in 15 25)))
    (:suite :clim3.properties.children)
  "The pointer does not move meanwhile."
  (let ((port (make-instance 'test-port))
        (root (clim3:wrap)))
    (clim3:connect root port)
    (loop repeat 10
          do (loop repeat count
                   do (setf (clim3:child root) (clim3:motion #'list)))
             (trivial-garbage:gc))
    (holds (< (length (clim3-framebuffer::motion-listings port)) (* 5 count)))
    (clim3:disconnect root port)))

(defproperty children.must-be-a-proper-list
    ((count (gen-integer-in 0 6)) (end (gen-member :proper :dotted :circular))
     (target (gen-integer-in 0 5)) (before (gen-member nil :others :same :fewer)))
    (:suite :clim3.properties.children)
  "BEFORE says which children the zone has already. NIL stands for a new zone."
  (let* ((zones (loop repeat count collect (clim3:sponge)))
         (children (copy-list zones))
         (proper-p (or (eq end :proper) (zerop count)))
         (old-children (ecase before
                         ((nil) '())
                         (:others (list (clim3:sponge) (clim3:sponge)))
                         (:same (copy-list zones))
                         (:fewer (butlast zones))))
         (box (if (null before) nil (clim3:vbox (copy-list old-children)))))
    (unless proper-p
      (setf (cdr (last children))
            (if (eq end :dotted) 5 (nthcdr (mod target count) children))))
    (flet ((give-children ()
             (with-time-limit (1)
               (if (null box)
                   (setf box (clim3:vbox children))
                   (setf (clim3:children box) children))))
           (found ()
             (let ((found '()))
               (clim3-ext:map-over-children (lambda (zone) (push zone found)) box)
               (nreverse found))))
      (cond (proper-p
             (give-children)
             (holds (equal (found) zones)))
            (t
             ;; The time limit is an error as well.
             (holds (handler-case (progn (give-children) nil)
                      (time-limit-exceeded () nil)
                      (error () t)))
             (unless (null box)
               (holds (equal (found) old-children))))))))

(defun attach-again (count)
  (let ((zones (list (clim3:brick 1 1) (clim3:brick 1 1)))
        (parent (clim3:wrap)))
    (dotimes (index count)
      (setf (clim3:children parent) (elt zones (mod index 2))))))

(defproperty children.count-up-returns-the-previous-value
    ((count (gen-integer-in 1 1000)))
    (:suite :clim3.properties.children)
  (let ((counter (clim3-zone::make-counter)))
    (dotimes (i count)
      (holds (= i (clim3-zone::count-up counter))))
    (holds (= count (clim3-zone::counter-value counter)))))

(defun counted-by-threads (counter thread-count function)
  (let* ((start (bt2:make-semaphore))
         (threads (loop repeat thread-count
                        collect (bt:make-thread
                                 (lambda ()
                                   (bt2:wait-on-semaphore start)
                                   (funcall function))
                                 :name "counting")))
         (before (clim3-zone::counter-value counter)))
    (bt2:signal-semaphore start :count thread-count)
    (mapc #'bt:join-thread threads)
    (- (clim3-zone::counter-value counter) before)))

(defproperty children.threads-count-every-attachment
    ((count (gen-integer-in 1 1000)))
    (:suite :clim3.properties.children)
  "Otherwise a window can miss that something was attached to it."
  (flet ((counted (thread-count)
           (counted-by-threads clim3-zone::*attachments* thread-count
                               (lambda () (attach-again count)))))
    (let ((alone (counted 1)))
      (holds (>= alone count))
      (holds (= (counted 2) (* 2 alone))))))

(defproperty children.threads-count-every-mark
    ((count (gen-integer-in 1 1000)))
    (:suite :clim3.properties.children)
  "Otherwise a window can miss that a zone has changed since its layout."
  (flet ((counted (thread-count)
           (counted-by-threads clim3-zone::*marks-set* thread-count
                               (lambda ()
                                 (loop with zone = (clim3:brick 1 1)
                                       repeat count
                                       do (clim3-ext:note-changed zone))))))
    (let ((alone (counted 1)))
      (holds (>= alone count))
      (holds (= (counted 2) (* 2 alone))))))
