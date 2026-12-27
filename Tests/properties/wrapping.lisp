(cl:in-package #:clim3-properties)

;;; Zones whose height depends on their width. A puddle covers the same area
;;; whatever its width is, so its height for a width is known without any code
;;; under test.

(defclass puddle (clim3:standard-zone clim3-ext:atomic-mixin)
  ((area :initarg :area :accessor puddle-area)
   (natural-width :initarg :natural-width :accessor puddle-natural-width)))

(defun puddle-height (puddle width)
  (ceiling (puddle-area puddle) (max 1 width)))

(defmethod clim3-ext:compute-hsprawl ((zone puddle))
  (setf (clim3-ext:hsprawl zone)
        (clim3-sprawl:sprawl 0 (puddle-natural-width zone) nil)))

(defmethod clim3-ext:compute-height-depends-on-width-p ((zone puddle))
  t)

(defmethod clim3-ext:compute-vsprawl-for-width ((zone puddle) width)
  (let ((height (puddle-height zone width)))
    (clim3-sprawl:sprawl height height nil)))

(defmethod clim3-ext:paint ((zone puddle))
  nil)

(defun change-puddle (puddle area natural-width)
  "Change the size of PUDDLE, and invalidate no more than is necessary."
  (unless (= area (puddle-area puddle))
    (setf (puddle-area puddle) area
          (clim3:vsprawl puddle) nil))
  (unless (= natural-width (puddle-natural-width puddle))
    (setf (puddle-natural-width puddle) natural-width
          (clim3:hsprawl puddle) nil)))

(defproperty wrapping.natural-dimensions-follow-sprawl-changes
    ((area (gen-integer-in 0 3000)) (width (gen-integer-in 0 90))
     (other (gen-integer-in 0 90)))
    (:suite :clim3.properties.wrapping)
  (let ((zone (make-instance 'puddle :area area :natural-width width)))
    (holds (= width (clim3:natural-width zone)))
    (holds (null (clim3:vsprawl zone)))
    (holds (= (puddle-height zone width) (clim3:natural-height zone)))
    (change-puddle zone area other)
    ;; Ask for the height first, even if there is a cached answer for
    ;; another width.
    (clim3-ext:vsprawl-for-width zone (1+ other))
    (holds (= (puddle-height zone other) (clim3:natural-height zone)))
    (holds (= other (clim3:natural-width zone)))
    (holds (equal (list other (puddle-height zone other))
                  (multiple-value-list (clim3:natural-size zone))))))

;;; Hierarchies
;;;
;;;   (:puddle area width)  (:rigid width height)
;;;   (KIND zones) for the kinds in *ROW-KINDS*
;;;   (KIND number zone) for the kinds in *HOLDER-KINDS*

(defparameter *row-kinds*
  '(:vbox :hbox :pile :grid :table :filled-table :vtree :htree :bboard :flow
    :uniform-flow))

(defparameter *holder-kinds*
  '(:border :center :top :bottom :left :right :top-left :top-right :bottom-left
    :bottom-right :hframe :hbrick :hsponge :wrap :hsnug :vsnug :framed
    :edge-column :shadowed :label-above :label-beside :vscroll :hscroll :scroll))

(defun layout-descriptor-p (descriptor)
  (and (consp descriptor)
       (destructuring-bind (kind &optional a b) descriptor
         (cond ((member kind '(:puddle :rigid))
                (and (typep a '(integer 0)) (typep b '(integer 0))))
               ((member kind *row-kinds*)
                (and (listp a) (every #'layout-descriptor-p a)))
               ((member kind *holder-kinds*)
                (and (typep a '(integer 0)) (layout-descriptor-p b)))))
       t))

(define-generator gen-layout-leaf () #'layout-descriptor-p
  (frequency (3 (tuple :puddle (gen-integer-in 0 3000) (gen-integer-in 0 90)))
             (2 (tuple :rigid (gen-integer-in 0 50) (gen-integer-in 0 30)))))

(define-generator gen-layout (&optional (depth 3)) #'layout-descriptor-p
  (if (zerop depth)
      (gen-layout-leaf)
      (flet ((child () (generator (chain () (gen-layout (1- depth))))))
        (generator
         (frequency
          (1 (gen-layout-leaf))
          (3 (tuple (apply #'gen-member *row-kinds*) (list (child) :max-length 4)))
          (3 (tuple (apply #'gen-member *holder-kinds*) (gen-integer-in 0 80)
                    (child))))))))

(defun two-columns (zones)
  (loop for (a b) on zones by #'cddr
        collect (list a (or b (clim3:wrap)))))

(defun build-tree (tree zones)
  (loop for zone in zones
        for index from 0
        do (clim3:insert-zone tree zone index))
  tree)

(defun build-row (kind zones)
  (ecase kind
    (:vbox (clim3:vbox zones))
    (:hbox (clim3:hbox zones))
    (:pile (clim3:pile zones))
    (:grid (let ((rows (two-columns zones)))
             (clim3:grid (make-array (list (length rows) 2) :initial-contents rows))))
    (:table (clim3:table (two-columns zones) :hspacing 3 :vspacing 5))
    (:filled-table
     (clim3:table (two-columns zones)
                  :columns (if zones '((:align :fill) (:align :fill)) '())))
    (:vtree (build-tree (clim3:vtree) zones))
    (:htree (build-tree (clim3:htree) zones))
    (:bboard (clim3:bboard zones))
    (:flow (clim3:flow zones :hspacing 3 :vspacing 5))
    (:uniform-flow (clim3:flow zones :hspacing 3 :vspacing 5 :uniform t))))

(defun build-holder (kind number zone)
  (flet ((label () (clim3:brick number 7)))
    (ecase kind
      (:border (clim3:border (floor number 8) zone))
      (:center (clim3:center zone))
      (:top (clim3:top zone))
      (:bottom (clim3:bottom zone))
      (:left (clim3:left zone))
      (:right (clim3:right zone))
      (:top-left (clim3:top-left zone))
      (:top-right (clim3:top-right zone))
      (:bottom-left (clim3:bottom-left zone))
      (:bottom-right (clim3:bottom-right zone))
      (:hframe (clim3:hframe 0 number nil zone))
      (:hbrick (clim3:hbrick number zone))
      (:hsponge (clim3:hsponge zone))
      (:wrap (clim3:wrap zone))
      (:edge-column (clim3-application::edge-column zone))
      (:hsnug (clim3:hsnug zone))
      (:vsnug (clim3:vsnug zone))
      (:framed (clim3-gadgets:framed zone :thickness 1 :padding (floor number 16)
                                          :background clim3:+white+))
      (:shadowed (clim3-gadgets:shadowed zone))
      (:label-above (clim3-gadgets:labelled zone (label)))
      (:label-beside (clim3-gadgets:labelled zone (label) :side :left))
      (:vscroll (clim3:vscroll zone))
      (:hscroll (clim3:hscroll zone))
      (:scroll (clim3:scroll zone)))))

(defun build-layout (descriptor)
  "Return the zone, and a list of the puddles in it, in a fixed order."
  (let ((puddles '()))
    (labels ((build (descriptor)
               (destructuring-bind (kind a &optional b) descriptor
                 (cond ((eq kind :puddle)
                        (first (push (make-instance 'puddle :area a :natural-width b)
                                     puddles)))
                       ((eq kind :rigid)
                        (clim3:brick a b))
                       ((member kind *row-kinds*)
                        (build-row kind (mapcar #'build a)))
                       (t
                        (build-holder kind a (build b)))))))
      (let ((zone (build descriptor)))
        (values zone (reverse puddles))))))

(defun lay-out-visible (root width height)
  (clim3-ext:impose-size root width height)
  (clim3-framebuffer::layout-visible-zones root width height))

(defun geometry (root width height)
  "The rectangles of the zones of which ROOT shows some part."
  (let ((rectangles '()))
    (map-visible-zones
     (lambda (zone left top right bottom hpos vpos)
       (declare (ignore left top right bottom))
       (push (list hpos vpos (clim3:width zone) (clim3:height zone)) rectangles))
     root width height)
    (nreverse rectangles)))

(defun connect-layout (descriptor port)
  "Connect a new hierarchy below a zone that scrolls. Return that zone and the
puddles."
  (multiple-value-bind (zone puddles) (build-layout descriptor)
    (values (clim3:connect (clim3:vscroll zone) port) puddles)))

(defparameter *all-of-it* 1000000)

;;; Most of the random widths are larger than this.
(defparameter *narrow-column-width* 60)

(defproperty wrapping.nothing-is-cut
    ((descriptor (gen-layout))
     (width (gen-integer-in 1 200)))
    (:suite :clim3.properties.wrapping)
  (let ((clim3:*port* (make-instance 'test-port))
        (clim3-application::*edge-column-width* *narrow-column-width*))
    (multiple-value-bind (root puddles) (connect-layout descriptor clim3:*port*)
      (classify (if puddles :wrapping :rigid))
      (clim3-ext:impose-size root width *all-of-it*)
      (lay-out-below root)
      (dolist (puddle puddles)
        (holds (>= (clim3:height puddle)
                   (puddle-height puddle (clim3:width puddle))))))))

;;; After any sequence of new widths, scrolling and changes, the zones are where
;;; they are in a new hierarchy that never had another width.

(defproperty wrapping.layout-does-not-depend-on-history
    ((descriptor (gen-layout))
     (operations (list (frequency
                        (3 (tuple :width (gen-integer-in 1 200)))
                        (1 (tuple :scroll (gen-integer-in 0 300)))
                        (3 (tuple :change (gen-natural) (gen-integer-in 0 3000)
                                  (gen-integer-in 0 90))))
                       :max-length 8))
     (width (gen-integer-in 1 200)))
    (:suite :clim3.properties.wrapping)
  (let ((clim3:*port* (make-instance 'test-port))
        (clim3-application::*edge-column-width* *narrow-column-width*))
    (multiple-value-bind (root puddles) (connect-layout descriptor clim3:*port*)
      (let ((content (clim3:child root))
            (current-width 100))
        (loop for (kind . arguments) in (append operations `((:width ,width)))
              do (ecase kind
                   (:width (setf current-width (first arguments)))
                   (:scroll (setf (clim3:vpos content) (- (first arguments))))
                   (:change
                    (when puddles
                      (destructuring-bind (index area natural-width) arguments
                        (change-puddle (elt puddles (mod index (length puddles)))
                                       area natural-width)))))
                 (lay-out-visible root current-width 60))
        (multiple-value-bind (new-content new-puddles)
            (build-layout descriptor)
          (loop for new in new-puddles
                for puddle in puddles
                do (change-puddle new (puddle-area puddle)
                                  (puddle-natural-width puddle)))
          ;; Connecting it would lay it out with the width of its window.
          (let ((new-root (clim3:vscroll new-content)))
            (flet ((check (height)
                     (setf (clim3:vpos new-content) (clim3:vpos content))
                     (lay-out-visible root width height)
                     (lay-out-visible new-root width height)
                     (holds (= (clim3:height content) (clim3:height new-content)))
                     (holds (equal (geometry root width height)
                                   (geometry new-root width height)))))
              (check 60)
              (setf (clim3:vpos content) 0)
              (check *all-of-it*))))))))

;;; A flow of rigid zones against a reference that decides about each zone by
;;; adding up the widths of all zones since the beginning of the row.

(defun reference-flow-rows (sizes width spacing)
  (loop while sizes
        collect (loop for count from (length sizes) downto 1
                      for row = (subseq sizes 0 count)
                      until (or (= count 1)
                                (<= (sum-with-spacing (mapcar #'first row) spacing)
                                    width))
                      finally (setf sizes (nthcdr (max 1 count) sizes))
                              (return row))))

(defun check-flow (sizes width hspacing vspacing align uniform-p)
  (let* ((zones (loop for (width height) in sizes collect (clim3:brick width height)))
         (flow (clim3:flow zones :hspacing hspacing :vspacing vspacing :align align
                                 :uniform uniform-p))
         (sizes (if uniform-p
                    (loop with widest = (reduce #'max sizes :key #'first :initial-value 0)
                          for (nil height) in sizes
                          collect (list widest height))
                    sizes))
         ;; No child is wider than the flow.
         (rows (reference-flow-rows
                (loop for (zone-width height) in sizes
                      collect (list (min zone-width width) height))
                width hspacing))
         (heights (loop for row in rows collect (reduce #'max row :key #'second))))
    (classify (if (rest rows) :several-rows :one-row))
    (let ((height (clim3-sprawl:size (clim3-ext:vsprawl-for-width flow width))))
      (holds (= height (if rows (sum-with-spacing heights vspacing) 0)))
      (clim3-ext:impose-size flow width height))
    (lay-out-below flow)
    (loop for row in rows
          for row-height in heights
          for row-vpos in (running-positions heights vspacing)
          do (loop for (zone-width zone-height) in row
                   for hpos in (running-positions (mapcar #'first row) hspacing)
                   for zone = (pop zones)
                   do (holds (equal (rectangle-in-root zone)
                                    (list hpos
                                          (+ row-vpos
                                             (ecase align
                                               (:top 0)
                                               (:center (floor (- row-height zone-height) 2))
                                               (:bottom (- row-height zone-height))))
                                          zone-width
                                          zone-height)))))
    ;; It prefers to have all of its children in a row.
    (clim3-ext:ensure-hsprawl-valid flow)
    (holds (= (clim3-sprawl:size (clim3:hsprawl flow))
              (if sizes (sum-with-spacing (mapcar #'first sizes) hspacing) 0)))))

(defproperty wrapping.flow-is-where-a-reference-puts-it
    ((sizes (list (tuple (gen-integer-in 0 60) (gen-integer-in 0 30)) :max-length 12))
     (width (gen-integer-in 0 200))
     (hspacing (gen-integer-in 0 12)) (vspacing (gen-integer-in 0 12))
     (align (gen-member :top :center :bottom)))
    (:suite :clim3.properties.wrapping)
  (check-flow sizes width hspacing vspacing align nil))

(defproperty wrapping.a-uniform-flow-has-columns
    ((sizes (list (tuple (gen-integer-in 0 60) (gen-integer-in 0 30)) :max-length 12))
     (width (gen-integer-in 0 200))
     (hspacing (gen-integer-in 0 12)) (vspacing (gen-integer-in 0 12))
     (align (gen-member :top :center :bottom)))
    (:suite :clim3.properties.wrapping)
  "It is as if all zones were as wide as the widest one."
  (check-flow sizes width hspacing vspacing align t))

;;; A layout class that does not know about widths.

(defclass plain-box
    (clim3:standard-zone
     clim3-ext:list-children-mixin
     clim3-ext:changing-child-hsprawl-changes-hsprawl-mixin
     clim3-ext:changing-child-vsprawl-changes-vsprawl-mixin
     clim3-ext:changing-children-changes-both-sprawls-mixin
     clim3-ext:changing-child-position-not-allowed-mixin
     clim3-ext:child-depth-insignificant-mixin)
  ())

(defmethod clim3-ext:compute-hsprawl ((zone plain-box))
  (clim3-ext:map-over-children #'clim3-ext:ensure-hsprawl-valid zone)
  (setf (clim3-ext:hsprawl zone) (clim3-sprawl:sprawl 0 50 nil)))

(defmethod clim3-ext:compute-vsprawl ((zone plain-box))
  (clim3-ext:map-over-children #'clim3-ext:ensure-vsprawl-valid zone)
  (setf (clim3-ext:vsprawl zone) (clim3-sprawl:sprawl 0 50 nil)))

(defmethod clim3-ext:impose-child-layouts ((zone plain-box))
  (dolist (child (clim3:children zone))
    (clim3-ext:ensure-hsprawl-valid child)
    (clim3-ext:ensure-vsprawl-valid child)
    (multiple-value-call #'clim3-ext:impose-size child (clim3:natural-size child))))

(defproperty wrapping.missing-method-is-an-error
    ((holders (list (apply #'gen-member *holder-kinds*) :max-length 3))
     (zones (list (gen-layout 1) :max-length 3))
     (later-p (gen-boolean)))
    (:suite :clim3.properties.wrapping)
  (let* ((clim3:*port* (make-instance 'test-port))
         (contents (mapcar #'build-layout zones))
         (dependent-p (some #'clim3-ext:height-depends-on-width-p contents))
         (box (make-instance 'plain-box :children (if later-p '() contents)))
         (root (reduce (lambda (kind zone) (build-holder kind 40 zone))
                       holders :from-end t :initial-value box))
         (message (handler-case
                      (progn (clim3:connect root clim3:*port*)
                             (setf (clim3:children box) contents)
                             (lay-out-visible root 100 100)
                             ;; The box can be in a zone without any height.
                             (lay-out-below root)
                             nil)
                    (error (condition) (princ-to-string condition)))))
    (classify (if dependent-p :wrapping :rigid))
    (holds (if dependent-p
               (and message (search "PLAIN-BOX" message))
               (null message)))))

;;; A class that computes its vertical sprawl in its own way must also say what it
;;; is for a width. Otherwise it would inherit an answer that is wrong for it.

(defun primary-method-class (generic-function class)
  "The class that the method of GENERIC-FUNCTION for CLASS is specialized to."
  (loop for super in (sb-mop:class-precedence-list class)
        when (find-if (lambda (method)
                        (eq super (first (sb-mop:method-specializers method))))
                      (sb-mop:generic-function-methods generic-function))
          return super))

(defun passes-height-on-p (class)
  (subtypep class 'clim3-ext:changing-child-vsprawl-changes-vsprawl-mixin))

(defun layout-classes ()
  (loop for method in (sb-mop:generic-function-methods #'clim3-ext:compute-vsprawl)
        for class = (first (sb-mop:method-specializers method))
        do (sb-mop:finalize-inheritance class)
        when (and (passes-height-on-p class)
                  (not (eq class (find-class 'plain-box)))
                  ;; Such a class says that its height is independent.
                  (eq (primary-method-class
                       #'clim3-ext:compute-height-depends-on-width-p class)
                      (find-class
                       'clim3-ext:changing-child-vsprawl-changes-vsprawl-mixin)))
          append (if (eq class (find-class 'clim3-gadgets:split))
                     ;; Every split is one of these, because it has an orientation.
                     (list (find-class 'clim3-gadgets:hsplit)
                           (find-class 'clim3-gadgets:vsplit))
                     (list class))))

(defproperty wrapping.every-layout-class-answers
    ((index (gen-natural)))
    (:suite :clim3.properties.wrapping)
  (let* ((classes (layout-classes))
         (class (elt classes (mod index (length classes)))))
    (holds (eq class (primary-method-class #'clim3-ext:compute-vsprawl-for-width
                                           class)))))
