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

(defun change-puddle (puddle area natural-width)
  "Change the size of PUDDLE, and invalidate no more than is necessary."
  (unless (= area (puddle-area puddle))
    (setf (puddle-area puddle) area
          (clim3:vsprawl puddle) nil))
  (unless (= natural-width (puddle-natural-width puddle))
    (setf (puddle-natural-width puddle) natural-width
          (clim3:hsprawl puddle) nil)))

;;; Hierarchies
;;;
;;;   (:puddle area width)  (:rigid width height)
;;;   (KIND zones) for the kinds in *ROW-KINDS*
;;;   (KIND number zone) for the kinds in *HOLDER-KINDS*

(defparameter *row-kinds*
  '(:vbox :hbox :pile :grid :table :filled-table :vtree :htree :bboard))

(defparameter *holder-kinds*
  '(:border :center :top :bottom :left :right :top-left :top-right :bottom-left
    :bottom-right :hframe :hbrick :hsponge :wrap :hsnug :framed
    :shadowed :label-above :label-beside :vscroll :hscroll :scroll))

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
    ;; The rows of a tree have their natural height, which is not that of the
    ;; tree if it is in a zone that wants all of its children to be as high.
    (:vtree (clim3:top-left (build-tree (clim3:vtree) zones)))
    (:htree (build-tree (clim3:htree) zones))
    (:bboard (clim3:bboard zones))))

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
      (:hsnug (clim3:hsnug zone))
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
                       ;; It can be in a place that is higher than it is.
                       ((eq kind :rigid)
                        (clim3:top-left (clim3:brick a b)))
                       ((member kind *row-kinds*)
                        (build-row kind (mapcar #'build a)))
                       (t
                        (build-holder kind a (build b)))))))
      (let ((zone (build descriptor)))
        (values zone (reverse puddles))))))

(defun lay-out-visible (root width height)
  (clim3-ext:impose-size root width height)
  (clim3-framebuffer::layout-visible-zones root width height))

(defun geometry (zone top bottom)
  "The rectangles of the zones in ZONE that show anything between TOP and BOTTOM."
  (let ((rectangles '()))
    (labels ((walk (zone hpos vpos)
               (let ((width (clim3:width zone))
                     (height (clim3:height zone)))
                 (when (and (plusp width) (plusp height)
                            (< vpos bottom) (< top (+ vpos height)))
                   (push (list hpos vpos width height) rectangles)
                   (clim3-ext:map-over-children
                    (lambda (child)
                      (walk child (+ hpos (clim3:hpos child))
                            (+ vpos (clim3:vpos child))))
                    zone)))))
      (walk zone 0 0))
    (nreverse rectangles)))

(defun connect-layout (descriptor port)
  "Connect a new hierarchy below a zone that scrolls. Return that zone and the
puddles."
  (multiple-value-bind (zone puddles) (build-layout descriptor)
    (values (clim3:connect (clim3:vscroll zone) port) puddles)))

(defparameter *all-of-it* 1000000)

(defproperty wrapping.nothing-is-cut
    ((descriptor (gen-layout))
     (width (gen-integer-in 1 200)))
    (:suite :clim3.properties.wrapping)
  (let ((clim3:*port* (make-instance 'test-port)))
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
  (let ((clim3:*port* (make-instance 'test-port)))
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
        (multiple-value-bind (new-root new-puddles)
            (connect-layout descriptor clim3:*port*)
          (loop for new in new-puddles
                for puddle in puddles
                do (change-puddle new (puddle-area puddle)
                                  (puddle-natural-width puddle)))
          (lay-out-visible new-root width *all-of-it*)
          (let ((new-content (clim3:child new-root))
                (top (- (clim3:vpos content))))
            (holds (= (clim3:height content) (clim3:height new-content)))
            (holds (equal (geometry content top (+ top 60))
                          (geometry new-content top (+ top 60))))
            (lay-out-visible root width *all-of-it*)
            (setf (clim3:vpos content) 0)
            (lay-out-visible root width *all-of-it*)
            (holds (equal (geometry content 0 *all-of-it*)
                          (geometry new-content 0 *all-of-it*)))))))))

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
        when (and (passes-height-on-p class)
                  (not (eq class (find-class 'plain-box)))
                  ;; Such a class says that its height is independent.
                  (eq (primary-method-class
                       #'clim3-ext:compute-height-depends-on-width-p class)
                      (find-class
                       'clim3-ext:changing-child-vsprawl-changes-vsprawl-mixin)))
          collect class))

(defproperty wrapping.every-layout-class-answers
    ((index (gen-natural)))
    (:suite :clim3.properties.wrapping)
  (let* ((classes (layout-classes))
         (class (elt classes (mod index (length classes)))))
    (holds (eq class (primary-method-class #'clim3-ext:compute-vsprawl-for-width
                                           class)))))
