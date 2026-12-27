;;; When something is scrolled, a port can move pixels instead of painting them again.
;;; What the zones say about their pixels must be right for that.

(cl:in-package #:clim3-properties)

(defparameter *independent-of-clipping*
  '(clim3:image clim3:opaque clim3:translucent clim3-text:text clim3-text:line
    clim3:paragraph clim3-gadgets::edit-line clim3-gadgets:outline clim3-gadgets:raise
    clim3-gadgets:sink clim3-gadgets-default::vbar clim3-gadgets-default::hbar
    clim3-gadgets-default::vditch clim3-gadgets-default::hditch clim3-gadgets::cover
    clim3-gadgets::bar-action-cover clim3-gadgets::backdrop clim3-gadgets::focus-mark
    clim3-gadgets::text-background clim3-gadgets::button-edges
    clim3-gadgets::divider-line clim3-gadgets::output-strip
    clim3-application::return-mark clim3-ext:presented-line clim3:input
    clim3-ext:compound-mixin))

(defparameter *independent-of-the-place*
  '(clim3:figure clim3:graph clim3-gadgets-default::check-mark clim3-gadgets-default::radio-mark
    clim3-gadgets::option-mark clim3-gadgets::submenu-mark clim3-gadgets::strip))

(defparameter *with-an-even-part*
  '(clim3:opaque clim3:translucent clim3-gadgets::cover clim3-gadgets::bar-action-cover
    clim3-gadgets::backdrop clim3-gadgets::focus-mark clim3-gadgets::text-background
    clim3-gadgets:outline clim3-application::return-mark))

;;; The :BEFORE method of ditches belongs to classes that answer for it.
(defparameter *painters-with-parts* '(clim3-gadgets-default::ditch))

(defun painter-of (zone)
  "The class with the most specific method on PAINT for ZONE."
  (let ((painters (library-painters)))
    (find-if (lambda (class) (member class painters))
             (sb-mop:class-precedence-list (class-of zone)))))

(defun of-the-library-p (zone)
  (let ((package (package-name (symbol-package (class-name (class-of zone))))))
    (and (uiop:string-prefix-p "CLIM3" package)
         (not (uiop:string-prefix-p "CLIM3-DEMO" package))
         (not (string= package "CLIM3-PROPERTIES")))))

(defmacro with-zones-of-the-library (() &body body)
  `(let ((clim3:*port* (make-instance 'test-port))
         (*update-told* '()))
     (handler-bind ((clim3:missing-key #'muffle-warning))
       ,@body)))

(define-generator gen-kind-of-the-library () #'consp
  (apply #'gen-member *kinds-of-the-library*))

(defun expected-independence (zone)
  (let ((name (class-name (painter-of zone))))
    (cond ((member name *independent-of-clipping*) :clipped)
          ((member name *independent-of-the-place*) t)
          (t nil))))

(defproperty moves.classes-of-the-library ((kind (gen-kind-of-the-library)))
    (:suite :clim3.properties.moves)
  (with-zones-of-the-library ()
    (dolist (zone (zones-in 'clim3:zone (apply #'build-zone-of-the-library kind)))
      (when (of-the-library-p zone)
        (holds (eq (expected-independence zone) (clim3-paint:known-independence zone))
               "~s" zone)
        (holds (or (member (class-name (painter-of zone)) *with-an-even-part*)
                   (null (clim3-paint:known-even-part zone)))
               "~s" zone)))))

;;; The lists above and the kinds of zones have every class.
(5am:def-test moves.every-class-is-there (:suite :clim3.properties.moves)
  (with-zones-of-the-library ()
    (let ((seen (loop for content in (zones-of-the-library)
                      append (mapcar (lambda (zone) (class-name (painter-of zone)))
                                     (remove-if-not #'of-the-library-p
                                                    (zones-in 'clim3:zone content)))))
          ;; It is only there while something in the output is marked.
          (strip (make-instance 'clim3-gadgets::output-strip)))
      (5am:is (eq (expected-independence strip) (clim3-paint:known-independence strip)))
      (push 'clim3-gadgets::output-strip seen)
      (5am:is (null (set-difference (mapcar #'class-name (library-painters))
                                    (append seen *painters-with-parts*))))
      (5am:is (null (set-difference *with-an-even-part* seen))))))

;;; A method answers only for the methods on PAINT of its own class and of superclasses.

(defclass opaque-in-its-own-way (clim3:opaque) ())

(defmethod clim3-ext:paint ((zone opaque-in-its-own-way))
  (clim3:with-area (0 0 (floor (clim3:width zone) 2) (clim3:height zone))
    (call-next-method)))

(defclass opaque-with-an-answer (opaque-in-its-own-way) ())

(defmethod clim3-ext:looks-the-same-anywhere-p ((zone opaque-with-an-answer))
  t)

(defclass opaque-as-usual (clim3:opaque) ())

(defclass ink-of-an-application (clim3:color) ())

(defparameter *who-answers*
  '((clim3:opaque :clipped (0 0 20 10))
    (opaque-as-usual :clipped (0 0 20 10))
    (opaque-in-its-own-way nil nil)
    (opaque-with-an-answer t nil)
    (depends-on-its-place nil nil))
  "Classes, and what they answer when they are 20 by 10 units large and have a color.")

(defproperty moves.answers-for-paint
    ((index (gen-integer-in 0 4)) (ink (gen-integer-in 0 7)))
    (:suite :clim3.properties.moves)
  (destructuring-bind (class independence part) (nth index *who-answers*)
    (let ((ink (case ink
                 (6 clim3:+red+)
                 (7 (make-instance 'ink-of-an-application :red 1 :green 0 :blue 0))
                 (t (aref *damage-inks* ink))))
          (zone (make-instance class)))
      (when (typep zone 'clim3:monochrome)
        (setf (clim3:ink zone) ink))
      (clim3-ext:impose-size zone 20 10)
      (holds (eq independence (clim3-paint:known-independence zone)))
      (holds (equal (if (classify (typep ink '(or clim3:tile ink-of-an-application)))
                        nil
                        part)
                    (clim3-paint:known-even-part zone))))))

;;; Somebody who develops an application gives such an answer while windows are open.
(defproperty moves.new-answers-are-noticed ((answer (gen-member t :clipped)))
    (:suite :clim3.properties.moves)
  (let ((zone (make-instance 'opaque-in-its-own-way :color clim3:+red+))
        (count (clim3-paint:look-count)))
    (holds (null (clim3-paint:known-independence zone)))
    (let ((method (define-now `(defmethod clim3-ext:looks-the-same-anywhere-p
                                   ((zone opaque-in-its-own-way))
                                 ,answer))))
      (unwind-protect
           (progn
             (holds (eq answer (clim3-paint:known-independence zone)))
             (holds (< count (clim3-paint:look-count))))
        (remove-method #'clim3-ext:looks-the-same-anywhere-p method)))
    (holds (null (clim3-paint:known-independence zone)))))

;;; Even parts, by their pixels

(defparameter *even-origins* '((10 10) (31/3 41/4)))

(defun paint-on-color (zone color scale hpos vpos part)
  "Paint ZONE on COLOR. Return the pixels, and the pixels that PART has as a list."
  (let ((pixels (make-array '(300 300) :element-type '(unsigned-byte 32)
                                       :initial-element color))
        (area nil))
    (clim3-port:with-entire-array (300 300)
      (let ((clim3-framebuffer::*pixel-array* pixels)
            (clim3-framebuffer::*damage-hend* 300)
            (clim3-framebuffer::*damage-vend* 300)
            (clim3-ext:*scale* scale)
            (clim3-port:*hpos* hpos)
            (clim3-port:*vpos* vpos))
        (clim3-port:call-with-clipped-area
         (lambda ()
           (clim3-ext:paint zone)
           (destructuring-bind (left top right bottom) part
             (when (and (< left right) (< top bottom))
               (clim3:with-area (left top (- right left) (- bottom top))
                 (setf area (list clim3-port:*hstart* clim3-port:*vstart*
                                  clim3-port:*hend* clim3-port:*vend*))))))
         0 0 (clim3:width zone) (clim3:height zone))))
    (values pixels area)))

(defun even-area-p (pixels area)
  (destructuring-bind (hstart vstart hend vend) area
    (loop with color = (aref pixels vstart hstart)
          for row from vstart below vend
          always (loop for column from hstart below hend
                       always (= color (aref pixels row column))))))

(defun check-even-part (zone scale)
  (let ((part (clim3-paint:known-even-part zone)))
    (unless (null part)
      (loop for (hpos vpos) in *even-origins*
            do (dolist (color '(#x000000 #xffffff))
                 (multiple-value-bind (pixels area)
                     (paint-on-color zone color scale hpos vpos part)
                   (holds (or (null area) (even-area-p pixels area))
                          "~s: ~s" zone area)))))))

(defun give-every-focus (root)
  (dolist (gadget (zones-in 'clim3-gadgets::focus-mixin root))
    (setf (clim3-gadgets::focused-p gadget) t)))

(defproperty moves.even-parts-are-even
    ((kind (gen-kind-of-the-library)) (focused-p (gen-boolean))
     (scale (gen-member 1 2 3/2 5/4)))
    (:suite :clim3.properties.moves)
  (with-zones-of-the-library ()
    (let ((root (clim3:wrap (apply #'build-zone-of-the-library kind))))
      (when focused-p
        (give-every-focus root))
      (call-with-damage-window
       root (* 120 scale) (* 120 scale) scale
       (lambda (entry)
         (clim3-framebuffer:update-entry entry)
         (dolist (zone (zones-in 'clim3:zone root))
           (when (of-the-library-p zone)
             (check-even-part zone scale))))))))

;;; Bands of any thickness, with any ink, alone and around the background of a text.
(defproperty moves.even-parts-of-bands
    ((thickness (gen-member 0 1 2 3 5 7 8 9 1/3 1/2 3/2)) (ink (gen-integer-in 0 5))
     (field-ink (gen-integer-in 0 5))
     (scale (gen-member 1 2 3/2)))
    (:suite :clim3.properties.moves)
  (let* ((clim3:*port* (make-instance 'test-port))
         (theme clim3-gadgets:*theme*)
         (color (clim3-gadgets:field-color theme))
         (ink (aref *damage-inks* ink))
         (outline (make-instance 'clim3-gadgets:outline :thickness thickness :color ink))
         (background (first (zones-in 'clim3-gadgets::text-background
                                      (clim3-gadgets:text-field)))))
    (clim3-ext:impose-size outline 24 16)
    (clim3-ext:impose-size background 24 16)
    (holds (eq (null (clim3-paint:known-even-part outline))
               (or (< 0 thickness 1)
                   (and (>= thickness 8) (typep ink 'clim3:tile)))))
    (check-even-part outline scale)
    (unwind-protect
         (progn
           (setf (clim3-gadgets:field-color theme) (aref *damage-inks* field-ink))
           (check-even-part background scale))
      (setf (clim3-gadgets:field-color theme) color))))

;;; Units that are cut in another way after they have moved. All numbers in CUT are
;;; eighths of a pixel, and the first two are relative to the origin of the zone.

(defun gen-cut ()
  (generator (tuple (gen-integer-in -8 500) (gen-integer-in -8 500)
                    (frequency (2 (gen-integer-in 1 8)) (1 (gen-integer-in 9 500)))
                    (frequency (2 (gen-integer-in 1 8)) (1 (gen-integer-in 9 500))))))

(defun paint-cut (zone scale hpos vpos cut)
  "Paint what CUT leaves of ZONE. Return the pixels and the node, or NIL if none is left."
  (let ((pixels (make-array '(300 300) :element-type '(unsigned-byte 32)
                                       :initial-element #x123456))
        (node nil))
    (destructuring-bind (left top width height) (mapcar (lambda (n) (/ n 8)) cut)
      (clim3-port:with-entire-array (300 300)
        (let ((clim3-framebuffer::*pixel-array* pixels)
              (clim3-framebuffer::*damage-hend* 300)
              (clim3-framebuffer::*damage-vend* 300)
              (clim3-ext:*scale* 1))
          (clim3-port:call-with-clipped-area
           (lambda ()
             (let ((clim3-ext:*scale* scale)
                   (clim3-port:*hpos* hpos)
                   (clim3-port:*vpos* vpos))
               (clim3-port:call-with-clipped-area
                (lambda ()
                  (setf node (clim3-framebuffer::make-node zone '() t nil nil))
                  (clim3-ext:paint zone))
                0 0 (clim3:width zone) (clim3:height zone))))
           (+ hpos left) (+ vpos top) width height))))
    (values pixels node)))

(defun first-wrong-pixel (old-pixels old-node pixels node dh dv)
  "The first pixel of the old node that is wrong where the new one gets it."
  (destructuring-bind (hstart vstart hend vend)
      (clim3-framebuffer::common-area
       (clim3-framebuffer::shift-area (clim3-framebuffer::painted-area old-node) dh dv)
       (clim3-framebuffer::painted-area node))
    (loop for row from vstart below vend
          do (loop for column from hstart below hend
                   unless (= (aref old-pixels (- row dv) (- column dh))
                             (aref pixels row column))
                     do (return-from first-wrong-pixel (list column row))))))

(defproperty moves.cut-units-keep-their-pixels
    ((kind (gen-kind-of-the-library)) (focused-p (gen-boolean)) (scale (gen-member 1 3/2 5/4))
     (origin (tuple (gen-integer-in 0 7) (gen-integer-in 0 7)))
     (distance (tuple (gen-integer-in -20 20) (gen-integer-in -20 20)))
     (old-cut (gen-cut)) (cut (gen-cut)))
    (:suite :clim3.properties.moves)
  (with-zones-of-the-library ()
    (let ((root (clim3:wrap (apply #'build-zone-of-the-library kind))))
      (when focused-p
        (give-every-focus root))
      (call-with-damage-window
       root (* 120 scale) (* 120 scale) scale
       (lambda (entry)
         (clim3-framebuffer:update-entry entry)
         (destructuring-bind (dh dv) distance
           (let ((hpos (+ 40 (/ (first origin) 8)))
                 (vpos (+ 40 (/ (second origin) 8))))
             (dolist (zone (remove-if-not #'painter-of (zones-in 'clim3:zone root)))
               (multiple-value-bind (old-pixels old-node)
                   (paint-cut zone scale hpos vpos old-cut)
                 (multiple-value-bind (pixels node)
                     (paint-cut zone scale (+ hpos dh) (+ vpos dv) cut)
                   (when (and old-node node
                              (clim3-framebuffer::moved-below-edges-p old-node node))
                     (holds (null (first-wrong-pixel old-pixels old-node pixels node dh dv))
                            "~s" zone))))))))))))

;;; Moves

(defmacro with-and-without-marks (() &body body)
  "Evaluate BODY twice, because what is different is found in two ways."
  `(dolist (clim3-framebuffer::*marks-believed-p*
            (list nil clim3-framebuffer::*marks-believed-p*))
     ,@body))

(defmacro with-every-move (() &body body)
  "Evaluate BODY where each move that is possible is made, even if it saves little."
  `(let ((*old-pixels-stay-p* t)
         (clim3-framebuffer::*smallest-move* 0)
         (clim3-framebuffer::*cost-of-moving* 0))
     (with-and-without-marks ()
       ,@body)))

(defproperty moves.equal-a-complete-repaint
    ((rows (tuple (list (gen-scrolled-row) :min-length 3 :max-length 14)
                  (list (gen-scrolled-row) :min-length 3 :max-length 14)))
     (tree-p (gen-boolean))
     (updates (list (list (gen-scrolled-operation) :min-length 1 :max-length 4)
                    :min-length 1 :max-length 8))
     (scale (apply #'gen-member *scrolled-scales*)))
    (:suite :clim3.properties.moves :max-size 30)
  (with-every-move ()
    (classify (if (plusp (getf (scroll-and-check rows tree-p updates scale) :pixels-moved))
                  :moved
                  :painted))))

;;; There, zones that are not even are all around, so few moves are large. Here, there is
;;; one view, and everything can change in the update that scrolls it.

(defclass look-of-its-own (clim3:wrap) ()
  (:documentation "It paints a band of its own around its child and says that it can be moved."))

(defmethod clim3-ext:appearance ((zone look-of-its-own))
  t)

(defmethod clim3-ext:looks-the-same-anywhere-p ((zone look-of-its-own))
  t)

(defmethod clim3-ext:paint ((zone look-of-its-own))
  (clim3:paint-opaque clim3:+green+)
  (call-next-method))

;;; What an application can combine with a class of the library that says that it can be
;;; moved, and what can only be moved at some scales.

(defun paint-by-place ()
  (clim3:paint-opaque (aref *zone-colors* (mod (floor clim3-port:*vpos*) 6))))

(defclass place-mixin () ())

(defmethod clim3-ext:paint :after ((zone place-mixin))
  (clim3:with-area (0 0 4 4)
    (paint-by-place)))

(defclass opaque-by-its-place (clim3:opaque place-mixin) ())

(defclass moves-if-not-scaled (clim3:opaque) ())

(defmethod clim3-ext:appearance ((zone moves-if-not-scaled))
  (call-next-method))

(defmethod clim3-ext:looks-the-same-anywhere-p ((zone moves-if-not-scaled))
  (= clim3-ext:*scale* 1))

(defmethod clim3-ext:paint ((zone moves-if-not-scaled))
  (if (= clim3-ext:*scale* 1)
      (call-next-method)
      (paint-by-place)))

(defun simple-row (kind variant)
  (case kind
    (:by-place (clim3:brick 25 6 (make-instance 'opaque-by-its-place :color clim3:+red+)))
    (:by-scale (clim3:brick 25 6 (make-instance 'moves-if-not-scaled :color clim3:+red+)))
    (:thin (clim3:brick 25 9 (make-instance 'clim3-gadgets:outline
                                            :thickness (elt '(1/3 1/2 2/3) (mod variant 3)))))
    (:return-mark (build-zone-of-the-library :return-mark (mod variant 2)))
    (:container (make-instance 'look-of-its-own
                               :children (clim3:brick 30 7 (scrolled-row :place 0))))
    (:colored-container
     (make-instance 'look-of-its-own
                    :children (clim3:brick 20 6 (clim3:opaque (aref *zone-colors* variant)))))
    (t (scrolled-row kind variant))))

(define-generator gen-simple-row () #'consp
  (tuple (gen-member :text :plain :framed :button :figure :place :container :colored-container
                     :by-place :by-scale :thin :return-mark)
         (gen-integer-in 0 5)))

(define-generator gen-simple-operation () #'consp
  (frequency (2 (tuple :color (gen-natural) (gen-integer-in 0 5)))
             (2 (tuple :swap))
             (2 (tuple :swap-around))
             (2 (tuple :color-around (gen-integer-in 0 5)))
             (2 (tuple :move-around (gen-integer-in 0 40)))
             (2 (tuple :note-everything))
             (1 (tuple :insert (gen-integer-in 0 14) (gen-simple-row)))))

(defparameter *surroundings*
  '(:nothing :color :pattern :half :outline :pair :thin :badge :return-mark)
  "What stays when the view is scrolled.")

(defun zones-that-stay (kind)
  "Zones in front of the view and behind it, with their depths."
  (let ((pattern (clim3:opaque clim3:+white+)))
    (setf (clim3:ink pattern) (aref *damage-inks* 4))
    (loop for (zone width height hpos vpos depth)
            in (ecase kind
                 (:nothing '())
                 (:color (list (list (clim3:opaque clim3:+yellow+) 80 60 0 0 9)))
                 (:pattern (list (list pattern 80 60 0 0 9)))
                 (:half (list (list (clim3:opaque clim3:+yellow+) 33 41 5 9 9)))
                 (:outline (list (list (clim3-gadgets:outline :thickness 2) 70 50 3 4 -9)))
                 (:thin (list (list (make-instance 'clim3-gadgets:outline :thickness 1/3)
                                    70 50 3 4 -9)))
                 (:badge (list (list (make-instance (class-with-badge 'badge-after-mixin
                                                                      'clim3:opaque nil)
                                                    :color clim3:+yellow+)
                                     40 40 5 9 -9)))
                 (:return-mark (list (list (build-zone-of-the-library :return-mark 0)
                                           50 40 5 9 -9)))
                 ;; They overlap, and an operation changes their order.
                 (:pair (list (list (clim3:opaque clim3:+red+) 20 20 30 10 -8)
                              (list (clim3:opaque clim3:+blue+) 20 20 40 20 -9))))
          collect (let ((brick (clim3:wrap (clim3:brick width height zone))))
                    (setf (clim3:hpos brick) hpos
                          (clim3:vpos brick) vpos
                          (clim3:depth brick) depth)
                    brick))))

(defun apply-simple-operation (view staying operation)
  (destructuring-bind (kind &optional a b) operation
    (let ((rows (scrolled-rows view)))
      (ecase kind
        (:color (let ((zones (remove-if-not #'any-ink-p (zones-in 'clim3:monochrome rows))))
                  (when zones
                    (setf (clim3:color (elt zones (mod a (length zones))))
                          (aref *zone-colors* b)))))
        (:swap (destructuring-bind (first second) (scrolled-pair view)
                 (rotatef (clim3:depth first) (clim3:depth second))))
        (:swap-around (when (rest staying)
                        (rotatef (clim3:depth (first staying)) (clim3:depth (second staying)))))
        (:color-around (dolist (zone staying)
                         (dolist (part (zones-in 'clim3:opaque zone))
                           (setf (clim3:color part) (aref *zone-colors* a)))))
        (:move-around (when staying
                        (setf (clim3:hpos (first staying)) a)))
        (:note-everything
         (dolist (zone (cons (scrolled-scroller view) staying))
           (mapc #'clim3-ext:note-changed (zones-in 'clim3-ext:update-mixin zone))))
        (:insert (let* ((children (clim3:children rows))
                        (position (min a (length children))))
                   (setf (clim3:children rows)
                         (append (subseq children 0 position)
                                 (list (clim3:left (apply #'simple-row b)))
                                 (nthcdr position children)))))))))

(defproperty moves.of-one-view
    ((rows (list (gen-simple-row) :min-length 3 :max-length 16))
     (surroundings (apply #'gen-member *surroundings*))
     (updates (list (tuple (gen-integer-in -3 3) (gen-integer-in -20 20)
                           (list (gen-simple-operation) :max-length 2))
                    :min-length 1 :max-length 5))
     (scale (gen-member 1 2 3/2 1/2 1/3)))
    (:suite :clim3.properties.moves :max-size 30)
  (with-every-move ()
    (let ((view (make-view-of-rows
                 (clim3:vbox (loop for (kind variant) in rows
                                   collect (clim3:left (simple-row kind variant))))))
          (staying (zones-that-stay surroundings))
          (*update-told* '()))
      (call-with-damage-window
       (clim3:wrap (clim3:pile* (clim3:bboard staying) (scrolled-scroller view)))
       80 60 scale
       (lambda (entry)
         (let ((shown (check-damage entry (copy-pixels entry)))
               (port (clim3-framebuffer:port entry)))
           (dolist (update updates)
             (destructuring-bind (dh dv operations) update
               (clim3:scroll-by (scrolled-scroller view) dh dv)
               (dolist (operation operations)
                 (apply-simple-operation view staying operation))
               (let ((work (clim3-port:call-counting-work
                            (lambda () (setf shown (check-damage entry shown)))
                            port)))
                 (classify (if (> (getf work :pixels-moved) 1000) :moved :painted)))))))))))

;;; Another view scrolls, so that the window has units that moved by a small distance.
(defproperty moves.of-high-zones
    ((extra (gen-member -1000 0 1000)) (vertical-p (gen-boolean))
     (steps (list (gen-member 0 1/2 1) :min-length 1 :max-length 4)))
    (:suite :clim3.properties.moves)
  (with-every-move ()
    (let* ((length (+ most-positive-fixnum extra))
           (color (clim3:opaque clim3:+red+))
           (high (if vertical-p
                     (clim3:vscroll (clim3:vbrick length color))
                     (clim3:hscroll (clim3:hbrick length color))))
           (view (make-view-of-rows
                  (clim3:vbox (loop repeat 9 collect (clim3:left (simple-row :text 0)))))))
      (call-with-damage-window
       (clim3:hbox* (clim3:brick 40 40 high) (clim3:brick 40 40 (scrolled-scroller view)))
       80 40 1
       (lambda (entry)
         (let ((shown (check-damage entry (copy-pixels entry))))
           (dolist (step (append steps '(0)))
             (let ((position (floor (* step (- length 40)))))
               (clim3:scroll-to high (if vertical-p 0 position) (if vertical-p position 0)))
             (clim3:scroll-by (scrolled-scroller view) 0 1)
             (setf shown (check-damage entry shown)))))))))

;;; What is scrolled by users. Without this, the property above would also hold if nothing
;;; was ever moved.

(defun lines-of-text (count)
  (loop for i below count
        collect (format nil "Line ~d, with words" i)))

(defun scrolled-content (kind)
  (ecase kind
    (:rows (clim3:vscroll (clim3:vbox (mapcar #'clim3-gadgets:text (lines-of-text 60)))))
    (:tree (let ((tree (clim3:vtree)))
             (loop for line in (lines-of-text 60) for i from 0
                   do (clim3:insert-zone tree (clim3-gadgets:text line) i))
             (clim3:vscroll tree)))
    (:framed (clim3-gadgets::framed (scrolled-content :rows)))
    (:list-box (clim3-gadgets:list-box (lines-of-text 60)))
    (:text-editor (clim3-gadgets:text-editor
                   :value (format nil "~{~a~%~}" (lines-of-text 60))))
    (:page (clim3:vscroll (clim3:paragraph (format nil "~{~a ~}" (lines-of-text 700)))))
    (:buttons (clim3:vscroll
               (clim3:vbox (loop for line in (lines-of-text 40)
                                 collect (clim3-gadgets:button
                                          (clim3-gadgets:text line) (constantly nil))))))))

(defproperty moves.are-made
    ((kind (gen-member :rows :tree :framed :list-box :text-editor :page :buttons))
     (distance (gen-member 1 7 20 -5)) (scale (gen-member 1 2)))
    (:suite :clim3.properties.moves)
  (with-every-move ()
    (let* ((content (scrolled-content kind))
           (scroller (first (zones-in 'clim3-ext:scroll-mixin content)))
           (background (clim3:opaque clim3:+white+)))
      (setf (clim3:depth background) 10)
      (call-with-damage-window
       (clim3:wrap (clim3:pile* content background)) (* 200 scale) (* 150 scale) scale
       (lambda (entry)
         (clim3-framebuffer:update-entry entry)
         (clim3:scroll-to scroller 0 100)
         (clim3-framebuffer:update-entry entry)
         (let* ((shown (copy-pixels entry))
                (work (clim3-port:call-counting-work
                       (lambda ()
                         (clim3:scroll-by scroller 0 distance)
                         (check-damage entry shown))
                       (clim3-framebuffer:port entry))))
           ;; At least half of the window.
           (holds (> (getf work :pixels-moved) (* 100 150 scale scale)))))))))

;;; The same with the parameters as they are, in windows that are large enough. A second
;;; case can not be moved, because nothing behind the view is even.
(defproperty moves.save-painting
    ((kind (gen-member :rows :list-box :page)) (even-p (gen-boolean))
     (distance (gen-member 20 -20 60)))
    (:suite :clim3.properties.moves)
  (with-and-without-marks ()
    (let ((content (scrolled-content kind))
          (background (clim3:opaque clim3:+white+)))
      (setf (clim3:depth background) 10)
      (unless even-p
        (setf (clim3:ink background) (aref *damage-inks* 1)))
      (call-with-damage-window
       (clim3:wrap (clim3:pile* content background)) 700 400 1
       (lambda (entry)
         (let ((scroller (first (zones-in 'clim3-ext:scroll-mixin content))))
           (clim3-framebuffer:update-entry entry)
           (clim3:scroll-to scroller 0 100)
           (clim3-framebuffer:update-entry entry)
           (clim3:scroll-by scroller 0 distance)
           (let ((work (work-of-an-update entry)))
             (holds (null (first-difference (shown-pixels entry) (complete-repaint entry))))
             (cond ((classify even-p)
                    (holds (plusp (getf work :pixels-moved)))
                    ;; A line is about 15 units high, and one can be cut at each edge.
                    (holds (<= (getf work :texts-painted) (+ 3 (ceiling (abs distance) 12)))
                           "~s" work))
                   (t
                    (holds (zerop (getf work :pixels-moved))))))))))))

;;; Nobody hears about a change of a zone that says nothing about how it looks. It is
;;; painted together with a difference elsewhere, also with one that is moved.

(defvar *silent-color*)

(defclass silent (clim3:opaque) ())

(defmethod clim3-ext:paint ((zone silent))
  (clim3:paint-opaque *silent-color*))

(defproperty moves.silent-zones-are-painted
    ((width (gen-integer-in 1 40)) (depth (gen-member -9 9)) (distance (gen-member 1 7 -5))
     (scale (gen-member 1 2 3/2)))
    (:suite :clim3.properties.moves)
  (with-every-move ()
    (let ((*silent-color* clim3:+red+)
          (view (make-view-of-rows
                 (clim3:vbox (loop repeat 12 collect (clim3:left (simple-row :text 0))))))
          (silent (clim3:wrap (clim3:brick width 60 (make-instance 'silent :color clim3:+red+)))))
      (setf (clim3:depth silent) depth)
      (call-with-damage-window
       (clim3:wrap (clim3:pile* (clim3:bboard* silent)
                                (clim3:hbox* (clim3:brick 20 60 (clim3:opaque clim3:+white+))
                                             (clim3:brick 60 60 (scrolled-scroller view)))))
       80 60 scale
       (lambda (entry)
         (clim3:scroll-by (scrolled-scroller view) 0 10)
         (let ((shown (check-damage entry (copy-pixels entry))))
           (setf *silent-color* clim3:+blue+)
           (clim3:scroll-by (scrolled-scroller view) 0 distance)
           (check-damage entry shown)))))))

;;; Two views, one in the other or side by side. When both scroll in one update, then
;;; there is one move at most, and what has gone another way is painted.

(defproperty moves.of-two-views
    ((nested-p (gen-boolean))
     (updates (list (tuple (gen-integer-in -8 8) (gen-integer-in -8 8))
                    :min-length 1 :max-length 6))
     (scale (gen-member 1 2 3/2)))
    (:suite :clim3.properties.moves)
  (with-every-move ()
    (flet ((view (&rest others)
             (make-view-of-rows
              (clim3:vbox (append others
                                  (loop for i below 14
                                        collect (clim3:left (simple-row :text (mod i 6)))))))))
      (let* ((inner (view))
             (inner-zone (clim3:brick 50 40 (scrolled-scroller inner)))
             (outer (if nested-p (view inner-zone) (view))))
        (call-with-damage-window
         (clim3:wrap (clim3:pile* (if nested-p
                                      (scrolled-scroller outer)
                                      (clim3:hbox* (clim3:brick 50 70 (scrolled-scroller outer))
                                                   inner-zone))
                                  (let ((white (clim3:opaque clim3:+white+)))
                                    (setf (clim3:depth white) 10)
                                    white)))
         100 70 scale
         (lambda (entry)
           (let ((shown (check-damage entry (copy-pixels entry)))
                 (port (clim3-framebuffer:port entry)))
             (loop for (outer-distance inner-distance) in updates
                   do (clim3:scroll-by (scrolled-scroller outer) 0 outer-distance)
                      (clim3:scroll-by (scrolled-scroller inner) 0 inner-distance)
                      (let ((work (clim3-port:call-counting-work
                                   (lambda () (setf shown (check-damage entry shown)))
                                   port)))
                        (classify (if (plusp (getf work :pixels-moved)) :moved :painted)))))))))))

;;; What a move costs where there is none, and what it leaves as it is

(defproperty moves.nothing-is-walked-without-a-distance
    ((count (gen-integer-in 1 40)) (color (gen-integer-in 1 5)))
    (:suite :clim3.properties.moves)
  (with-and-without-marks ()
    (let ((tiles (loop repeat count collect (clim3:opaque (aref *zone-colors* 0)))))
      (call-with-damage-window
       (clim3:wrap (clim3:vbox tiles)) 400 400 1
       (lambda (entry)
         (dotimes (i 2)
           (clim3-framebuffer:update-entry entry))
         (dolist (tile tiles)
           (setf (clim3:color tile) (aref *zone-colors* color)))
         (holds (zerop (call-counting-calls
                        'clim3-framebuffer::damage-of-move
                        (lambda () (clim3-framebuffer:update-entry entry)))))
         (holds (= (* 400 400) (clim3-framebuffer::damage-size entry))))))))

(defproperty moves.leave-the-size-of-the-damage
    ((kind (gen-member :rows :list-box :page :buttons)) (distance (gen-member 5 20 -20 60)))
    (:suite :clim3.properties.moves)
  (with-and-without-marks ()
    (flet ((size-of-scrolling (clim3-framebuffer::*pixels-moved-p*)
             (let* ((content (scrolled-content kind))
                    (scroller (first (zones-in 'clim3-ext:scroll-mixin content))))
               (call-with-damage-window
                (clim3:wrap content) 700 400 1
                (lambda (entry)
                  (clim3-framebuffer:update-entry entry)
                  (clim3:scroll-to scroller 0 100)
                  (clim3-framebuffer:update-entry entry)
                  (clim3:scroll-by scroller 0 distance)
                  (clim3-framebuffer:update-entry entry)
                  (clim3-framebuffer::largest-damage-size entry))))))
      (holds (eql (size-of-scrolling nil) (size-of-scrolling t))))))

;;; The first steps of scrolling only look at marked zones. After them, everything is
;;; looked at in a window that has so many nodes.
(defproperty moves.are-made-from-the-first-step
    ((columns (gen-integer-in 5 8)) (distance (gen-member 20 -20 60)))
    (:suite :clim3.properties.moves)
  (let ((scroller (clim3:vscroll
                   (clim3:vbox (loop repeat 100
                                     collect (clim3:hbox
                                              (mapcar #'clim3-gadgets:text
                                                      (lines-of-text columns)))))))
        (tile (clim3:opaque clim3:+red+))
        (background (clim3:opaque clim3:+white+)))
    (setf (clim3:depth background) 10)
    (call-with-damage-window
     (clim3:wrap (clim3:pile* scroller (clim3:bboard* (clim3:brick 8 8 tile)) background))
     700 800 1
     (lambda (entry)
       (clim3-framebuffer:update-entry entry)
       (clim3:scroll-to scroller 0 300)
       (clim3-framebuffer:update-entry entry)
       ;; After small changes, the marks are believed again.
       (dotimes (i 4)
         (setf (clim3:color tile) (aref *zone-colors* i))
         (clim3-framebuffer:update-entry entry))
       (holds (clim3-framebuffer::linked-p entry))
       (holds (> (clim3-framebuffer::count-nodes (clim3-framebuffer::hierarchy entry))
                 clim3-framebuffer::*many-nodes*))
       (dotimes (step 4)
         (clim3:scroll-by scroller 0 distance)
         (let ((work (work-of-an-update entry)))
           (holds (> (getf work :pixels-moved) (* 700 400)) "~s ~s" step work)
           (holds (null (first-difference (shown-pixels entry) (complete-repaint entry))))))))))
