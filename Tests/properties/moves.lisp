;;; When something is scrolled, a port can move pixels instead of painting them again.
;;; What the zones say about their pixels must be right for that.

(cl:in-package #:clim3-properties)

(defparameter *independent-of-clipping*
  '(clim3:image clim3:opaque clim3:translucent clim3-text:text clim3-text:line
    clim3:paragraph clim3-gadgets::edit-line clim3-gadgets:outline clim3-gadgets:raise
    clim3-gadgets:sink clim3-gadgets-default::vbar clim3-gadgets-default::hbar
    clim3-gadgets-default::vditch clim3-gadgets-default::hditch clim3-gadgets::cover
    clim3-gadgets::bar-action-cover clim3-gadgets::backdrop clim3-gadgets::focus-mark
    clim3-gadgets::text-background clim3-application::return-mark
    clim3:input clim3-ext:compound-mixin))

(defparameter *independent-of-the-place*
  '(clim3:figure clim3-gadgets-default::check-mark clim3-gadgets-default::radio-mark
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
                                                    (zones-in 'clim3:zone content))))))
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
    ((thickness (gen-integer-in 0 9)) (ink (gen-integer-in 0 5)) (field-ink (gen-integer-in 0 5))
     (scale (gen-member 1 2 3/2)))
    (:suite :clim3.properties.moves)
  (let* ((clim3:*port* (make-instance 'test-port))
         (theme clim3-gadgets:*theme*)
         (color (clim3-gadgets:field-color theme))
         (ink (aref *damage-inks* ink))
         (outline (clim3-gadgets:outline :thickness thickness :color ink))
         (background (first (zones-in 'clim3-gadgets::text-background
                                      (clim3-gadgets:text-field)))))
    (clim3-ext:impose-size outline 24 16)
    (clim3-ext:impose-size background 24 16)
    (holds (eq (null (clim3-paint:known-even-part outline))
               (and (>= thickness 8) (typep ink 'clim3:tile))))
    (check-even-part outline scale)
    (unwind-protect
         (progn
           (setf (clim3-gadgets:field-color theme) (aref *damage-inks* field-ink))
           (check-even-part background scale))
      (setf (clim3-gadgets:field-color theme) color))))
