(cl:in-package #:clim3-text)

;;; Retain layers rather than a merged style. In particular a relative size
;;; must be applied exactly once, to the size of the enclosing layer. Local
;;; pairs compare with EQUAL, so consecutive writes can still form one run.
(defun local-layers (designator style ink)
  (append (if (listp designator) designator (list designator))
          (when (or style ink) (list (list :local style ink)))))

;;; Collapse adjacent explicit overrides only when their sizes can be
;;; composed without losing a relative step. This preserves kerning across
;;; redundant WITH-TEXT-STYLE / WITH-TEXT-COLOR scopes, but not across roles
;;; which happen to have the same current value.
(defun extend-layers (outer inner)
  (let ((old (car (last outer))) (new (first inner)))
    (if (and (consp old) (consp new)
             (or (null (second old)) (null (second new))
                 (realp (clim3:size (second old))) (null (clim3:size (second old)))
                 (realp (clim3:size (second new))) (null (clim3:size (second new)))))
        (append (butlast outer)
                (local-layers nil
                              (if (and (second old) (second new))
                                  (clim3:merge-text-styles (second new) (second old))
                                  (or (second new) (second old)))
                              (or (third new) (third old)))
                (rest inner))
        (append outer inner))))

(defun layer-value (layer)
  (if (consp layer)
      (destructuring-bind (tag style ink) layer
        (declare (ignore tag))
        (cond ((and style ink) (clim3:make-rendition :text-style style :foreground-ink ink))
              (style (clim3:make-rendition :text-style style))
              (t (clim3:make-rendition :foreground-ink ink))))
      layer))

(defclass rendition-wrap (clim3:wrap)
  ((%rendition :initarg :rendition :reader wrapper-rendition)))

(defun refresh-enclosed-text (zone)
  (when zone
    (clim3-ext:refresh-rendition zone)
    (clim3-ext:map-over-children #'refresh-enclosed-text zone)))

(defmethod initialize-instance :after ((zone rendition-wrap) &key)
  (refresh-enclosed-text (clim3:child zone)))

(defmethod (setf clim3:children) :around (new (zone rendition-wrap))
  (let ((old (clim3:child zone)))
    (multiple-value-prog1 (call-next-method)
      (unless (eq old new)
        (refresh-enclosed-text old)
        (refresh-enclosed-text new)))))

(defmethod clim3-ext:note-changed :after ((zone rendition-wrap))
  (refresh-enclosed-text (clim3:child zone)))

(defun clim3:rendition (designator zone)
  ;; Check for unknown roles before adopting the child.
  (clim3-ext:effective-rendition designator)
  (make-instance 'rendition-wrap :rendition designator :children zone))

(defun enclosing-layers (zone)
  (let ((layers nil))
    (loop for parent = (clim3-ext:parent zone) then (clim3-ext:parent parent)
          while (clim3:zone-p parent)
          when (typep parent 'rendition-wrap)
            do (setf layers (append (local-layers (wrapper-rendition parent) nil nil)
                                    layers)))
    layers))

(defun resolve-layers (layers &optional zone)
  (clim3-ext:effective-rendition
   (append (when zone (enclosing-layers zone)) (mapcar #'layer-value layers))))

(defun mark-thickness (mark)
  (if (eq mark t) 1 (clim3:decoration-thickness mark)))

(defun mark-style (mark)
  (if (eq mark t) :solid (clim3:decoration-style mark)))

(defun mark-ink (mark ink)
  (or (and (not (eq mark t)) (clim3:decoration-ink mark)) ink))

(defun mark-extent (mark)
  (if mark (* (mark-thickness mark)
              (ecase (mark-style mark) ((:solid :dotted) 1) ((:double :wavy) 3)))
      0))

(defun rendition-inks (value)
  (let ((ink (clim3:rendition-foreground-ink value)))
    (list* ink (append (when (clim3:rendition-background-ink value)
                        (list (clim3:rendition-background-ink value)))
                      (loop for mark in (list (clim3:rendition-underline value)
                                              (clim3:rendition-overline value)
                                              (clim3:rendition-strike-through value)
                                              (clim3:rendition-outline value))
                            when mark collect (mark-ink mark ink))))))

;;; Offsets are positive upwards. Keep both sides of the common baseline
;;; non-negative even when the whole run lies on one side of it.
(defun run-dimensions (port value)
  (let* ((style (clim3:rendition-text-style value))
         (ascent (clim3:text-style-ascent port style))
         (depth (1+ (clim3:text-style-descent port style)))
         (offset (clim3:rendition-baseline-offset value))
         (outline (mark-extent (clim3:rendition-outline value)))
         (strike (mark-extent (clim3:rendition-strike-through value)))
         (above (+ outline (max (+ ascent (mark-extent (clim3:rendition-overline value)))
                                (ceiling (+ ascent strike) 2))))
         (below (+ outline (max depth (ceiling (- strike ascent) 2)
                                (1+ (mark-extent (clim3:rendition-underline value)))))))
    (values (max 0 (+ above offset)) (max 0 (- below offset)))))

(defun fill-band (x y width height ink)
  (when (and ink (plusp width) (plusp height))
    (clim3:with-area (x y width height) (clim3:paint-rectangle ink))))

;;; The last segment is shortened to the advance. Rules never change text
;;; positions, including when a paragraph wraps or a bidi run is split.
(defun paint-rule (mark ink x y length &optional vertical)
  (when mark
    (let ((thickness (mark-thickness mark)) (ink (mark-ink mark ink)))
      (flet ((segment (start offset size)
               (if vertical
                   (fill-band (+ x offset) (+ y start) thickness size ink)
                   (fill-band (+ x start) (+ y offset) size thickness ink))))
        (ecase (mark-style mark)
          (:solid (segment 0 0 length))
          (:double (segment 0 0 length) (segment 0 (* 2 thickness) length))
          (:dotted (loop for i from 0 below length by (* 2 thickness)
                         do (segment i 0 (min thickness (- length i)))))
          (:wavy (loop for i from 0 below length by thickness
                       for phase from 0
                       do (segment i (* thickness (abs (- (mod phase 4) 2)))
                                   (min thickness (- length i))))))))))

(defun paint-outline (mark ink width height)
  (when (and mark (plusp width) (plusp height))
    (let ((extent (mark-extent mark)))
      (clim3:with-area (0 0 width height)
        (paint-rule mark ink 0 0 width)
        (paint-rule mark ink 0 (- height extent) width)
        (paint-rule mark ink 0 0 height t)
        (paint-rule mark ink (- width extent) 0 height t)))))

;;; Feedback changes paint, never the width, baseline or logical run split.
(defvar *feedback-ink* nil)

(defgeneric feedback-ink (zone)
  (:method (zone) (declare (ignore zone)) nil)
  (:method ((zone clim3:zone)) (feedback-ink (clim3-ext:parent zone))))

(defun paint-run (string value baseline &optional background-pass pixel-positions-p)
  (let* ((ink (or *feedback-ink* (clim3:rendition-foreground-ink value)))
         (style (clim3:rendition-text-style value))
         (background (clim3:rendition-background-ink value))
         (y (- baseline (clim3:rendition-baseline-offset value)))
         ;; Paragraph positions are in pixels. Rounding every fragment up
         ;; to a unit would let a rule protrude into the next fragment.
         (width (when (if background-pass background
                          (or (clim3:rendition-underline value) (clim3:rendition-overline value)
                              (clim3:rendition-strike-through value) (clim3:rendition-outline value)))
                  (if pixel-positions-p
                      (/ (clim3-fonts:text-width (clim3-ext:text-style-font clim3:*port* style)
                                                string)
                         clim3-ext:*scale*)
                      (clim3:text-width clim3:*port* style string)))))
    (if background-pass
        (when background
          (multiple-value-bind (above below) (run-dimensions clim3:*port* value)
            (fill-band 0 (- baseline above) width (+ above below) background)))
        (let* ((ascent (clim3:text-style-ascent clim3:*port* style))
               (under (clim3:rendition-underline value))
               (over (clim3:rendition-overline value))
               (strike (clim3:rendition-strike-through value))
               (outline (clim3:rendition-outline value)))
          (clim3:with-position (0 (- y ascent)) (clim3:paint-text string style ink))
          (when width
            (paint-rule under ink 0 (1+ y) width)
            (paint-rule over ink 0 (- y ascent (mark-extent over)) width)
            (paint-rule strike ink 0 (- y (ceiling (+ ascent (mark-extent strike)) 2)) width)
            (when outline
              (multiple-value-bind (above below) (run-dimensions clim3:*port* value)
                (clim3:with-position (0 (- baseline above))
                  (paint-outline outline ink width (+ above below))))))))))
