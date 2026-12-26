(cl:in-package #:clim3-properties)

;;; What a font remembers about a string, against the glyphs one after the other.

(defun clamped-mask (mask)
  "MASK with elements that are not greater than 1. Those of Camfer can be."
  (let ((result (make-array (array-dimensions mask) :element-type 'double-float)))
    (dotimes (i (array-total-size mask) result)
      (setf (row-major-aref result i) (min 1d0 (row-major-aref mask i))))))

(defun reference-run (font text)
  "A list of the masks with ink and their positions, and the width of TEXT."
  (let ((masks '()) (width 0))
    (clim3-fonts:map-over-glyphs
     (lambda (glyph origin pen)
       (let ((mask (clim3-fonts:glyph-mask glyph)))
         (when (plusp (array-total-size mask))
           (push (list (clamped-mask mask)
                       (+ origin (clim3-fonts:glyph-x-offset glyph))
                       (clim3-fonts:glyph-y-offset glyph))
                 masks)))
       (setf width pen))
     font text)
    (list (nreverse masks) width)))

(defun remembered-run (font text)
  (let ((run (clim3-fonts:glyph-run font text)))
    (list (map 'list #'list
               (clim3-fonts:run-masks run)
               (clim3-fonts:run-lefts run)
               (clim3-fonts:run-tops run))
          (clim3-fonts:run-width run))))

(defproperty runs.equal-the-glyphs
    ((texts (list (gen-mixed-text) :min-length 1 :max-length 5))
     (style (gen-text-style)) (limit (gen-integer-in 0 20)))
    (:suite :clim3.properties.runs)
  (let ((clim3-fonts::*maximum-run-characters* limit)
        (style (aref *text-styles* style)))
    (flet ((check ()
             (let ((font (clim3-fonts:text-style-to-font style)))
               (dolist (text (append texts texts))
                 (let ((copy (copy-seq text)))
                   (holds (equalp (remembered-run font copy)
                                  (reference-run font text))
                          "~S" text)
                   ;; The client can do this.
                   (fill copy #\x))))))
      (check)
      ;; The same texts with other fonts.
      (with-test-fonts ()
        (check)))))

(defproperty runs.parts-equal-the-whole
    ((text (gen-mixed-text)) (style (gen-text-style))
     (hpos (gen-integer-in -20 20)) (areas (gen-damaged-areas))
     (ink (gen-integer-in 0 5)) (scale (gen-member 1 2 3/2)))
    (:suite :clim3.properties.runs)
  (with-test-fonts ()
    (call-with-damage-window
     (clim3:wrap
      (clim3:bboard* (placed-zone hpos -4
                                  (clim3-text:text text (aref *text-styles* style)
                                                   (aref *damage-inks* ink)))))
     32 32 scale
     (lambda (entry)
       (clim3-framebuffer:update-entry entry)
       (let ((whole (complete-repaint entry)))
         (map-over-areas-inside
          (lambda (area)
            (let ((part (pixels-of-area entry area)))
              (dotimes (row 32)
                (dotimes (column 32)
                  (holds (= (aref part row column)
                            (if (damaged-pixel-p (list area) row column)
                                (aref whole row column)
                                +poison+))
                         "~S, at row ~D, column ~D" area row column)))))
          areas 32 32))))))

;;; The arithmetic of glyphs. The old value of a channel is the only thing that is
;;; looked up in a table.

;;; The function is inline, and a planted defect must be seen.
(declaim (notinline clim3-framebuffer::blend))

(defun reference-channel (old component opacity)
  (let ((sum (+ (* component opacity)
                (* (/ old 255d0) (- 1d0 opacity)))))
    (round (* 255 (max 0d0 (min 1d0 sum))))))

(defproperty runs.blended-like-the-formula
    ((numerator (gen-integer-in 0 4096)) (denominator (gen-member 4096 4095 4097 6000))
     (component (gen-integer-in 0 1000)))
    (:suite :clim3.properties.runs)
  (let ((opacity (coerce (/ numerator denominator) 'double-float))
        (component (coerce (coerce (/ component 1000) 'single-float) 'double-float)))
    (when (<= opacity 1)
      (dotimes (old 256)
        (let ((channel (reference-channel old component opacity)))
          (holds (= (clim3-framebuffer::blend (* old #x10101) component component
                                              component opacity)
                    (* channel #x10101))
                 "~D" old))))))

;;; A port with methods of its own on PAINT-MASK gets a call for each glyph, also for
;;; those without ink.

(defclass mask-port (damage-port)
  ((mask-calls :initform '() :accessor port-mask-calls)))

(defclass mask-port-with-method (mask-port) ())

(defmethod clim3-ext:paint-mask ((port mask-port-with-method) mask ink)
  (declare (ignore ink))
  (push mask (port-mask-calls port))
  (call-next-method))

(defclass mask-port-with-method-below (mask-port-with-method) ())

(defclass mask-port-with-around (mask-port) ())

(defmethod clim3-ext:paint-mask :around ((port mask-port-with-around) mask ink)
  (declare (ignore ink))
  (push mask (port-mask-calls port))
  (call-next-method))

(defclass mask-port-for-colors (mask-port) ())

(defmethod clim3-ext:paint-mask :before
    ((port mask-port-for-colors) mask (ink clim3:color))
  (push mask (port-mask-calls port)))

(defun painted-with-port (class text style)
  "The pixels of TEXT, and the masks that the methods of CLASS were called with."
  (let ((port (make-instance class)))
    (let ((clim3:*port* port)
          (zone (clim3:wrap (clim3:pile* (clim3-text:text text style clim3:+black+)
                                         (white-background)))))
      (clim3:connect zone port)
      (unwind-protect
           (let ((entry (clim3-framebuffer:find-zone-entry port zone)))
             (set-test-entry-size entry 60 30)
             (clim3-framebuffer:update-entry entry)
             (setf (port-mask-calls port) '())
             (list (complete-repaint entry) (reverse (port-mask-calls port))))
        (clim3:disconnect zone port)))))

(defun masks-of (text style)
  (let ((masks '()))
    (clim3-fonts:map-over-glyphs
     (lambda (glyph origin pen)
       (declare (ignore origin pen))
       (push (clim3-fonts:glyph-mask glyph) masks))
     (clim3-fonts:text-style-to-font style) text)
    (nreverse masks)))

(defproperty runs.methods-of-other-ports-are-called
    ((text (gen-text)) (style (gen-text-style)))
    (:suite :clim3.properties.runs)
  (let* ((style (aref *text-styles* style))
         (masks (masks-of text style))
         (expected (first (painted-with-port 'mask-port text style))))
    (dolist (class '(mask-port-with-method mask-port-with-method-below
                     mask-port-with-around mask-port-for-colors))
      (destructuring-bind (pixels calls) (painted-with-port class text style)
        (holds (equalp pixels expected) "~S" class)
        (holds (and (= (length calls) (length masks)) (every #'eq calls masks))
               "~S" class)))))

(defclass mask-port-that-changes (mask-port) ())

(defproperty runs.methods-that-come-later-are-called
    ((text (gen-text)) (around-p (gen-boolean)))
    (:suite :clim3.properties.runs)
  (let* ((style (aref *text-styles* 0))
         (count (length (masks-of text style))))
    (flet ((calls ()
             (length (second (painted-with-port 'mask-port-that-changes text style)))))
      (holds (zerop (calls)))
      ;; mallet:suppress no-eval -- the method must be new for each trial
      (let ((method (eval `(defmethod clim3-ext:paint-mask
                               ,(if around-p :around :before)
                             ((port mask-port-that-changes) mask ink)
                             (push mask (port-mask-calls port))
                             ,(if around-p '(call-next-method) nil)))))
        (unwind-protect (holds (= (calls) count))
          (remove-method #'clim3-ext:paint-mask method)))
      (holds (zerop (calls))))))

;;; The client can put anything in a mask.

(defproperty runs.masks-of-the-client-stay-in-their-place
    ((elements (list (gen-integer-in 0 7) :min-length 1 :max-length 12))
     (doubles-p (gen-boolean)) (quarters (gen-integer-in 0 4)))
    (:suite :clim3.properties.runs)
  (sb-int:with-float-traps-masked (:invalid :overflow :divide-by-zero :inexact)
    (let* ((infinity sb-ext:double-float-positive-infinity)
           (values (vector 0d0 1d0 1/2 7 -3 (sb-kernel:make-double-float -524288 0) infinity
                           (- infinity)))
           (mask (make-array (list 1 (length elements))
                             :element-type (if doubles-p 'double-float t)))
           (pixels (make-array '(3 20) :element-type '(unsigned-byte 32)
                                       :initial-element #xffffff))
           (port (make-instance 'test-port))
           (clim3:*port* port))
      (loop for element in elements
            for i from 0
            for value = (aref values element)
            do (setf (aref mask 0 i) (if doubles-p (coerce value 'double-float) value)))
      (clim3-port:with-entire-array (20 3)
        (let ((clim3-framebuffer::*pixel-array* pixels)
              (clim3-port:*hpos* 4)
              (clim3-port:*vpos* 1))
          (clim3-ext:paint-mask
           port mask (clim3:make-pixel clim3:+black+ (/ quarters 4)))))
      (dotimes (row 3)
        (dotimes (column 20)
          (let ((pixel (aref pixels row column)))
            (holds (<= 0 pixel #xffffff))
            (unless (and (= row 1) (< 3 column (+ 4 (length elements)))
                         ;; What is not a number is not painted.
                         (/= 5 (nth (- column 4) elements)))
              (holds (= pixel #xffffff) "~D ~D" row column))))))))
