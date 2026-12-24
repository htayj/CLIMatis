(cl:in-package #:clim3-properties)

;;; An ink is described by its components and its opacity, in fifths.

(defun ink-descriptor-p (value)
  (and (consp value) (= (length value) 4)
       (every (lambda (fifths) (typep fifths '(integer 0 5))) value)))

(define-generator gen-ink () #'ink-descriptor-p
  (tuple (gen-integer-in 0 5) (gen-integer-in 0 5) (gen-integer-in 0 5)
         (gen-integer-in 0 5)))

(defun descriptor-color (descriptor)
  (destructuring-bind (red green blue opacity) descriptor
    (declare (ignore opacity))
    (clim3:make-color (/ red 5) (/ green 5) (/ blue 5))))

(defun descriptor-ink (descriptor)
  (clim3:make-pixel (descriptor-color descriptor) (/ (fourth descriptor) 5)))

(defun close-pixels-p (a b &optional (tolerance 1))
  (loop for shift in '(0 8 16)
        always (<= (abs (- (ldb (byte 8 shift) a) (ldb (byte 8 shift) b)))
                   tolerance)))

(defproperty color.compose-over-is-associative
    ((a (gen-ink)) (b (gen-ink)) (c (gen-ink)))
    (:suite :clim3.properties.color)
  (let* ((a (descriptor-ink a)) (b (descriptor-ink b)) (c (descriptor-ink c))
         (left (clim3-color:compose-over (clim3-color:compose-over a b) c))
         (right (clim3-color:compose-over a (clim3-color:compose-over b c))))
    (holds (= (clim3:opacity left) (clim3:opacity right)))
    (unless (zerop (clim3:opacity left))
      (holds (equal (clim3-color:ink-components left)
                    (clim3-color:ink-components right))))))

(defproperty color.compose-over-is-painting-in-sequence
    ((above (gen-ink)) (below (gen-ink)))
    (:suite :clim3.properties.color)
  (let ((above (descriptor-ink above))
        (below (descriptor-ink below)))
    (holds (close-pixels-p
            (aref (painting (1 1)
                    (clim3:paint-rectangle below)
                    (clim3:paint-rectangle above))
                  0 0)
            (aref (painting (1 1)
                    (clim3:paint-rectangle (clim3-color:compose-over above below)))
                  0 0)))))

(defun paint-with-every-function (ink)
  (clim3:with-area (0 0 6 6) (clim3:paint-rectangle ink))
  (clim3:with-position (6 0)
    (clim3:paint-mask #2A((0 1/2 1) (1/4 1 0)) ink))
  (clim3:with-position (10 0)
    (clim3:paint-polygons '(((0 . 0) (7 . 2) (1 . 8))) ink))
  (clim3:with-position (0 8)
    (clim3:paint-paths '(((1 . 1) (9 . 5))) ink 2))
  (clim3:with-position (0 12)
    (clim3:paint-text "ink" (clim3:text-style :camfer :sans :roman 12) ink)))

(defproperty color.opacity-one-equals-the-color ((ink (gen-ink)))
    (:suite :clim3.properties.color)
  (let ((color (descriptor-color ink)))
    (holds (equalp (painting (40 40) (paint-with-every-function color))
                   (painting (40 40)
                     (paint-with-every-function (clim3:make-pixel color 1)))))))

(defproperty color.opacity-zero-changes-nothing ((ink (gen-ink)))
    (:suite :clim3.properties.color)
  (holds (blank-p (painting (40 40)
                    (paint-with-every-function
                     (clim3:make-pixel (descriptor-color ink) 0))))))

(defproperty color.every-function-honors-the-opacity ((ink (gen-ink)))
    (:suite :clim3.properties.color)
  (let ((solid (painting (40 40)
                 (paint-with-every-function (clim3:make-color 0 0 0))))
        (inked (painting (40 40)
                 (paint-with-every-function (descriptor-ink ink)))))
    (dotimes (i (array-total-size solid))
      (let ((coverage (/ (- 255 (ldb (byte 8 0) (row-major-aref solid i))) 255)))
        (holds (close-pixels-p
                (row-major-aref inked i)
                (reference-blend #xffffff (descriptor-color ink)
                                 (coerce (* coverage (/ (fourth ink) 5))
                                         'double-float))))))))

(defproperty color.rectangles-fill-the-clipping-region
    ((ink (gen-ink)) (hpos (gen-integer-in -5 15)) (vpos (gen-integer-in -5 15)))
    (:suite :clim3.properties.color)
  (let ((color (descriptor-color ink))
        (opacity (/ (fourth ink) 5)))
    (flet ((fill-at (hpos vpos)
             (painting (20 20)
               (clim3:with-area (5 5 10 10)
                 (clim3:with-position (hpos vpos)
                   (clim3:paint-translucent color opacity))))))
      (holds (equalp (fill-at hpos vpos) (fill-at 0 0))))))

(defproperty color.equal-inks-look-unchanged
    ((color (gen-integer-in 0 5)) (quarters (gen-integer-in 0 4)))
    (:suite :clim3.properties.color)
  (dolist (descriptor (list (list :opaque color) (list :translucent color quarters)))
    (with-connected-zone (zone port entry descriptor 10 10)
      (let ((count (test-port-present-count port))
            (old (aref *zone-colors* color)))
        (setf (clim3:color (aref *zone-painted* 0))
              (clim3:make-color (clim3:red old) (clim3:green old) (clim3:blue old)))
        (clim3-framebuffer:update-entry entry)
        (holds (= (test-port-present-count port) count))))))
