(cl:in-package #:clim3-properties)

;;; Pointer operations are (:move hpos vpos) and (:leave).

(defun pointer-operation-p (operation)
  (or (equal operation '(:leave))
      (and (consp operation) (eq (first operation) :move)
           (integerp (second operation)) (integerp (third operation))
           (null (cdddr operation)))))

(define-generator gen-pointer-operation () #'pointer-operation-p
  (frequency (1 (tuple :leave))
             (8 (tuple :move (gen-integer-in -5 85) (gen-integer-in -5 85)))))

(defun apply-pointer-operation (entry operation)
  "Tell ENTRY about the pointer and return its new position or NIL."
  (ecase (first operation)
    (:move
     (clim3-framebuffer:handle-pointer-position
      entry (second operation) (third operation))
     (rest operation))
    (:leave
     (clim3-framebuffer:handle-pointer-leave entry)
     nil)))

(defun expected-probe (zone width height position)
  (let ((visited (and position
                      (reference-visited zone width height
                                         (first position) (second position)))))
    (and visited (probe-id visited))))

(defun zone-origin (zone)
  "The position of ZONE in its window."
  (let ((hpos 0) (vpos 0))
    (loop for parent = (clim3-ext:parent zone)
          while (clim3:zone-p parent)
          do (incf hpos (clim3:hpos zone))
             (incf vpos (clim3:vpos zone))
             (setf zone parent))
    (values hpos vpos)))

(defun motion-zones (zone)
  (let ((zones '()))
    (labels ((walk (zone)
               (when (typep zone 'motion-probe-zone)
                 (push zone zones))
               (when (typep zone 'clim3-ext:compound-mixin)
                 (clim3-ext:map-over-children #'walk zone))))
      (walk zone))
    zones))

(defproperty pointer.enter-and-leave-follow-the-pointer
    ((descriptor (gen-zone))
     (width (gen-window-size))
     (height (gen-window-size))
     (operations (list (gen-pointer-operation))))
    (:suite :clim3.properties.pointer)
  (with-connected-zone (zone port entry descriptor width height)
    (dolist (operation operations)
      (let ((position (apply-pointer-operation entry operation)))
        (clim3-framebuffer:update-entry entry)
        (let ((expected (expected-probe zone width height position)))
          (classify (if expected :inside-a-probe :outside))
          (holds (eql (entered-probe *zone-log*) expected)))))))

(defproperty pointer.disconnecting-leaves-the-zone
    ((descriptor (gen-zone))
     (operations (list (gen-pointer-operation))))
    (:suite :clim3.properties.pointer)
  (with-connected-zone (zone port entry descriptor 80 80)
    (dolist (operation operations)
      (apply-pointer-operation entry operation))
    (clim3:disconnect zone port)
    (holds (null (entered-probe *zone-log*)))
    (holds (null (clim3-ext:parent zone)))
    (holds (null (clim3-framebuffer:zone-entries port)))))

(defproperty pointer.motion-is-reported-in-zone-coordinates
    ((descriptor (gen-zone))
     (operations (list (gen-pointer-operation))))
    (:suite :clim3.properties.pointer)
  (with-connected-zone (zone port entry descriptor 80 80)
    (let ((zones (motion-zones zone))
          (previous nil))
      (classify (if zones :motion-zones :no-motion-zones))
      (dolist (operation operations)
        (setf *zone-log* '())
        (let* ((position (apply-pointer-operation entry operation))
               (reports (remove :motion *zone-log* :key #'first :test-not #'eq)))
          (cond ((or (null position) (equal position previous))
                 (holds (null reports)))
                (t
                 (holds (= (length reports) (length zones)))
                 (dolist (motion-zone zones)
                   (multiple-value-bind (hpos vpos) (zone-origin motion-zone)
                     (holds (member (list :motion (probe-id motion-zone)
                                          (- (first position) hpos)
                                          (- (second position) vpos))
                                    reports :test #'equal))))))
          (setf previous position))))))
