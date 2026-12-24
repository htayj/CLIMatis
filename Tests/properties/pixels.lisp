(cl:in-package #:clim3-properties)

(defun descriptor-layers (descriptor)
  "How many zones of DESCRIPTOR blend, each of which can round differently."
  (cond ((atom descriptor) 0)
        ((member (first descriptor) '(:translucent :image)) 1)
        (t (reduce #'+ (mapcar #'descriptor-layers (rest descriptor))
                   :initial-value (descriptor-layers (first descriptor))))))

(defun paint-over (pixels background)
  "What painting PIXELS on a window with the color BACKGROUND gives."
  (let ((result (make-array (array-dimensions pixels) :element-type '(unsigned-byte 32))))
    (dotimes (i (array-total-size pixels) result)
      (let ((ink (clim3:argb-ink (row-major-aref pixels i))))
        (setf (row-major-aref result i)
              (reference-blend background (clim3:color ink)
                               (coerce (clim3:opacity ink) 'double-float)))))))

(defun all-close-p (a b tolerance)
  (and (equal (array-dimensions a) (array-dimensions b))
       (loop for i from 0 below (array-total-size a)
             always (close-pixels-p (row-major-aref a i) (row-major-aref b i)
                                    tolerance))))

;;; A window without a size of its own is first laid out at a large one, and that
;;; moves what a scroll zone shows. The brick prevents it.
(defproperty pixels.show-what-the-zone-shows-on-any-color
    ((descriptor (gen-zone)) (width (gen-integer-in 0 60)) (height (gen-integer-in 0 60))
     (color (gen-integer-in 0 5)))
    (:suite :clim3.properties.pixels)
  (let* ((color (aref *zone-colors* color))
         (pixels (with-zone-registry ()
                   (clim3:zone-pixels (build-zone descriptor)
                                      :width width :height height)))
         (port (make-instance 'test-port))
         (zone (with-zone-registry ()
                 (clim3:brick
                  width height
                  (clim3:pile* (build-zone descriptor)
                               (let ((background (clim3:opaque color)))
                                 (setf (clim3:depth background) 1000)
                                 background))))))
    (holds (equal (array-dimensions pixels) (list height width)))
    (clim3:connect zone port)
    (let ((entry (clim3-framebuffer:find-zone-entry port zone)))
      (set-test-entry-size entry width height)
      (clim3-framebuffer:update-entry entry)
      (holds (all-close-p (paint-over pixels (clim3-color:ink-rgb color))
                          (shown-pixels entry)
                          (+ 1 (descriptor-layers descriptor)))))
    (clim3:disconnect zone port)))

(defproperty pixels.an-image-gives-its-pixels
    ((width (gen-integer-in 1 9)) (height (gen-integer-in 1 9)))
    (:suite :clim3.properties.pixels)
  (let* ((pixels (random-image width height))
         (result (clim3:zone-pixels (clim3:image pixels))))
    (dotimes (i (* width height))
      (let ((old (row-major-aref pixels i)) (new (row-major-aref result i)))
        (holds (= (ldb (byte 8 24) old) (ldb (byte 8 24) new)))
        ;; A color is as exact as its opacity permits.
        (when (= 255 (ldb (byte 8 24) old))
          (holds (= old new)))))))

(defproperty pixels.a-connected-zone-stays-as-it-is
    ((descriptor (gen-zone)) (width (gen-integer-in 1 60)) (height (gen-integer-in 1 60)))
    (:suite :clim3.properties.pixels)
  (with-connected-zone (zone port entry descriptor width height)
    (let ((count (test-port-present-count port))
          (before (alexandria:copy-array (shown-pixels entry)))
          (child (clim3:children zone)))
      (holds (all-close-p before (paint-over (clim3:zone-pixels zone) #xffffff)
                          (+ 1 (descriptor-layers descriptor))))
      (holds (equalp (clim3:zone-pixels zone) (clim3:zone-pixels child)))
      (holds (typep (nth-value 1 (ignore-errors
                                  (clim3:zone-pixels zone :width (1+ width))))
                    'error))
      (holds (eq zone (clim3-ext:parent child)))
      (holds (eq port (clim3-ext:parent zone)))
      (clim3-framebuffer:update-entry entry)
      (holds (= count (test-port-present-count port)))
      (holds (equalp before (shown-pixels entry))))))

(defproperty pixels.a-zone-can-be-connected-afterwards ((descriptor (gen-zone)))
    (:suite :clim3.properties.pixels)
  (with-zone-registry ()
    (let ((zone (clim3:wrap (build-zone descriptor)))
          (port (make-instance 'test-port)))
      (let ((first (clim3:zone-pixels zone)))
        (holds (null (clim3-ext:parent zone)))
        (holds (equalp first (clim3:zone-pixels zone :port port)))
        (holds (null (clim3-framebuffer:zone-entries port))))
      (clim3:connect zone port)
      (holds (eq port (clim3-ext:parent zone)))
      (clim3:disconnect zone port)
      (holds (typep (nth-value 1 (ignore-errors
                                  (clim3:zone-pixels (clim3:children zone))))
                    'error)))))
