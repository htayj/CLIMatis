(cl:in-package #:clim3-properties)

(defun shown-pixels (entry)
  (clim3-framebuffer:pixel-array entry))

(defproperty render.matches-reference
    ((descriptor (gen-zone))
     (width (gen-window-size))
     (height (gen-window-size)))
    (:suite :clim3.properties.render)
  (with-connected-zone (zone port entry descriptor width height)
    (classify (if (or (zerop width) (zerop height)) :empty-window :window))
    (holds (null (first-difference (shown-pixels entry)
                                   (reference-render zone width height))))
    (holds (null (test-port-problems port)))))

(defproperty render.offscreen-rendering-agrees
    ((descriptor (gen-zone))
     (width (gen-window-size))
     (height (gen-window-size)))
    (:suite :clim3.properties.render)
  (with-connected-zone (zone port entry descriptor width height)
    (holds (null (first-difference
                  (clim3-framebuffer:render-zone entry width height)
                  (shown-pixels entry))))))

(defproperty render.unchanged-window-is-not-presented-again
    ((descriptor (gen-zone))
     (width (gen-window-size))
     (height (gen-window-size)))
    (:suite :clim3.properties.render)
  (with-connected-zone (zone port entry descriptor width height)
    (let ((count (test-port-present-count port))
          (pixels (alexandria:copy-array (shown-pixels entry))))
      (clim3-framebuffer:update-entry entry)
      (holds (= (test-port-present-count port) count))
      (clim3-framebuffer:update-entry entry :force t)
      (holds (= (test-port-present-count port)
                (if (and (plusp width) (plusp height)) (1+ count) count)))
      (holds (null (first-difference (shown-pixels entry) pixels))))))

(defproperty render.resized-window-is-shown
    ((descriptor (gen-zone))
     (sizes (list (tuple (gen-window-size) (gen-window-size)) :max-length 4)))
    (:suite :clim3.properties.render)
  (with-connected-zone (zone port entry descriptor 20 20)
    (loop for (width height) in sizes
          do (set-test-entry-size entry width height)
             (clim3-framebuffer:update-entry entry)
             (holds (null (first-difference (shown-pixels entry)
                                            (reference-render zone width height)))))
    (holds (null (test-port-problems port)))))

(defproperty render.recolored-zone-is-shown
    ((descriptor (gen-zone))
     (changes (list (tuple (gen-natural) (gen-integer-in 0 5)) :max-length 4)))
    (:suite :clim3.properties.render)
  (with-connected-zone (zone port entry descriptor 50 50)
    (when (zerop (length *zone-painted*))
      (discard))
    (loop for (index color) in changes
          for painted = (aref *zone-painted* (mod index (length *zone-painted*)))
          do (setf (clim3:color painted) (aref *zone-colors* color))
             (clim3-framebuffer:update-entry entry)
             (holds (null (first-difference (shown-pixels entry)
                                            (reference-render zone 50 50)))))))
