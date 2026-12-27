(cl:in-package #:clim3-properties)

(defun shown-pixels (entry)
  (clim3-framebuffer:pixel-array entry))

;;; A pixel that no painting gives.
(defconstant +poison+ #xff123456)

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

;;; Paths are painted by a renderer of their own. The zone below has a path that
;;; crosses all of it, and is moved around under a scroll zone that shows only a
;;; part of it.

(defclass render-path-zone (clim3:standard-zone clim3-ext:atomic-mixin)
  ()
  (:default-initargs :hsprawl (clim3-sprawl:sprawl 40 40 40)
                     :vsprawl (clim3-sprawl:sprawl 40 40 40)))

(defmethod clim3-ext:paint ((zone render-path-zone))
  (clim3:paint-paths '(((0 . 0) (40 . 40)) ((0 . 40) (40 . 0)))
                     (clim3:make-color 1 0 0) 6))

(defproperty render.paths-stay-inside-the-clipping-region
    ((hpos (gen-integer-in -40 30))
     (vpos (gen-integer-in -40 30)))
    (:suite :clim3.properties.render)
  (let* ((port (make-instance 'test-port))
         (path (make-instance 'render-path-zone))
         (view (clim3:brick 30 30 (clim3:scroll path)))
         (root (clim3:bboard* view)))
    (setf (clim3:hpos view) 20 (clim3:vpos view) 20
          (clim3:hpos path) hpos (clim3:vpos path) vpos)
    (clim3:connect root port)
    (let ((entry (clim3-framebuffer:find-zone-entry port root)))
      (set-test-entry-size entry 70 70)
      (clim3-framebuffer:update-entry entry)
      (let ((pixels (shown-pixels entry)))
        (dotimes (row 70)
          (dotimes (column 70)
            (unless (and (<= 20 row 49) (<= 20 column 49))
              (holds (= (aref pixels row column) #xffffff)
                     "at row ~D, column ~D" row column))))))
    (clim3:disconnect root port)))
