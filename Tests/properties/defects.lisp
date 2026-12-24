(cl:in-package #:clim3-properties)

;;; Mutants of the backend. Each must be caught by a pinned case in
;;; regressions.lisp; see scripts/properties --planted.

(define-planted-defect mailbox.never-coalesces
    (:suite :clim3.properties.mailbox :function clim3-sdl::replaces-p)
  (lambda (new old)
    (declare (ignore new old))
    nil))

(define-planted-defect mailbox.coalesces-across-windows
    (:suite :clim3.properties.mailbox :function clim3-sdl::replaces-p)
  (lambda (new old)
    (and (member (first new) '(:motion :resize))
         (eq (first new) (first old)))))

(define-planted-defect mailbox.coalesces-every-kind
    (:suite :clim3.properties.mailbox :function clim3-sdl::replaces-p)
  (lambda (new old)
    (and (eq (first new) (first old))
         (eq (second new) (second old)))))

(define-planted-defect keys.shift-is-lost
    (:suite :clim3.properties.keys :function clim3-sdl:modifier-names)
  (lambda (modifiers)
    (remove :shift (call-original modifiers))))

(define-planted-defect keys.surrogate-is-decoded
    (:suite :clim3.properties.keys :function clim3-sdl:decode-key)
  (lambda (key-code modifiers)
    (if (and (integerp key-code) (<= #xd800 key-code #xdfff))
        (list (code-char key-code))
        (call-original key-code modifiers))))

(define-planted-defect render.clip-is-one-pixel-wide
    (:suite :clim3.properties.render
     :function clim3-framebuffer::call-with-clipped-area)
  (lambda (thunk hpos vpos width height)
    (call-original thunk hpos vpos (1+ width) height)))

(define-planted-defect render.changes-are-never-seen
    (:suite :clim3.properties.render
     :function clim3-framebuffer::visible-hierarchy-unchanged-p)
  (lambda (&rest arguments)
    (declare (ignore arguments))
    t))

(define-planted-defect render.always-presents
    (:suite :clim3.properties.render
     :function clim3-framebuffer::visible-hierarchy-unchanged-p)
  (lambda (&rest arguments)
    (declare (ignore arguments))
    nil))

(define-planted-defect pointer.lowest-zone-wins
    (:suite :clim3.properties.pointer
     :function clim3-framebuffer::find-visited-zone)
  (lambda (entry hpos vpos)
    (let ((visited nil))
      (map-visible-zones
       (lambda (zone left top right bottom zone-hpos zone-vpos)
         (declare (ignore zone-hpos zone-vpos))
         (when (and (null visited) (typep zone 'clim3:visit)
                    (<= left hpos (1- right)) (<= top vpos (1- bottom)))
           (setf visited zone)))
       (clim3-framebuffer:zone entry)
       (clim3-framebuffer:width entry) (clim3-framebuffer:height entry))
      visited)))

(define-planted-defect pointer.leave-is-not-told
    (:suite :clim3.properties.pointer
     :function clim3-framebuffer:handle-pointer-leave)
  (lambda (entry)
    (declare (ignore entry))
    nil))

(define-planted-defect pointer.motion-in-window-coordinates
    (:suite :clim3.properties.pointer :function clim3-framebuffer::root-zone)
  (lambda (zone)
    (values (call-original zone) 0 0)))

(define-planted-defect drawing.holes-are-filled
    (:suite :clim3.properties.drawing :function clim3-rendering:map-coverage)
  (lambda (function outline left top right bottom &key rule)
    (declare (ignore rule))
    (call-original function outline left top right bottom :rule :nonzero)))

(define-planted-defect drawing.crossings-are-not-seen
    (:suite :clim3.properties.drawing :function clim3-rendering::add-polygon)
  (lambda (outline points)
    (call-original outline (sort (copy-list points) #'< :key #'cdr))))

(define-planted-defect color.opacity-is-ignored
    (:suite :clim3.properties.color :function clim3-color:ink-components)
  (lambda (ink)
    (append (subseq (call-original ink) 0 3) (list 1d0))))

(define-planted-defect color.scaling-takes-the-first-pixel
    (:suite :clim3.properties.color :function clim3-color::scaling-weights)
  (lambda (source-size size)
    (map 'vector (lambda (weights) (list (first weights) 1d0))
         (call-original source-size size))))

(define-planted-defect color.hyphens-matter
    (:suite :clim3.properties.color :function clim3-color::normalize-color-name)
  (lambda (name)
    (string-downcase (remove #\Space name))))

(define-planted-defect path.curves-are-single-lines
    (:suite :clim3.properties.path :function clim3-rendering::lines-per-curve)
  (lambda (&rest arguments)
    (declare (ignore arguments))
    1))

(define-planted-defect path.bounds-ignore-extremes
    (:suite :clim3.properties.path :function clim3-rendering::cubic-extremes)
  (lambda (a b c d)
    (declare (ignore a b c d))
    '()))

(define-planted-defect stroke.joints-are-missing
    (:suite :clim3.properties.stroke :function clim3-rendering::joint-polygon)
  (lambda (&rest arguments)
    (declare (ignore arguments))
    nil))

(define-planted-defect stroke.phase-is-ignored
    (:suite :clim3.properties.stroke :function clim3-rendering::initial-dash-state)
  (lambda (dashes phase)
    (declare (ignore phase))
    (call-original dashes 0)))

(define-planted-defect transformation.composed-in-the-wrong-order
    (:suite :clim3.properties.transformation :function clim3:compose)
  (lambda (&rest transformations)
    (apply #'call-original (reverse transformations))))

(define-planted-defect figures.bounds-without-the-stroke
    (:suite :clim3.properties.figures :function clim3-graphics::ink-bounds)
  (lambda (path filled-p line-style)
    (declare (ignore filled-p))
    (call-original path t line-style)))

(define-planted-defect stroke.curves-do-not-move-with-lines
    (:suite :clim3.properties.stroke :function clim3-rendering::spread-distances)
  (lambda (nodes curves closed-p position reader writer)
    (declare (ignore curves closed-p position))
    (map nil (lambda (node)
               (unless (funcall reader node)
                 (funcall writer 0d0 node)))
         nodes)))
