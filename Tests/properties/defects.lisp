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

(define-planted-defect mailbox.input-overtakes-functions
    (:suite :clim3.properties.mailbox :function clim3-sdl:mailbox-push)
  (lambda (mailbox event)
    (let ((cell (clim3-sdl::mailbox-last-input mailbox)))
      (if (and cell (clim3-sdl::replaces-p event (first cell)))
          (setf (first cell) event)
          (call-original mailbox event)))))

(define-planted-defect mailbox.functions-prevent-coalescing
    (:suite :clim3.properties.mailbox :function clim3-sdl:mailbox-push)
  (lambda (mailbox event)
    (when (eq (first event) :call)
      (setf (clim3-sdl::mailbox-last-input mailbox) nil))
    (call-original mailbox event)))

(define-planted-defect calls.exit-loses-a-function
    (:suite :clim3.properties.calls :function clim3-sdl::dispatch-event)
  (lambda (port event)
    (let ((next (clim3-sdl:mailbox-pop (clim3-sdl::mailbox port))))
      (call-original port event)
      (when next
        (call-original port next)))))

(define-planted-defect calls.batches-never-end
    (:suite :clim3.properties.calls :function clim3-sdl:process-events)
  (lambda (port &rest arguments)
    (let ((clim3-sdl::*batch-seconds* 1000))
      (apply #'call-original port arguments))))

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

(define-planted-defect children.checks-are-left-out
    (:suite :clim3.properties.children :function clim3-zone::check-new-child)
  (lambda (child zone)
    (declare (ignore child zone))
    nil))

(define-planted-defect children.clients-are-cleared
    (:suite :clim3.properties.children
     :method ((setf clim3-ext:parent) :after (clim3:zone clim3-ext:client-mixin)))
  (lambda (new-parent zone)
    (clim3-ext:set-clients zone (clim3-ext:client new-parent))))

(define-planted-defect children.staying-children-are-told
    (:suite :clim3.properties.children
     :method ((setf clim3:children) :around (t clim3-ext:several-children-mixin)))
  (lambda (new-children zone)
    (prog1 (call-original new-children zone)
      (clim3-ext:map-over-children
       (lambda (child) (setf (clim3-ext:parent child) zone))
       zone))))

(define-planted-defect sprawl.offsets-are-vertical
    (:suite :clim3.properties.sprawl
     :method (clim3-layout::axis (clim3-layout::horizontal-mixin)))
  (constantly :vertical))

(define-planted-defect sprawl.rows-keep-their-natural-size
    (:suite :clim3.properties.sprawl
     :method (clim3-ext:impose-child-layouts (clim3-layout::leaf)))
  (lambda (leaf)
    (call-original leaf)
    (let ((item (2-3-tree:item leaf)))
      (multiple-value-call #'clim3-ext:impose-size item (clim3:natural-size item)))))

(define-planted-defect borders.corners-are-left-out
    (:suite :clim3.properties.borders
     :method (clim3-ext:paint (clim3-gadgets:outline)))
  (lambda (zone)
    (clim3:with-area (1 0 (- (clim3:width zone) 2) (clim3:height zone))
      (call-original zone))))

(define-planted-defect borders.space-is-counted-once
    (:suite :clim3.properties.borders :function clim3-gadgets::add-space)
  (lambda (sprawl space)
    (call-original sprawl (floor space 2))))

(define-planted-defect borders.theme-is-not-noticed
    (:suite :clim3.properties.borders
     :method (clim3-ext:appearance (clim3-gadgets:outline)))
  (constantly nil))

(define-planted-defect tables.columns-have-the-average-width
    (:suite :clim3.properties.tables :function clim3-sprawl:combine-by-maximum)
  (lambda (sprawls)
    (clim3-sprawl:combine-in-parallel sprawls)))

(define-planted-defect tables.space-after-the-last-column
    (:suite :clim3.properties.tables :function clim3-layout::total-spacing)
  (lambda (spacing count)
    (* spacing count)))

(define-planted-defect tables.cells-are-not-checked
    (:suite :clim3.properties.tables :function clim3-ext:check-unconnected)
  (constantly nil))

(define-planted-defect follow.removal-moves-the-view
    (:suite :clim3.properties.follow :function clim3-demo:remove-oldest-row)
  (lambda (scroller)
    (let ((position (clim3:vpos (clim3-demo:rows-of scroller))))
      (call-original scroller)
      (setf (clim3-ext:vpos (clim3-demo:rows-of scroller)) position))))

(define-planted-defect follow.is-never-locked
    (:suite :clim3.properties.follow :function clim3-demo::move-rows-to)
  (lambda (scroller position)
    (call-original scroller position)
    (setf (clim3-demo::following-p scroller) t)))

(define-planted-defect wrap.last-line-is-not-extended
    (:suite :clim3.properties.follow :function clim3-demo:extend-lines)
  (lambda (port style lines string width)
    (append lines (clim3-demo:wrap-lines port style string width))))
