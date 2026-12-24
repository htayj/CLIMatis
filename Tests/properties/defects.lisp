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
     :method (clim3-ext:map-over-children-at-position (t t t t)))
  (lambda (function zone hpos vpos)
    (let ((children '()))
      (call-original (lambda (&rest arguments) (push arguments children))
                     zone hpos vpos)
      (loop for arguments in children do (apply function arguments)))))

(define-planted-defect pointer.outer-zone-hides-inner-zones
    (:suite :clim3.properties.pointer :function clim3-input::path-at-position)
  (lambda (zone hpos vpos)
    (if (clim3-input::visited-at-position-p zone hpos vpos)
        (values (list (list zone hpos vpos)) t)
        (call-original zone hpos vpos))))

(define-planted-defect pointer.every-zone-is-asked
    (:suite :clim3.properties.pointer :function clim3-framebuffer::offer-event)
  (lambda (entry zones event)
    (loop with acceptor = nil
          for zone in zones
          do (when (call-original entry (list zone) event)
               (setf acceptor (or acceptor zone)))
          finally (return acceptor))))

(define-planted-defect pointer.release-does-not-end-the-capture
    (:suite :clim3.properties.pointer :function clim3-framebuffer::finish-capture)
  (lambda (entry)
    (declare (ignore entry))
    nil))

(define-planted-defect pointer.exit-from-a-press-does-not-capture
    (:suite :clim3.properties.pointer :function clim3-framebuffer::offer-press)
  (lambda (entry zones event)
    (let ((zone (clim3-framebuffer::offer-event entry zones event)))
      (when zone
        (setf (clim3-framebuffer::capture entry)
              (make-instance 'clim3-framebuffer::capture :zone zone))
        t))))

(define-planted-defect pointer.exit-forgets-zones
    (:suite :clim3.properties.pointer :function clim3-framebuffer::leave-every-zone)
  (lambda (entry)
    (loop until (null (clim3-framebuffer::entered-zones entry))
          do (clim3:leave (pop (clim3-framebuffer::entered-zones entry))))))

(define-planted-defect pointer.leave-is-not-told
    (:suite :clim3.properties.pointer
     :function clim3-framebuffer:handle-pointer-leave)
  (lambda (entry)
    (declare (ignore entry))
    nil))

(define-planted-defect pointer.motion-in-window-coordinates
    (:suite :clim3.properties.pointer :function clim3-ext:root-zone)
  (lambda (zone)
    (values (call-original zone) 0 0)))

(define-planted-defect events.distance-is-ignored
    (:suite :clim3.properties.events :function clim3-clx-framebuffer::count-click)
  (lambda (counter window button time hpos vpos)
    (declare (ignore hpos vpos))
    (call-original counter window button time 0 0)))

(define-planted-defect sensitivity.outermost-zone-wins
    (:suite :clim3.properties.sensitivity :function clim3-ext:find-sensitive-zone)
  (lambda (zones)
    (call-original (reverse zones))))

(define-planted-defect sensitivity.is-remembered
    (:suite :clim3.properties.sensitivity
     :function clim3-framebuffer::refresh-highlight)
  (lambda (entry)
    (unless (and (clim3-framebuffer::highlighted-zone entry)
                 (member (clim3-framebuffer::highlighted-zone entry)
                         (clim3-framebuffer::entered-zones entry)))
      (call-original entry))))

(define-planted-defect focus.stays-on-a-removed-zone
    (:suite :clim3.properties.focus :function clim3-framebuffer::refresh-focus)
  (lambda (entry)
    (declare (ignore entry))
    nil))

(define-planted-defect focus.is-recorded-too-late
    (:suite :clim3.properties.focus :function clim3-framebuffer::set-focus)
  (lambda (entry zone)
    (let ((previous (clim3-framebuffer::focused-zone entry)))
      (unless (eq zone previous)
        (when previous (clim3:focus-lost previous))
        (when zone (clim3:focus-gained zone))
        (setf (clim3-framebuffer::focus-ancestors entry)
              (and zone (clim3-framebuffer::ancestors zone))
              (clim3-framebuffer::focused-zone entry) zone)))))

(define-planted-defect focus.ancestors-are-not-asked
    (:suite :clim3.properties.focus :function clim3-framebuffer::focus-path)
  (lambda (entry)
    (list (first (call-original entry)))))
