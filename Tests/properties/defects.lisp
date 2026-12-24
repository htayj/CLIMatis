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

(define-planted-defect command.arguments-are-not-asked-for
    (:suite :clim3.properties.command :function clim3-command::acquire-arguments)
  (lambda (required-types initial-arguments)
    (call-original (subseq required-types
                           0 (min (length required-types)
                                  (length initial-arguments)))
                   initial-arguments)))

(define-planted-defect command-table.keystrokes-are-not-inherited
    (:suite :clim3.properties.command-table
     :method (clim3:lookup-keystrokes (clim3-command::standard-command-table t)))
  (lambda (command-table sequence)
    (clim3-command::lookup-own-keystrokes command-table sequence)))

(define-planted-defect command-table.farthest-table-wins
    (:suite :clim3.properties.command-table
     :function clim3-command::compute-ancestors)
  (lambda (parents)
    (reverse (call-original parents))))

(define-planted-defect command-table.tables-are-visited-twice
    (:suite :clim3.properties.command-table
     :function clim3-command::compute-ancestors)
  (lambda (parents)
    (loop for parent in parents
          collect parent
          append (clim3-command::ancestors parent))))

(define-planted-defect command-table.conflicts-are-accepted
    (:suite :clim3.properties.command-table
     :function clim3-command::check-keystrokes)
  (constantly nil))

(define-planted-defect key-processor.prefix-is-not-cleared
    (:suite :clim3.properties.key-processor
     :function clim3-command::submit-command-keystroke)
  (lambda (key-processor keystroke)
    (let ((prefix (clim3-command::prefix key-processor)))
      (unwind-protect (call-original key-processor keystroke)
        (when (null (clim3-command::prefix key-processor))
          (setf (clim3-command::prefix key-processor) prefix))))))

(define-planted-defect key-processor.prefix-survives-other-actions
    (:suite :clim3.properties.key-processor
     :function clim3-command::pending-prefix)
  (lambda (key-processor)
    (clim3-command::prefix key-processor)))

(define-planted-defect key-processor.disabling-has-no-effect
    (:suite :clim3.properties.key-processor
     :method (clim3:command-enabled (t clim3:application)))
  (constantly t))

(define-planted-defect application.windows-stay-connected
    (:suite :clim3.properties.application
     :function clim3-application::close-windows)
  (constantly nil))

(define-planted-defect application.redisplay-is-repeated
    (:suite :clim3.properties.application
     :method (clim3:command-loop-iteration (t t)))
  (lambda (application view)
    (call-original application view)
    (clim3:redisplay-application application)))
