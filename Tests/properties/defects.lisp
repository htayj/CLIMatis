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

(define-planted-defect follow.gesture-never-ends
    (:suite :clim3.properties.follow :function clim3-demo::gesture-continues-p)
  (lambda (gesture time)
    (declare (ignore time))
    (not (null gesture))))

(define-planted-defect follow.gesture-chases-the-last-row
    (:suite :clim3.properties.follow :function clim3-demo::gesture-continues-p)
  (constantly nil))

(define-planted-defect text.x-offset-is-ignored
    (:suite :clim3.properties.text
     :method (clim3-fonts:glyph-x-offset (clim3-truetype:glyph-instance)))
  (lambda (glyph)
    (declare (ignore glyph))
    0))

(define-planted-defect text.zone-is-as-wide-as-the-advance
    (:suite :clim3.properties.text :function clim3-text::horizontal-extents)
  (lambda (port style chars)
    (values 0 (clim3:text-width port style chars))))

(define-planted-defect text.width-ends-with-the-ink
    (:suite :clim3.properties.text :function clim3-fonts:text-width)
  (lambda (font string)
    (nth-value 1 (clim3-fonts:text-ink-extents font string))))

(define-planted-defect text.width-ignores-kerning
    (:suite :clim3.properties.text :function clim3-fonts:text-width)
  (lambda (font string)
    (loop for char across string sum (clim3-fonts:glyph-advance font char))))

(define-planted-defect text.prefix-may-be-too-wide
    (:suite :clim3.properties.text :function clim3-fonts:text-prefix-length)
  (lambda (font string width)
    (min (length string) (1+ (call-original font string width)))))

(define-planted-defect text.relative-size-is-not-resolved
    (:suite :clim3.properties.text :function clim3-text-style::merge-sizes)
  (lambda (size default)
    (or size default)))

(define-planted-defect text.size-limit-changes-a-small-size
    (:suite :clim3.properties.text :function clim3-text-style::smaller-size)
  (lambda (size)
    (max clim3-text-style::*minimum-size*
         (/ size clim3-text-style::*size-factor*))))

(define-planted-defect text.face-order-is-significant
    (:suite :clim3.properties.text :function clim3-text-style::canonical-face)
  (lambda (face) face))

(define-planted-defect text.missing-family-has-no-font
    (:suite :clim3.properties.text :function clim3-fonts::candidate-families)
  (lambda (family)
    (if (stringp family)
        (list (first (call-original family)))
        (call-original family))))

(define-planted-defect edit.kills-are-not-joined
    (:suite :clim3.properties.edit :function clim3-edit:kill-word)
  (lambda (buffer &optional (count 1))
    (setf (clim3-edit::command-kind buffer) nil)
    (call-original buffer count)))

(define-planted-defect edit.goal-column-is-forgotten
    (:suite :clim3.properties.edit :function clim3-edit::move-by-lines)
  (lambda (buffer count)
    (setf (clim3-edit::previous-command-kind buffer) nil)
    (call-original buffer count)))

(define-planted-defect edit.only-the-last-change-is-reported
    (:suite :clim3.properties.edit :function clim3-edit::note-change)
  (lambda (buffer start end count)
    (setf (clim3-edit::changes buffer) nil)
    (call-original buffer start end count)))

(define-planted-defect edit.every-mark-is-right-sticky
    (:suite :clim3.properties.edit
     :method (clim3-edit::sticky (clim3-edit:mark)))
  (lambda (mark)
    (declare (ignore mark))
    :right))

(define-planted-defect transcript.changed-line-looks-the-same
    (:suite :clim3.properties.transcript
     :method (clim3-ext:appearance (clim3-text:line)))
  (lambda (line)
    (declare (ignore line))
    nil))

(define-planted-defect transcript.arrangement-is-stale
    (:suite :clim3.properties.transcript :function clim3-text::arrangement)
  (let ((arrangements (make-hash-table :test #'eq :weakness :key)))
    (lambda (line)
      (or (gethash line arrangements)
          (setf (gethash line arrangements) (call-original line))))))

(define-planted-defect transcript.zones-hang-from-the-top
    (:suite :clim3.properties.transcript
     :method (clim3-ext:baseline (clim3:zone)))
  (lambda (zone)
    (declare (ignore zone))
    0))

(define-planted-defect transcript.newline-does-not-keep-empty-lines
    (:suite :clim3.properties.transcript
     :method (clim3-ext:end-line (clim3:transcript)))
  (lambda (transcript)
    (setf (clim3-text::open-line transcript) nil)))

(define-planted-defect transcript.column-is-only-zero-or-one
    (:suite :clim3.properties.transcript
     :method (clim3-ext:sink-column (clim3:transcript)))
  (lambda (transcript)
    (if (plusp (call-original transcript)) 1 0)))
