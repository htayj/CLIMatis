(cl:in-package #:clim3-properties)

;;; Mutants of the backend. Each must be caught by a pinned case in
;;; regressions.lisp; see scripts/properties --planted.

(define-planted-defect bidi.brackets-are-ordinary-neutrals
    (:suite :clim3.properties.bidi :function clim3-bidi::resolve-brackets)
  (lambda (string classes indices types embedding sos)
    (declare (ignore string classes indices types embedding sos))
    nil))

(define-planted-defect bidi.every-gap-has-only-one-edge
    (:suite :clim3.properties.bidi :function clim3-text::visual-gap)
  (lambda (line index trailing-p)
    (declare (ignore trailing-p))
    (call-original line index nil)))

(define-planted-defect mailbox.never-coalesces
    (:suite :clim3.properties.mailbox :function clim3-port::replaces-p)
  (lambda (new old)
    (declare (ignore new old))
    nil))

(define-planted-defect mailbox.coalesces-across-windows
    (:suite :clim3.properties.mailbox :function clim3-port::last-input-cell)
  (lambda (mailbox window)
    (declare (ignore window))
    (cdr (first (clim3-port::mailbox-last-inputs mailbox)))))

(define-planted-defect mailbox.coalesces-every-kind
    (:suite :clim3.properties.mailbox :function clim3-port::replaces-p)
  (lambda (new old)
    (and (eq (first new) (first old))
         (eq (second new) (second old)))))

(define-planted-defect mailbox.input-overtakes-functions
    (:suite :clim3.properties.mailbox :function clim3-port:mailbox-push)
  (lambda (mailbox event &key token)
    (let ((cell (clim3-port::last-input-cell mailbox (second event))))
      (if (and cell
               (clim3-port::input-p event)
               (clim3-port::replaces-p event (car (first cell))))
          (setf (car (first cell)) event)
          (call-original mailbox event :token token)))))

(define-planted-defect mailbox.functions-prevent-coalescing
    (:suite :clim3.properties.mailbox :function clim3-port:mailbox-push)
  (lambda (mailbox event &key token)
    (when (eq (first event) :call)
      (setf (clim3-port::mailbox-last-inputs mailbox) '()))
    (call-original mailbox event :token token)))

(define-planted-defect calls.exit-loses-a-function
    (:suite :clim3.properties.calls :function clim3-framebuffer::dispatch-event)
  (lambda (port event)
    (let ((next (clim3-port:mailbox-pop (clim3-ext:event-queue port))))
      (call-original port event)
      (when next
        (call-original port next)))))

(define-planted-defect calls.batches-never-end
    (:suite :clim3.properties.calls :function clim3:process-events)
  (lambda (port &rest arguments)
    (let ((clim3-framebuffer::*batch-seconds* 1000))
      (apply #'call-original port arguments))))

(define-planted-defect keys.shift-is-lost
    (:suite :clim3.properties.keys :function clim3-sdl:modifier-names)
  (lambda (modifiers)
    (remove :shift (call-original modifiers))))

(define-planted-defect backends.dead-key-inserts-a-character
    (:suite :clim3.properties.backends :function clim3-clx-framebuffer::decode-keysym)
  (lambda (keysym)
    (if (= keysym #xfe51) (code-char keysym) (call-original keysym))))

(define-planted-defect backends.a-memory-fault-is-only-noted
    (:suite :clim3.properties.backends :function clim3-sdl::note-error)
  (lambda (driver condition)
    (declare (ignore condition))
    (incf (clim3-sdl::driver-error-count driver))))

(define-planted-defect backends.every-update-opens-the-window-again
    (:suite :clim3.properties.backends :function clim3-framebuffer::reopen-entry)
  (lambda (entry)
    (let ((opened-p nil))
      (unwind-protect (progn (call-original entry)
                             (setf opened-p t))
        (unless opened-p
          (setf (clim3-framebuffer::gone-p entry) t))))))

(define-planted-defect backends.cleanup-forms-do-not-know-of-a-fault
    (:suite :clim3.properties.backends :function clim3-sdl::note-fault)
  (constantly nil))

(define-planted-defect backends.only-a-first-window-is-closed
    (:suite :clim3.properties.backends :function clim3-sdl::close-abandoned-window)
  (lambda (entry)
    (when (null (clim3-sdl::native entry))
      (call-original entry))))

(define-planted-defect backends.window-of-the-same-identity-will-do
    (:suite :clim3.properties.backends :function clim3-sdl::current-window-p)
  (lambda (driver native)
    (and (clim3-sdl::native-window-alive-p native)
         (gethash (clim3-sdl::native-window-id native)
                  (clim3-sdl::driver-windows driver))
         t)))

(define-planted-defect backends.reopened-window-keeps-the-input
    (:suite :clim3.properties.backends :function clim3-framebuffer::forget-input)
  (constantly nil))

(define-planted-defect backends.paste-asks-twice
    (:suite :clim3.properties.backends :function clim3-gadgets::text-to-paste)
  (lambda (control)
    (clim3:clipboard (clim3-ext:client control))
    (call-original control)))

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

(define-planted-defect marks.nobody-compares
    (:suite :clim3.properties.marks
     :function clim3-framebuffer::visible-hierarchy-unchanged-p)
  (lambda (&rest arguments)
    (declare (ignore arguments))
    t))

(define-planted-defect marks.marks-are-never-seen
    (:suite :clim3.properties.marks :function clim3-zone::changed-p)
  (constantly nil))

(define-planted-defect marks.no-zone-is-asked
    (:suite :clim3.properties.marks :function clim3-framebuffer::ask-zones)
  (constantly t))

(define-planted-defect marks.the-environment-does-not-count
    (:suite :clim3.properties.marks
     :method (clim3-framebuffer::environment (clim3-framebuffer::zone-entry)))
  (lambda (entry)
    (declare (ignore entry))
    (clim3-zone::display-environment)))

(define-planted-defect render.always-presents
    (:suite :clim3.properties.render :function clim3-framebuffer::update-entry-once)
  (lambda (entry force)
    (declare (ignore force))
    (call-original entry t)))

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
              (make-instance 'clim3-framebuffer::capture
                             :zone zone :client zone))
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

(define-planted-defect pointer.a-path-is-kept-after-a-mark
    (:suite :clim3.properties.pointer :function clim3-framebuffer::found-path)
  (lambda (finder)
    (if (null (clim3-framebuffer::finder-marks finder))
        (call-original finder)
        (clim3-framebuffer::finder-path finder))))

(define-planted-defect pointer.a-path-is-kept-after-telling-a-zone
    (:suite :clim3.properties.pointer :function clim3-framebuffer::forget-path)
  (constantly nil))

(define-planted-defect limits.motion-leaves-out-a-flowing-value
    (:suite :clim3.properties.limits :function clim3-text::motion-text)
  (lambda (row)
    (if (and (typep row 'clim3:paragraph)
             (some #'clim3-text::inline-line-p (clim3-text::items row)))
        (clim3-text:line-string row)
        (call-original row))))

(define-planted-defect limits.a-key-reads-the-whole-row
    (:suite :clim3.properties.limits :function clim3-text::motion-text)
  (constantly nil))

(define-planted-defect limits.removed-children-keep-their-parent
    (:suite :clim3.properties.limits :function clim3-zone::release-removed-children)
  (constantly nil))

(define-planted-defect limits.only-one-neighbor-is-remembered
    (:suite :clim3.properties.limits :function clim3-edit::neighboring-expressions)
  (lambda (whole index backward-p)
    (let ((parts (call-original whole index backward-p)))
      (when parts (list (first parts))))))

(define-planted-defect limits.case-is-changed-one-character-at-a-time
    (:suite :clim3.properties.limits :function clim3-edit::change-unmarked-words)
  #'clim3-edit::change-marked-words)

(define-planted-defect limits.a-path-is-searched-for-each-time
    (:suite :clim3.properties.limits :function clim3-framebuffer::found-path)
  (lambda (finder)
    (clim3-framebuffer::forget-path finder)
    (call-original finder)))

(define-planted-defect drawing.holes-are-filled
    (:suite :clim3.properties.drawing :function clim3-rendering:map-coverage)
  (lambda (function outline left top right bottom &key rule)
    (declare (ignore rule))
    (call-original function outline left top right bottom :rule :nonzero)))

(define-planted-defect drawing.crossings-are-not-seen
    (:suite :clim3.properties.drawing :function clim3-rendering::add-polygon)
  (lambda (outline points)
    (call-original outline (sort (copy-list points) #'< :key #'cdr))))

(define-planted-defect color.a-pixel-fills-the-clip
    (:suite :clim3.properties.color :function clim3:paint-pixel)
  (lambda (ink &rest components)
    (if components
        (apply #'call-original ink components)
        (clim3:paint-rectangle ink))))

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

(define-planted-defect color.contrasting-colors-start-again
    (:suite :clim3.properties.color :function clim3:contrasting-colors)
  (lambda (count)
    (loop with colors = (call-original 7)
          for i from 0 below count
          collect (nth (mod i 7) colors))))

(define-planted-defect tiles.copies-stay-where-the-window-is
    (:suite :clim3.properties.tiles
     :method (clim3-ext:call-with-zone (clim3-port:clipping-port t t)))
  (lambda (port thunk zone)
    (let ((hpos clim3-framebuffer::*zone-hpos*)
          (vpos clim3-framebuffer::*zone-vpos*))
      (call-original port
                     (lambda ()
                       (let ((clim3-framebuffer::*zone-hpos* hpos)
                             (clim3-framebuffer::*zone-vpos* vpos))
                         (funcall thunk)))
                     zone))))

(define-planted-defect tiles.position-is-ignored
    (:suite :clim3.properties.tiles :function clim3:tile)
  (lambda (pixels &rest arguments)
    (declare (ignore arguments))
    (call-original pixels)))

(define-planted-defect image-files.any-size-is-accepted
    (:suite :clim3.properties.image-files :function clim3-image-files:check-size)
  (lambda (width height)
    ;; Even a planted defect must not use all of the memory.
    (when (> (* width height) 1000000)
      (call-original width height))))

(define-planted-defect image-files.first-row-has-no-filter
    (:suite :clim3.properties.image-files :function clim3-image-files::remove-filter)
  (lambda (filter row above pixel-size)
    (unless (every #'zerop above)
      (call-original filter row above pixel-size))))

(define-planted-defect pixels.everything-is-opaque
    (:suite :clim3.properties.pixels :function clim3-framebuffer::solve-opacity)
  (lambda (on-black on-white)
    (declare (ignore on-white))
    (logior #xff000000 on-black)))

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

(define-planted-defect regions.difference-is-backwards
    (:suite :clim3.properties.regions :function clim3:region-difference)
  (lambda (a b) (call-original b a)))

(define-planted-defect regions.crossing-does-not-end-a-band
    (:suite :clim3.properties.regions :function clim3-rendering::next-band-bottom)
  (lambda (edges next)
    (let ((bottom (reduce #'min edges :key #'clim3-rendering::region-edge-bottom)))
      (if next (min bottom (clim3-rendering::region-edge-top next)) bottom))))

(define-planted-defect regions.pointer-is-at-the-corner
    (:suite :clim3.properties.regions :function clim3:region-hit-test)
  (lambda (region &optional (left 0) (top 0))
    (lambda (x y) (clim3:region-contains-p region (+ x left) (+ y top)))))

(define-planted-defect transformation.composed-in-the-wrong-order
    (:suite :clim3.properties.transformation :function clim3:compose)
  (lambda (&rest transformations)
    (apply #'call-original (reverse transformations))))

(define-planted-defect figures.bounds-without-the-stroke
    (:suite :clim3.properties.figures :function clim3-graphics::ink-bounds)
  (lambda (path filled-p line-style)
    (declare (ignore filled-p))
    (call-original path t line-style)))

(define-planted-defect pdf.a-small-dot-is-an-octagon
    (:suite :clim3.properties.pdf :function clim3-truetype::add-contour)
  (lambda (outline contour factor)
    (let ((clim3-truetype::*largest-distance* 0.1d0))
      (call-original outline contour factor))))

(define-planted-defect pdf.tiles-stay-at-the-corner-of-the-page
    (:suite :clim3.properties.pdf :function clim3-pdf::pattern-matrix)
  (lambda (port tile element-size)
    (let ((clim3-port:*zone-hpos* 0)
          (clim3-port:*zone-vpos* 0))
      (call-original port tile element-size))))

(define-planted-defect pdf.glyphs-have-the-widths-of-the-font
    (:suite :clim3.properties.pdf :function clim3-pdf::glyph-runs)
  (lambda (port instance text)
    (let ((runs (call-original port instance text)))
      (dolist (run runs runs)
        (setf (clim3-pdf::run-elements run)
              (remove #\< (clim3-pdf::run-elements run)
                      :key (lambda (element) (char element 0)) :test-not #'char=))))))

(define-planted-defect placement.positions-are-rounded-down
    (:suite :clim3.properties.placement :function clim3-text::aligned-position)
  (lambda (coordinate offset)
    (values (floor (- coordinate offset)))))

(define-planted-defect image-files.the-jpeg-decoder-is-trusted
    (:suite :clim3.properties.image-files
     :function clim3-image-files::jpeg-decoder-checked-p)
  (lambda () t))

(define-planted-defect stroke.bands-are-not-limited
    (:suite :clim3.properties.stroke :function clim3-rendering:map-coverage)
  (lambda (&rest arguments)
    (let ((clim3-rendering::*maximum-bands* 20000))
      (apply #'call-original arguments))))

;;; Only strips are moved. A band is exact.
(define-planted-defect stroke.strips-are-those-below
    (:suite :clim3.properties.stroke :function clim3-rendering:map-coverage)
  (lambda (function outline &rest arguments)
    (if (plusp clim3-rendering::*maximum-bands*)
        (apply #'call-original function outline arguments)
        (let ((moved (clim3-rendering::make-outline)))
          (clim3-rendering::map-edges
           (lambda (x1 y1 x2 y2 sign)
             (if (plusp sign)
                 (clim3-rendering::add-edge moved x1 (- y1 1/128) x2 (- y2 1/128))
                 (clim3-rendering::add-edge moved x2 (- y2 1/128) x1 (- y1 1/128))))
           outline)
          (apply #'call-original function moved arguments)))))

(define-planted-defect stroke.short-dashes-are-not-replaced
    (:suite :clim3.properties.stroke :function clim3-rendering:visible-line-style)
  (lambda (line-style)
    line-style))

(define-planted-defect stroke.curves-move-only-with-the-line-before
    (:suite :clim3.properties.stroke :function clim3-rendering::linear-shift)
  (lambda (position1 distance1 position2 distance2)
    (declare (ignore position1 position2 distance2))
    (constantly distance1)))

(define-planted-defect events.distance-is-ignored
    (:suite :clim3.properties.events :function clim3-clx-framebuffer::count-click)
  (lambda (counter window button time hpos vpos)
    (declare (ignore hpos vpos))
    (call-original counter window button time 0 0)))

(define-planted-defect sensitivity.outermost-zone-wins
    (:suite :clim3.properties.sensitivity :function clim3-ext:find-sensitive-zone)
  (lambda (zones &rest arguments)
    (apply #'call-original (reverse zones) arguments)))

(define-planted-defect sensitivity.is-remembered
    (:suite :clim3.properties.sensitivity
     :function clim3-framebuffer::refresh-highlight)
  (lambda (entry finder)
    (unless (and (clim3-framebuffer::highlighted-zone entry)
                 (member (clim3-framebuffer::highlighted-zone entry)
                         (clim3-framebuffer::entered-zones entry)))
      (call-original entry finder))))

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

(define-planted-defect tables.printed-cells-never-wrap
    (:suite :clim3.properties.tables :function clim3-text::collect-cell)
  (lambda (stream kind thunk wrap)
    (declare (ignore wrap))
    (call-original stream kind thunk nil)))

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

(define-planted-defect sprawl.contradictions-are-averaged
    (:suite :clim3.properties.sprawl :function clim3-sprawl:combine-in-parallel)
  (lambda (sprawls)
    (let* ((maxima (remove nil (mapcar #'clim3-sprawl:max-size sprawls)))
           (min (reduce #'max sprawls :key #'clim3-sprawl:min-size
                                      :initial-value 0))
           (max (and maxima (reduce #'min maxima))))
      (if (and max (< max min))
          (let ((size (round (+ min max) 2)))
            (clim3-sprawl:sprawl size size size))
          (call-original sprawls)))))

(define-planted-defect wrapping.width-computes-both-dimensions
    (:suite :clim3.properties.wrapping :function clim3:natural-width)
  (lambda (zone)
    (clim3-ext:ensure-vsprawl-valid zone)
    (call-original zone)))

(define-planted-defect wrapping.widths-of-neighbors-are-forgotten
    (:suite :clim3.properties.wrapping
     :method ((setf clim3:hsprawl) :after (t clim3-ext:sprawls-mixin)))
  (constantly nil))

(define-planted-defect wrapping.old-heights-are-used
    (:suite :clim3.properties.wrapping :function clim3-layout::vsprawls-for-width)
  (lambda (children width)
    (declare (ignore width))
    (mapc #'clim3-ext:ensure-vsprawl-valid children)
    (mapcar #'clim3:vsprawl children)))

(define-planted-defect wrapping.the-height-of-a-column-is-for-all-of-the-width
    (:suite :clim3.properties.wrapping
     :method (clim3-ext:compute-vsprawl-for-width (clim3-application::edge-column t)))
  (lambda (zone width)
    (clim3-ext:vsprawl-for-width (clim3:child zone) width)))

(define-planted-defect wrapping.missing-method-is-ignored
    (:suite :clim3.properties.wrapping
     :method (clim3-ext:compute-vsprawl-for-width (t t)))
  (lambda (zone width)
    (declare (ignore width))
    (clim3-ext:compute-vsprawl zone)))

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

(define-planted-defect follow.resizing-moves-the-view-each-time
    (:suite :clim3.properties.follow :function clim3-demo::change-row-width)
  (lambda (scroller width)
    (setf (clim3-demo::anchor scroller) nil)
    (call-original scroller width)))

(define-planted-defect command.arguments-are-not-asked-for
    (:suite :clim3.properties.command :function clim3-command::acquire-arguments)
  (lambda (command-name required-types initial-arguments)
    (call-original command-name
                   (subseq required-types
                           0 (min (length required-types)
                                  (length initial-arguments)))
                   initial-arguments)))

(define-planted-defect command-table.every-active-command-can-be-typed
    (:suite :clim3.properties.command-table
     :function clim3-command::readable-command-p)
  #'clim3:active-command-p)

(define-planted-defect command-table.a-secret-is-no-longer-recognized
    (:suite :clim3.properties.command-table
     :function clim3-command::read-supplied-text)
  #'clim3-presentation::read-contents)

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

(define-planted-defect application.another-exit-interrupts-cleanup
    (:suite :clim3.properties.application
     :function clim3-application::close-windows)
  (lambda (application)
    (loop while (clim3-application::windows application)
          do (clim3:disconnect (pop (clim3-application::windows application))
                               (clim3:port application)))))

(define-planted-defect application.windows-stay-connected
    (:suite :clim3.properties.application
     :function clim3-application::close-windows)
  (constantly nil))

(define-planted-defect application.a-rejected-window-is-kept
    (:suite :clim3.properties.application :function clim3:open-window)
  (lambda (application zone)
    (when (and (typep zone 'clim3:window)
               (eq (clim3-ext:parent zone) (clim3:port application))
               (not (member zone (clim3-application::windows application))))
      (push zone (clim3-application::windows application)))
    (call-original application zone)))

(define-planted-defect application.a-close-is-for-any-opening
    (:suite :clim3.properties.application
     :function clim3-application::request-close-later)
  (lambda (application window)
    (clim3:call-in-application
     application
     (lambda ()
       (when (member window (clim3-application::windows application))
         (clim3:window-close-requested application window))))
    (invoke-restart 'continue)))

(define-planted-defect application.the-answer-closes-a-new-opening
    (:suite :clim3.properties.application
     :method (clim3:window-close-requested (t t)))
  #'clim3:close-window)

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
     :method (clim3-ext:appearance (clim3-text::row)))
  (lambda (row)
    (declare (ignore row))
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

(define-planted-defect transcript.a-collected-line-is-a-transcript
    (:suite :clim3.properties.transcript :function clim3-text::collected-zone)
  (lambda (collector)
    (clim3-text::ensure-transcript collector)))

(define-planted-defect transcript.moved-zones-keep-their-parent
    (:suite :clim3.properties.transcript :function clim3-text::move-items)
  (lambda (from to)
    (let ((zones (clim3:children from)))
      (call-original from to)
      (dolist (zone zones)
        (setf (clim3-ext:parent zone) nil)
        (setf (clim3-ext:parent zone) from)))))

(define-planted-defect transcript.a-block-is-appended-to-the-open-line
    (:suite :clim3.properties.transcript
     :method (clim3-ext:append-block (clim3:transcript t)))
  (lambda (transcript zone)
    (clim3-ext:append-zone transcript zone)
    (clim3-ext:end-line transcript)))

(define-planted-defect transcript.the-sink-is-not-restored
    (:suite :clim3.properties.transcript :function clim3-text::call-with-sink)
  (lambda (stream sink thunk)
    (let ((old-sink (clim3-text::sink stream)))
      (setf (clim3-text::sink stream) sink)
      (multiple-value-prog1 (funcall thunk)
        (setf (clim3-text::sink stream) old-sink)))))

(define-planted-defect transcript.a-cleared-block-can-not-be-used-again
    (:suite :clim3.properties.transcript :function clim3-text::release-output)
  (lambda (child)
    (when (typep child 'clim3-text::row)
      (call-original child))))

(define-planted-defect transcript.margins-are-not-restored
    (:suite :clim3.properties.transcript :function clim3-text::call-with-line-format)
  (lambda (stream format thunk)
    (let ((old-format (clim3-text::line-format stream)))
      (setf (clim3-text::line-format stream) format)
      (multiple-value-prog1 (funcall thunk)
        (setf (clim3-text::line-format stream) old-format)))))

(define-planted-defect transcript.margins-stay-in-a-collector
    (:suite :clim3.properties.transcript :function clim3-text::call-with-sink)
  (lambda (stream sink thunk)
    (let ((format (clim3-text::line-format stream)))
      (call-original stream sink
                     (lambda ()
                       (clim3-text::call-with-line-format stream format thunk))))))

(define-planted-defect select-text.a-wildcard-steals-the-mark
    (:suite :clim3.properties.select-text :function clim3-input::reserved-press-p)
  (constantly nil))

(define-planted-defect select-text.update-forgets-the-mark
    (:suite :clim3.properties.select-text :function clim3-text::output-place-current-p)
  (constantly nil))

(define-planted-defect select-text.marking-takes-the-keyboard
    (:suite :clim3.properties.select-text :function clim3-gadgets::keep-input-focus-p)
  (lambda (surface) (declare (ignore surface)) nil))

(define-planted-defect select-text.ignore-driver-faults
    (:suite :clim3.properties.select-text :function clim3-gadgets::transfer-output)
  (lambda (surface selection limit)
    (ignore-errors (call-original surface selection limit))))

(define-planted-defect select-text.overwrite-the-clipboard
    (:suite :clim3.properties.select-text :function clim3-gadgets::publish-output-selection)
  (lambda (surface) (clim3:copy-output-selection surface)))

(define-planted-defect select-text.publish-a-prefix
    (:suite :clim3.properties.select-text :function clim3-gadgets::output-snapshot)
  (lambda (surface limit)
    (let ((text (call-original surface nil)))
      (if (and limit (> (length text) limit)) (subseq text 0 limit) text))))

(define-planted-defect select-text.lose-fractional-pixels
    (:suite :clim3.properties.select-text :function clim3-gadgets::output-scroll-amount)
  (lambda (distance line size seconds fraction)
    (declare (ignore fraction))
    (values (call-original distance line size seconds 0) 0)))

(define-planted-defect select-text.scroll-only-on-motion
    (:suite :clim3.properties.select-text :function clim3-gadgets::scroll-output-axis)
  (lambda (surface axis distance move-p)
    (declare (ignore move-p))
    (call-original surface axis distance nil)))

(define-planted-defect select-text.clear-keeps-the-old-range
    (:suite :clim3.properties.select-text :function clim3-gadgets::invalidate-output-places)
  (constantly nil))

(define-planted-defect select-text.cannot-move-to-another-row
    (:suite :clim3.properties.select-text :function clim3-text::adjacent-output-row)
  (constantly nil))

(define-planted-defect select-text.walk-the-background
    (:suite :clim3.properties.select-text
     :method (clim3-ext:output-content (clim3-presentation::presented-block)))
  (lambda (zone) (clim3-presentation::background zone)))

(define-planted-defect select-text.print-the-gem
    (:suite :clim3.properties.select-text
     :method (clim3-ext:output-content (clim3-text::row)))
  (lambda (zone)
    (if (typep zone 'clim3-ext:presented-line)
        (clim3:paragraph (princ-to-string (clim3:gem zone)))
        (call-original zone))))

(define-planted-defect select-text.the-midpoint-belongs-to-the-left
    (:suite :clim3.properties.select-text :function clim3-text::output-on-right-p)
  (lambda (x left right) (> (* 2 x) (+ left right))))

(define-planted-defect select-text.the-border-belongs-to-the-row-above
    (:suite :clim3.properties.select-text :function clim3-text::output-row-at)
  (lambda (output y) (call-original output (max 0 (- y 1/2)))))

(define-planted-defect select-text.the-last-newline-is-lost
    (:suite :clim3.properties.select-text :function clim3-text::closed-output-row-p)
  (lambda (output row)
    (and (call-original output row)
         (< (clim3:zone-index row) (1- (clim3:zone-count output))))))

(define-planted-defect select-text.columns-are-places
    (:suite :clim3.properties.select-text :function clim3-text::row-end-index)
  (lambda (row)
    (if (typep row 'clim3-text::row)
        (clim3-text::column row)
        (call-original row))))

(define-planted-defect text-streams.only-the-left-margin-counts-for-the-size
    (:suite :clim3.properties.text-streams :function clim3-text::margins)
  (lambda (format)
    (clim3-text::left-margin format)))

(define-planted-defect text-streams.a-block-ignores-the-right-margin
    (:suite :clim3.properties.text-streams :function clim3-text::space-between-margins)
  (lambda (zone width)
    (max 0 (- width (clim3-text::left zone)))))

(define-planted-defect text-streams.other-margins-are-not-noticed
    (:suite :clim3.properties.text-streams :function clim3-text::same-line-format-p)
  (constantly t))

(define-planted-defect transcript.margins-forget-the-filling
    (:suite :clim3.properties.transcript :function clim3-ext:call-with-margins)
  (lambda (stream left right thunk)
    (let ((format (clim3-text::line-format stream)))
      (clim3-text::call-with-line-format
       stream
       (clim3-ext:make-line-format :left (+ left (clim3-text::left-margin format))
                                   :right (+ right (clim3-text::right-margin format)))
       thunk))))

(define-planted-defect text-streams.filled-output-is-as-wide-as-the-window
    (:suite :clim3.properties.text-streams :function clim3-text::text-width)
  (lambda (paragraph width)
    (let ((space (max 0 (- width (clim3-text::margins (clim3-text::line-format paragraph))))))
      (values space space))))

(define-planted-defect text-streams.a-wide-word-widens-all-lines
    (:suite :clim3.properties.text-streams :function clim3-text::text-width)
  (lambda (paragraph width)
    (multiple-value-bind (width space) (call-original paragraph width)
      (values (min space (max width (clim3-text::words-widest
                                     (clim3-text::paragraph-words paragraph))))
              space))))

(define-planted-defect text-streams.the-view-moves-when-lines-are-deleted
    (:suite :clim3.properties.text-streams :function clim3-layout::keep-view)
  (constantly 0))

(define-planted-defect text-streams.a-view-at-the-end-is-moved-back
    (:suite :clim3.properties.text-streams :function clim3-layout::move-view-back)
  (lambda (zone scrollee top height remainder)
    (declare (ignore zone remainder))
    (let ((position (- (clim3:vpos scrollee))))
      (setf (clim3:vpos scrollee)
            (- (floor (- position (max 0 (min height (- position top))))))))
    0))

(define-planted-defect text-streams.a-stop-is-the-end-of-the-character-before
    (:suite :clim3.properties.text-streams :function clim3-text::places-in-line)
  (lambda (paragraph line)
    (let ((places (call-original paragraph line))
          (rights (nth-value 1 (clim3-text::character-edges
                                paragraph (clim3-text::line-start line)
                                (clim3-text::line-end line) nil))))
      (replace places rights :start1 1))))

(define-planted-defect text-streams.a-stop-does-not-begin-a-line
    (:suite :clim3.properties.text-streams
     :method (clim3-ext:sink-start-line-p (clim3:transcript)))
  (lambda (transcript)
    (zerop (clim3-ext:sink-column transcript))))

(define-planted-defect transcript.a-stop-is-a-character
    (:suite :clim3.properties.transcript :function clim3-text::append-stop)
  (lambda (row stop)
    (incf (clim3-text::column row))
    (call-original row stop)))

(define-planted-defect transcript.a-moved-stop-is-lost
    (:suite :clim3.properties.transcript :function clim3-text::move-items)
  (lambda (from to)
    (call-original from to)
    (setf (slot-value to 'clim3-text::%items)
          (delete-if #'integerp (clim3-text::items to)))))

(define-planted-defect text-streams.a-stop-moves-text-back
    (:suite :clim3.properties.text-streams :function clim3-text::compute-arrangement)
  (lambda (line)
    (let ((arrangement (call-original line)))
      (setf (slot-value arrangement 'clim3-text::%positions)
            (loop with stop = nil
                  for item across (clim3-text::items line)
                  for position in (clim3-text::positions arrangement)
                  collect (if stop (min position stop) position)
                  do (setf stop (if (integerp item)
                                    (+ item (clim3-text::left-margin
                                             (clim3-text::line-format line)))
                                    nil))))
      arrangement)))

(define-planted-defect text-streams.a-stop-forgets-the-overhang
    (:suite :clim3.properties.text-streams :function clim3-text::part-ink-left)
  (lambda (paragraph item from to pen)
    (declare (ignore paragraph item from to))
    pen))

(define-planted-defect text-streams.a-stop-has-no-width-after-a-break
    (:suite :clim3.properties.text-streams :function clim3-text::after-newline-p)
  (constantly t))

(define-planted-defect text-streams.a-highlight-is-not-noted
    (:suite :clim3.properties.text-streams
     :method (clim3:unhighlight (clim3-ext:presented-line)))
  (lambda (zone)
    (setf (clim3-presentation::highlighted-p zone) nil)))

(define-planted-defect text-streams.a-highlight-does-not-change-the-look
    (:suite :clim3.properties.text-streams
     :method (clim3-ext:appearance (clim3-ext:presented-line)))
  (lambda (zone)
    (rest (call-original zone))))

(define-planted-defect text-streams.a-highlight-changes-the-size
    (:suite :clim3.properties.text-streams
     :method (clim3:highlight (clim3-ext:presented-line)))
  (lambda (zone)
    (call-original zone)
    (setf (clim3:hsprawl zone) nil)))

(define-planted-defect text-streams.a-presentation-has-the-wrong-object
    (:suite :clim3.properties.text-streams
     :function clim3-ext:call-with-output-as-presentation)
  (lambda (stream object type thunk &key wrap)
    (declare (ignore type))
    (let ((object (list object)))
      (call-original stream object (clim3:ptype-of object) thunk :wrap wrap))))

(define-planted-defect text-streams.a-highlight-asks-for-a-layout
    (:suite :clim3.properties.text-streams :function clim3-zone::mark-look-changed)
  (lambda (zone)
    (clim3-ext:note-changed zone)))

(define-planted-defect text-streams.rows-with-presentations-are-asked
    (:suite :clim3.properties.text-streams :function clim3-text::baseline-noted-p)
  (constantly nil))

(define-planted-defect transcript.a-presentation-is-one-character
    (:suite :clim3.properties.transcript
     :method (clim3-text::columns-of (clim3-ext:presented-line)))
  (constantly 1))

(define-planted-defect text-streams.zones-stay-in-a-deleted-presentation
    (:suite :clim3.properties.text-streams :function clim3-text::remove-zones)
  (constantly nil))

(define-planted-defect text-streams.the-layer-of-a-drag-is-looked-for-again
    (:suite :clim3.properties.text-streams
     :function clim3-presentation::drag-container)
  (lambda (drag)
    (or (clim3-presentation::enclosing-layer (clim3-presentation::source drag))
        (clim3:child (clim3-presentation::root drag)))))

(define-planted-defect text-streams.any-sprawl-is-forgotten
    (:suite :clim3.properties.text-streams :function clim3-text::forget-dimensions)
  (lambda (row)
    (clim3-text::invalidate-row row)))

(define-planted-defect text-streams.a-typeout-has-no-margins
    (:suite :clim3.properties.text-streams
     :function clim3-application::output-transcript)
  (lambda (sink)
    (let ((transcript (call-original sink)))
      (setf (clim3-ext:sink-line-format transcript) nil)
      transcript)))

(define-planted-defect text-streams.a-stop-does-not-begin-a-line-of-a-typeout
    (:suite :clim3.properties.text-streams
     :method (clim3-ext:sink-start-line-p (clim3-application::typeout-sink)))
  (lambda (sink)
    (zerop (clim3-ext:sink-column sink))))

(define-planted-defect text-streams.zones-stay-in-a-hidden-typeout
    (:suite :clim3.properties.text-streams :function clim3-application::hide-typeout)
  (lambda (typeout)
    (clim3-gadgets:hide-edge-zone typeout)))

(define-planted-defect graphs.a-long-plan-is-always-different
    (:suite :clim3.properties.graphs
     :method (clim3-ext:same-value-p (clim3-graphics::plan clim3-graphics::plan)))
  (constantly nil))

(define-planted-defect graphs.numbers-share-a-place-in-a-set
    (:suite :clim3.properties.graphs :function clim3-graphics::set-member-p)
  (lambda (integer set)
    (call-original (ash integer -1) set)))

(define-planted-defect graphs.each-layout-has-new-edges
    (:suite :clim3.properties.graphs
     :method (clim3-ext:impose-child-layouts (clim3:graph)))
  (lambda (graph)
    (call-original graph)
    (setf (clim3-graphics::edges graph) (copy-seq (clim3-graphics::edges graph)))))

(define-planted-defect graphs.a-generation-is-a-level
    (:suite :clim3.properties.graphs :function clim3-graphics::arrange-nodes)
  (lambda (nodes)
    (loop for node across nodes
          do (setf (clim3-graphics::node-generation node) (clim3-graphics::node-level node)))
    (loop for node across nodes
          for i from 0
          do (dolist (target (clim3-graphics::node-targets node))
               (let ((target-node (aref nodes target)))
                 (when (and (null (clim3-graphics::node-owner target-node))
                            (= (clim3-graphics::node-level target-node)
                               (1+ (clim3-graphics::node-level node))))
                   (setf (clim3-graphics::node-owner target-node) i)))))))

(defun edge-with-points (edge function)
  (clim3-graphics::make-edge
   :points (funcall function (clim3-graphics::edge-points edge))
   :back-p (clim3-graphics::edge-back-p edge)))

(define-planted-defect graphs.an-edge-leads-back-if-it-looks-so
    (:suite :clim3.properties.graphs :function clim3-graphics::compute-edges)
  (lambda (graph &rest arguments)
    (map 'vector
         (lambda (edge)
           (let ((points (clim3-graphics::edge-points edge)))
             (destructuring-bind (x1 y1 x2 y2) (edge-ends points)
               (clim3-graphics::make-edge
                :points points
                :back-p (if (eq (clim3-graphics::orientation graph) :horizontal)
                            (<= x2 x1)
                            (<= y2 y1))))))
         (apply #'call-original graph arguments))))

(define-planted-defect graphs.an-arrowhead-has-no-room
    (:suite :clim3.properties.graphs :function clim3-graphics::least-bands)
  (lambda (shape lanes thickness)
    (declare (ignore lanes thickness))
    (make-array (length shape) :initial-element 0)))

(define-planted-defect graphs.a-long-edge-is-straight
    (:suite :clim3.properties.graphs :function clim3-graphics::compute-edges)
  (lambda (graph &rest arguments)
    (map 'vector (lambda (edge) (edge-with-points edge #'edge-ends))
         (apply #'call-original graph arguments))))

(define-planted-defect graphs.edges-share-a-lane
    (:suite :clim3.properties.graphs :function clim3-graphics::compute-edges)
  (lambda (graph &rest arguments)
    (let* ((edges (apply #'call-original graph arguments))
           (index (if (eq (clim3-graphics::orientation graph) :horizontal) 2 3))
           (lane (loop for edge across edges
                       when (clim3-graphics::edge-back-p edge)
                         maximize (elt (clim3-graphics::edge-points edge) index))))
      (map 'vector
           (lambda (edge)
             (if (clim3-graphics::edge-back-p edge)
                 (edge-with-points edge (lambda (points)
                                          (let ((points (copy-list points)))
                                            (setf (elt points index) lane
                                                  (elt points (+ index 2)) lane)
                                            points)))
                 edge))
           edges))))

(define-planted-defect graphs.an-arrowhead-is-missing
    (:suite :clim3.properties.graphs :function clim3-graphics::arrowheads-path)
  (lambda (edges orientation size)
    (declare (ignore edges orientation size))
    nil))

(define-planted-defect graphs.an-edge-turns-inside-its-generation
    (:suite :clim3.properties.graphs :function clim3-graphics::compute-edges)
  (lambda (graph &rest arguments)
    (map 'vector (lambda (edge)
                   (edge-with-points edge (lambda (points)
                                            (if (> (length points) 4)
                                                (append (subseq points 0 2) (nthcdr 4 points))
                                                points))))
         (apply #'call-original graph arguments))))

(define-planted-defect graphs.a-large-node-has-no-space-of-its-own
    (:suite :clim3.properties.graphs :function clim3-graphics::cross-positions)
  (lambda (structure node-count roots sizes least-bands spacing)
    (call-original structure node-count roots
                   (loop for (nil dependents) in structure
                         for size in sizes
                         collect (if dependents (min size 1) size))
                   least-bands spacing)))

(define-planted-defect graphs.edges-that-end-below-are-not-painted
    (:suite :clim3.properties.graphs :function clim3-graphics::edges-to-paint)
  (lambda (edges thickness)
    (let ((painted (call-original edges thickness)))
      (if (= (length painted) (length edges))
          painted
          (rest painted)))))

(define-planted-defect transcript.the-limit-deletes-the-last-lines
    (:suite :clim3.properties.transcript :function clim3-text::delete-first-lines)
  (lambda (transcript)
    (unless (null (clim3-text::limit transcript))
      (loop while (> (clim3:zone-count transcript) (clim3-text::limit transcript))
            do (clim3:delete-zone transcript (1- (clim3:zone-count transcript)))))))

(define-planted-defect transcript.every-paragraph-belongs-to-the-transcript
    (:suite :clim3.properties.transcript :function clim3-text::release-output)
  (lambda (child)
    (when (typep child 'clim3:paragraph)
      (setf (clim3-text::transcript-line-p child) t))
    (call-original child)))

(define-planted-defect wide-values.every-value-is-a-box
    (:suite :clim3.properties.wide-values :function clim3-text::inline-line-p)
  (constantly nil))

(define-planted-defect transcript.zones-in-deleted-lines-keep-their-parent
    (:suite :clim3.properties.transcript :function clim3-text::release-output)
  (constantly nil))

(define-planted-defect limits.a-new-line-makes-all-lines-forget-their-sizes
    (:suite :clim3.properties.limits :function clim3-text::add-at-end)
  (lambda (transcript zone)
    (call-original transcript zone)
    (when (> (clim3:zone-count transcript) 5000)
      (dotimes (i (clim3:zone-count transcript))
        (clim3-text::invalidate-row (clim3:find-zone transcript i))))
    zone))

(define-planted-defect scrolling.position-is-not-limited
    (:suite :clim3.properties.scrolling :function clim3-layout::limit-position)
  (lambda (position size available-size)
    (declare (ignore size available-size))
    position))

(define-planted-defect scrolling.a-vertical-bar-cannot-bring-a-horizontal-one
    (:suite :clim3.properties.scrolling :function clim3-gadgets::automatic-view-size)
  (lambda (zone width height)
    (values (call-original zone width height)
            (max 0 (- height (clim3-gadgets::needed-bar-height zone width))))))

(define-planted-defect scrolling.bars-use-the-previous-layout
    (:suite :clim3.properties.scrolling :function clim3-ext:ensure-layout-valid)
  (constantly nil))

(define-planted-defect scrolling.changed-contents-are-not-noticed
    (:suite :clim3.properties.scrolling :function clim3-gadgets::geometry)
  (constantly nil))

(define-planted-defect scrolling.wheel-stops-at-the-inner-zone
    (:suite :clim3.properties.scrolling :function clim3-layout::room-p)
  (constantly t))

(define-planted-defect tables.cells-hide-the-row
    (:suite :clim3.properties.tables
     :method (clim3-ext:map-over-children-at-position (t clim3:table t t)))
  (lambda (function table hpos vpos)
    (let ((row (clim3-layout::row-at-position table vpos)))
      (when row
        (clim3-layout::map-over-cells-at-position
         function table row hpos
         (- vpos (aref (clim3-layout::row-positions table) row)))))))

(define-planted-defect gadgets.outlines-always-use-the-default-thickness
    (:suite :clim3.properties.gadgets :function clim3-gadgets::current-thickness)
  (lambda (outline)
    (or (slot-value outline 'clim3-gadgets::%thickness) 1)))

(define-planted-defect gadgets.disabling-has-no-effect
    (:suite :clim3.properties.gadgets
     :method (clim3-gadgets:active-p (clim3-gadgets:gadget)))
  (constantly t))

(define-planted-defect gadgets.the-release-is-not-told
    (:suite :clim3.properties.gadgets
     :method (clim3-gadgets::stop-dragging (clim3-gadgets:slider t)))
  (constantly nil))

(define-planted-defect gadgets.only-the-first-question-mark-is-replaced
    (:suite :clim3.properties.gadgets :function clim3-gadgets::perform-with-value)
  (lambda (action gadget value)
    (if (consp action)
        (clim3-gadgets::perform (substitute value 'clim3:? action :count 1) gadget)
        (call-original action gadget value))))

(define-planted-defect choices.items-are-in-the-order-of-the-value
    (:suite :clim3.properties.choices :function clim3-gadgets::normalized-value)
  (lambda (choice value)
    (if (consp value)
        (loop for item in value
              append (clim3-gadgets::items-at
                      choice (list (clim3-gadgets::existing-index choice item))))
        (call-original choice value))))

(define-planted-defect choices.keys-do-not-scroll
    (:suite :clim3.properties.choices :function clim3-gadgets::show-item)
  (constantly nil))

(define-planted-defect choices.control-also-selects
    (:suite :clim3.properties.choices :function clim3-gadgets::move-cursor)
  (lambda (choice index)
    (call-original choice index)
    (clim3-gadgets::click-item choice index :select)))

;;; The bar is dragged to where the end was when the button was pressed.
(define-planted-defect follow.the-end-of-the-bar-is-a-fixed-position
    (:suite :clim3.properties.follow :function clim3-gadgets::scroll-limit)
  (let ((limits (make-hash-table :test #'eq :weakness :key)))
    (lambda (control)
      (or (gethash control limits)
          (setf (gethash control limits) (call-original control))))))

(define-planted-defect command.interrupting-action-is-lost
    (:suite :clim3.properties.command
     :function clim3-command::acquire-arguments-or-action)
  (lambda (view command-name action)
    (multiple-value-prog1 (call-original view command-name action)
      (setf clim3-command::*interrupting-action* nil))))

(define-planted-defect presentation-types.lisp-classes-are-not-covered
    (:suite :clim3.properties.presentation-types
     :function clim3-presentation::covered-class)
  (constantly nil))

(define-planted-defect presentation-types.classes-admit-everything
    (:suite :clim3.properties.presentation-types
     :method (clim3:ptype-admits-p (clim3:class-type clim3:presentation-type)))
  (constantly t))

(define-planted-defect syntax.strings-are-not-quoted
    (:suite :clim3.properties.syntax :function clim3:write-token)
  (lambda (string stream)
    (write-string string stream)))

(define-planted-defect syntax.incomplete-text-is-wrong
    (:suite :clim3.properties.syntax :function clim3-presentation::fail)
  (lambda (buffer position &optional extendable-p message)
    (declare (ignore extendable-p))
    (call-original buffer position nil message)))

(define-planted-defect syntax.backslashes-are-dropped
    (:suite :clim3.properties.syntax :function clim3-presentation::unfinished-text)
  (lambda (characters)
    (remove #\\ characters)))

(define-planted-defect syntax.a-common-beginning-has-no-quote
    (:suite :clim3.properties.syntax :function clim3:common-completion)
  (lambda (completions)
    (multiple-value-bind (text only-p) (call-original completions)
      (values (and text (remove #\" text)) only-p))))

(define-planted-defect syntax.elements-are-read-in-reverse
    (:suite :clim3.properties.syntax :function clim3-presentation::parse-elements)
  (lambda (type buffer view)
    (reverse (call-original type buffer view))))

(define-planted-defect syntax.vectors-are-written-as-strings
    (:suite :clim3.properties.syntax :function clim3-presentation::unparse-elements)
  (lambda (type elements stream view)
    (if (vectorp elements)
        (clim3:write-token (princ-to-string elements) stream)
        (call-original type elements stream view))))

(define-planted-defect syntax.messages-are-lost
    (:suite :clim3.properties.syntax :function clim3-presentation::fail)
  (lambda (buffer position &optional (extendable-p t) message)
    (declare (ignore message))
    (call-original buffer position extendable-p)))

(define-planted-defect input-contexts.outermost-request-is-answered
    (:suite :clim3.properties.input-contexts :function clim3:supply)
  (lambda (object &optional label gesture)
    (let ((clim3-ext:*input-context* (reverse clim3-ext:*input-context*)))
      (call-original object label gesture))))

(define-planted-defect input-contexts.priority-is-ignored
    (:suite :clim3.properties.input-contexts
     :method (clim3:translator-priority (clim3:translator)))
  (constantly 0))

(define-planted-defect input-contexts.translator-check-is-skipped
    (:suite :clim3.properties.input-contexts
     :function clim3-presentation::translation)
  (lambda (translator context &rest arguments)
    (let ((clim3-ext:*check-translators-p* nil))
      (apply #'call-original translator context arguments))))

(define-planted-defect input-contexts.inherited-translators-never-change
    (:suite :clim3.properties.input-contexts
     :function clim3-command::forget-translators)
  (lambda (table)
    (setf (clim3-command::translator-cache table) nil)))

(define-planted-defect input-contexts.tester-is-not-asked
    (:suite :clim3.properties.input-contexts
     :method (clim3-presentation::tester (clim3:translator)))
  (constantly (constantly t)))

(define-planted-defect pointer-documentation.is-noted-every-time
    (:suite :clim3.properties.pointer-documentation
     :function clim3-presentation::update-documentation)
  (lambda (state)
    (setf (clim3-presentation::key state) '())
    (call-original state)))

(define-planted-defect pointer-documentation.the-prompt-is-hidden-by-gestures
    (:suite :clim3.properties.pointer-documentation
     :function clim3-presentation::update-documentation)
  (lambda (state)
    (setf (clim3-presentation::shown-prompt state) (clim3:current-prompt))
    (call-original state)))

(define-planted-defect pointer-documentation.requests-do-not-matter
    (:suite :clim3.properties.pointer-documentation
     :function clim3-presentation::update-documentation)
  (lambda (state)
    (unless (clim3-presentation::key state)
      (call-original state))))

(define-planted-defect input-contexts.highlight-remains
    (:suite :clim3.properties.input-contexts
     :method (clim3:unhighlight (clim3:standard-presentation)))
  (constantly nil))

(define-planted-defect timers.catch-up-when-late
    (:suite :clim3.properties.timers :function clim3-port::advance-timer)
  (lambda (mailbox timer now)
    (declare (ignore now))
    (call-original mailbox timer (clim3-port::deadline timer))))

(define-planted-defect timers.removed-zones-are-told
    (:suite :clim3.properties.timers :function clim3-framebuffer::connected-client-p)
  (constantly t))

(define-planted-defect gestures.more-modifiers-match
    (:suite :clim3.properties.gestures :function clim3-input::matches-p)
  (lambda (event specification)
    (and (typep event (clim3-input::event-class specification))
         (multiple-value-bind (key modifiers)
             (clim3-input::event-key-and-modifiers event)
           (and (eql key (clim3-input::key specification))
                (subsetp (clim3-input::modifiers specification) modifiers))))))

(define-planted-defect gestures.nothing-is-hidden
    (:suite :clim3.properties.gestures :function clim3-input::find-gesture)
  (lambda (name table)
    (values (append (call-original name table)
                    (loop for parent in (clim3-input::parents table)
                          append (call-original name parent)))
            t)))

(define-planted-defect cursors.captured-zone-is-ignored
    (:suite :clim3.properties.cursors :function clim3-framebuffer::wanted-cursor)
  (lambda (entry finder)
    (declare (ignore entry))
    (or (some #'clim3:cursor (clim3-framebuffer::found-path finder)) :default)))

(define-planted-defect ports.exit-keeps-windows
    (:suite :clim3.properties.ports :function clim3-framebuffer::disconnect-every-zone)
  (lambda (port)
    (loop until (null (clim3-framebuffer:zone-entries port))
          do (clim3:disconnect (clim3-framebuffer:zone
                                (first (clim3-framebuffer:zone-entries port)))
                               port))))

(define-planted-defect clipboard.other-programs-are-ignored
    (:suite :clim3.properties.clipboard :function clim3-ext:system-clipboard-text)
  (lambda (port selection)
    (let ((contents (clim3-port::selection-contents selection)))
      (if contents
          (clim3-port::contents-text contents)
          (call-original port selection)))))

(define-planted-defect pointing.innermost-zone-wins
    (:suite :clim3.properties.pointing
     :method (clim3-ext:request-rank (clim3:presentation t)))
  (lambda (zone gestures)
    (and (call-original zone gestures) 0)))

(define-planted-defect pointing.buttons-are-not-boundaries
    (:suite :clim3.properties.pointing
     :method (clim3-ext:request-rank (clim3:action t)))
  (lambda (zone gestures)
    (clim3-presentation::innermost-request zone gestures)))

(define-planted-defect pointing.every-presentation-accepts-a-press
    (:suite :clim3.properties.pointing
     :method (clim3-ext:accepts-press-p (clim3:presentation t)))
  (lambda (zone event)
    (let ((clim3-ext:*pointed-zone* zone))
      (call-original zone event))))

(define-planted-defect pointing.inner-zones-do-not-hide-gestures
    (:suite :clim3.properties.pointing
     :method (clim3-ext:request-rank (clim3:presentation t)))
  (lambda (zone gestures)
    (declare (ignore gestures))
    (call-original zone (clim3-ext:press-gestures))))

(define-planted-defect pointing.equal-depths-have-any-order
    (:suite :clim3.properties.pointing
     :function clim3-zone::ensure-depth-ordered-children)
  (lambda (zone)
    (when (null (clim3-zone::depth-ordered-children zone))
      (let ((children '()))
        (clim3-ext:map-over-children (lambda (child) (push child children)) zone)
        (setf (clim3-zone::depth-ordered-children zone)
              (sort (coerce children 'vector) #'< :key #'clim3:depth))))))

(define-planted-defect pointing.only-one-method-counts
    (:suite :clim3.properties.pointing :function clim3-framebuffer::offer-press)
  (lambda (entry zones event)
    (call-original entry
                   (remove-if-not (lambda (zone)
                                    (clim3-ext:accepts-press-p zone event))
                                  zones)
                   event)))

(define-planted-defect gadgets.clicks-are-not-announced
    (:suite :clim3.properties.gadgets
     :method (clim3-ext:accepts-press-p (clim3-gadgets::release-mixin t)))
  (constantly nil))

(define-planted-defect gadgets.drags-are-not-announced
    (:suite :clim3.properties.gadgets
     :method (clim3-ext:accepts-press-p (clim3-gadgets::bar-control t)))
  (constantly nil))

(define-planted-defect tracking.lost-pointer-is-not-reported
    (:suite :clim3.properties.tracking
     :method (clim3:handle-event (clim3-input::tracker clim3:capture-lost-event)))
  (lambda (tracker event)
    (declare (ignore tracker event))
    nil))

(define-planted-defect tracking.end-is-called-again
    (:suite :clim3.properties.tracking :function clim3-input::end-tracking)
  (lambda (tracker &optional hpos vpos)
    (funcall (clim3-input::end tracker) hpos vpos)))

(define-planted-defect tracking.first-release-ends-the-drag
    (:suite :clim3.properties.tracking
     :method (clim3:handle-event (clim3-input::tracker clim3:button-release-event)))
  (lambda (tracker event)
    (multiple-value-call #'clim3-input::end-tracking tracker
      (clim3:event-position event (clim3-input::relative-to tracker)))))

(define-planted-defect tracking.escape-is-not-special
    (:suite :clim3.properties.tracking :function clim3-framebuffer::abort-capture)
  (lambda (entry event)
    (declare (ignore entry event))
    nil))

(define-planted-defect tracking.escape-is-seen-by-others
    (:suite :clim3.properties.tracking :function clim3-framebuffer::abort-capture)
  (lambda (entry event)
    (call-original entry event)
    nil))

(define-planted-defect tracking.held-escape-is-seen-by-others
    (:suite :clim3.properties.tracking :function clim3-framebuffer::abort-capture)
  (lambda (entry event)
    (setf (clim3-framebuffer::aborting-p entry) nil)
    (call-original entry event)))

(define-planted-defect tracking.outer-zone-gets-the-press-too
    (:suite :clim3.properties.tracking :function clim3-framebuffer::offer-press)
  (lambda (entry zones event)
    (loop for zone in zones
          do (when (call-original entry (list zone) event)
               (unless (and (typep zone 'drag-tile) (eq (tile-style zone) :silent))
                 (return t))))))

(define-planted-defect tracking.previous-drag-is-dropped
    (:suite :clim3.properties.tracking
     :method (clim3-ext:capture-pointer (clim3-framebuffer:framebuffer-port t t)))
  (lambda (port zone client)
    (let ((entry (clim3-framebuffer:find-zone-entry port (clim3-ext:root-zone zone))))
      (when entry
        (setf (clim3-framebuffer::capture entry) nil)))
    (call-original port zone client)))

(define-planted-defect gadgets.giving-up-is-a-choice
    (:suite :clim3.properties.gadgets
     :method (clim3-gadgets::stop-dragging (clim3-gadgets:slider t)))
  (lambda (slider completed-p)
    (declare (ignore completed-p))
    (call-original slider t)))

(define-planted-defect paragraph.wide-words-are-not-broken
    (:suite :clim3.properties.paragraph :function clim3-text::break-word)
  (lambda (function paragraph width word)
    (declare (ignore function width))
    (let ((words (clim3-text::paragraph-words paragraph)))
      (values t
              (aref (clim3-text::words-starts words) word)
              (aref (clim3-text::words-lefts words) word)
              (aref (clim3-text::words-rights words) word)
              (aref (clim3-text::words-origins words) word)))))

(define-planted-defect paragraph.lines-are-remembered-for-wider-paragraphs
    (:suite :clim3.properties.paragraph :function clim3-text::paragraph-height)
  (lambda (paragraph width)
    (prog1 (call-original paragraph width)
      (setf (clim3-text::words-end-width (clim3-text::paragraph-words paragraph))
            most-positive-fixnum))))

(define-planted-defect paragraph.ink-is-cut-at-the-edges
    (:suite :clim3.properties.paragraph :function clim3-fonts:character-metrics)
  (lambda (metrics char)
    (list (first (call-original metrics char)) 0 0)))

(define-planted-defect paragraph.moved-words-are-not-painted-again
    (:suite :clim3.properties.paragraph
     :method (clim3-ext:appearance (clim3-text::row)))
  (lambda (row)
    (clim3-text::version row)))

(define-planted-defect wrapping.a-uniform-flow-is-an-ordinary-one
    (:suite :clim3.properties.wrapping :function clim3-layout::flow-child-size)
  (lambda (child width uniform-width)
    (declare (ignore uniform-width))
    (call-original child width nil)))

(define-planted-defect wrapping.flow-forgets-the-space
    (:suite :clim3.properties.wrapping :function clim3-layout::flow-rows)
  (lambda (zone width)
    (call-original zone (+ width (clim3-layout::hspacing zone)))))

(define-planted-defect paragraph.words-have-the-width-of-another-style
    (:suite :clim3.properties.paragraph :function clim3-fonts:font-metrics)
  (lambda (port style)
    (declare (ignore style))
    (call-original port clim3:*default-text-style*)))

(define-planted-defect syntax.quoted-names-are-names
    (:suite :clim3.properties.syntax :function clim3:parse-name)
  (lambda (candidates buffer &optional reader)
    (declare (ignore reader))
    (call-original candidates buffer)))

(define-planted-defect buffers.frame-means-release
    (:suite :clim3.properties.buffers :function clim3-sdl::note-frame)
  (lambda (output)
    (dolist (buffer (clim3-sdl::buffers output))
      (clim3-sdl::note-release output buffer))
    (call-original output)))

(define-planted-defect buffers.pixels-are-dropped-while-a-frame-is-pending
    (:suite :clim3.properties.buffers
     :method (clim3-sdl::show-pixels (clim3-sdl::buffered-output t)))
  (lambda (output pixel-array &rest damage)
    (unless (clim3-sdl::frame-pending-p output)
      (apply #'call-original output pixel-array damage))))

(define-planted-defect buffers.earlier-damage-is-forgotten
    (:suite :clim3.properties.buffers :function clim3-sdl::extend-region)
  (lambda (region damage)
    (if (eq region :everything) region damage)))

(define-planted-defect buffers.frame-of-a-hidden-window-is-awaited
    (:suite :clim3.properties.buffers
     :method (clim3-sdl::note-hidden (clim3-sdl::buffered-output)))
  (lambda (output)
    (declare (ignore output))
    nil))

(define-planted-defect buffers.old-sizes-are-kept
    (:suite :clim3.properties.buffers :function clim3-sdl::free-old-buffers)
  (lambda (output)
    (declare (ignore output))
    nil))

(define-planted-defect buffers.frames-are-not-awaited
    (:suite :clim3.properties.buffers
     :method (clim3-sdl::advance (clim3-sdl::buffered-output)))
  (lambda (output)
    (clim3-sdl::note-frame output)
    (call-original output)))

(define-planted-defect buffers.size-of-the-window-is-ignored
    (:suite :clim3.properties.buffers :function clim3-sdl::shown-size-p)
  (lambda (output)
    (declare (ignore output))
    t))

(define-planted-defect buffers.rest-of-the-window-is-white
    (:suite :clim3.properties.buffers :function clim3-sdl::repeat-pixel)
  (lambda (pointer count)
    (loop for index from 1 to count
          do (setf (cffi:mem-aref pointer :uint32 index) #xffffff))))

(define-planted-defect buffers.rows-below-the-last-one-are-white
    (:suite :clim3.properties.buffers :function clim3-sdl::fill-buffer)
  (lambda (buffer pixels width height)
    (call-original buffer pixels width height)
    (loop for index from (* height (clim3-sdl::buffer-width buffer))
            below (* (clim3-sdl::buffer-height buffer) (clim3-sdl::buffer-width buffer))
          do (setf (cffi:mem-aref (clim3-sdl::pointer buffer) :uint32 index) #xffffff))))

(define-planted-defect buffers.shown-buffer-is-overwritten
    (:suite :clim3.properties.buffers :function clim3-sdl::writable-buffer)
  (lambda (output width height &optional kept)
    (let ((shown (clim3-sdl::shown output)))
      (if (and shown (not (clim3-sdl::busy-p shown)) (not (eq shown kept))
               (clim3-sdl::buffer-size-p shown width height))
          shown
          (call-original output width height kept)))))

(define-planted-defect buffers.new-size-waits-for-a-frame
    (:suite :clim3.properties.buffers :function clim3-sdl::frame-awaited-p)
  (lambda (output)
    (clim3-sdl::frame-pending-p output)))

(define-planted-defect buffers.half-a-spare-is-enough
    (:suite :clim3.properties.buffers :function clim3-sdl::copy-stale-pixels)
  (lambda (output buffer contents)
    (call-original output buffer contents)
    (setf (clim3-sdl::stale-region buffer) '())))

(define-planted-defect buffers.damage-during-the-preparation-is-lost
    (:suite :clim3.properties.buffers :function clim3-sdl::copy-stale-pixels)
  (lambda (output buffer contents)
    (call-original output buffer contents)
    (setf (clim3-sdl::stale-region buffer)
          (last (clim3-sdl::stale-region buffer)))))

(define-planted-defect buffers.spares-are-not-prepared
    (:suite :clim3.properties.buffers
     :method (clim3-sdl::prepare (clim3-sdl::buffered-output)))
  (lambda (output)
    (declare (ignore output))
    nil))

(define-planted-defect buffers.hidden-windows-keep-an-allocation
    (:suite :clim3.properties.buffers :function clim3-sdl::free-old-buffers)
  (lambda (output)
    (let ((allocation (shiftf (clim3-sdl::allocation output) nil)))
      (call-original output)
      (setf (clim3-sdl::allocation output) allocation))))

(define-planted-defect buffers.the-shown-buffer-is-prepared
    (:suite :clim3.properties.buffers :function clim3-sdl::writable-buffers)
  (lambda (output width height &optional kept)
    (append (call-original output width height kept)
            (remove-if-not (lambda (buffer)
                             (and (clim3-sdl::busy-p buffer)
                                  (clim3-sdl::buffer-size-p buffer width height)
                                  (clim3-sdl::stale-region buffer)))
                           (clim3-sdl::buffers output)))))

(define-planted-defect buffers.memory-file-is-closed-twice
    (:suite :clim3.properties.buffers :function clim3-sdl::call-with-new-buffer-proxy)
  (lambda (function memory width height)
    (clim3-sdl::close-memory-file (clim3-sdl::descriptor memory))
    (call-original function memory width height)))

(define-planted-defect buffers.memory-file-stays-open
    (:suite :clim3.properties.buffers
     :method (clim3-sdl::cancel-allocation (t clim3-sdl::shared-memory-allocation)))
  (lambda (output allocation)
    (declare (ignore output allocation))
    nil))

(define-planted-defect buffers.memory-stays-mapped
    (:suite :clim3.properties.buffers :function clim3-sdl::unmap-memory)
  (lambda (pointer size)
    (declare (ignore pointer size))
    0))

(define-planted-defect buffers.unheard-buffer-is-kept
    (:suite :clim3.properties.buffers :function clim3-sdl::destroy-buffer-proxy)
  (lambda (proxy)
    (declare (ignore proxy))
    nil))

(define-planted-defect pdf.words-have-the-width-on-another-port
    (:suite :clim3.properties.pdf :function clim3-fonts:font-metrics)
  (let ((table (make-hash-table :test #'equalp)))
    (lambda (port style)
      (or (gethash style table)
          (setf (gethash style table) (call-original port style))))))

(define-planted-defect pdf.paragraphs-are-divided-anywhere
    (:suite :clim3.properties.pdf :function clim3-text:map-over-lines)
  (lambda (function paragraph)
    (funcall function 0 (clim3:height paragraph))))

(define-planted-defect pdf.lines-of-other-pages-are-hidden-text
    (:suite :clim3.properties.pdf :function clim3-pdf::text-visible-p)
  (lambda (instance baseline)
    (declare (ignore instance baseline))
    t))

(define-planted-defect scrolling.the-limit-is-for-the-natural-width
    (:suite :clim3.properties.scrolling :function clim3-layout::scrollee-size)
  (lambda (zone scrollee orientation)
    (declare (ignore zone))
    (clim3-ext:ensure-hsprawl-valid scrollee)
    (clim3-ext:ensure-vsprawl-valid scrollee)
    (multiple-value-bind (width height) (clim3:natural-size scrollee)
      (ecase orientation
        (:horizontal width)
        (:vertical height)))))

(define-planted-defect pdf.high-lines-are-divided
    (:suite :clim3.properties.pdf :function clim3-pdf::map-over-rows)
  (lambda (function zone &rest top)
    (apply #'call-original
           (lambda (top bottom &optional line-p)
             (declare (ignore line-p))
             (funcall function top bottom))
           zone top)))

(define-planted-defect scaled.sizes-are-rounded-and-not-edges
    (:suite :clim3.properties.scaled :function clim3-port::call-with-clipped-area)
  (lambda (thunk hpos vpos width height)
    (let ((scale clim3-ext:*scale*))
      (call-original thunk hpos vpos
                     (/ (round (* scale width)) scale)
                     (/ (round (* scale height)) scale)))))

(define-planted-defect scaled.the-pointer-is-at-the-corner-of-a-pixel
    (:suite :clim3.properties.scaled :function clim3-port:scale-place)
  (lambda (place scale)
    (/ place scale)))

(define-planted-defect scaled.inside-gets-whole-units
    (:suite :clim3.properties.scaled :function clim3-input::visited-at-position-p)
  (lambda (zone hpos vpos)
    (call-original zone (clim3-ext:unit-at hpos) (clim3-ext:unit-at vpos))))

(define-planted-defect scaled.old-measures-are-kept
    (:suite :clim3.properties.scaled
     :method ((setf clim3-ext:scale) :after (t clim3-ext:sprawls-mixin)))
  (constantly nil))

(define-planted-defect scaled.fonts-are-not-scaled
    (:suite :clim3.properties.scaled :function clim3-fonts:text-style-to-font)
  (lambda (style &optional scale)
    (declare (ignore scale))
    (call-original style 1)))

(define-planted-defect scaled.lines-keep-their-thickness
    (:suite :clim3.properties.scaled :function clim3-rendering:scale-line-style)
  (lambda (line-style factor)
    (declare (ignore factor))
    line-style))

(define-planted-defect scaled.hatches-are-enlarged
    (:suite :clim3.properties.scaled
     :method (clim3-color:tile-part (clim3:hatch t t t t t)))
  (lambda (tile step left top width height)
    (let* ((first-column (floor left))
           (first-row (floor top))
           (pixels (call-original tile 1 first-column first-row
                                  (+ 2 (ceiling (* step width)))
                                  (+ 2 (ceiling (* step height)))))
           (result (make-array (list height width) :element-type '(unsigned-byte 32))))
      (dotimes (row height result)
        (dotimes (column width)
          (setf (aref result row column)
                (aref pixels
                      (- (floor (+ top (* step row))) first-row)
                      (- (floor (+ left (* step column))) first-column))))))))

(define-planted-defect scaled.a-child-exceeds-its-limit
    (:suite :clim3.properties.scaled :function clim3-layout::scaled-child-size)
  (lambda (zone sprawl size)
    (declare (ignore sprawl))
    (values (ceiling size (clim3:scale-factor zone)))))

(define-planted-defect scaled.lines-are-not-closed-up
    (:suite :clim3.properties.scaled :function clim3-text::closing-shifts)
  (lambda (paragraph start count excess origins rights)
    (declare (ignore paragraph start excess origins rights))
    (make-array count :initial-element 0)))

(define-planted-defect scaled.words-are-measured-at-the-scale
    (:suite :clim3.properties.scaled :function clim3-text::unscaled-metrics)
  (lambda (port style)
    (clim3-fonts:font-metrics port style)))

(define-planted-defect scaled.zones-do-not-hear-about-the-window
    (:suite :clim3.properties.scaled :function clim3-ext:window-scale-changed)
  (constantly nil))

(define-planted-defect pdf.the-scale-of-the-window-is-printed
    (:suite :clim3.properties.pdf :function clim3-pdf::add-page)
  (lambda (zone port width top bottom reduction)
    (call-original zone port width top bottom (* reduction (clim3-ext:scale zone)))))

(define-planted-defect update.old-zones-keep-their-slots
    (:suite :clim3.properties.update :function clim3-update::copy-slots)
  (lambda (old new)
    (declare (ignore old new))
    nil))

(define-planted-defect update.keys-are-not-found
    (:suite :clim3.properties.update :function clim3-update::table-of-keys)
  (lambda (zones)
    (declare (ignore zones))
    (make-hash-table)))

(define-planted-defect update.duplicate-keys-are-accepted
    (:suite :clim3.properties.update :function clim3-update::check-keys)
  (lambda (zones)
    (declare (ignore zones))
    nil))

(define-planted-defect update.captures-are-not-noticed
    (:suite :clim3.properties.update :function clim3-update::find-captured-zone)
  (lambda (holder)
    (declare (ignore holder))
    nil))

(define-planted-defect update.memo-zones-forget-their-value
    (:suite :clim3.properties.update :function clim3-update::call-memo-zone)
  (lambda (key value function)
    (declare (ignore value))
    (call-original key nil function)))

(define-planted-defect update.highlights-are-lost
    (:suite :clim3.properties.update :function clim3-update::light-up-again)
  (lambda (zones holder)
    (declare (ignore zones holder))
    nil))

(define-planted-defect update.missing-keys-are-not-reported
    (:suite :clim3.properties.update :function clim3-update::check-places)
  (lambda (suspects new-zones zone)
    (declare (ignore suspects new-zones zone))
    nil))

(define-planted-defect update.rows-of-a-table-stay-where-they-are
    (:suite :clim3.properties.update :function clim3-layout::row-map)
  (lambda (old new)
    (declare (ignore old new))
    #'identity))

(define-planted-defect update.a-stand-in-stays
    (:suite :clim3.properties.update :function clim3-update::commit-new)
  (lambda (flags new)
    (declare (ignore flags new))
    nil))

(define-planted-defect update.zones-are-known-before-the-update-is-done
    (:suite :clim3.properties.update :function clim3-update::visit-new-hierarchy)
  (lambda (new)
    (setf (clim3-zone::marked-p new clim3-zone::+known+) t)
    (call-original new)))

(define-planted-defect update.one-zone-gets-two-places
    (:suite :clim3.properties.update :function clim3-update::claim-partner)
  (lambda (stand-in)
    (declare (ignore stand-in))
    nil))

(define-planted-defect update.moved-words-are-not-painted-again
    (:suite :clim3.properties.update
     :method (clim3-ext:appearance (clim3-text::row)))
  (lambda (row)
    (clim3-text::version row)))

(define-planted-defect update.the-factor-is-not-passed-on
    (:suite :clim3.properties.update :method (clim3-ext:take-over (clim3:scaled t)))
  (constantly nil))

(define-planted-defect update.the-scale-counts-as-state
    (:suite :clim3.properties.update :method (clim3-ext:stateful-p (t t)))
  (lambda (old new)
    (or (/= (clim3-ext:scale old) (clim3-ext:scale new))
        (call-original old new))))

(define-planted-defect scaled.thin-areas-get-no-pixel
    (:suite :clim3.properties.scaled :function clim3-port::without-pixels-p)
  (constantly nil))

(define-planted-defect scaled.thin-zones-are-painted-over
    (:suite :clim3.properties.scaled :function clim3-paint::thin-p)
  (constantly nil))

(define-planted-defect scaled.lines-outside-a-view-are-visible
    (:suite :clim3.properties.scaled :function clim3-port::clip-extent)
  (lambda (start end clip-start clip-end exact-start exact-end)
    (declare (ignore exact-start exact-end))
    (call-original start end clip-start clip-end (1- clip-start) (1+ clip-end))))

(define-planted-defect pixels.the-zone-is-first-laid-out-larger
    (:suite :clim3.properties.pixels :function clim3-framebuffer::transparent-pixels)
  (lambda (zone port width height)
    (call-original zone port (+ width 100) (+ height 100))
    (call-original zone port width height)))

(define-planted-defect figures.filled-figures-are-a-pixel-too-high
    (:suite :clim3.properties.figures :function clim3-graphics::ink-bounds)
  (lambda (path filled-p line-style)
    (multiple-value-bind (left top right bottom)
        (call-original path filled-p line-style)
      (values left top right (if filled-p (1+ bottom) bottom)))))

(define-planted-defect windows.titles-stay-the-same
    (:suite :clim3.properties.windows :function clim3-framebuffer::refresh-attributes)
  (lambda (entry)
    (when (equal (clim3-framebuffer::attributes entry) '(nil nil))
      (call-original entry))))

(define-planted-defect windows.a-closed-window-is-remembered
    (:suite :clim3.properties.windows :function clim3-application::forget-window)
  (constantly nil))

(define-planted-defect windows.other-windows-end-the-application
    (:suite :clim3.properties.windows :function clim3-application::main-window)
  (lambda (application)
    (first (clim3-application::windows application))))

(define-planted-defect windows.a-refused-window-stays-away
    (:suite :clim3.properties.windows :function clim3-framebuffer::reopen-entry)
  (constantly nil))


(define-planted-defect gadgets.disabled-gadgets-get-the-focus
    (:suite :clim3.properties.gadgets
     :method (clim3:accepts-focus-p (clim3-gadgets::focus-mixin)))
  (constantly t))

(define-planted-defect gadgets.a-disabled-drag-is-not-told
    (:suite :clim3.properties.gadgets :function clim3-gadgets::abandon-value)
  (lambda (slider value-before)
    (if (clim3-gadgets:active-p slider)
        (call-original slider value-before)
        (setf (clim3-gadgets:value slider)
              (clim3-gadgets::client-value slider)))))

(define-planted-defect gadgets.holding-a-key-presses-again
    (:suite :clim3.properties.gadgets
     :method (clim3:event-repeat-p (clim3:key-event)))
  (constantly nil))

(define-planted-defect gadgets.the-focus-looks-like-a-frame
    (:suite :clim3.properties.gadgets
     :method (clim3-ext:paint (clim3-gadgets::focus-mark)))
  (lambda (mark)
    (when (clim3-gadgets::marked-p (clim3-gadgets:gadget mark))
      (clim3-gadgets::paint-band 1 (clim3-gadgets:outline-color clim3-gadgets:*theme*)
                                 (clim3:width mark) (clim3:height mark)))))

(define-planted-defect gadgets.a-mistake-hides-the-focus
    (:suite :clim3.properties.gadgets :function clim3-gadgets::frame-of-text)
  (lambda (control)
    (if (null (clim3-gadgets::wrong-marks control))
        (call-original control)
        (list (list 2 (clim3-gadgets:error-color clim3-gadgets:*theme*))))))

(define-planted-defect edit.every-character-is-a-step
    (:suite :clim3.properties.edit :function clim3-edit::continues-p)
  (constantly nil))

(define-planted-defect edit.modifying-keeps-what-was-undone
    (:suite :clim3.properties.edit :function clim3-edit::close-step)
  (lambda (buffer step amend-p)
    (let ((redos (clim3-edit::redo-steps buffer)))
      (call-original buffer step amend-p)
      (setf (clim3-edit::redo-steps buffer) redos))))

(define-planted-defect edit.history-keeps-the-callers-string
    (:suite :clim3.properties.edit :function clim3-edit::note-modification)
  (lambda (buffer start removed inserted ended begun)
    (call-original buffer start removed inserted ended begun)
    (when clim3-edit::*recording-p*
      (setf (clim3-edit::modification-inserted
             (first (clim3-edit::modifications (clim3-edit::open-step buffer))))
            inserted))))

(define-planted-defect edit.undo-ignores-read-only
    (:suite :clim3.properties.edit :function clim3-edit::undo-step)
  (lambda (buffer)
    (let ((clim3-edit:*read-only-p* nil))
      (call-original buffer))))

(define-planted-defect fields.a-moved-caret-looks-the-same
    (:suite :clim3.properties.fields
     :method (clim3-ext:appearance (clim3-gadgets::edit-line)))
  (lambda (line)
    (butlast (call-original line))))

(define-planted-defect fields.the-caret-leaves-the-view
    (:suite :clim3.properties.fields :function clim3-gadgets::revealing-offset)
  (constantly 0))

(define-planted-defect fields.typing-keeps-the-selection
    (:suite :clim3.properties.fields :function clim3-gadgets::delete-selection)
  (constantly nil))

(define-planted-defect fields.pasted-lines-are-joined
    (:suite :clim3.properties.fields :function clim3-edit::one-line)
  (lambda (string)
    (remove #\Newline string)))

(define-planted-defect fields.kills-of-a-hidden-text-are-kept
    (:suite :clim3.properties.fields :function clim3-gadgets::call-with-kill-ring)
  (lambda (function control)
    (declare (ignore control))
    (funcall function)))

(define-planted-defect fields.a-correction-is-a-step
    (:suite :clim3.properties.fields :function clim3-edit:call-as-step)
  (lambda (function buffer &key amend-p)
    (declare (ignore amend-p))
    (call-original function buffer)))

(define-planted-defect fields.the-caret-blinks-without-the-keyboard
    (:suite :clim3.properties.fields :function clim3-gadgets::may-blink-p)
  (lambda (control)
    (and (clim3-gadgets::focused-p control)
         (clim3-gadgets:active-p control))))

(define-planted-defect fields.scrolling-continues-after-the-release
    (:suite :clim3.properties.fields :function clim3-gadgets::end-drag)
  (lambda (control)
    (setf (clim3-gadgets::anchor control) nil)))

(define-planted-defect focus.unwanted-text-is-lost
    (:suite :clim3.properties.focus :function clim3-framebuffer:handle-text-input)
  (lambda (entry text)
    (let ((zone (shown-focus entry)))
      (when (and zone (clim3:accepts-text-p zone))
        (call-original entry text)))))

(define-planted-defect editors.the-caret-leaves-the-view
    (:suite :clim3.properties.editors
     :method (clim3-gadgets::reveal-caret (clim3-gadgets:text-editor)))
  (constantly nil))

(define-planted-defect editors.the-goal-is-forgotten
    (:suite :clim3.properties.editors :function clim3-gadgets::move-vertically)
  (lambda (control count)
    (clim3-edit:end-command-sequence (clim3-gadgets::buffer control))
    (call-original control count)))

(define-planted-defect editors.all-lines-are-replaced
    (:suite :clim3.properties.editors :function clim3-gadgets::replace-lines)
  (lambda (control start old-end new-end)
    (declare (ignore start old-end new-end))
    (call-original control 0 0
                   (clim3-edit:line-count (clim3-gadgets::buffer control)))
    (let ((rows (clim3-gadgets::rows control))
          (count (clim3-edit:line-count (clim3-gadgets::buffer control))))
      (loop until (= count (clim3:zone-count rows))
            do (clim3:delete-zone rows count)))))

(define-planted-defect editors.a-wider-line-keeps-its-size
    (:suite :clim3.properties.editors :function clim3-gadgets::set-line-chars)
  (lambda (line chars)
    (setf (clim3-gadgets::chars line) chars)))

(define-planted-defect editors.the-view-follows-the-end-of-the-selection
    (:suite :clim3.properties.editors
     :method (clim3-gadgets::reveal-caret (clim3-gadgets:text-editor)))
  (lambda (control &optional position)
    (declare (ignore position))
    (call-original control)))

(define-planted-defect editors.a-smaller-view-loses-the-caret
    (:suite :clim3.properties.editors :function clim3-gadgets::note-what-is-shown)
  (constantly nil))

(define-planted-defect editors.a-smaller-view-goes-back-to-the-caret
    (:suite :clim3.properties.editors :function clim3-gadgets::caret-in-view-p)
  (constantly t))

(define-planted-defect fields.every-update-sets-the-value
    (:suite :clim3.properties.fields :function clim3-gadgets::take-value)
  (lambda (control)
    (setf (clim3-gadgets:value control)
          (or (slot-value control 'clim3-gadgets::%value) ""))))

(define-planted-defect displays.scale-is-the-quotient-of-the-sizes
    (:suite :clim3.properties.displays :function clim3-sdl::pixel-scale)
  (lambda (width height pixel-width pixel-height)
    (declare (ignore height pixel-height))
    (/ pixel-width width)))

(define-planted-defect displays.pointer-is-in-points
    (:suite :clim3.properties.displays :function clim3-sdl::pixel-position)
  (lambda (x y width height pixel-width pixel-height)
    (declare (ignore width height pixel-width pixel-height))
    (values (floor x) (floor y))))

(define-planted-defect displays.windows-are-not-fitted-again
    (:suite :clim3.properties.displays :function clim3-framebuffer::fit-window-to-zone)
  (lambda (entry)
    (declare (ignore entry))
    nil))

(define-planted-defect displays.chosen-sizes-are-lost
    (:suite :clim3.properties.displays
     :function clim3-framebuffer::natural-window-size-p)
  (lambda (zone pixel-width pixel-height scale)
    (declare (ignore zone pixel-width pixel-height scale))
    t))

(define-planted-defect scaled.empty-zones-ask-their-child
    (:suite :clim3.properties.scaled
     :method (clim3-ext:compute-height-depends-on-width-p
              (clim3-ext:changing-child-vsprawl-changes-vsprawl-mixin)))
  (lambda (zone)
    (or (typep zone 'clim3:scaled) (call-original zone))))

(define-planted-defect scaled.rows-are-measured-at-any-scale
    (:suite :clim3.properties.scaled
     :method (clim3-ext:appearance (clim3-text::row)))
  (lambda (row)
    (list (clim3-text::version row)
          (if (null (clim3-ext:client row)) nil (clim3-text::arrangement row)))))

(define-planted-defect scaled.moved-words-are-not-painted-again
    (:suite :clim3.properties.scaled
     :method (clim3-ext:appearance (clim3-text::row)))
  (lambda (row)
    (clim3-text::version row)))

(define-planted-defect damage.old-places-are-forgotten
    (:suite :clim3.properties.damage :function clim3-framebuffer::map-over-differences)
  (lambda (function old new)
    (declare (ignore old))
    (clim3-framebuffer::report-new function new)))

(define-planted-defect damage.order-of-siblings-is-ignored
    (:suite :clim3.properties.damage
     :function clim3-framebuffer::map-over-child-differences)
  (lambda (function old new)
    (let ((zones (mapcar #'clim3-framebuffer::skeleton-zone
                         (clim3-framebuffer::skeleton-children old))))
      (call-original
       function old
       (clim3-framebuffer::make-skeleton
        :children (stable-sort
                   (copy-list (clim3-framebuffer::skeleton-children new)) #'<
                   :key (lambda (child)
                          (or (position (clim3-framebuffer::skeleton-zone child) zones)
                              -1))))))))

(define-planted-defect damage.unknown-looks-are-trusted
    (:suite :clim3.properties.damage :function clim3-paint:zone-kind)
  (lambda (zone)
    (let ((kind (call-original zone)))
      (if (eq kind :unknown) :known kind))))

(define-planted-defect damage.areas-are-a-pixel-too-narrow
    (:suite :clim3.properties.damage :function clim3-framebuffer::painted-area)
  (lambda (skeleton)
    (destructuring-bind (left top right bottom) (call-original skeleton)
      (list left top (max left (1- right)) bottom))))

(define-planted-defect damage.exact-places-are-ignored
    (:suite :clim3.properties.damage :function clim3-framebuffer::same-look-p)
  (lambda (old new)
    (and (eq (clim3-framebuffer::skeleton-kind new) :known)
         (flet ((pixels (skeleton)
                  (let ((place (clim3-framebuffer::skeleton-place skeleton)))
                    (if (null place) '() (subseq place 0 4)))))
           (equal (pixels old) (pixels new)))
         (equal (clim3-framebuffer::skeleton-appearance old)
                (clim3-framebuffer::skeleton-appearance new)))))

(define-planted-defect damage.appearances-are-ignored
    (:suite :clim3.properties.damage :function clim3-framebuffer::same-look-p)
  (lambda (old new)
    (equal (clim3-framebuffer::skeleton-place old)
           (clim3-framebuffer::skeleton-place new))))

(define-planted-defect damage.neighbors-of-thin-zones-are-invisible
    (:suite :clim3.properties.damage :function clim3-framebuffer::visible-margin)
  (constantly 0))

(define-planted-defect damage.areas-get-lost
    (:suite :clim3.properties.damage :function clim3-framebuffer::join-cheapest-pair)
  #'butlast)

;;; The clipping region is the damaged area.
(define-planted-defect damage.thin-zones-depend-on-the-damage
    (:suite :clim3.properties.damage :function clim3-framebuffer::paint-area)
  (lambda (zone pixel-array area background)
    (destructuring-bind (left top right bottom) area
      (clim3-framebuffer::fill-clipping-region pixel-array background
                                               left top right bottom)
      (clim3-port:with-entire-array (right bottom)
        (let ((clim3-port:*hstart* left)
              (clim3-port:*vstart* top)
              (clim3-port:*exact-hstart* left)
              (clim3-port:*exact-vstart* top)
              (clim3-framebuffer::*pixel-array* pixel-array))
          (clim3-port:with-root (zone)
            (clim3-ext:paint zone)))))))

(define-planted-defect damage.everything-is-painted
    (:suite :clim3.properties.damage :function clim3-framebuffer::paint-damage)
  (lambda (zone pixel-array damage)
    (declare (ignore damage))
    (clim3-framebuffer::paint-visible-area zone pixel-array)))

(define-planted-defect damage.text-close-to-the-damage-is-skipped
    (:suite :clim3.properties.damage
     :function clim3-port:rows-painted-p)
  (lambda (port top bottom)
    (call-original port (+ top 2) bottom)))

(define-planted-defect paragraph.lines-are-remembered-for-any-width
    (:suite :clim3.properties.paragraph :function clim3-text::current-lines)
  (lambda (paragraph)
    (let ((words (clim3-text::arrangement paragraph)))
      (or (clim3-text::words-lines words) (call-original paragraph)))))

(define-planted-defect layers.the-port-keeps-a-closed-layer
    (:suite :clim3.properties.layers :function clim3-ext:remove-layer)
  (lambda (window layer)
    (setf (clim3-ext:layers window) (remove layer (clim3-ext:layers window)))
    (setf (clim3-ext:parent layer) nil)))

(define-planted-defect layers.the-focus-stays-behind-the-layer
    (:suite :clim3.properties.layers
     :function clim3-framebuffer::refresh-focus-layer)
  (constantly nil))

(define-planted-defect layers.drags-go-on-behind-the-layer
    (:suite :clim3.properties.layers :function clim3-framebuffer::reachable-p)
  (constantly t))

(define-planted-defect layers.floating-zones-cover-their-anchor
    (:suite :clim3.properties.layers :function clim3-layout::place-beside)
  (lambda (start end size limit)
    (declare (ignore start))
    (max 0 (min (- limit size) end))))

(define-planted-defect layers.nobody-notices-that-the-window-is-closed
    (:suite :clim3.properties.layers :function clim3-gadgets::dismiss-later)
  (constantly nil))

(define-planted-defect menus.disabled-entries-can-be-chosen
    (:suite :clim3.properties.menus :function clim3-gadgets::usable-p)
  (lambda (entry)
    (not (null entry))))

(define-planted-defect menus.current-entry-is-not-scrolled-into-view
    (:suite :clim3.properties.menus :function clim3-gadgets::show-current)
  (lambda (panel entry)
    (setf (clim3-gadgets::current panel) entry)))

(define-planted-defect menus.submenus-stay-open
    (:suite :clim3.properties.menus :function clim3-gadgets::close-panels-above)
  (constantly nil))

(define-planted-defect menus.the-release-of-a-button-switches-the-menu
    (:suite :clim3.properties.menus
     :method (clim3-gadgets::heading-event (clim3-gadgets:menu-bar t t)))
  (lambda (bar layer event)
    (if (typep event 'clim3:button-release-event)
        (call-original bar layer
                       (make-instance 'clim3:motion-event
                         :window (clim3:event-window event)
                         :hpos (clim3:event-hpos event)
                         :vpos (clim3:event-vpos event)))
        (call-original bar layer event))))

(define-planted-defect inspect.an-outer-label-copies-a-secret
    (:suite :clim3.properties.inspect :function clim3-inspect::secret-content-p)
  (constantly nil))

(define-planted-defect inspect.every-command-is-active
    (:suite :clim3.properties.inspect :function clim3-inspect::inactive-reason)
  (constantly nil))

(define-planted-defect modal.other-windows-are-not-blocked
    (:suite :clim3.properties.modal :function clim3-framebuffer::input-layer)
  (lambda (entry &key for-focus)
    (let* ((zone (clim3-framebuffer:zone entry))
           (layers (when (typep zone 'clim3:window) (clim3-ext:layers zone))))
      (values (if for-focus (find-if #'clim3-layout::suspends-focus-p layers) (first layers))
              nil))))

(define-planted-defect modal.commands-can-be-supplied
    (:suite :clim3.properties.modal
     :method (clim3-gadgets:call-with-transient-layer (t t t t)))
  (lambda (port window layer thunk)
    (let ((context clim3-ext:*input-context*)
          (table clim3-ext:*command-table*))
      (call-original port window layer
                     (lambda ()
                       (let ((clim3-ext:*input-context* context)
                             (clim3-ext:*command-table* table))
                         (funcall thunk)))))))

(define-planted-defect modal.drags-are-not-cancelled
    (:suite :clim3.properties.modal
     :method (clim3-gadgets:call-with-transient-layer (t t t t)))
  (lambda (port window layer thunk)
    (let ((original (fdefinition 'clim3-framebuffer::end-capture)))
      (sb-ext:without-package-locks
        (setf (fdefinition 'clim3-framebuffer::end-capture) (constantly nil))
        (unwind-protect (call-original port window layer thunk)
          (setf (fdefinition 'clim3-framebuffer::end-capture) original))))))

(define-planted-defect modal.panes-keep-their-text
    (:suite :clim3.properties.modal :function clim3-application::show-documentation)
  (lambda (pane entries prompt default)
    (when (null (clim3:child pane))
      (call-original pane entries prompt default))))

(define-planted-defect fields.the-caret-is-told-in-pixels
    (:suite :clim3.properties.fields :function clim3-framebuffer::wanted-text-input)
  (lambda (entry)
    (destructuring-bind (kind area) (call-original entry)
      (list kind (mapcar (lambda (size)
                           (floor (* size (clim3-framebuffer:window-scale entry))))
                         area)))))

(define-planted-defect edit.undoing-loses-the-object
    (:suite :clim3.properties.edit :function clim3-edit::undo-step)
  (lambda (buffer)
    (dolist (modification (clim3-edit::modifications (first (clim3-edit::undo-steps buffer))))
      (setf (clim3-edit::modification-ended modification) '()))
    (call-original buffer)))

(define-planted-defect edit.objects-survive-a-change
    (:suite :clim3.properties.edit :function clim3-edit::end-extents-if)
  (constantly '()))

(define-planted-defect edit.joined-kills-have-the-first-indices
    (:suite :clim3.properties.edit :function clim3-edit::move-extents)
  (lambda (extents distance)
    (declare (ignore distance))
    extents))

(define-planted-defect edit.indices-count-dropped-newlines
    (:suite :clim3.properties.edit :function clim3-edit::one-line-text)
  (lambda (text)
    (clim3-edit:make-fragment (clim3-edit::one-line (clim3-edit:text-string text))
                              (clim3-edit:text-extents text))))

(define-planted-defect text-objects.pasting-gives-a-string
    (:suite :clim3.properties.text-objects :function clim3-gadgets::text-to-paste)
  (lambda (control)
    (clim3-edit:text-string (call-original control))))

(define-planted-defect text-objects.objects-look-like-text
    (:suite :clim3.properties.text-objects :function clim3-gadgets::visible-extents)
  (constantly '()))

(define-planted-defect text-objects.a-hidden-text-has-objects
    (:suite :clim3.properties.text-objects :function clim3-gadgets::visible-extents)
  (lambda (control)
    (clim3-edit:buffer-extents (clim3-gadgets::buffer control))))

(define-planted-defect text-objects.typing-is-not-told
    (:suite :clim3.properties.text-objects
     :method (clim3-gadgets:selection-changed (clim3-gadgets:text-control)))
  (lambda (control)
    (when (clim3-gadgets:selection-range control)
      (call-original control))))

(define-planted-defect text-objects.a-drag-starts-at-the-old-column
    (:suite :clim3.properties.text-objects :function clim3-gadgets::place-anchor)
  (lambda (control start end unit)
    (flet ((numbers (position)
             (cons (clim3-edit:line position) (clim3-edit:column position))))
      (setf (clim3-gadgets::anchor control)
            (list (numbers start) (numbers end) unit)))))

(define-planted-defect fields.other-windows-get-text-behind-a-layer
    (:suite :clim3.properties.fields :function clim3-framebuffer::offer-text-event)
  (lambda (entry event)
    (clim3-framebuffer::offer-event
     entry (clim3-framebuffer::focus-path entry) event)))

(define-planted-defect modal.the-frame-stays-on-the-first-button
    (:suite :clim3.properties.modal :function clim3-application::return-button)
  #'first)

(define-planted-defect fields.typed-text-is-no-state
    (:suite :clim3.properties.fields :function clim3-update::state-inside-p)
  (constantly nil))

;;; Layers

(define-planted-defect damage.what-a-closed-layer-covered-is-forgotten
    (:suite :clim3.properties.damage
     :function clim3-framebuffer::map-over-child-differences)
  (lambda (function old new)
    (let ((zones (mapcar #'clim3-framebuffer::skeleton-zone
                         (clim3-framebuffer::skeleton-children new))))
      (call-original
       function
       (clim3-framebuffer::make-skeleton
        :children (remove-if (lambda (child)
                               (let ((zone (clim3-framebuffer::skeleton-zone child)))
                                 (and (typep zone 'clim3-ext:layer)
                                      (not (member zone zones)))))
                             (clim3-framebuffer::skeleton-children old)))
       new))))

(define-planted-defect damage.changes-behind-a-closed-layer-are-forgotten
    (:suite :clim3.properties.damage
     :function clim3-framebuffer::map-over-child-differences)
  (lambda (function old new)
    (let* ((zones (mapcar #'clim3-framebuffer::skeleton-zone
                          (clim3-framebuffer::skeleton-children new)))
           (closed (remove-if-not
                    (lambda (child)
                      (let ((zone (clim3-framebuffer::skeleton-zone child)))
                        (and (typep zone 'clim3-ext:layer) (not (member zone zones)))))
                    (clim3-framebuffer::skeleton-children old))))
      (if (null closed)
          (call-original function old new)
          (dolist (child closed)
            (clim3-framebuffer::report-old function child))))))

(define-planted-defect damage.reopened-window-is-thought-to-show-the-pixels
    (:suite :clim3.properties.damage :function clim3-framebuffer::reopen-entry)
  (lambda (entry)
    (let ((hierarchy (clim3-framebuffer::hierarchy entry)))
      (call-original entry)
      (setf (clim3-framebuffer::hierarchy entry) hierarchy))))

(define-planted-defect damage.a-new-title-repaints-the-window
    (:suite :clim3.properties.damage :function clim3-framebuffer::refresh-attributes)
  (lambda (entry)
    (let ((attributes (clim3-framebuffer::attributes entry)))
      (call-original entry)
      (unless (eq attributes (clim3-framebuffer::attributes entry))
        (setf (clim3-framebuffer::hierarchy entry) nil)))))

(define-planted-defect typed-input.moving-the-caret-does-not-count
    (:suite :clim3.properties.typed-input :function clim3-application::follow-contents)
  (lambda (session)
    (unless (equalp (clim3-application::contents session)
                    (clim3-application::known-elements session))
      (call-original session))))

(define-planted-defect typed-input.the-first-of-several-names-is-taken
    (:suite :clim3.properties.typed-input
     :function clim3-presentation::candidates-between)
  (lambda (&rest arguments)
    (let ((candidates (apply #'call-original arguments)))
      (if candidates (list (first candidates)) '()))))

(define-planted-defect typed-input.completing-parses-again
    (:suite :clim3.properties.typed-input :function clim3-presentation::candidates-at)
  (lambda (reading caret)
    (clim3-presentation::read-contents (clim3-presentation::reading-type reading)
                                       (clim3-presentation::elements reading))
    (call-original reading caret)))

(define-planted-defect typed-input.the-last-word-is-replaced
    (:suite :clim3.properties.typed-input :function clim3-presentation::token-around)
  (lambda (reading caret)
    (declare (ignore caret))
    (first (clim3-presentation::tokens reading))))

(define-planted-defect typed-input.a-command-must-be-complete
    (:suite :clim3.properties.typed-input :function clim3-application::read-answer)
  (lambda (session elements)
    (clim3-presentation::read-contents (clim3-application::request-type session)
                                       elements)))

(define-planted-defect typed-input.the-default-stays
    (:suite :clim3.properties.typed-input
     :function clim3-application::request-without-default)
  #'clim3-application::request)

(define-planted-defect typed-fields.the-text-is-enough
    (:suite :clim3.properties.typed-fields :function clim3-application::text-for-object)
  (lambda (object type)
    (clim3:present-to-string object type)))

(define-planted-defect typed-fields.wrong-texts-are-reported
    (:suite :clim3.properties.typed-fields :function clim3-application::objects-of)
  (lambda (reading)
    (list (clim3-presentation::object reading))))

(define-planted-defect typed-fields.an-update-puts-the-object-again
    (:suite :clim3.properties.typed-fields :function clim3-application::told-objects)
  (constantly '(:nothing)))

;; The dialog can be anywhere, but the keys that no field wants do nothing.
(define-planted-defect dialogs.the-frame-wants-no-keys
    (:suite :clim3.properties.dialogs
     :method (clim3:handle-event (clim3-application::dialog-frame
                                  clim3:key-press-event)))
  (constantly nil))

(define-planted-defect dialogs.every-place-is-modal
    (:suite :clim3.properties.dialogs :function clim3-application::usable-place)
  (constantly :modal))

(define-planted-defect dialogs.an-update-empties-the-place
    (:suite :clim3.properties.dialogs
     :method (clim3-ext:own-children-p (clim3:dialog-place)))
  (constantly nil))

(define-planted-defect dialogs.a-wide-place-pulls-the-parts-apart
    (:suite :clim3.properties.dialogs :function clim3-application::zone-for-place)
  (lambda (place title zone)
    (declare (ignore place title))
    zone))

(define-planted-defect dialogs.a-smaller-view-forgets-the-focus
    (:suite :clim3.properties.dialogs :function clim3-gadgets::focus-extent)
  (constantly nil))

(define-planted-defect dialogs.nobody-looks-for-the-place
    (:suite :clim3.properties.dialogs
     :method (clim3-application::misplaced-p (clim3-application::placed-dialog)))
  (constantly nil))

(define-planted-defect dialogs.a-place-keeps-the-last-dialog
    (:suite :clim3.properties.dialogs :function clim3-application::show-innermost-dialog)
  (lambda (place)
    (unless (null (clim3-application::dialog-zones place))
      (call-original place))))

(define-planted-defect dialogs.a-dialog-that-has-moved-has-no-focus
    (:suite :clim3.properties.dialogs :function clim3-application::focus-again)
  (constantly nil))

(define-planted-defect dialogs.texts-are-in-the-zones
    (:suite :clim3.properties.dialogs :function clim3-application::find-controls)
  (lambda (dialog)
    (call-original dialog)
    (loop for entry being the hash-values of (clim3-application::entries dialog)
          do (when (null (clim3-application::control entry))
               (clim3-application::put-text-into-entry entry "")))))

(define-planted-defect dialogs.every-event-evaluates-the-body
    (:suite :clim3.properties.dialogs :function clim3-application::take-contents)
  (lambda (&rest arguments)
    (apply #'call-original arguments)
    t))

(define-planted-defect dialogs.the-body-is-evaluated-once
    (:suite :clim3.properties.dialogs :function clim3-application::outdated-p)
  (constantly nil))

(define-planted-defect dialogs.an-object-ends-the-dialog
    (:suite :clim3.properties.dialogs
     :method (clim3-presentation::supply-to (clim3-application::dialog-request t t t)))
  (lambda (context object label gesture)
    (declare (ignore label gesture))
    (throw (clim3-application::tag (clim3-application::dialog context))
      (list (list 'count object)))))

(define-planted-defect dialogs.the-request-stays-when-a-button-has-the-focus
    (:suite :clim3.properties.dialogs :function clim3-application::set-dialog-requests)
  (lambda (dialog field part-requests &optional (notify-p t))
    (unless (null field)
      (call-original dialog field part-requests notify-p))))

(define-planted-defect dialogs.done-does-not-look-for-missing-values
    (:suite :clim3.properties.dialogs :function clim3-application::unfinished-p)
  (constantly nil))

(define-planted-defect dialogs.each-evaluation-has-new-types
    (:suite :clim3.properties.dialogs :function clim3-application::type-for-entry)
  (lambda (entry designator)
    (declare (ignore entry))
    (clim3:ptype designator)))

(define-planted-defect dialogs.the-hint-is-only-the-type
    (:suite :clim3.properties.dialogs :function clim3-application::hint-for-entry)
  (lambda (entry)
    (clim3-application::sentence
     (clim3-presentation:type-description (clim3-application::entry-type entry)))))

(define-planted-defect dialogs.only-the-gadget-itself-has-the-focus
    (:suite :clim3.properties.dialogs :function clim3-application::find-focusable)
  (lambda (predicate control)
    (and (typep control 'clim3:focusable)
         (funcall predicate control)
         control)))

(define-planted-defect dialogs.an-old-gadget-counts
    (:suite :clim3.properties.dialogs :function clim3-application::shown-gadget-p)
  (constantly t))

(define-planted-defect dialogs.gadgets-are-only-shown
    (:suite :clim3.properties.dialogs :function clim3-application::note-object)
  (constantly nil))

(define-planted-defect dialogs.another-style-starts-empty
    (:suite :clim3.properties.dialogs :function clim3-application::change-style)
  (lambda (entry style)
    (setf (clim3-application::style entry) style)))

(define-planted-defect dialogs.complaints-are-ignored
    (:suite :clim3.properties.dialogs :function clim3-application::find-complaints)
  (constantly '()))

(define-planted-defect dialogs.no-neighbor-gets-the-focus
    (:suite :clim3.properties.dialogs :function clim3-application::focus-neighbor)
  (lambda (dialog entry before)
    (declare (ignore entry before))
    (clim3-application::leave-fields dialog)))

(define-planted-defect dialogs.a-composition-moves-with-the-focus
    (:suite :clim3.properties.dialogs :function clim3-gadgets::cancel-input)
  (constantly nil))

(define-planted-defect dialogs.sliders-have-no-number
    (:suite :clim3.properties.dialogs :function clim3-gadgets::show-value)
  (constantly nil))

(define-planted-defect outlines.curves-are-lines
    (:suite :clim3.properties.outlines :function clim3-outline::curve-to)
  (lambda (sink x1 y1 x2 y2 x y)
    (declare (ignore x1 y1 x2 y2))
    (clim3-outline::line-to sink x y)))

(define-planted-defect outlines.weight-is-ignored
    (:suite :clim3.properties.outlines :function clim3-outline::normalized-position)
  (lambda (fvar avar weight)
    (declare (ignore weight))
    (call-original fvar avar 400)))

(define-planted-defect outlines.last-character-stands-for-the-rest
    (:suite :clim3.properties.outlines :function clim3-outline::mapped-glyph)
  (lambda (map format code)
    (max 1 (call-original map format code))))

(define-planted-defect outlines.points-can-be-anywhere
    (:suite :clim3.properties.outlines :function clim3-outline::note-point)
  (lambda (sink x y)
    (setf (clim3-outline::sink-x sink) (* 1d300 x)
          (clim3-outline::sink-y sink) (* 1d300 y))))

(define-planted-defect fallback.no-other-font-is-used
    (:suite :clim3.properties.fallback :function clim3-fonts::search-glyph)
  (constantly nil))

(define-planted-defect fallback.failures-are-forgotten
    (:suite :clim3.properties.fallback :function clim3-fonts::search-glyph)
  (lambda (generic face char patient-p)
    (let ((key (list generic face char)))
      (unless (gethash key clim3-fonts::*found-glyphs*)
        (remhash key clim3-fonts::*found-glyphs*))
      (call-original generic face char patient-p))))

(define-planted-defect fallback.the-font-used-last-is-preferred
    (:suite :clim3.properties.fallback :function clim3-fonts::search-glyph)
  (let ((last nil))
    (lambda (generic face char patient-p)
      (let ((index (and last (clim3-outline:glyph-index last char))))
        (if index
            (list last index)
            (let ((found (call-original generic face char patient-p)))
              (when found (setf last (first found)))
              found))))))

(define-planted-defect fallback.high-fonts-keep-their-size
    (:suite :clim3.properties.fallback :function clim3-fonts::fitting-factor)
  (constantly 1))

(define-planted-defect fallback.each-character-has-its-own-size
    (:suite :clim3.properties.fallback :function clim3-truetype:instantiate-foreign-glyph)
  (lambda (font index outline pixel-size &rest limits)
    (apply #'call-original font index outline (- pixel-size (/ index 10)) limits)))

(define-planted-defect fallback.accents-take-space
    (:suite :clim3.properties.fallback :function clim3-fonts::advance)
  (lambda (font glyph char)
    (if (clim3-characters:combining-p char)
        3
        (call-original font glyph char))))

(define-planted-defect fallback.accents-stay-where-the-font-has-them
    (:suite :clim3.properties.fallback :function clim3-fonts::mark-shift)
  (lambda (font mark edges ink advance)
    (declare (ignore font mark edges ink))
    (values advance 0)))

(define-planted-defect fallback.answers-can-fill-the-memory
    (:suite :clim3.properties.fallback :function clim3-fonts::read-answer)
  (lambda (stream end)
    (let ((clim3-fonts::*maximum-answer* (expt 2 27)))
      (call-original stream end))))

(define-planted-defect fallback.only-the-start-of-an-answer-is-read
    (:suite :clim3.properties.fallback :function clim3-fonts::read-answer)
  (lambda (stream end)
    (let ((answer (call-original stream end)))
      (subseq answer 0 (min 65536 (length answer))))))

(define-planted-defect fallback.fontconfig-has-all-the-time
    (:suite :clim3.properties.fallback :function clim3-fonts::short-wait)
  (constantly 10))

(define-planted-defect fallback.each-style-waits-again
    (:suite :clim3.properties.fallback :function clim3-fonts::short-wait)
  (constantly 1))

(define-planted-defect fallback.late-answers-are-ignored
    (:suite :clim3.properties.fallback :function clim3-fonts::late-answer-p)
  (constantly nil))

(define-planted-defect fallback.nobody-says-that-an-answer-is-there
    (:suite :clim3.properties.fallback :function clim3-framebuffer::wake-event-loops)
  (constantly nil))

(define-planted-defect fallback.late-glyphs-have-the-width-of-a-box
    (:suite :clim3.properties.fallback :function clim3-ext:text-dimensions-changed)
  (constantly nil))

(define-planted-defect fallback.fonts-of-styles-are-not-waited-for
    (:suite :clim3.properties.fallback :function clim3-fonts::find-font-file)
  (lambda (filename patient-p)
    (declare (ignore patient-p))
    (call-original filename nil)))

(define-planted-defect fallback.programs-go-on
    (:suite :clim3.properties.fallback :function clim3-fonts::end-process)
  (constantly nil))

(define-planted-defect pdf.fonts-are-not-waited-for
    (:suite :clim3.properties.pdf :function clim3-fonts::call-with-patient-fonts)
  (lambda (function fonts)
    (declare (ignore fonts))
    (funcall function)))

(define-planted-defect pdf.window-keeps-its-boxes
    (:suite :clim3.properties.pdf :function clim3-fonts:wait-for-late-answers)
  (constantly nil))

(define-planted-defect fallback.old-places-are-remembered
    (:suite :clim3.properties.fallback :function clim3-fonts::forget-installed-fonts)
  (constantly nil))

(define-planted-defect damage.accents-are-as-high-as-their-letters
    (:suite :clim3.properties.damage :function clim3-fonts::text-ink-rows)
  (lambda (metrics text)
    (call-original metrics (remove-if #'clim3-characters:combining-p text))))

(define-planted-defect paragraph.lines-are-as-high-as-their-letters
    (:suite :clim3.properties.damage :function clim3-text::ink-rows)
  (lambda (paragraph)
    (let ((metrics (clim3-fonts:font-metrics clim3:*port*
                                             (clim3-text::style paragraph))))
      (values (- (clim3-fonts:metrics-ascent metrics))
              (clim3-fonts:metrics-depth metrics)))))

(define-planted-defect paragraph.parts-start-where-they-did-before
    (:suite :clim3.properties.damage :function clim3-text::paragraph-lines-for-width)
  (lambda (paragraph width)
    (let ((lines (call-original paragraph width)))
      (loop for line across lines
            for old-line across (clim3-text::words-lines
                                 (clim3-text::arrangement paragraph))
            do (when (and (= (clim3-text::line-start line) (clim3-text::line-start old-line))
                          (= (clim3-text::line-end line) (clim3-text::line-end old-line)))
                 (setf (clim3-text::line-painted-parts line)
                       (clim3-text::line-painted-parts old-line))))
      lines)))

(define-planted-defect limits.every-line-is-painted
    (:suite :clim3.properties.limits :function clim3-text::lines-to-paint)
  (lambda (paragraph lines)
    (declare (ignore paragraph))
    (values 0 (length lines))))

(define-planted-defect marks.every-method-is-noted
    (:suite :clim3.properties.marks :function clim3-zone::noted-p)
  (lambda (thing class)
    (call-original thing class)
    t))

(define-planted-defect marks.children-are-not-asked-about
    (:suite :clim3.properties.marks :function clim3-zone::children-noted-p)
  (lambda (zone)
    (values t (nth-value 1 (call-original zone)))))

;;; What can go wrong when nodes are kept

(define-planted-defect marks.a-kept-node-can-be-elsewhere
    (:suite :clim3.properties.marks :function clim3-framebuffer::same-as-current-place-p)
  (lambda (place)
    (not (null place))))

(define-planted-defect marks.lists-are-forgotten-during-the-walk
    (:suite :clim3.properties.marks :function clim3-framebuffer::forget-remaining-lists)
  (lambda (listed-children)
    (mapc #'clim3-zone::forget-listed-children listed-children)))

(define-planted-defect marks.remaining-lists-are-kept
    (:suite :clim3.properties.marks :function clim3-framebuffer::forget-remaining-lists)
  (constantly nil))

(define-planted-defect marks.kept-nodes-are-not-examined
    (:suite :clim3.properties.marks :function clim3-framebuffer::examine-kept-node)
  (constantly nil))

(define-planted-defect marks.unknown-looks-are-not-reached
    (:suite :clim3.properties.marks :function clim3-framebuffer::leads-to-asking-p)
  (lambda (skeleton)
    (or (clim3-framebuffer::skeleton-asked-p skeleton)
        (not (null (clim3-framebuffer::skeleton-asked-children skeleton))))))

(define-planted-defect marks.other-visible-children-are-not-noticed
    (:suite :clim3.properties.marks :function clim3-framebuffer::find-children-to-enter)
  (lambda (&rest arguments)
    (values (apply #'call-original arguments))))

(define-planted-defect marks.a-node-in-a-unit-is-replaced
    (:suite :clim3.properties.marks :function clim3-framebuffer::replace-children)
  (lambda (skeleton pairs)
    (let ((clim3-framebuffer::*below-unit-p* nil))
      (call-original skeleton pairs))))

(define-planted-defect marks.dropped-zones-keep-their-nodes
    (:suite :clim3.properties.marks :function clim3-framebuffer::drop-node)
  (constantly nil))

(define-planted-defect marks.many-marked-children-are-not-looked-at
    (:suite :clim3.properties.marks :function clim3-framebuffer::keep-node)
  (lambda (skeleton zone listed-children &rest arguments)
    (if (clim3-framebuffer::too-many-to-enter-p listed-children)
        skeleton
        (apply #'call-original skeleton zone listed-children arguments))))

(define-planted-defect marks.nothing-is-alive
    (:suite :clim3.properties.marks :function clim3-framebuffer::alive-p)
  (constantly nil))

(define-planted-defect marks.a-node-is-alive-without-its-parent
    (:suite :clim3.properties.marks :function clim3-framebuffer::alive-p)
  (lambda (skeleton)
    (eq (clim3-zone::node (clim3-framebuffer::skeleton-zone skeleton)) skeleton)))

(define-planted-defect marks.nodes-do-not-know-their-new-parent
    (:suite :clim3.properties.marks :function clim3-framebuffer::adopt-children)
  #'identity)

(define-planted-defect marks.children-are-dropped-before-their-parent
    (:suite :clim3.properties.marks :function clim3-framebuffer::drop-node)
  (lambda (skeleton)
    (unless (or (clim3-framebuffer::alive-p skeleton)
                (clim3-framebuffer::replaced-p skeleton))
      (mapc #'clim3-framebuffer::drop-node
            (clim3-framebuffer::skeleton-children skeleton))
      (let ((zone (clim3-framebuffer::skeleton-zone skeleton)))
        (when (eq (clim3-zone::node zone) skeleton)
          (setf (clim3-zone::node zone) nil))))))

(define-planted-defect marks.a-disturbed-update-counts
    (:suite :clim3.properties.marks :function clim3-framebuffer::undisturbed-p)
  (constantly t))

(define-planted-defect marks.the-check-forgets-the-order-of-children
    (:suite :clim3.properties.marks :function clim3-framebuffer::same-children-now-p)
  (constantly t))

(define-planted-defect marks.scrolling-is-not-noticed
    (:suite :clim3.properties.marks :function clim3-framebuffer::everything-changes-p)
  (constantly nil))

(define-planted-defect marks.one-large-update-is-enough
    (:suite :clim3.properties.marks :function clim3-framebuffer::everything-changes-p)
  (lambda (entry)
    (>= (clim3-framebuffer::complete-update-count entry) 1)))

(defun layout-with-fault (fault)
  "A function that lays out what has changed, except for what FAULT says."
  (labels ((lay-out (zone)
             (let* ((node (clim3-framebuffer::current-node zone clim3-framebuffer::*life*))
                    (due-p (or (and (null node) (not (eq fault :new)))
                               (and node (clim3-framebuffer::skeleton-asked-p node)
                                    (not (eq fault :asked)))
                               (and (clim3-zone::has-marks-p zone)
                                    (clim3-zone::marked-p zone clim3-zone::+layout-needed+)
                                    (not (eq fault :marked)))
                               (eq fault :everything))))
               (when due-p
                 (clim3-port::lay-out-zone zone))
               (if (or due-p (null node)
                       (not (or (eq fault :moved)
                                (clim3-framebuffer::same-as-current-place-p
                                 (clim3-framebuffer::skeleton-place node)))))
                   (clim3-port::map-over-children-in-place #'lay-out zone)
                   (dolist (child (append
                                   (unless (eq fault :listed)
                                     (clim3-zone::listed-children zone))
                                   (unless (eq fault :asked-below)
                                     (mapcar #'clim3-framebuffer::skeleton-zone
                                             (clim3-framebuffer::skeleton-asked-children
                                              node)))))
                     (when (eq (clim3-ext:parent child) zone)
                       (clim3:with-zone child
                         (lay-out child))))))))
    #'lay-out))

(define-planted-defect marks.zones-that-come-into-view-are-not-laid-out
    (:suite :clim3.properties.marks :function clim3-framebuffer::lay-out-changed-zones)
  (layout-with-fault :new))

(define-planted-defect marks.asked-zones-are-not-laid-out
    (:suite :clim3.properties.marks :function clim3-framebuffer::lay-out-changed-zones)
  (layout-with-fault :asked))

(define-planted-defect marks.marked-zones-are-not-laid-out
    (:suite :clim3.properties.marks :function clim3-framebuffer::lay-out-changed-zones)
  (layout-with-fault :marked))

(define-planted-defect marks.nothing-is-laid-out-below-a-zone-that-moved
    (:suite :clim3.properties.marks :function clim3-framebuffer::lay-out-changed-zones)
  (layout-with-fault :moved))

(define-planted-defect marks.listed-zones-are-not-laid-out
    (:suite :clim3.properties.marks :function clim3-framebuffer::lay-out-changed-zones)
  (layout-with-fault :listed))

(define-planted-defect marks.nothing-is-laid-out-on-the-way-to-asked-zones
    (:suite :clim3.properties.marks :function clim3-framebuffer::lay-out-changed-zones)
  (layout-with-fault :asked-below))

(define-planted-defect marks.a-node-is-believed-about-who-must-be-asked
    (:suite :clim3.properties.marks :function clim3-framebuffer::asked-now-p)
  (lambda (zone node)
    (declare (ignore zone))
    (clim3-framebuffer::skeleton-asked-p node)))

(define-planted-defect marks.changed-zones-are-laid-out-in-any-order
    (:suite :clim3.properties.marks :function clim3-framebuffer::in-order-of-children)
  (lambda (children zone)
    (declare (ignore zone))
    children))

(define-planted-defect marks.changed-zones-are-laid-out-in-the-order-of-depth
    (:suite :clim3.properties.marks :function clim3-framebuffer::in-order-of-children)
  (lambda (children zone)
    (let ((found '()))
      (clim3-ext:map-over-children-top-to-bottom
       (lambda (child)
         (when (member child children :test #'eq)
           (push child found)))
       zone)
      (nreverse found))))

(define-planted-defect limits.every-zone-is-laid-out
    (:suite :clim3.properties.limits :function clim3-framebuffer::lay-out-changed-zones)
  (layout-with-fault :everything))

(define-planted-defect marks.definitions-of-sizes-are-not-noticed
    (:suite :clim3.properties.marks :function clim3-zone::size-definition-count)
  (constantly 0))

(define-planted-defect marks.every-track-of-a-slider-is-believed
    (:suite :clim3.properties.marks
     :method (clim3-ext:changes-noted-p (clim3-gadgets::slider-track)))
  (constantly t))

(define-planted-defect marks.the-check-overlooks-places-that-nobody-can-see
    (:suite :clim3.properties.marks
     :function clim3-framebuffer::check-places-of-children)
  (constantly nil))

(define-planted-defect marks.new-zones-do-not-count
    (:suite :clim3.properties.marks :function clim3-framebuffer::note-round)
  (lambda (entry old new)
    (let ((clim3-framebuffer::*round*
            (and clim3-framebuffer::*round*
                 (copy-structure clim3-framebuffer::*round*))))
      (when clim3-framebuffer::*round*
        (setf (clim3-framebuffer::round-new-nodes clim3-framebuffer::*round*) '()))
      (call-original entry old new))))

(define-planted-defect marks.the-last-round-of-an-update-counts
    (:suite :clim3.properties.marks :function clim3-framebuffer::note-round)
  (lambda (entry old new)
    (declare (ignore old))
    (let ((count (if (null clim3-framebuffer::*round*)
                     0
                     (+ (length (clim3-framebuffer::round-replacements
                                 clim3-framebuffer::*round*))
                        (length (clim3-framebuffer::round-new-nodes
                                 clim3-framebuffer::*round*))))))
      (setf (clim3-framebuffer::largest-damage-size entry)
            (clim3-framebuffer::damage-size entry))
      (setf (clim3-framebuffer::most-nodes-made-p entry)
            (and (> count clim3-framebuffer::*many-nodes*)
                 (> (* 2 count) (clim3-framebuffer::count-nodes new)))))))

(define-planted-defect marks.another-class-loses-the-lists
    (:suite :clim3.properties.marks
     :method (change-class :before (clim3-ext:update-mixin t)))
  (lambda (zone new-class &key &allow-other-keys)
    (declare (ignore new-class))
    (clim3-zone::leave-parent zone)
    (clim3-zone::forget-listed-children zone)))

(define-planted-defect marks.revisions-begin-again
    (:suite :clim3.properties.marks
     :method (update-instance-for-different-class :after (t clim3-ext:update-mixin)))
  (lambda (previous current &key &allow-other-keys)
    (unless (typep previous 'clim3-ext:update-mixin)
      (clim3-zone::list-changed-children current))
    (clim3-ext:note-changed current)
    (clim3-zone::mark-parent current clim3-zone::+new-zone+)))

(define-planted-defect marks.a-class-with-marks-does-not-look-for-them
    (:suite :clim3.properties.marks :function clim3-zone::list-changed-children)
  (constantly nil))

(define-planted-defect marks.a-given-up-node-leads-to-its-parent
    (:suite :clim3.properties.marks :function clim3-framebuffer::finish-round)
  (lambda (round)
    (let ((parents (loop for (old . new) in (clim3-framebuffer::round-replacements round)
                         collect (cons old new))))
      (call-original round)
      (loop for (old . new) in parents
            do (setf (clim3-framebuffer::skeleton-parent old) new)))))

(define-planted-defect marks.new-children-are-not-given-up
    (:suite :clim3.properties.marks :function clim3-framebuffer::give-up-round)
  (lambda (round skeleton)
    (setf (clim3-framebuffer::round-new-nodes round) '())
    (call-original round skeleton)))

(define-planted-defect marks.an-update-inherits-the-state-of-its-caller
    (:suite :clim3.properties.marks :function clim3-framebuffer:update-entry)
  (lambda (entry &key force)
    (unwind-protect (clim3-framebuffer::update-connected-entry entry force)
      (unless (clim3-framebuffer::connected-p entry)
        (clim3-framebuffer::let-go-of-window entry)))))

(define-planted-defect marks.a-round-goes-on-with-nodes-that-are-gone
    (:suite :clim3.properties.marks :function clim3-framebuffer::abandon-round)
  (constantly nil))

(define-planted-defect marks.a-check-is-never-disturbed
    (:suite :clim3.properties.marks :function clim3-framebuffer::check-disturbed-p)
  (constantly nil))

(define-planted-defect marks.a-check-compares-marks-with-an-old-skeleton
    (:suite :clim3.properties.marks :function clim3-framebuffer::call-without-vain-marks)
  (lambda (function skeleton)
    (let ((revisions (clim3-framebuffer::sum-of-revisions skeleton)))
      (multiple-value-prog1 (funcall function)
        (when (and (= revisions (clim3-framebuffer::sum-of-revisions skeleton))
                   (clim3-framebuffer::marked-in-vain-p skeleton))
          (clim3-framebuffer::remove-marks skeleton))))))

(define-planted-defect marks.moves-of-zones-without-a-node-do-not-count
    (:suite :clim3.properties.marks :function clim3-zone::in-window-p)
  (lambda (zone)
    (not (null (clim3-zone::node zone)))))

(define-planted-defect marks.moves-of-zones-without-marks-do-not-count
    (:suite :clim3.properties.marks :function clim3-zone::note-move)
  (lambda (zone)
    (when (and clim3-zone::*moves-count-p*
               (clim3-zone::has-marks-p zone)
               (clim3-zone::in-window-p zone))
      (clim3-zone::count-up clim3-zone::*moves*))))

(define-planted-defect marks.a-mark-in-any-window-counts
    (:suite :clim3.properties.marks :function clim3-framebuffer::changed-since-layout-p)
  (lambda (zone)
    (declare (ignore zone))
    (/= clim3-framebuffer::*marks-before*
        (clim3-zone::counter-value clim3-zone::*marks-set*))))

(define-planted-defect marks.nothing-that-was-painted-is-doubtful
    (:suite :clim3.properties.marks :function clim3-framebuffer::doubtful-areas)
  (constantly '()))

(define-planted-defect marks.a-child-without-marks-is-not-noted
    (:suite :clim3.properties.marks :function clim3-zone::note-child-without-marks)
  (constantly nil))

(define-planted-defect marks.moves-during-a-round-are-not-noticed
    (:suite :clim3.properties.marks :function clim3-framebuffer::moved-p)
  (constantly nil))

(define-planted-defect marks.other-windows-do-not-hear-of-a-disturbance
    (:suite :clim3.properties.marks :function clim3-framebuffer::undisturbed-p)
  (lambda (entry)
    (prog1 (call-original entry)
      (setf clim3-framebuffer::*moves-before* nil))))

(define-planted-defect marks.an-interruption-that-was-caught-is-not-noticed
    (:suite :clim3.properties.marks :function clim3-framebuffer::undisturbed-p)
  (lambda (entry)
    (unless (null clim3-framebuffer::*round*)
      (setf (clim3-framebuffer::round-depth clim3-framebuffer::*round*) 0))
    (call-original entry)))

(define-planted-defect marks.a-parent-without-marks-keeps-its-nodes
    (:suite :clim3.properties.marks :function clim3-framebuffer::alive-p)
  (lambda (skeleton)
    (let ((parent (clim3-framebuffer::skeleton-parent skeleton)))
      (if (or (null parent)
              (clim3-zone::has-marks-p (clim3-framebuffer::skeleton-zone parent)))
          (call-original skeleton)
          t))))

(define-planted-defect marks.asked-children-are-not-checked
    (:suite :clim3.properties.marks :function clim3-framebuffer::check-asked-children)
  (constantly nil))

(define-planted-defect marks.replaced-nodes-are-not-given-up
    (:suite :clim3.properties.marks :function clim3-framebuffer::give-up-round)
  (lambda (round skeleton)
    (declare (ignore round))
    (clim3-framebuffer::take-nodes skeleton)))

(define-planted-defect marks.nodes-stay-when-zones-disappear
    (:suite :clim3.properties.marks :function clim3-framebuffer::take-nodes)
  (constantly nil))

(define-planted-defect marks.new-nodes-are-taken-as-well
    (:suite :clim3.properties.marks :function clim3-framebuffer::take-nodes)
  (lambda (skeleton)
    (let ((zone (clim3-framebuffer::skeleton-zone skeleton)))
      (when (clim3-zone::has-marks-p zone)
        (setf (clim3-zone::node zone) nil)))
    (mapc #'clim3-framebuffer::take-nodes
          (clim3-framebuffer::skeleton-children skeleton))))

(define-planted-defect marks.every-skeleton-has-the-same-life
    (:suite :clim3.properties.marks :function clim3-framebuffer::make-life)
  (constantly '(nil)))

(define-planted-defect marks.only-the-parent-hears-of-a-change
    (:suite :clim3.properties.marks :function clim3-zone::mark)
  (lambda (zone marks)
    (setf (clim3-zone::marks zone) (logior (clim3-zone::marks zone) marks))
    (let ((parent (clim3-ext:parent zone)))
      (when (and (clim3:zone-p parent)
                 (not (clim3-zone::marked-p zone clim3-zone::+listed+)))
        (clim3-zone::link-to-parent zone parent)))))

(define-planted-defect marks.a-zone-that-leaves-stays-in-the-list
    (:suite :clim3.properties.marks :function clim3-zone::leave-parent)
  (lambda (zone)
    (setf (clim3-zone::marked-p zone clim3-zone::+listed+) nil)
    (clim3-zone::mark-parent zone clim3-zone::+new-zone+)))

(define-planted-defect marks.a-zone-is-marked-as-seen-too-late
    (:suite :clim3.properties.marks
     :function clim3-framebuffer::build-visible-hierarchy)
  (lambda (zone &rest arguments)
    (multiple-value-prog1 (apply #'call-original zone arguments)
      (clim3-zone::unmark zone clim3-zone::+look-changed+)
      (clim3-zone::forget-listed-children zone))))

(define-planted-defect marks.late-layouts-are-forgotten
    (:suite :clim3.properties.marks :function clim3-framebuffer::call-looking-at-zones)
  (lambda (function)
    (call-original (lambda ()
                     (prog1 (funcall function)
                       (setf clim3-framebuffer::*late-zones* '()))))))

(define-planted-defect marks.a-menu-bar-does-not-mark-its-cover
    (:suite :clim3.properties.marks :function clim3-gadgets::map-over-parts)
  (lambda (function gadget)
    (when (typep gadget 'clim3-ext:compound-mixin)
      (clim3-ext:map-over-children
       (lambda (child)
         (when (typep child 'clim3-gadgets::part)
           (funcall function child)))
       gadget))))

(define-planted-defect color.setters-always-paint
    (:suite :clim3.properties.color :function clim3-zone::mark-changed)
  #'clim3-ext:note-changed)

(define-planted-defect marks.marks-set-while-asking-are-lost
    (:suite :clim3.properties.marks :function clim3-framebuffer::ask-zones)
  (lambda (skeleton)
    (let ((root (clim3-framebuffer::skeleton-zone skeleton)))
      (prog1 (call-original skeleton)
        (clim3-zone::unmark root clim3-zone::+new-zone+)
        (clim3-zone::forget-listed-children root)))))

(define-planted-defect marks.late-marks-count-as-changes
    (:suite :clim3.properties.marks
     :method ((setf clim3-framebuffer::marked-late-p)
              (t clim3-framebuffer::zone-entry)))
  (lambda (late-p entry)
    (declare (ignore late-p entry))
    nil))

(define-planted-defect marks.unknown-zones-are-a-reason-to-paint
    (:suite :clim3.properties.marks :function clim3-framebuffer::same-hierarchy-p)
  (lambda (old new &optional unknown-p)
    (declare (ignore unknown-p))
    (call-original old new)))

(define-planted-defect marks.no-second-round
    (:suite :clim3.properties.marks :function clim3-framebuffer:update-entry)
  (lambda (entry &rest arguments)
    (let ((clim3-framebuffer::*maximum-update-rounds* 1))
      (apply #'call-original entry arguments))))

(define-planted-defect marks.an-error-leaves-the-old-hierarchy
    (:suite :clim3.properties.marks :function clim3-framebuffer::update-entry-once)
  (lambda (entry force)
    (let ((hierarchy (clim3-framebuffer::hierarchy entry))
          (done-p nil))
      (unwind-protect (multiple-value-prog1 (call-original entry force)
                        (setf done-p t))
        (unless done-p
          (setf (clim3-framebuffer::hierarchy entry) hierarchy))))))

(define-planted-defect marks.commands-are-functions
    (:suite :clim3.properties.marks
     :method (clim3-ext:changes-noted-p (clim3-gadgets::cover)))
  (lambda (cover)
    (declare (ignore cover))
    t))

(define-planted-defect marks.definitions-never-change
    (:suite :clim3.properties.marks :function clim3-zone::display-environment)
  (lambda ()
    (cons 0 (rest (call-original)))))

(define-planted-defect marks.nothing-is-checked
    (:suite :clim3.properties.marks :function clim3-framebuffer::check-nothing-changed)
  (lambda (&rest arguments)
    (declare (ignore arguments))
    nil))

(define-planted-defect marks.every-zone-is-asked
    (:suite :clim3.properties.marks :function clim3-framebuffer::find-zones-to-ask)
  (lambda (skeleton)
    (prog1 (call-original skeleton)
      (setf (clim3-framebuffer::skeleton-asked-p skeleton) t))))

(define-planted-defect marks.nobody-looks-for-zones-to-ask
    (:suite :clim3.properties.marks :function clim3-framebuffer::zones-to-ask-known-p)
  (constantly t))

(define-planted-defect marks.trust-is-inherited
    (:suite :clim3.properties.marks :function clim3-zone::declared-zone-class-p)
  (lambda (class)
    (some #'call-original (sb-mop:class-precedence-list class))))

(define-planted-defect marks.objects-are-believed
    (:suite :clim3.properties.marks :method (clim3-ext:object-noted-p (t)))
  (constantly t))

(define-planted-defect marks.readers-of-objects-are-believed
    (:suite :clim3.properties.marks :method (clim3-ext:object-noted-p (t)))
  (lambda (object)
    (clim3-zone::declared-p (class-of object))))

(define-planted-defect marks.a-captured-gadget-is-not-marked
    (:suite :clim3.properties.marks :function clim3-update::copy-functions)
  (lambda (old new)
    (loop with info = (clim3-update::zone-info old)
          for location across (clim3-update::info-locations info)
          for role across (clim3-update::info-roles info)
          for value = (clim3-update::slot-at new location)
          when (or (functionp value) (eq role :invisible))
            do (setf (clim3-update::slot-at old location) value))))

(define-planted-defect marks.a-new-method-counts-as-plain
    (:suite :clim3.properties.marks :function clim3-zone::compute-child-noted-p)
  (lambda (class)
    (let ((clim3-zone::*plain-methods*
            (loop for function in clim3-zone::*child-functions*
                  append (clim3-zone::methods-for-class
                          function (find-class 'clim3:standard-zone)))))
      (call-original class))))

(define-planted-defect marks.only-the-last-argument-counts
    (:suite :clim3.properties.marks :function clim3-zone::methods-for-class)
  (lambda (function class)
    (let ((clim3-zone::*object-first-functions* '()))
      (call-original function class))))

(define-planted-defect marks.unknown-looks-are-only-marked
    (:suite :clim3.properties.marks :function clim3-zone::mark-changed)
  (lambda (zone)
    (clim3-zone::mark zone clim3-zone::+new-zone+)))

(define-planted-defect marks.the-bar-of-a-slider-is-forgotten
    (:suite :clim3.properties.marks
     :method ((setf clim3-gadgets:value) :before (t clim3-gadgets:slider)))
  (lambda (new-value slider)
    (clim3-gadgets::check-slider-value slider new-value)
    (unless (eql new-value (clim3-gadgets:value slider))
      (clim3-zone::mark-changed (clim3-gadgets::track slider)))))

(define-planted-defect marks.functions-never-paint
    (:suite :clim3.properties.marks :function clim3-update::same-look-p)
  (lambda (new-value old-value zone)
    (or (and (functionp new-value) (functionp old-value)
             (not (eq (clim3-zone::declared-zone-class-p (class-of zone)) t)))
        (call-original new-value old-value zone))))

(define-planted-defect marks.scales-of-children-are-not-compared
    (:suite :clim3.properties.marks :function clim3-framebuffer::different-aspect)
  (lambda (skeleton zone)
    (let ((aspect (call-original skeleton zone)))
      (if (and (eq aspect :scale)
               (= (clim3-framebuffer::skeleton-scale skeleton) (clim3-ext:scale zone)))
          nil
          aspect))))

(define-planted-defect marks.zones-are-asked-somewhere-else
    (:suite :clim3.properties.marks :function clim3-framebuffer::call-in-place-of)
  (lambda (skeleton function)
    (declare (ignore skeleton))
    (funcall function)))

(define-planted-defect marks.detached-zones-remember-nothing
    (:suite :clim3.properties.marks
     :method ((setf clim3-ext:parent) :before (null clim3-ext:client-mixin)))
  (constantly nil))

(define-planted-defect marks.the-style-of-the-theme-is-not-a-measure
    (:suite :clim3.properties.marks :function clim3-gadgets::theme-text-measures)
  (constantly nil))

(define-planted-defect marks.registered-fonts-are-not-new
    (:suite :clim3.properties.marks :function clim3-fonts:register-font-family)
  (lambda (&rest arguments)
    (prog1 (apply #'call-original arguments)
      (decf clim3-fonts::*font-generation*))))

(define-planted-defect marks.only-one-more-round
    (:suite :clim3.properties.marks :function clim3-framebuffer:update-entry)
  (lambda (entry &rest arguments)
    (let ((clim3-framebuffer::*maximum-update-rounds* 2))
      (apply #'call-original entry arguments))))

(define-planted-defect marks.the-same-list-is-believed
    (:suite :clim3.properties.marks :function clim3-zone::certainly-same-children-p)
  (lambda (new-children zone)
    (or (and (consp new-children)
             (eq new-children (clim3:children zone)))
        (call-original new-children zone))))

(define-planted-defect marks.children-are-always-new
    (:suite :clim3.properties.marks :function clim3-zone::certainly-same-children-p)
  (constantly nil))

(define-planted-defect marks.methods-for-some-arguments-are-overlooked
    (:suite :clim3.properties.marks :function clim3-zone::methods-for-class)
  (lambda (function class)
    (remove-if-not (lambda (method)
                     (every (lambda (specializer) (eq specializer (find-class 't)))
                            (butlast (sb-mop:method-specializers method))))
                   (call-original function class))))

(define-planted-defect marks.nobody-asks-for-a-baseline
    (:suite :clim3.properties.marks :method (clim3-ext:child-noted-p (clim3:at)))
  (constantly t))

(define-planted-defect marks.parents-are-never-asked
    (:suite :clim3.properties.marks :function clim3-zone::compute-child-noted-p)
  (constantly t))

(define-planted-defect marks.zones-below-stay-listed
    (:suite :clim3.properties.marks :function clim3-zone::forget-listed-children)
  (lambda (zone)
    (loop for child = (clim3-zone::first-listed zone) then next
          until (null child)
          for next = (clim3-zone::next-listed child)
          do (setf (clim3-zone::next-listed child) nil
                   (clim3-zone::previous-listed child) nil
                   (clim3-zone::marked-p child clim3-zone::+listed+) nil))
    (setf (clim3-zone::first-listed zone) nil)))

(define-planted-defect marks.old-measures-of-texts-are-kept
    (:suite :clim3.properties.marks
     :function clim3-framebuffer::refresh-text-measures)
  (constantly nil))

(define-planted-defect marks.changed-arrays-are-not-painted
    (:suite :clim3.properties.marks
     :method (clim3-ext:note-changed (clim3-ext:update-mixin)))
  (lambda (zone)
    (clim3-zone::mark zone clim3-zone::+new-zone+)
    zone))

(define-planted-defect marks.other-functions-look-the-same
    (:suite :clim3.properties.marks :function clim3-update::same-look-p)
  (lambda (new-value old-value zone)
    (or (call-original new-value old-value zone)
        (and (functionp new-value) (functionp old-value)))))

(define-planted-defect paragraph.lines-begin-with-punctuation
    (:suite :clim3.properties.paragraph :function clim3-characters::break-between-p)
  (lambda (before after)
    (declare (ignore before))
    (not (clim3-characters:combining-p after))))

(define-planted-defect paragraph.accents-begin-a-line
    (:suite :clim3.properties.paragraph :function clim3-text::combining-at-p)
  (constantly nil))

(define-planted-defect edit.accents-are-characters
    (:suite :clim3.properties.edit :function clim3-characters:next-boundary)
  (lambda (string index)
    (declare (ignore string))
    (1+ index)))

(define-planted-defect pdf.drawn-glyphs-have-no-characters
    (:suite :clim3.properties.pdf :function clim3-pdf::character-map)
  (lambda (indices characters &optional (digits 4))
    (call-original (if (= digits 2) '() indices) characters digits)))

(define-planted-defect typed-input.an-update-keeps-the-old-width
    (:suite :clim3.properties.typed-input
     :method (clim3-ext:take-over (clim3:interactor-pane t)))
  (lambda (old new)
    (declare (ignore new))
    (clim3-application::show-prompt old)))

(define-planted-defect image-files.nothing-is-compressed-like-anything
    (:suite :clim3.properties.image-files :function clim3-pdf::compress)
  (lambda (octets)
    (coerce (salza2:compress-data octets 'salza2:zlib-compressor)
            '(simple-array (unsigned-byte 8) (*)))))

(define-planted-defect borders.edges-do-not-share-the-corners
    (:suite :clim3.properties.borders :function clim3-gadgets::paint-edge-pixels)
  (lambda (width height thickness upper-left lower-right)
    (clim3:with-area (0 1 width (- height 1))
      (call-original width (- height 1) thickness upper-left lower-right))))

(define-planted-defect pdf.edges-are-lit-from-below
    (:suite :clim3.properties.pdf :function clim3-gadgets::fill-edges)
  (lambda (width height thickness upper-left lower-right)
    (call-original width height thickness lower-right upper-left)))

(define-planted-defect pdf.shading-has-the-wrong-direction
    (:suite :clim3.properties.pdf :function clim3-pdf::shading-name)
  (lambda (port coordinates colors)
    (call-original port coordinates (reverse colors))))

(define-planted-defect pdf.bars-are-painted-pixel-by-pixel
    (:suite :clim3.properties.pdf :function clim3-gadgets-default::shade-bar)
  (lambda (width height color raised-p vertical-p)
    (clim3-gadgets-default::paint-bar-pixels width height color raised-p vertical-p)))

(define-planted-defect options.outdated-menu-stays-open
    (:suite :clim3.properties.options :function clim3-gadgets::offer-stands-p)
  (lambda (layer)
    (declare (ignore layer))
    t))

(define-planted-defect options.any-new-list-closes-the-menu
    (:suite :clim3.properties.options :function clim3-gadgets::offer-stands-p)
  (lambda (layer)
    (eq (clim3-gadgets:items (clim3-gadgets::pane layer))
        (clim3-gadgets::offered-items layer))))

(define-planted-defect options.selected-item-is-not-lit-up
    (:suite :clim3.properties.options :function clim3-gadgets::show-current)
  (lambda (panel entry)
    (if (null (clim3-gadgets::current panel))
        nil
        (call-original panel entry))))

(define-planted-defect options.size-is-the-one-of-the-first-label
    (:suite :clim3.properties.options :function clim3-sprawl:combine-by-maximum)
  (lambda (sprawls)
    (first sprawls)))

(define-planted-defect presentation-menus.disabled-commands-are-left-out
    (:suite :clim3.properties.presentation-menus
     :function clim3-ext:presentation-menu-entries)
  (lambda (&rest arguments)
    (remove nil (apply #'call-original arguments) :key #'second)))

(define-planted-defect presentation-menus.disabled-commands-can-be-chosen
    (:suite :clim3.properties.presentation-menus
     :function clim3-ext:presentation-menu-entries)
  (lambda (&rest arguments)
    (loop for (string nil . rest) in (apply #'call-original arguments)
          collect (list* string t rest))))

(define-planted-defect presentation-menus.entries-for-each-request
    (:suite :clim3.properties.presentation-menus
     :function clim3-presentation::entries-for-menu)
  (lambda (presentation contexts)
    (remove-if-not #'clim3:translator-menu-p
                   (clim3:applicable-translators presentation contexts)
                   :key #'car)))

(define-planted-defect dragging.accepts-itself
    (:suite :clim3.properties.dragging :function clim3-presentation::presentations-at)
  (lambda (drag hpos vpos)
    (let ((presentations (call-original drag hpos vpos))
          (source (clim3-presentation::source drag)))
      (if (null presentations) '() (cons source presentations)))))

(define-planted-defect dragging.outer-presentation-first
    (:suite :clim3.properties.dragging :function clim3-presentation::presentations-at)
  (lambda (drag hpos vpos)
    (reverse (call-original drag hpos vpos))))

(define-planted-defect dragging.feedback-takes-the-focus
    (:suite :clim3.properties.dragging
     :method (clim3-layout::suspends-focus-p (clim3-presentation::drag-layer)))
  (constantly t))

(define-planted-defect dragging.layer-stays
    (:suite :clim3.properties.dragging :function clim3-ext:remove-layer)
  (lambda (window layer)
    (unless (typep layer 'clim3-presentation::drag-layer)
      (call-original window layer))))

(define-planted-defect dragging.click-is-forgotten
    (:suite :clim3.properties.dragging :function clim3-presentation::click-on-source)
  (lambda (drag)
    (declare (ignore drag))
    nil))

(define-planted-defect dragging.target-is-remembered
    (:suite :clim3.properties.dragging :function clim3-presentation::change-target)
  (lambda (drag presentation)
    (when (null (clim3-presentation::target drag))
      (call-original drag presentation))))

(define-planted-defect dragging.text-of-the-drop-stays
    (:suite :clim3.properties.dragging :function clim3-presentation::note-drop-text)
  (lambda (text)
    (unless (null text)
      (call-original text))))

(define-planted-defect editors.the-end-of-a-row-is-the-start-of-the-next
    (:suite :clim3.properties.editors :function clim3-gadgets::at-row-end-p)
  (lambda (control position)
    (declare (ignore control position))
    nil))

(define-planted-defect editors.rows-end-anywhere
    (:suite :clim3.properties.editors :function clim3-gadgets::find-row-end)
  (lambda (string positions start limit)
    (declare (ignore string))
    (max (1+ start) (1- (clim3-gadgets::count-until positions limit)))))

(define-planted-defect editors.the-topmost-row-is-forgotten
    (:suite :clim3.properties.editors :function clim3-gadgets::note-topmost-row)
  (lambda (view)
    (declare (ignore view))
    nil))

;;; So the text creeps from one width to the next.
(define-planted-defect editors.the-topmost-row-is-noted-for-each-width
    (:suite :clim3.properties.editors :function clim3-gadgets::top-still-there-p)
  (constantly nil))

(define-planted-defect editors.vertical-motion-skips-rows
    (:suite :clim3.properties.editors :function clim3-gadgets::row-at-distance)
  (lambda (control line row count)
    (declare (ignore row))
    (call-original control line 0 count)))

(define-planted-defect pdf.parts-of-composed-glyphs-are-left-out
    (:suite :clim3.properties.pdf :function clim3-pdf::component-indices)
  (lambda (glyf start end)
    (declare (ignore glyf start end))
    '()))

(define-planted-defect pdf.subsets-have-the-wrong-glyphs
    (:suite :clim3.properties.pdf :function clim3-pdf::necessary-glyphs)
  (lambda (glyf offsets indices)
    (call-original glyf offsets (rest indices))))

(define-planted-defect typed-input.a-removed-pane-counts
    (:suite :clim3.properties.typed-input :function clim3-application::in-window-of-p)
  (constantly t))

(define-planted-defect typed-input.outer-parts-are-offered
    (:suite :clim3.properties.typed-input
     :function clim3-presentation::requests-for-inner-one)
  (lambda ()
    clim3-ext:*input-context*))

(define-planted-defect typed-input.what-is-excluded-is-offered
    (:suite :clim3.properties.typed-input :function clim3-presentation::rejects-names-p)
  (constantly nil))

(define-planted-defect typed-input.completing-can-go-on-for-ever
    (:suite :clim3.properties.typed-input :function clim3-application::further-on-p)
  (constantly t))

(define-planted-defect typein.the-question-covers-the-contents
    (:suite :clim3.properties.typein
     :method (clim3-ext:takes-space-p (clim3-gadgets::overlay)))
  (constantly nil))

(define-planted-defect typein.the-strip-stays
    (:suite :clim3.properties.typein :function clim3-gadgets:hide-edge-zone)
  (lambda (transient)
    (unless (typep transient 'clim3-application::typein)
      (call-original transient))))

(define-planted-defect typein.an-empty-overlay-stays
    (:suite :clim3.properties.typein :function clim3-gadgets:hide-edge-zone)
  (lambda (transient)
    (let ((layer (clim3-ext:parent transient)))
      (when layer
        (clim3-gadgets:hide-transient-zone layer transient)))))

(define-planted-defect typein.a-modal-zone-is-not-noticed
    (:suite :clim3.properties.typein :function clim3-gadgets::edge-layer)
  (lambda (window layer)
    (declare (ignore layer))
    (or (clim3-gadgets::find-overlay window)
        (clim3-ext:add-overlay window (make-instance 'clim3-gadgets::overlay)))))

(define-planted-defect typein.everything-can-be-typed
    (:suite :clim3.properties.typein :function clim3-application::typable-p)
  (constantly t))

(define-planted-defect typein.the-prompt-is-shown-twice
    (:suite :clim3.properties.typein :function clim3-application::prompt-shown-p)
  (constantly nil))

(define-planted-defect typein.any-prompt-pane-shows-the-prompt
    (:suite :clim3.properties.typein :function clim3-application::prompt-shown-p)
  (lambda (window application)
    (declare (ignore application))
    (some (lambda (pane)
            (and (typep pane '(or clim3:pointer-documentation-pane clim3:prompt-pane))
                 (eq (clim3-ext:root-zone pane) window)))
          (clim3-application::listed-panes clim3:*port*))))

(define-planted-defect typein.every-pane-shows-the-prompt
    (:suite :clim3.properties.typein :function clim3-application::place-for-prompt-p)
  (lambda (pane application)
    (let ((context (clim3-ext:current-request)))
      (and context
           (not (clim3-application::prompt-with-question-p
                 (clim3-ext:root-zone pane) context))
           (clim3-application::prompt-rank pane application)
           t))))

(define-planted-defect typein.panes-do-not-know-of-the-field
    (:suite :clim3.properties.typein
     :function clim3-application::prompt-with-question-p)
  (constantly nil))

(define-planted-defect dialogs.panes-repeat-the-label
    (:suite :clim3.properties.dialogs
     :method (clim3-application::labeled-zone (clim3-application::dialog-request)))
  (constantly nil))

(define-planted-defect keep-line.the-old-index-is-always-there
    (:suite :clim3.properties.keep-line
     :method (clim3-layout::part-extent (clim3:paragraph integer)))
  (lambda (zone index)
    (multiple-value-bind (x y height) (clim3-ext:paragraph-index-position zone index)
      (declare (ignore x))
      (values y height))))

(define-planted-defect keep-line.the-place-is-looked-up-each-time
    (:suite :clim3.properties.keep-line :function clim3-layout::place-to-keep)
  (lambda (child old-place)
    (declare (ignore old-place))
    (call-original child nil)))

(define-planted-defect keep-line.the-place-survives-scrolling
    (:suite :clim3.properties.keep-line :function clim3-layout::place-to-keep)
  (let ((last (list nil)))
    (lambda (child old-place)
      (if (and (eq (first last) child) (rest last))
          (rest last)
          (let ((place (call-original child old-place)))
            (setf last (cons child place))
            place)))))

(define-planted-defect keep-line.the-hidden-part-is-forgotten
    (:suite :clim3.properties.keep-line :function clim3-layout::find-place)
  (lambda (zone vpos)
    (let ((place (call-original zone vpos)))
      (setf (clim3-layout::place-distance place) 0)
      place)))

(define-planted-defect keep-line.the-place-is-not-found
    (:suite :clim3.properties.keep-line :function clim3-layout::place-to-keep)
  (constantly nil))

(define-planted-defect keep-line.deleted-lines-forget-the-place
    (:suite :clim3.properties.keep-line
     :method (clim3-layout::call-keeping-place (clim3:vscroll t)))
  (lambda (zone thunk)
    (declare (ignore zone))
    (funcall thunk)))

(define-planted-defect keep-line.a-text-editor-notes-the-row-each-time
    (:suite :clim3.properties.keep-line :function clim3-gadgets::top-still-there-p)
  (constantly nil))

(define-planted-defect keep-line.old-positions-are-believed
    (:suite :clim3.properties.keep-line :function clim3-layout::find-place)
  (lambda (zone vpos)
    (loop
      (let ((part (clim3-layout::part-at zone vpos)))
        (unless (clim3:zone-p part)
          (return (multiple-value-bind (top height) (clim3-layout::part-extent zone part)
                    (clim3-layout::make-place zone part (- vpos top) height))))
        (setf vpos (- (/ vpos (clim3-ext:child-scale zone)) (clim3:vpos part))
              zone part)))))

(define-planted-defect typein.columns-with-an-anchor-are-not-asked
    (:suite :clim3.properties.typein
     :method (clim3-ext:changes-noted-p (clim3-application::edge-column)))
  (constantly t))

(define-planted-defect typein.a-menu-hides-the-question
    (:suite :clim3.properties.typein :function clim3-presentation:requests-of)
  (lambda (application)
    (let ((clim3-presentation:*requests-behind-menu* '()))
      (call-original application))))

(define-planted-defect typein.the-default-is-shown-while-asking
    (:suite :clim3.properties.typein :function clim3-application::text-without-prompt)
  (lambda (pane application)
    (declare (ignore application))
    (clim3-application::default-text pane)))

(define-planted-defect typein.the-column-is-as-wide-as-the-window
    (:suite :clim3.properties.typein :function clim3-application::column-width)
  (lambda (zone width) (declare (ignore zone)) width))

(define-planted-defect typein.wide-output-is-cut-off
    (:suite :clim3.properties.typein :function clim3-application::column-width)
  (lambda (zone width) (declare (ignore zone)) (min width 1100)))

(define-planted-defect typein.the-list-begins-at-the-edge
    (:suite :clim3.properties.typein :function clim3-application::anchor-start)
  (constantly 0))

(define-planted-defect typein.panes-repeat-the-prompt-of-a-part
    (:suite :clim3.properties.typein :function clim3-application::only-gestures)
  #'identity)

(define-planted-defect typein.nobody-sees-that-a-place-is-gone
    (:suite :clim3.properties.typein :function clim3-application::misplaced-p)
  (constantly nil))

(define-planted-defect typein.a-prompt-goes-away-with-its-pane
    (:suite :clim3.properties.typein :function clim3-application::prompt-placed-p)
  (lambda (question)
    (clim3-application::connected-window-p
     (clim3-application::prompt-window question))))

(define-planted-defect typein.a-field-goes-away-with-its-pane
    (:suite :clim3.properties.typein
     :function clim3-application::place-lost-questions-later)
  (constantly nil))

(define-planted-defect typein.a-closed-window-keeps-the-question
    (:suite :clim3.properties.typein :function clim3-application::connected-window-p)
  (lambda (zone)
    (typep zone 'clim3:window)))

(define-planted-defect typein.an-outer-field-is-not-read-again
    (:suite :clim3.properties.typein :function clim3-application::up-to-date-p)
  (constantly t))

(define-planted-defect typein.a-closed-window-keeps-the-field
    (:suite :clim3.properties.typein :function clim3-application::place-lost-questions)
  (constantly nil))

(define-planted-defect typein.a-covered-field-keeps-the-focus
    (:suite :clim3.properties.typein :function clim3-application::uncover-focus)
  (constantly nil))

(define-planted-defect typein.a-hidden-request-is-answered
    (:suite :clim3.properties.typein :function clim3-application::asked-for-p)
  (constantly t))

(define-planted-defect typein.requests-are-compared-by-their-tag
    (:suite :clim3.properties.typein :function clim3-application::request-of-p)
  (lambda (session context)
    (and context
         (eq (clim3-presentation::tag context)
             (clim3-presentation::tag (clim3-application::request session))))))

(define-planted-defect typein.the-text-of-a-held-key-hides-the-output
    (:suite :clim3.properties.typein :function clim3-framebuffer::text-of-press-p)
  (constantly nil))

(define-planted-defect typein.any-text-is-from-the-held-key
    (:suite :clim3.properties.typein :function clim3-framebuffer::text-of-press-p)
  (constantly t))

(define-planted-defect typein.the-focus-is-not-passed-on
    (:suite :clim3.properties.typein :function clim3-application::focus-field)
  #'clim3:focus)

(define-planted-defect typein.a-covered-field-accepts-the-focus
    (:suite :clim3.properties.typein :function clim3-application::covering-typein)
  (constantly nil))

(define-planted-defect typein.the-latest-strip-is-on-top
    (:suite :clim3.properties.typein :function clim3-application::arrange-typeins)
  (constantly nil))

(define-planted-defect typein.a-modal-zone-takes-the-question
    (:suite :clim3.properties.typein :function clim3-application::layer)
  (lambda (session)
    (declare (ignore session))
    (clim3-application::input-layer)))

(define-planted-defect typein.the-focus-of-the-new-window-is-forgotten
    (:suite :clim3.properties.typein :function clim3-application::take-focus)
  (lambda (session outer focused)
    (declare (ignore focused))
    (call-original session outer nil)))

(define-planted-defect typein.all-output-goes-with-the-answer
    (:suite :clim3.properties.typein :function clim3-application::due-p)
  (constantly t))

(define-planted-defect typein.older-output-goes-when-the-body-is-left
    (:suite :clim3.properties.typein :function clim3-application::own-typeouts)
  (lambda (sink)
    (let ((typeout (clim3-application::typeout sink)))
      (if typeout (list typeout) '()))))

(define-planted-defect typein.typing-hides-the-output
    (:suite :clim3.properties.typein :function clim3-application::input-expected-p)
  (constantly nil))

(define-planted-defect typein.the-space-bar-is-used-twice
    (:suite :clim3.properties.typein :function clim3-application::hide-for-keystroke)
  (lambda (typeout keystroke abort-p)
    (call-original typeout keystroke abort-p)
    nil))

(define-planted-defect typein.the-space-bar-never-removes-the-output
    (:suite :clim3.properties.typein :function clim3-application::hide-for-keystroke)
  (lambda (typeout keystroke abort-p)
    (cond ((not (equal keystroke '(#\Space)))
           (call-original typeout keystroke abort-p))
          ((clim3-application::scroll-output typeout keystroke)
           t)
          (t
           (not (clim3-application::input-expected-p typeout))))))

(define-planted-defect typein.output-is-hidden-before-the-press
    (:suite :clim3.properties.typein :function clim3-application::hide-typeout-later)
  (lambda (typeout &rest arguments)
    (declare (ignore arguments))
    (clim3-application::hide-typeout typeout)))

(define-planted-defect application.a-modal-dialog-forgets-the-question
    (:suite :clim3.properties.application :function clim3-application::run-dialog)
  (lambda (dialog initial-focus)
    (let ((clim3-application::*typeouts-behind-modal-zones* nil))
      (call-original dialog initial-focus))))

(define-planted-defect application.output-stays-after-a-dialog
    (:suite :clim3.properties.application :function clim3-application::note-request-over)
  (lambda (window &optional (outer (rest clim3-ext:*input-context*)))
    (unless (typep (clim3-ext:current-request) 'clim3-application::dialog-request)
      (call-original window outer))))

(define-planted-defect typein.output-stays-after-the-answer
    (:suite :clim3.properties.typein :function clim3-application::note-request-over)
  (constantly nil))

(define-planted-defect typein.later-output-is-lost
    (:suite :clim3.properties.typein :function clim3-application::usable-typeout-p)
  (constantly t))


(define-planted-defect update.successor-only-looks-at-the-first-thousand-conses
    (:suite :clim3.properties.update :function clim3-update::contains-zones-p)
  (lambda (value)
    (if (consp value)
        (loop repeat 1000 while (consp value)
              when (typep (pop value) 'clim3-ext:update-mixin) return t
              finally (return (typep value 'clim3-ext:update-mixin)))
        (call-original value))))

(define-planted-defect update.successor-ignores-non-simple-vectors
    (:suite :clim3.properties.update :function clim3-update::contains-zones-p)
  (lambda (value)
    (if (and (vectorp value) (not (simple-vector-p value)))
        nil
        (call-original value))))

(define-planted-defect update.successor-drops-dotted-tails
    (:suite :clim3.properties.update :function clim3-update::list-successor)
  (lambda (list)
    (loop repeat clim3-update::*cons-limit*
          for rest = list then (rest rest)
          while (consp rest)
          collect (clim3-update::replace-zone (first rest)))))

(define-planted-defect pdf.paginate-descends-into-scrollers-and-scaled
    (:suite :clim3.properties.pdf :function clim3-pdf::map-over-rows)
  (lambda (function zone &optional (top 0))
    (labels ((walk (zone top scale)
               (typecase zone
                 ((or clim3:vbox clim3:vtree clim3-layout::node
                      clim3-ext:at-most-one-child-mixin)
                  (let ((children '()))
                    (clim3-ext:map-over-children
                     (lambda (child) (push child children)) zone)
                    (if (null children)
                        (funcall function top (+ top (* scale (clim3:height zone))))
                        (loop with child-scale = (* scale (clim3-ext:child-scale zone))
                              for child in (sort children #'< :key #'clim3:vpos)
                              do (walk child (+ top (* child-scale (clim3:vpos child)))
                                       child-scale)))))
                 (t
                  (call-original (lambda (a b &optional l)
                                   (funcall function
                                            (+ top (* scale (- a top)))
                                            (+ top (* scale (- b top)))
                                            l))
                                 zone top)))))
      (walk zone top 1))))

(define-planted-defect update.stand-in-loses-position-in-new-bboard
    (:suite :clim3.properties.update :function clim3-update::commit-stand-in)
  (lambda (flags old new)
    (call-original (logandc2 flags clim3-update::+places+) old new)))

(define-planted-defect menus.disabled-bar-heading-is-sensitive
    (:suite :clim3.properties.menus
     :method (clim3:sensitive-p (clim3-gadgets::menu-heading)))
  (constantly t))

(define-planted-defect menus.disabled-bar-action-stays-active
    (:suite :clim3.properties.menus
     :method (clim3-gadgets:active-p (clim3-gadgets::bar-action)))
  (lambda (zone)
    (and (clim3-gadgets:enabled-p zone)
         (every #'clim3-gadgets::available-p (clim3-gadgets::actions zone)))))

(define-planted-defect modal.disconnect-checks-only-bottom-layer
    (:suite :clim3.properties.modal
     :method (clim3-ext:note-disconnected (clim3:window t)))
  (lambda (zone port)
    (let ((layer (first (last (clim3-ext:layers zone)))))
      (when (typep layer 'clim3-gadgets::transient-layer)
        (clim3-gadgets::dismiss-later layer port)))))

(define-planted-defect input-contexts.default-prompt-uses-requested-type
    (:suite :clim3.properties.input-contexts
     :function clim3-presentation::default-prompt)
  (lambda (type default view)
    (format nil "Choose ~a~@[ [~a]~]"
            (clim3-presentation::type-description type)
            (if (null default)
                nil
                (clim3:present-to-string (first default) type view)))))

(define-planted-defect presentation-menus.sensitive-p-ignores-gestures
    (:suite :clim3.properties.presentation-menus
     :method (clim3:sensitive-p (clim3:presentation)))
  (lambda (zone)
    (or (not (null (clim3:applicable-translators zone clim3-ext:*input-context*)))
        (call-original zone))))

(define-planted-defect modal.panes-are-not-registered
    (:suite :clim3.properties.modal :function clim3-application::list-pane)
  (constantly nil))

(define-planted-defect modal.the-list-of-panes-only-grows
    (:suite :clim3.properties.modal :function clim3-application::list-pane)
  (lambda (pane port)
    (setf (clim3-presentation:pane-limit (clim3-presentation:state-of-port port)) 16)
    (setf (clim3-application::listing-port pane) port)
    (push (sb-ext:make-weak-pointer pane)
          (clim3-presentation:panes (clim3-presentation:state-of-port port)))))

(define-planted-defect modal.panes-show-the-documentation-only-when-it-changes
    (:suite :clim3.properties.modal
     :function clim3-application::show-current-documentation)
  (lambda (pane)
    (clim3-application::show-documentation
     pane '() nil (clim3-application::default-text pane))))

(define-planted-defect modal.detached-panes-stay-in-the-list
    (:suite :clim3.properties.modal :function clim3-application::in-window-of-p)
  (constantly t))

(define-planted-defect modal.detached-panes-are-not-told-again
    (:suite :clim3.properties.modal :function clim3-zone::tell-again)
  (constantly nil))

(define-planted-defect modal.only-the-pane-is-told-again
    (:suite :clim3.properties.modal :function clim3-zone::tell-again)
  (lambda (zone)
    (setf (clim3-zone::tell-again-p zone) t)))

(define-planted-defect modal.zones-around-a-detached-pane-lose-their-client
    (:suite :clim3.properties.modal :function clim3-zone::tell-again)
  (lambda (zone)
    (call-original zone)
    (loop while (clim3:zone-p zone)
          do (setf (slot-value zone 'clim3-zone::%client) nil)
             (setf zone (clim3-ext:parent zone)))))

(define-planted-defect modal.zones-are-told-again-for-ever
    (:suite :clim3.properties.modal :function clim3-zone::tell-zones)
  (lambda (zone client connecting-p)
    (let ((again-p (clim3-zone::tell-again-p zone)))
      (call-original zone client connecting-p)
      (when again-p
        (clim3-zone::tell-again zone)))))

(define-planted-defect modal.a-pane-that-is-told-outside-of-a-window-is-content
    (:suite :clim3.properties.modal
     :method ((setf clim3-ext:client) :after
              (clim3:port clim3-application::listed-pane)))
  (lambda (new-client pane)
    (when (and (clim3-application::in-window-of-p pane new-client)
               (not (eq (clim3-application::listing-port pane) new-client)))
      (clim3-application::list-pane pane new-client))))

(define-planted-defect modal.a-drag-goes-on-without-the-pointer
    (:suite :clim3.properties.modal :function clim3-presentation::pointer-kept-p)
  (constantly t))

(define-planted-defect children.motion-zones-are-listed-for-ever
    (:suite :clim3.properties.children :function clim3-framebuffer::list-motion-zone)
  (lambda (port zone entry)
    (setf (clim3-framebuffer::motion-room port) 1000)
    (call-original port zone entry)))

(define-planted-defect children.a-motion-zone-is-listed-twice
    (:suite :clim3.properties.children :function clim3-framebuffer::listed-zone)
  (lambda (listing)
    (sb-ext:weak-pointer-value (clim3-framebuffer::listing-zone listing))))

(define-planted-defect children.the-oldest-motion-zone-comes-first
    (:suite :clim3.properties.children :function clim3-framebuffer::find-motion-zones)
  (lambda (entry)
    (reverse (call-original entry))))

(define-planted-defect children.count-up-returns-the-new-value
    (:suite :clim3.properties.children :function clim3-zone::count-up)
  (lambda (counter)
    (1+ (call-original counter))))

(define-planted-defect children.threads-count-over-each-other
    (:suite :clim3.properties.children :function clim3-zone::count-up)
  (lambda (counter)
    (let ((value (clim3-zone::counter-value counter)))
      (sb-thread:thread-yield)
      (setf (clim3-zone::counter-value counter) (1+ value))
      value)))

(define-planted-defect children.a-window-looks-once-for-its-motion-zones
    (:suite :clim3.properties.children :function clim3-framebuffer::find-motion-zones)
  (lambda (entry)
    (if (clim3-framebuffer::attachments-seen entry)
        (clim3-framebuffer::motion-zones entry)
        (call-original entry))))

(define-planted-defect limits.each-motion-looks-at-the-motion-zones-of-other-windows
    (:suite :clim3.properties.limits :function clim3-framebuffer::find-motion-zones)
  (lambda (entry)
    (setf (clim3-framebuffer::attachments-seen entry) nil)
    (call-original entry)))

(define-planted-defect children.motion-zones-are-only-listed-in-a-window
    (:suite :clim3.properties.children
     :method ((setf clim3-ext:client) :after
              (clim3-framebuffer:framebuffer-port clim3:motion)))
  (lambda (new-client zone)
    (when (clim3-framebuffer:find-zone-entry new-client (clim3-ext:root-zone zone))
      (call-original new-client zone))))

(define-planted-defect modal.a-layer-finds-its-port-by-its-client
    (:suite :clim3.properties.modal :function clim3-ext:remove-layer)
  (lambda (window layer)
    (let ((port (clim3-ext:client layer)))
      (setf (clim3-ext:layers window) (remove layer (clim3-ext:layers window)))
      (when (typep port 'clim3:port)
        (setf (clim3-ext:layers port) (remove layer (clim3-ext:layers port))))
      (setf (clim3-ext:parent layer) nil))))

(define-planted-defect pointer-documentation.zones-are-remembered-without-a-port
    (:suite :clim3.properties.pointer-documentation
     :method (clim3-ext:note-sensitive-zone :after (t t t)))
  (lambda (zones zone gestures)
    (unless (null zones)
      (setf (clim3-presentation::pointed-zone (clim3-presentation::pointer-state)) zone))
    (call-original zones zone gestures)))

(define-planted-defect pointer-documentation.ports-share-the-state
    (:suite :clim3.properties.pointer-documentation
     :function clim3-presentation:state-of-port)
  (lambda (port)
    (declare (ignore port))
    (call-original nil)))

(define-planted-defect scaled.zero-size-zone-is-thin
    (:suite :clim3.properties.scaled :function clim3-paint:thin-p)
  (lambda (zone)
    (< (* clim3-ext:*scale* (min (clim3:width zone) (clim3:height zone))) 1)))

(define-planted-defect damage.demo-appearance-is-unstable
    (:suite :clim3.properties.damage
     :method (clim3-ext:appearance (clim3-demo-shapes::lamp)))
  (lambda (zone)
    (declare (ignore zone))
    (list (gensym))))

(define-planted-defect damage.demo-appearance-ignores-color
    (:suite :clim3.properties.damage
     :method (clim3-ext:appearance (clim3-demo-text::measured-text)))
  (constantly nil))

(define-planted-defect cover.translucent-zones-cover
    (:suite :clim3.properties.cover :method (clim3-ext:covers-p (clim3:translucent)))
  (constantly t))

(define-planted-defect cover.tiles-cover
    (:suite :clim3.properties.cover
     :method (clim3-color:solid-ink-p (clim3:tile)))
  (constantly t))

(define-planted-defect cover.a-zone-with-a-fractional-edge-covers
    (:suite :clim3.properties.cover :function clim3-framebuffer::extent-contains-p)
  (lambda (position size scale start end)
    (and (<= (floor position) start)
         (>= (ceiling (+ position (* scale size))) end))))

(define-planted-defect cover.a-zone-that-covers-part-of-the-damage-covers
    (:suite :clim3.properties.cover :function clim3-framebuffer::extent-contains-p)
  (lambda (position size scale start end)
    (and (< position end)
         (> (+ position (* scale size)) start))))

(define-planted-defect damage.only-the-most-specific-painter-counts
    (:suite :clim3.properties.damage :function clim3-paint::classes-with-methods)
  (lambda (generic-function class ignored-classes)
    (multiple-value-bind (classes certain-p)
        (call-original generic-function class ignored-classes)
      (values (if (eq generic-function #'clim3-ext:paint)
                  (subseq classes 0 (min 1 (length classes)))
                  classes)
              certain-p))))

(define-planted-defect damage.paint-methods-with-qualifiers-are-ignored
    (:suite :clim3.properties.damage :function clim3-paint::classes-with-methods)
  (lambda (generic-function class ignored-classes)
    (if (eq generic-function #'clim3-ext:paint)
        (values (loop for method in (sb-mop:compute-applicable-methods-using-classes
                                     generic-function (list class))
                      for specializer = (first (sb-mop:method-specializers method))
                      unless (or (method-qualifiers method)
                                 (member (class-name specializer) ignored-classes))
                        collect specializer)
                t)
        (call-original generic-function class ignored-classes))))

(define-planted-defect cover.subclasses-that-paint-are-trusted
    (:suite :clim3.properties.cover :function clim3-framebuffer::zone-way)
  (lambda (zone)
    (if (typep zone 'clim3:opaque) :asked (call-original zone))))

(define-planted-defect cover.zones-paint-all-of-their-children
    (:suite :clim3.properties.cover :function clim3-framebuffer::zone-way)
  (lambda (zone)
    (let ((way (call-original zone)))
      (if (eq way :own) :children way))))

(define-planted-defect cover.thin-zones-are-hidden-by-their-neighbors
    (:suite :clim3.properties.cover
     :method (clim3-ext:paint (clim3-ext:compound-mixin)))
  (lambda (zone)
    (clim3-paint:call-with-lowest-child
     clim3:*port*
     (lambda (lowest-child)
       (if (null lowest-child)
           (call-original zone)
           (let ((hidden-p t))
             (clim3-ext:map-over-children-bottom-to-top
              (lambda (child)
                (when (eq child lowest-child)
                  (setf hidden-p nil))
                (unless hidden-p
                  (clim3:with-zone child (clim3-ext:paint child))))
              zone))))
     zone)))

(define-planted-defect cover.a-search-is-good-for-any-region
    (:suite :clim3.properties.cover :function clim3-framebuffer::searched-p)
  (lambda (cover zone hstart vstart hend vend)
    (declare (ignore zone hstart vstart hend vend))
    (not (null cover))))

(define-planted-defect runs.kerning-of-the-first-pair-is-reused
    (:suite :clim3.properties.runs :function clim3-fonts::make-run)
  (lambda (font string)
    (let ((run (call-original font string)))
      (if (< (length string) 3)
          run
          (clim3-fonts::make-glyph-run
           :masks (clim3-fonts:run-masks run)
           :lefts (clim3-fonts:run-lefts run)
           :tops (clim3-fonts:run-tops run)
           :width (+ (* (- (length string) 1)
                        (clim3-fonts:kerning font (char string 0) (char string 1)))
                     (loop for char across string
                           sum (clim3-fonts:glyph-advance font char))))))))

(define-planted-defect runs.survive-a-new-font-generation
    (:suite :clim3.properties.runs :function clim3-fonts:glyph-run)
  (let ((table (make-hash-table :test #'equal)))
    (lambda (font string)
      (let ((key (list (copy-seq string) (class-of font) (clim3-fonts:ascent font))))
        (or (gethash key table)
            (setf (gethash key table) (call-original font string)))))))

(define-planted-defect runs.glyphs-that-begin-outside-are-skipped
    (:suite :clim3.properties.runs :function clim3-framebuffer::paint-masks)
  (lambda (pixels masks lefts tops hpos vpos hstart &rest arguments)
    (let ((first (or (position-if (lambda (left) (>= (+ hpos left) hstart)) lefts)
                     (length lefts))))
      (apply #'call-original pixels (subseq masks first) (subseq lefts first)
             (subseq tops first) hpos vpos hstart arguments))))

(define-planted-defect runs.halves-are-rounded-up
    (:suite :clim3.properties.runs :function clim3-framebuffer::blend)
  (lambda (old r g b alpha)
    (flet ((channel (new position)
             (ash (floor (+ 1/2 (* 255 (+ (* (rational new) (rational alpha))
                                          (* (/ (ldb (byte 8 position) old) 255)
                                             (- 1 (rational alpha)))))))
                  position)))
      (logior (channel r 16) (channel g 8) (channel b 0)))))

(define-planted-defect cover.images-with-holes-cover
    (:suite :clim3.properties.cover :function clim3-color:solid-image-p)
  (constantly t))

(define-planted-defect cover.images-cover-a-larger-zone
    (:suite :clim3.properties.cover :method (clim3-ext:covers-p (clim3:image)))
  (lambda (zone)
    (nth-value 1 (clim3-graphics::current-source zone))))

(define-planted-defect cover.updated-images-give-the-old-answer
    (:suite :clim3.properties.cover :method (clim3-ext:covers-p (clim3:image)))
  ;; This form is evaluated for each call.
  (let ((answers (load-time-value (make-hash-table :test #'eq :weakness :key))))
    (lambda (zone)
      (multiple-value-bind (answer known-p) (gethash zone answers)
        (if known-p
            answer
            (setf (gethash zone answers) (call-original zone)))))))

(define-planted-defect cover.scaled-images-are-a-pixel-too-narrow
    (:suite :clim3.properties.cover :function clim3-framebuffer::scaled-image)
  (lambda (port pixels width height)
    (call-original port pixels
                   (if (= width (array-dimension pixels 1)) width (max 1 (1- width)))
                   height)))

(define-planted-defect runs.methods-of-other-ports-are-ignored
    (:suite :clim3.properties.runs :function clim3-framebuffer::glyphs-together-p)
  (constantly t))

(define-planted-defect runs.only-primary-methods-count
    (:suite :clim3.properties.runs :function clim3-framebuffer::overriding-method-p)
  (lambda (method precedence-list)
    (and (null (method-qualifiers method))
         (call-original method precedence-list))))

(define-planted-defect runs.methods-that-come-later-are-ignored
    (:suite :clim3.properties.runs
     :method (sb-mop:update-dependent (t clim3-framebuffer::mask-watcher)))
  (constantly nil))

(define-planted-defect buffers.the-end-of-a-row-is-missing
    (:suite :clim3.properties.buffers :function clim3-sdl::copy-past-cache)
  (lambda (to from size)
    (call-original to from (* 64 (floor size 64)))))

;;; The buffers of the other properties have no room for this.
(define-planted-defect buffers.more-than-a-row-is-copied
    (:suite :clim3.properties.buffers :function clim3-sdl::copy-past-cache)
  (lambda (to from size)
    (call-original to from (if (> size 600) (* 64 (ceiling size 64)) size))))

(define-planted-defect buffers.only-the-first-area-is-copied
    (:suite :clim3.properties.buffers :function clim3-sdl::copy-region)
  (lambda (buffer pixels region)
    (call-original buffer pixels (list (first region)))))

(define-planted-defect measuring.no-font-has-kerning
    (:suite :clim3.properties.measuring :function clim3-truetype:kerned-p)
  (constantly nil))

(define-planted-defect measuring.marks-move-the-pen
    (:suite :clim3.properties.measuring :function clim3-fonts::character-entry)
  (lambda (font char)
    (if (clim3-characters:combining-p char)
        (clim3-fonts::glyph-entry (clim3-fonts::make-glyph font char) 5)
        (call-original font char))))

(define-planted-defect measuring.entries-of-similar-characters-are-shared
    (:suite :clim3.properties.measuring :function clim3-fonts::find-entry)
  (lambda (font char)
    (call-original font (if (char= char #\g) #\y char))))

(define-planted-defect measuring.ink-starts-at-the-origin
    (:suite :clim3.properties.measuring :function clim3-fonts::glyph-entry)
  (lambda (glyph advance)
    (let ((entry (call-original glyph advance)))
      (setf (clim3-fonts::entry-left entry) (max 0 (clim3-fonts::entry-left entry)))
      entry)))

(define-planted-defect measuring.the-last-word-is-looked-up
    (:suite :clim3.properties.measuring :function clim3-fonts:word-metrics-between)
  (lambda (metrics string start end buffer)
    (let ((length (min (- end start) (array-dimension buffer 0))))
      (setf (fill-pointer buffer) length)
      (replace buffer string :start2 start :end2 (+ start length))
      (clim3-fonts:word-metrics metrics (copy-seq buffer)))))

(define-planted-defect measuring.characters-overlap
    (:suite :clim3.properties.measuring :function clim3-fonts:space-between)
  (lambda (metrics char1 char2)
    (let ((font (clim3-fonts::font metrics)))
      (clim3-fonts:kerning font char1 char2))))

(define-planted-defect measuring.methods-of-other-ports-are-ignored
    (:suite :clim3.properties.measuring :function clim3-text::horizontal-extents)
  (lambda (port style chars)
    (let ((run (clim3-fonts:glyph-run (clim3-ext:text-style-font port style) chars)))
      (values (min 0 (floor (clim3-fonts::run-left run) clim3-ext:*scale*))
              (ceiling (max (clim3-fonts::run-right run) (clim3-fonts:run-width run))
                       clim3-ext:*scale*)))))

(define-planted-defect measuring.curves-are-lines
    (:suite :clim3.properties.measuring :function clim3-truetype::add-foreign-contour)
  (lambda (outline contour factor)
    (call-original outline
                   (list* (first contour) (second contour)
                          (mapcar (lambda (segment) (last segment 2)) (cddr contour)))
                   factor)))

(define-planted-defect measuring.lines-are-far-from-the-curve
    (:suite :clim3.properties.measuring :function clim3-truetype::add-contour)
  (lambda (outline contour factor)
    (let ((clim3-truetype::*largest-distance* 0.03d0))
      (call-original outline contour factor))))

(define-planted-defect measuring.contours-stay-open
    (:suite :clim3.properties.measuring :function clim3-truetype::add-contour)
  (lambda (outline contour factor)
    (call-original outline contour factor)
    (let ((count (clim3-rendering::outline-count outline)))
      (when (plusp count)
        (setf (clim3-rendering::outline-count outline) (1- count))))
    outline))

(define-planted-defect measuring.any-open-file-is-used
    (:suite :clim3.properties.measuring :function clim3-outline::call-with-font-file)
  (lambda (function pathname)
    (call-original function (or clim3-outline::*open-pathname* pathname))))

(define-planted-defect threads.a-file-is-read-by-several-threads
    (:suite :clim3.properties.threads :function clim3-truetype::call-with-reading-lock)
  #'funcall)

(define-planted-defect threads.each-has-fonts-of-its-own
    (:suite :clim3.properties.threads :function clim3-fonts::remember)
  (lambda (key value table &optional limit)
    (declare (ignore limit))
    (sleep 1/1000)
    (setf (gethash key table) value)))

(define-planted-defect threads.each-has-types-of-its-own
    (:suite :clim3.properties.threads :function clim3-presentation::remember-type)
  (lambda (class type)
    (sleep 1/1000)
    (setf (gethash class clim3-presentation::*parameterless-types*) type)))

(define-planted-defect threads.new-tables-are-not-synchronized
    (:suite :clim3.properties.threads :function clim3-fonts::make-font-tables)
  (lambda ()
    (values (make-hash-table :test #'eq) (make-hash-table :test #'equal))))

(define-planted-defect measuring.files-are-found-by-the-end-of-their-names
    (:suite :clim3.properties.measuring :function clim3-fonts::find-font-file)
  (lambda (filename patient-p)
    (loop for name in (clim3-fonts::ask-fontconfig
                       (list clim3-fonts::*list-program*) patient-p)
          when (and (uiop:string-suffix-p name filename) (probe-file name))
            return (pathname name))))

(define-planted-defect buffers.the-shown-buffer-gets-a-new-size
    (:suite :clim3.properties.buffers :function clim3-sdl::outgrown-buffer)
  (lambda (output width height &optional kept)
    (declare (ignore kept))
    (find-if-not (lambda (buffer) (clim3-sdl::buffer-size-p buffer width height))
                 (clim3-sdl::buffers output))))

(define-planted-defect buffers.memory-is-not-used-again
    (:suite :clim3.properties.buffers :function clim3-sdl::reuse-buffer)
  (constantly nil))

(define-planted-defect buffers.nobody-waits-for-new-pixels
    (:suite :clim3.properties.buffers :function clim3-sdl::remaining-patience)
  (constantly nil))

(define-planted-defect buffers.larger-sizes-get-no-memory
    (:suite :clim3.properties.buffers :function clim3-sdl::reserve-memory)
  (lambda (memory size)
    (<= size (clim3-sdl::byte-count memory))))

(define-planted-defect buffers.the-file-size-limit-is-ignored
    (:suite :clim3.properties.buffers :function clim3-sdl::shared-memory-capacity)
  (lambda (size)
    (* 4 size)))

(define-planted-defect buffers.spare-memory-is-kept
    (:suite :clim3.properties.buffers
     :method (clim3-sdl::release-spare-memory (clim3-sdl::shared-buffer)))
  (constantly nil))

(define-planted-defect damage.the-old-array-stays-in-use
    (:suite :clim3.properties.damage :function clim3-framebuffer::resized-pixels)
  (lambda (array height width keep-p)
    (call-original array height width keep-p)
    array))

(define-planted-defect damage.rows-are-moved-in-the-wrong-order
    (:suite :clim3.properties.damage :function clim3-framebuffer::copy-common-pixels)
  (lambda (to from to-width from-width height)
    (let ((width (min to-width from-width)))
      (dotimes (row height)
        (replace to from :start1 (* row to-width)
                         :start2 (* row from-width) :end2 (+ (* row from-width) width))))))

(define-planted-defect damage.new-parts-of-the-window-are-not-painted
    (:suite :clim3.properties.damage :function clim3-framebuffer::damage-of-resizing)
  (lambda (damage old-width old-height width height)
    (declare (ignore old-width old-height))
    (call-original damage width height width height)))

(define-planted-defect damage.interrupted-updates-are-thought-to-be-finished
    (:suite :clim3.properties.damage :function clim3-framebuffer::update-entry-once)
  (lambda (entry force)
    (let ((skeleton (clim3-framebuffer::hierarchy entry)) (finished-p nil))
      (unwind-protect (multiple-value-prog1 (call-original entry force)
                        (setf finished-p t))
        (unless finished-p
          (setf (clim3-framebuffer::hierarchy entry) skeleton))))))

(define-planted-defect buffers.the-edge-is-not-reported
    (:suite :clim3.properties.buffers :function clim3-sdl::contents-size-p)
  (constantly t))

(define-planted-defect update.lost-rows-are-still-found
    (:suite :clim3.properties.update :function clim3-layout::row-at-position)
  (lambda (table vpos)
    (if (and (plusp (length (clim3-layout::row-positions table)))
             (zerop (array-dimension (clim3:children table) 0)))
        0
        (call-original table vpos))))

(define-planted-defect damage.closed-windows-keep-everything
    (:suite :clim3.properties.damage :function clim3-framebuffer::let-go-of-window)
  (constantly nil))

(define-planted-defect damage.updates-keep-what-closed-windows-had
    (:suite :clim3.properties.damage :function clim3-framebuffer:update-entry)
  (lambda (entry &key force)
    (clim3-framebuffer::update-connected-entry entry force)))

(define-planted-defect marks.detached-children-count-as-the-same
    (:suite :clim3.properties.marks :function clim3-zone::certainly-same-children-p)
  (lambda (new-children zone)
    (and (clim3:zone-p new-children)
         (eq new-children (clim3:children zone)))))

(define-planted-defect marks.equal-lists-count-as-the-same
    (:suite :clim3.properties.marks :function clim3-zone::certainly-same-children-p)
  (lambda (new-children zone)
    (or (call-original new-children zone)
        (let ((old-children (clim3:children zone)))
          (and (consp new-children) (consp old-children)
               (not (eq new-children old-children))
               (every (lambda (child) (eq (clim3-ext:parent child) zone)) old-children)
               (equal new-children old-children))))))

(define-planted-defect cover.modified-images-are-painted-from-the-old-source
    (:suite :clim3.properties.cover :function clim3-graphics::number-of-pixels)
  (constantly 0))

(define-planted-defect cover.updated-images-are-painted-from-the-scaled-pixels
    (:suite :clim3.properties.cover :function clim3-graphics::pixels-number)
  ;; The number stays the one of the first image.
  (let ((numbers (load-time-value (make-hash-table :test #'eq :weakness :key))))
    (lambda (zone)
      (multiple-value-bind (number known-p) (gethash zone numbers)
        (if known-p number (setf (gethash zone numbers) (call-original zone)))))))

(define-planted-defect cover.what-is-known-about-an-image-stays
    (:suite :clim3.properties.cover :function clim3-graphics::current-source)
  (lambda (zone)
    (if (null (clim3-graphics::known-source zone))
        (call-original zone)
        (values-list (rest (clim3-graphics::known-source zone))))))

(define-planted-defect cover.captured-images-get-another-number
    (:suite :clim3.properties.cover :method (clim3-ext:slot-roles append (clim3:image)))
  (constantly '((clim3-graphics::%known-source :derived)
                (clim3-graphics::%pixels-number :invisible))))

(define-planted-defect children.their-number-is-asked-before-the-check
    (:suite :clim3.properties.children :function clim3-zone::certainly-same-children-p)
  (lambda (new-children zone)
    (if (and (consp new-children) (consp (clim3:children zone)))
        (and (= (length new-children) (length (clim3:children zone)))
             (call-original new-children zone))
        (call-original new-children zone))))

(define-planted-defect marks.detached-zones-remember-the-present-measures
    (:suite :clim3.properties.marks :function clim3-zone::measures-around)
  (constantly nil))

(define-planted-defect marks.only-the-parent-is-asked-for-the-measures
    (:suite :clim3.properties.marks :function clim3-zone::measures-around)
  (lambda (zone)
    (let ((parent (clim3-ext:parent zone)))
      (if (clim3:zone-p parent) (clim3-zone::measured-with parent) nil))))

(define-planted-defect marks.windows-do-not-tell-what-they-were-measured-with
    (:suite :clim3.properties.marks :function clim3-zone::measures-around)
  (lambda (zone)
    (if (typep (clim3-ext:parent (clim3-ext:root-zone zone)) 'clim3:port)
        nil
        (call-original zone))))

(define-planted-defect damage.joining-forgets-the-second-area
    (:suite :clim3.properties.damage :function clim3-framebuffer::joining-cost)
  (lambda (area1 area2)
    (+ (call-original area1 area2) (clim3-framebuffer:area-size area2))))

(define-planted-defect damage.joining-looks-only-at-the-first-starts
    (:suite :clim3.properties.damage :function clim3-framebuffer::joining-cost)
  (lambda (area1 area2)
    (let ((joined (list (first area1) (second area1)
                        (max (third area1) (third area2)) (max (fourth area1) (fourth area2)))))
      (- (clim3-framebuffer:area-size joined)
         (clim3-framebuffer:area-size area1) (clim3-framebuffer:area-size area2)))))

(define-planted-defect marks.kinds-of-nodes-are-not-compared
    (:suite :clim3.properties.marks :function clim3-framebuffer::same-hierarchy-p)
  (lambda (old new &optional unknown-p)
    (let ((new (copy-structure new)))
      (setf (clim3-framebuffer::skeleton-kind new) (clim3-framebuffer::skeleton-kind old))
      (call-original old new unknown-p))))

(define-planted-defect marks.the-kind-of-a-zone-is-not-compared
    (:suite :clim3.properties.marks :function clim3-framebuffer::different-aspect)
  (lambda (skeleton zone)
    (let ((aspect (call-original skeleton zone)))
      (if (eq aspect :kind) nil aspect))))

(define-planted-defect marks.another-class-is-only-marked
    (:suite :clim3.properties.marks
     :method (update-instance-for-different-class :after (t clim3-ext:update-mixin)))
  (lambda (previous current &key &allow-other-keys)
    (declare (ignore previous))
    (clim3-zone::mark-changed current)
    (clim3-zone::mark-parent current clim3-zone::+new-zone+)))

(define-planted-defect marks.definitions-are-not-noticed
    (:suite :clim3.properties.marks :function clim3-framebuffer::refresh-look)
  (constantly nil))

(define-planted-defect marks.only-definitions-of-paint-are-noticed
    (:suite :clim3.properties.marks
     :method (sb-mop:update-dependent (t clim3-paint::look-watcher)))
  (lambda (generic-function dependent &rest arguments)
    (when (eq generic-function #'clim3-ext:paint)
      (apply #'call-original generic-function dependent arguments))))

(define-planted-defect ports.an-idle-loop-waits-for-an-event
    (:suite :clim3.properties.ports
     :method (clim3:process-events (clim3-framebuffer:framebuffer-port)))
  (lambda (port &key (timeout 0))
    (call-original port :timeout (if (plusp timeout) 60 0))))

(define-planted-defect moves.tiles-are-even
    (:suite :clim3.properties.moves :function clim3-color:even-ink-p)
  (constantly t))

(define-planted-defect moves.inks-of-applications-are-even
    (:suite :clim3.properties.moves :function clim3-color:even-ink-p)
  (lambda (ink)
    (not (typep ink 'clim3:tile))))

(define-planted-defect moves.bands-are-even
    (:suite :clim3.properties.moves :function clim3-gadgets::part-inside-band)
  (lambda (thickness color zone)
    (declare (ignore thickness color))
    (clim3-paint:entire-part zone)))

(define-planted-defect moves.the-ink-of-a-band-that-fills-is-not-checked
    (:suite :clim3.properties.moves :function clim3-gadgets::part-inside-band)
  (lambda (thickness color zone)
    (declare (ignore color))
    (call-original thickness clim3:+black+ zone)))

(define-planted-defect moves.the-ink-below-a-band-is-not-checked
    (:suite :clim3.properties.moves
     :method (clim3-paint:even-part (clim3-gadgets::text-background)))
  (lambda (zone)
    (clim3-gadgets::part-inside-band 1 clim3:+black+ zone)))

(define-planted-defect moves.subclasses-that-paint-are-trusted
    (:suite :clim3.properties.moves :function clim3-paint::answers-for-paint-p)
  (lambda (generic-function class &optional (ignored-classes '(t)))
    (not (null (clim3-paint::classes-with-methods
                generic-function class ignored-classes)))))

(define-planted-defect moves.only-the-most-specific-painter-counts
    (:suite :clim3.properties.moves :function clim3-paint::classes-with-methods)
  (lambda (generic-function class ignored-classes)
    (multiple-value-bind (classes certain-p)
        (call-original generic-function class ignored-classes)
      (values (if (eq generic-function #'clim3-ext:paint)
                  (subseq classes 0 (min 1 (length classes)))
                  classes)
              certain-p))))

(define-planted-defect moves.answers-are-kept
    (:suite :clim3.properties.moves :function clim3-paint::forget-place-answers)
  (constantly nil))

(define-planted-defect moves.paths-do-not-depend-on-clipping
    (:suite :clim3.properties.moves
     :method (clim3-ext:looks-the-same-anywhere-p (clim3:figure)))
  (constantly :clipped))

(define-planted-defect moves.masks-look-the-same-anywhere
    (:suite :clim3.properties.moves :function clim3-paint:known-independence)
  (lambda (zone)
    (or (call-original zone) (and (typep zone 'clim3:masked) t))))

(define-planted-defect moves.changed-contents-are-moved
    (:suite :clim3.properties.moves :function clim3-framebuffer::same-but-moved-p)
  (lambda (old new)
    (and (eq (clim3-framebuffer::skeleton-zone old) (clim3-framebuffer::skeleton-zone new))
         (= (clim3-framebuffer::skeleton-width old) (clim3-framebuffer::skeleton-width new))
         (= (clim3-framebuffer::skeleton-height old)
            (clim3-framebuffer::skeleton-height new)))))

(define-planted-defect moves.zones-need-not-say-anything
    (:suite :clim3.properties.moves :function clim3-paint:known-independence)
  (lambda (zone)
    (or (call-original zone) t)))

(define-planted-defect moves.children-are-not-asked
    (:suite :clim3.properties.moves :function clim3-framebuffer::entirely-moved-p)
  (lambda (old new dh dv)
    (and (clim3-framebuffer::place-shifted-p (clim3-framebuffer::skeleton-place old)
                                             (clim3-framebuffer::skeleton-place new) dh dv)
         (clim3-framebuffer::same-but-moved-p old new)
         (clim3-paint:known-independence (clim3-framebuffer::skeleton-zone new))
         t)))

(define-planted-defect moves.fractions-of-a-pixel-are-rounded
    (:suite :clim3.properties.moves :function clim3-framebuffer::origin-distance)
  (lambda (old new)
    (destructuring-bind (old-hpos old-vpos)
        (subseq (clim3-framebuffer::skeleton-place old) 4 6)
      (destructuring-bind (hpos vpos) (subseq (clim3-framebuffer::skeleton-place new) 4 6)
        (let ((dh (round (- hpos old-hpos)))
              (dv (round (- vpos old-vpos))))
          (if (= 0 dh dv) nil (cons dh dv)))))))

(define-planted-defect moves.the-order-of-still-units-does-not-matter
    (:suite :clim3.properties.moves
     :function clim3-framebuffer::map-over-damage-of-report)
  (lambda (function old new moved-p area dh dv)
    (if (eq old new)
        (funcall function (clim3-framebuffer::painted-area new))
        (call-original function old new moved-p area dh dv))))

(define-planted-defect moves.the-uncovered-strip-is-not-painted
    (:suite :clim3.properties.moves
     :function clim3-framebuffer::map-over-damage-of-report)
  (lambda (function old new moved-p area dh dv)
    (call-original (if moved-p
                       (lambda (part)
                         (funcall function (clim3-framebuffer::common-area part area)))
                       function)
                   old new moved-p area dh dv)))

(define-planted-defect moves.copies-of-changed-units-stay
    (:suite :clim3.properties.moves
     :function clim3-framebuffer::map-over-damage-of-report)
  (lambda (function old new moved-p area dh dv)
    (if moved-p
        (call-original function old new moved-p area dh dv)
        (dolist (unit (remove nil (list old new)))
          (funcall function (clim3-framebuffer::painted-area unit))))))

(define-planted-defect moves.still-units-are-forgotten
    (:suite :clim3.properties.moves
     :function clim3-framebuffer::map-over-damage-of-still-unit)
  (constantly nil))

(define-planted-defect moves.even-units-count-as-larger-than-the-move
    (:suite :clim3.properties.moves
     :function clim3-framebuffer::map-over-damage-of-still-unit)
  (lambda (function skeleton area dh dv)
    (when (equal (clim3-framebuffer::even-area skeleton) clim3-framebuffer::*no-area*)
      (call-original function skeleton area dh dv))))

(define-planted-defect moves.even-parts-are-not-moved
    (:suite :clim3.properties.moves
     :function clim3-framebuffer::map-over-damage-of-still-unit)
  (lambda (function skeleton area dh dv)
    (declare (ignore dh dv))
    (clim3-framebuffer::map-over-rest
     function
     (clim3-framebuffer::common-area (clim3-framebuffer::painted-area skeleton) area)
     (clim3-framebuffer::even-area skeleton))))

(define-planted-defect moves.cut-units-are-moved-if-their-paths-are-clipped
    (:suite :clim3.properties.moves :function clim3-framebuffer::moved-below-edges-p)
  (lambda (old new)
    (and (eq (clim3-framebuffer::skeleton-kind new) :known)
         (null (clim3-framebuffer::skeleton-children old))
         (null (clim3-framebuffer::skeleton-children new))
         (clim3-framebuffer::same-but-moved-p old new)
         (eq (clim3-paint:known-independence (clim3-framebuffer::skeleton-zone new))
             :clipped))))

(define-planted-defect moves.units-without-the-center-of-a-pixel-are-moved
    (:suite :clim3.properties.moves :function clim3-framebuffer::has-center-p)
  (constantly t))

(define-planted-defect moves.zones-are-asked-at-the-scale-one
    (:suite :clim3.properties.moves :function clim3-framebuffer::independence-in-place)
  (lambda (skeleton)
    (clim3-paint:known-independence (clim3-framebuffer::skeleton-zone skeleton))))

(define-planted-defect moves.bands-are-never-thin
    (:suite :clim3.properties.moves :function clim3-gadgets::thin-band-p)
  (constantly nil))

(define-planted-defect moves.any-distance-is-tried
    (:suite :clim3.properties.moves :function clim3-framebuffer::keeps-pixels-p)
  (constantly t))

(define-planted-defect moves.rows-are-copied-in-the-wrong-order
    (:suite :clim3.properties.moves :function clim3-framebuffer::copy-rows)
  (lambda (vector width hstart vstart hend vend dh dv)
    (loop for row in (let ((rows (loop for row from vstart below vend collect row)))
                       (if (plusp dv) rows (reverse rows)))
          do (call-original vector width hstart row hend (1+ row) dh dv))))

(define-planted-defect ports.every-thread-can-run-the-event-loop
    (:suite :clim3.properties.ports :function clim3-framebuffer::register-runner)
  (lambda (port loop-p strict-p)
    (declare (ignore strict-p))
    (call-original port loop-p nil)))

(define-planted-defect ports.an-inner-loop-gives-the-port-away
    (:suite :clim3.properties.ports :function clim3-framebuffer::count-runner)
  (lambda (port loop-p delta)
    (prog1 (call-original port loop-p delta)
      (when (minusp delta)
        (setf (clim3-framebuffer::runners port)
              (remove (bt:current-thread) (clim3-framebuffer::runners port)
                      :key #'first))))))

(define-planted-defect ports.a-window-goes-to-the-thread-that-connects
    (:suite :clim3.properties.ports
     :function clim3-framebuffer::owner-for-new-window)
  (lambda (port candidate)
    (declare (ignore port candidate))
    (bt:current-thread)))

(define-planted-defect ports.a-window-without-owner-is-not-adopted
    (:suite :clim3.properties.ports :function clim3-framebuffer::adopt-entries)
  (lambda (port thread ownerless-p)
    (declare (ignore ownerless-p))
    (call-original port thread nil)))

(define-planted-defect ports.a-window-keeps-an-owner-that-is-gone
    (:suite :clim3.properties.ports
     :function clim3-framebuffer::adopt-entries)
  (lambda (port thread ownerless-p)
    (when ownerless-p
      (loop for entry in (clim3-framebuffer:zone-entries port)
            do (when (null (clim3-framebuffer::owner entry))
                 (setf (clim3-framebuffer::owner entry) thread))))))

(define-planted-defect application.the-port-keeps-the-last-request
    (:suite :clim3.properties.application
     :function clim3-presentation::forget-documentation)
  (constantly nil))

(define-planted-defect application.stays-listed
    (:suite :clim3.properties.application :function clim3-application::remove-entry)
  (constantly nil))

(define-planted-defect application.calls-are-for-the-current-application
    (:suite :clim3.properties.application :function clim3:call-in-application)
  (lambda (application function)
    (if (clim3:port application)
        (clim3:call-in-event-loop (clim3:port application) function)
        nil)))

(define-planted-defect application.the-place-is-taken-by-the-new-thread
    (:suite :clim3.properties.application
     :function clim3-application::run-in-new-thread)
  (lambda (application port)
    (clim3-application::start-thread
     (lambda ()
       (let ((entry (clim3-application::make-entry application)))
         (clim3-application::add-entry entry port)
         (clim3-application::run-entry entry port nil)))
     "Application")))

(define-planted-defect application.the-caller-does-not-wait-for-the-start
    (:suite :clim3.properties.application
     :function clim3-application::wait-for-start)
  (constantly nil))

(define-planted-defect application.a-thread-that-ended-counts-as-started
    (:suite :clim3.properties.application
     :function clim3-application::finish-start)
  (lambda (start state)
    (declare (ignore state))
    (call-original start :ready)))

(define-planted-defect application.a-place-stays-when-its-thread-is-killed
    (:suite :clim3.properties.application
     :function clim3-application::release-entry)
  (constantly nil))

(define-planted-defect application.a-new-thread-has-global-variables
    (:suite :clim3.properties.application
     :function clim3-application::with-inherited-variables)
  #'identity)

(define-planted-defect application.runs-on-a-port-that-is-taken
    (:suite :clim3.properties.application
     :function clim3-application::other-thread-of-port)
  (constantly nil))

(define-planted-defect frames.a-detached-zone-loses-the-focus-at-once
    (:suite :clim3.properties.frames :function clim3-zone::release-child)
  (lambda (child zone)
    (let ((root (clim3-ext:root-zone zone)))
      (when (and (clim3-ext:parent root)
                 (clim3:focused-zone root)
                 (member child (chain-to-root (clim3:focused-zone root))))
        (setf (clim3:focused-zone root) nil)))
    (call-original child zone)))

(define-planted-defect frames.the-focus-comes-back-to-a-removed-zone
    (:suite :clim3.properties.frames
     :function clim3-framebuffer::refresh-suspended-focuses)
  (constantly nil))

(define-planted-defect frames.the-old-slots-are-not-emptied
    (:suite :clim3.properties.frames :function clim3-application::move-panes)
  (lambda (application layout holder)
    (setf (clim3-application::shown-layout application) nil
          (clim3:child (clim3-application::holder application)) nil)
    (call-original application layout holder)))

(define-planted-defect frames.typing-leaves-the-caret-out-of-view
    (:suite :clim3.properties.frames
     :method (clim3-ext:show-focus-area (clim3-gadgets::text-control)))
  (constantly nil))

(define-planted-defect frames.a-pane-that-is-not-shown-is-made-again
    (:suite :clim3.properties.frames :function clim3:find-pane)
  (lambda (pane-name &optional (application clim3:*application*))
    (let ((known (assoc pane-name (clim3-application::panes application))))
      (when (and known (null (clim3-ext:parent (cdr known))))
        (setf (clim3-application::panes application)
              (remove known (clim3-application::panes application))))
      (call-original pane-name application))))

(define-planted-defect frames.a-layout-is-known-before-it-is-made
    (:suite :clim3.properties.frames :function clim3-application::find-layout)
  (lambda (application layout-name)
    (if (assoc layout-name (clim3-application::layouts application))
        (call-original application layout-name)
        (let ((entry (cons layout-name
                           (clim3-application::make-layout (clim3:wrap) '()))))
          (unwind-protect (call-original application layout-name)
            (alexandria:appendf (clim3-application::layouts application)
                                (list entry)))))))

(define-planted-defect frames.a-layout-is-made-for-each-switch
    (:suite :clim3.properties.frames :function clim3-application::find-layout)
  (lambda (application layout-name)
    (let ((known (assoc layout-name (clim3-application::layouts application))))
      (unless (or (null known)
                  (eq (cdr known) (clim3-application::shown-layout application)))
        (setf (clim3-application::layouts application)
              (remove known (clim3-application::layouts application)))))
    (call-original application layout-name)))

(define-planted-defect frames.a-drag-goes-on-after-a-switch
    (:suite :clim3.properties.frames
     :method (clim3:release-capture (clim3-framebuffer:framebuffer-port)))
  (constantly nil))

(define-planted-defect frames.a-pane-is-taken-out-of-any-zone
    (:suite :clim3.properties.frames
     :function clim3-application::check-panes-movable)
  (lambda (application layout)
    (loop for (pane-name) in (clim3-application::layout-slots layout)
          for parent = (clim3-ext:parent (clim3:find-pane pane-name application))
          do (when parent (setf (clim3:child parent) nil)))))

(define-planted-defect frames.stale-panes-are-displayed-too-late
    (:suite :clim3.properties.frames :function clim3-application::move-panes)
  (lambda (application layout holder)
    (loop for (pane-name) in (clim3-application::layout-slots layout)
          for pane = (clim3:find-pane pane-name application)
          do (when (typep pane 'clim3-application::display-pane)
               (setf (clim3-application::stale-p pane) t)))
    (call-original application layout holder)
    (clim3-application::redisplay-stale-panes application layout)))

(define-planted-defect frames.a-failure-is-forgotten
    (:suite :clim3.properties.frames
     :function clim3-application::redisplay-stale-panes)
  (lambda (application layout)
    (let ((completed-p nil))
      (unwind-protect (progn (call-original application layout)
                             (setf completed-p t))
        (unless completed-p
          (loop for (nil . pane) in (clim3-application::panes application)
                do (when (typep pane 'clim3-application::display-pane)
                     (setf (clim3-application::stale-p pane) nil))))))))

(define-planted-defect frames.explicit-panes-are-displayed-after-commands
    (:suite :clim3.properties.frames
     :function clim3-application::note-commands-executed)
  (lambda (application)
    (loop for (nil . pane) in (clim3-application::panes application)
          do (when (typep pane 'clim3-application::display-pane)
               (setf (clim3-application::stale-p pane) t)))))

(define-planted-defect frames.each-menu-bar-is-new
    (:suite :clim3.properties.frames
     :method (clim3-application::same-contents-p
              (clim3-application::menu-bar-pane t t)))
  (constantly nil))

(define-planted-defect frames.equal-texts-are-not-the-same
    (:suite :clim3.properties.frames
     :method (clim3-application::same-contents-p (t t t)))
  (lambda (pane old new)
    (declare (ignore pane))
    (eq old new)))

(define-planted-defect frames.a-switch-ends-every-drag
    (:suite :clim3.properties.frames
     :function clim3-application::end-drag-in-layout)
  (lambda (application)
    (clim3:release-capture (clim3:port application))))

(define-planted-defect application.errors-are-for-everybody
    (:suite :clim3.properties.application
     :function clim3-application::run-command-loop)
  (lambda (application)
    (handler-bind ((error (lambda (condition)
                            (unless (eq clim3:*application* application)
                              (clim3:handle-command-error application condition)))))
      (call-original application))))

(define-planted-defect application.a-posted-abort-abandons-the-command
    (:suite :clim3.properties.application
     :function clim3:call-in-application)
  (lambda (application function)
    (let ((entry (clim3-application::find-entry application)))
      (when entry
        (clim3:call-in-event-loop
         (clim3:port application)
         (lambda ()
           (when (eq entry (clim3-application::find-entry application))
             (clim3-application::call-as-application application function))))))))

(define-planted-defect application.requests-stay-in-other-calls
    (:suite :clim3.properties.application
     :function clim3-application::call-as-application)
  (lambda (application function)
    (let ((contexts clim3-ext:*input-context*) (command-table clim3-ext:*command-table*))
      (call-original application
                     (lambda ()
                       (let ((clim3-ext:*input-context* contexts)
                             (clim3-ext:*command-table* command-table))
                         (funcall function)))))))

(define-planted-defect limits.a-window-gives-its-contents-two-sizes
    (:suite :clim3.properties.limits
     :method (clim3-ext:impose-child-layouts (clim3:window)))
  (lambda (window)
    (let ((child (clim3:child window)))
      (unless (null child)
        (clim3-ext:impose-size child (clim3:width window) (clim3:height window))))
    (call-original window)))

(define-planted-defect typein.the-window-does-not-hear-of-the-bottom
    (:suite :clim3.properties.typein :function clim3-layout::note-bottom-changed)
  (constantly nil))

(define-planted-defect typein.the-heights-of-the-layers-are-added
    (:suite :clim3.properties.typein :function clim3-layout::height-above-layers)
  (lambda (window)
    (- (clim3:height window)
       (loop for layer in (clim3-ext:layers window)
             when (clim3-ext:takes-space-p layer)
               sum (clim3-layout::bottom-height
                    layer (clim3:width window) (clim3:height window))))))

(define-planted-defect typein.an-overlay-is-always-asked
    (:suite :clim3.properties.typein
     :method (clim3-ext:changes-noted-p (clim3-gadgets::overlay)))
  (constantly nil))

(define-planted-defect typein.an-overlay-is-never-asked
    (:suite :clim3.properties.typein
     :method (clim3-ext:changes-noted-p (clim3-gadgets::overlay)))
  (constantly t))

(define-planted-defect typein.candidates-get-new-zones
    (:suite :clim3.properties.typein :function clim3-application::same-candidate-p)
  (constantly nil))

(define-planted-defect typein.what-is-gone-stays-in-the-list
    (:suite :clim3.properties.typein :function clim3-application::in-window-of-p)
  (constantly t))

(define-planted-defect pointer.the-path-of-a-press-is-older-than-the-preview
    (:suite :clim3.properties.pointer :function clim3-framebuffer::offer-pointer-event)
  (lambda (entry event
           &optional (finder (clim3-framebuffer::make-path-finder entry)))
    (if (and (typep event 'clim3:button-press-event)
             (null (clim3-framebuffer::captured-zone entry))
             (not (nth-value 1 (clim3-framebuffer::input-layer entry))))
        (let ((path (clim3-framebuffer::found-path finder)))
          (or (clim3-framebuffer::preview entry event)
              (clim3-framebuffer::offer-press entry path event)))
        (call-original entry event finder))))

(define-planted-defect keys.hyper-is-forgotten-with-one-of-two-keys
    (:suite :clim3.properties.keys :function clim3-sdl::note-key)
  (lambda (held-keys key-code scancode down-p)
    (if down-p
        (call-original held-keys key-code scancode down-p)
        (remove (if (<= #x20000006 key-code #x20000007) :hyper :super)
                held-keys :key #'cdr))))

(define-planted-defect keys.hyper-is-super-as-well
    (:suite :clim3.properties.keys :function clim3-sdl::complete-modifiers)
  (lambda (modifiers held-keys)
    (logior modifiers (call-original modifiers held-keys))))

(define-planted-defect events.clx-hyper-hides-super
    (:suite :clim3.properties.events :function clim3-clx-framebuffer::bit-names)
  (lambda (keysyms)
    (let ((clim3-clx-framebuffer::*modifier-keysyms*
            (reverse clim3-clx-framebuffer::*modifier-keysyms*)))
      (call-original keysyms))))

(define-planted-defect events.clx-num-lock-is-hyper
    (:suite :clim3.properties.events :function clim3-clx-framebuffer::bit-names)
  (lambda (keysyms)
    (call-original (mapcar (lambda (bit-keysyms) (remove #xff7f bit-keysyms))
                           keysyms))))

(define-planted-defect keys.keypad-always-gives-digits
    (:suite :clim3.properties.keys :function clim3-sdl:decode-key)
  (lambda (key-code modifiers)
    (call-original key-code (if (integerp modifiers)
                                (logior #x1000 modifiers)
                                modifiers))))

(define-planted-defect gadgets.a-held-button-stays-sunk-outside
    (:suite :clim3.properties.gadgets
     :method (clim3-gadgets::pressed-p (clim3-gadgets::release-action)))
  (lambda (gadget)
    (and (clim3-gadgets::armed-button gadget) t)))

(define-planted-defect gadgets.edges-are-not-marked
    (:suite :clim3.properties.gadgets :function clim3-gadgets::mark-edges)
  (constantly nil))

(define-planted-defect scrolling.shift-does-not-matter
    (:suite :clim3.properties.scrolling :function clim3-layout::wheel-steps)
  (lambda (event)
    (values (clim3:event-dx event) (clim3:event-dy event))))

(define-planted-defect scrolling.what-is-turned-around-is-turned-back
    (:suite :clim3.properties.scrolling :function clim3-layout::wheel-steps)
  (lambda (event)
    (if (member :shift (clim3:event-modifiers event))
        (values (clim3:event-dy event) (clim3:event-dx event))
        (call-original event))))

(define-planted-defect fields.the-caret-is-on-the-prompt
    (:suite :clim3.properties.fields :function clim3-gadgets::text-indentation)
  (constantly 0))

(define-planted-defect gadgets.the-text-of-a-slider-stays
    (:suite :clim3.properties.gadgets :function clim3-gadgets::show-value)
  (lambda (slider)
    (let ((wrap (clim3-gadgets::value-wrap slider)))
      (when (and wrap (null (clim3:children wrap)))
        (call-original slider)))))

(define-planted-defect menus.what-gets-the-focus-back-is-shown
    (:suite :clim3.properties.menus :function clim3-framebuffer::gain-focus)
  (lambda (entry zone)
    (call-original entry zone)
    (clim3-ext:show-focus zone)))

(define-planted-defect fields.a-key-is-for-something-out-of-view
    (:suite :clim3.properties.fields :function clim3-framebuffer::offer-typed-event)
  (lambda (entry event)
    (and (clim3-framebuffer::offer-event
          entry (clim3-framebuffer::focus-path entry) event)
         t)))

(define-planted-defect fields.a-key-shows-the-start-of-a-long-control
    (:suite :clim3.properties.fields
     :method (clim3-ext:show-focus-area (clim3-gadgets::text-control)))
  (lambda (control)
    (clim3:scroll-into-view control)))

(define-planted-defect typein.a-request-shows-its-field
    (:suite :clim3.properties.typein :function clim3-ext:focus-in-place)
  (lambda (zone)
    (prog1 (call-original zone)
      (unless (null zone)
        (clim3-ext:show-focus zone)))))

(define-planted-defect focus.stays-out-of-view
    (:suite :clim3.properties.focus :function clim3:focus)
  (lambda (zone)
    (clim3-ext:focus-in-place zone)))

(define-planted-defect focus.a-click-moves-the-view
    (:suite :clim3.properties.focus :function clim3-ext:focus-in-place)
  (lambda (zone)
    (when (call-original zone)
      (clim3-ext:show-focus zone)
      t)))

(define-planted-defect keys.caps-lock-changes-shortcuts
    (:suite :clim3.properties.keys :function clim3-sdl::level-modifiers)
  (lambda (modifiers)
    (logior (logand modifiers #x2000) (call-original modifiers))))

(define-planted-defect keys.caps-lock-is-ignored
    (:suite :clim3.properties.keys :function clim3-sdl::level-modifiers)
  (lambda (modifiers)
    (logandc2 (call-original modifiers) #x2000)))

(define-planted-defect events.clx-caps-lock-changes-shortcuts
    (:suite :clim3.properties.events
     :function clim3-clx-framebuffer::caps-lock-applies-p)
  (lambda (port keysym modifiers)
    (call-original port keysym (logand modifiers 3))))

(define-planted-defect events.clx-shift-selects-digits
    (:suite :clim3.properties.events :function clim3-clx-framebuffer::decode-keysyms)
  (lambda (port keysyms modifiers)
    (call-original port keysyms
                   (if (logtest 1 modifiers)
                       (logxor modifiers (clim3-clx-framebuffer::num-lock port))
                       modifiers))))

(define-planted-defect events.clx-shift-selects-break
    (:suite :clim3.properties.events :function clim3-clx-framebuffer::first-keysym-only-p)
  (lambda (keysym)
    (declare (ignore keysym))
    nil))

(define-planted-defect moves.rounds-say-nothing-about-unknown-zones
    (:suite :clim3.properties.moves :function clim3-framebuffer::damage-of-round)
  (lambda (old new)
    (multiple-value-bind (region reports) (call-original old new)
      (values region
              (remove-if (lambda (report)
                           (and (eq (car report) (cdr report))
                                (eq (clim3-framebuffer::skeleton-kind (cdr report)) :unknown)))
                         reports)))))

(define-planted-defect moves.rounds-forget-a-report
    (:suite :clim3.properties.moves :function clim3-framebuffer::damage-of-round)
  (lambda (old new)
    (multiple-value-bind (region reports) (call-original old new)
      (values region (rest reports)))))

(define-planted-defect moves.rounds-report-nothing
    (:suite :clim3.properties.moves :function clim3-framebuffer::damage-of-round)
  (lambda (old new)
    (values (call-original old new))))

(define-planted-defect moves.every-unit-is-looked-at-without-a-distance
    (:suite :clim3.properties.moves :function clim3-framebuffer::find-move)
  (lambda (reports skeleton size)
    (clim3-framebuffer::damage-of-move '() '() (make-hash-table) skeleton '(0 0 400 400) 0 1)
    (call-original reports skeleton size)))

(define-planted-defect frames.the-pointer-overrides-the-command-pane
    (:suite :clim3.properties.frames :function clim3-application::prefer-local-interactors)
  (lambda (application panes)
    (declare (ignore application))
    panes))

(define-planted-defect frames.the-output-keeps-its-first-limit
    (:suite :clim3.properties.frames
     :method (clim3-ext:take-over (clim3-application::output-pane t)))
  (constantly nil))

(define-planted-defect frames.the-output-always-goes-with-the-input
    (:suite :clim3.properties.frames :function clim3-application::output-pane-stream)
  (constantly nil))

(define-planted-defect frames.a-command-can-use-another-applications-field
    (:suite :clim3.properties.frames
     :method (clim3-application::taken-p (clim3-application::application-pane t)))
  (constantly nil))

(define-planted-defect frames.prompts-are-those-of-any-application
    (:suite :clim3.properties.frames :function clim3-presentation:requests-of)
  (lambda (application)
    (declare (ignore application))
    clim3-ext:*input-context*))

(define-planted-defect frames.a-question-goes-to-another-application
    (:suite :clim3.properties.frames
     :method (clim3-application::taken-p (clim3-application::typein-pane t)))
  (constantly nil))

(define-planted-defect frames.prompts-of-parts-are-shown
    (:suite :clim3.properties.frames :function clim3-application::prompt-text)
  (lambda (requests command-loop-p)
    (if (and requests (clim3-ext:part-request-p (first requests)))
        (clim3:input-context-prompt (first requests))
        (call-original requests command-loop-p))))

(define-planted-defect frames.prompts-wait-for-another-documentation
    (:suite :clim3.properties.frames :function clim3-application::follow-panes)
  (let ((last-entries :none))
    (lambda (entries)
      (unless (eq entries last-entries)
        (setf last-entries entries)
        (call-original entries)))))

(define-planted-defect typed-input.a-possibility-that-was-given-up-leaves-parts
    (:suite :clim3.properties.typed-input :function clim3-presentation::forget-parsed-after)
  (lambda (buffer position)
    (declare (ignore buffer position))
    nil))

(define-planted-defect typed-input.parts-of-parts-are-parts
    (:suite :clim3.properties.typed-input :function clim3-presentation::outermost-parts)
  (lambda (reading)
    (reverse (rest (clim3-presentation::parsed reading)))))

(define-planted-defect typed-input.what-was-typed-is-forgotten
    (:suite :clim3.properties.typed-input :function clim3-application::answer)
  (lambda (session object label &optional gesture)
    (declare (ignore gesture))
    (call-original session object label)))

(define-planted-defect typed-input.an-action-is-noted-when-it-is-supplied
    (:suite :clim3.properties.typed-input :function clim3-command::wait-for-action)
  (lambda (view)
    (multiple-value-bind (action label gesture) (call-original view)
      (clim3-ext:note-answer clim3:*application* (clim3:ptype 'clim3:command) nil
                             action label gesture t)
      (values action label gesture))))

(define-planted-defect edit.yank-pop-works-after-any-command
    (:suite :clim3.properties.edit :function clim3-edit::previous-command-kind)
  (lambda (buffer)
    (if (clim3-edit::yank-start buffer) :yank (call-original buffer))))

(define-planted-defect input-history.each-type-object-has-a-history
    (:suite :clim3.properties.input-history
     :method (clim3:history-key (clim3:presentation-type)))
  #'identity)

(define-planted-defect input-history.a-yank-goes-to-the-end
    (:suite :clim3.properties.input-history :function clim3-application::insert-entry)
  (lambda (field entries index start end)
    (declare (ignore start end))
    (let ((end (length (clim3-gadgets:value field))))
      (call-original field entries index end end))))

(define-planted-defect input-history.goes-on-whatever-has-happened
    (:suite :clim3.properties.input-history :function clim3-application::contains-elements-p)
  (constantly t))

(define-planted-defect input-history.equal-answers-are-remembered-twice
    (:suite :clim3.properties.input-history :function clim3-application::same-text-p)
  (constantly nil))

(define-planted-defect input-history.every-answer-is-remembered
    (:suite :clim3.properties.input-history :function clim3-application::key-for)
  (lambda (type history)
    (declare (ignore history))
    (call-original type t)))

(define-planted-defect input-history.only-the-type-itself-is-secret
    (:suite :clim3.properties.input-history :function clim3-presentation::all-parts)
  (constantly '()))

(define-planted-defect input-history.a-click-tells-the-secret
    (:suite :clim3.properties.input-history :function clim3-application::secret-answer-type)
  (constantly nil))

(define-planted-defect input-history.a-buffered-object-has-no-secret-parts
    (:suite :clim3.properties.input-history :function clim3-application::part-type)
  (lambda (type start end object label elements)
    (declare (ignore start end object label elements))
    type))

(define-planted-defect input-history.a-secret-default-is-shown
    (:suite :clim3.properties.input-history :function clim3-presentation:default-text)
  (lambda (type default &optional view)
    (if (and default (clim3-presentation:secret-type type (first default)))
        (clim3:present-to-string (first default) type view)
        (call-original type default view))))

(define-planted-defect command.a-default-sees-no-arguments
    (:suite :clim3.properties.command :function clim3-ext:parameter-default)
  (lambda (parameter earlier-arguments)
    (declare (ignore earlier-arguments))
    (call-original parameter '())))

(define-planted-defect command.an-optional-argument-can-not-be-left-out
    (:suite :clim3.properties.command
     :function clim3-command::parse-optional-arguments)
  (lambda (parameters earlier named-p buffer view)
    (declare (ignore named-p))
    (call-original parameters earlier nil buffer view)))

(define-planted-defect typed-input.a-space-completes-nothing
    (:suite :clim3.properties.typed-input
     :function clim3-application::complete-before-space)
  (constantly nil))

(define-planted-defect command.a-default-that-fails-is-nil
    (:suite :clim3.properties.command :function clim3-command::argument-default)
  (lambda (parameter earlier-arguments)
    (multiple-value-bind (default state) (call-original parameter earlier-arguments)
      (values default (if (eq state :failed) :none state)))))

(define-planted-defect typed-input.the-dialog-is-forgotten
    (:suite :clim3.properties.typed-input :function clim3-application::ask-in-dialog)
  (constantly nil))

(define-planted-defect syntax.the-outer-type-is-asked-for-words
    (:suite :clim3.properties.syntax :function clim3-presentation::wrong-name-message)
  (lambda (token)
    (let ((clim3-presentation::*parsing* (last clim3-presentation::*parsing*)))
      (call-original token))))

(define-planted-defect command.any-name-is-taken
    (:suite :clim3.properties.command :function clim3-command::check-argument-names)
  (constantly nil))

(define-planted-defect mailbox.windows-are-compared-as-objects
    (:suite :clim3.properties.mailbox :function clim3-port::replaces-p)
  (lambda (new old)
    (and (eq (second new) (second old)) (call-original new old))))

(define-planted-defect calls.a-dropped-event-ends-the-queue
    (:suite :clim3.properties.calls :function clim3-ext:next-event)
  (lambda (port &key timeout)
    (declare (ignore timeout))
    (let ((event (clim3-port:mailbox-pop (clim3-ext:event-queue port))))
      (and event (clim3-framebuffer:decode-event port event)))))

(define-planted-defect reader.closed-windows-stay-in-the-table
    (:suite :clim3.properties.reader :function clim3-clx-framebuffer::remove-window)
  (lambda (connection generation)
    (declare (ignore connection generation))
    nil))

(define-planted-defect reader.windows-are-numbered-like-those-of-x
    (:suite :clim3.properties.reader :function clim3-clx-framebuffer::add-window)
  (lambda (connection id)
    (call-original connection id)
    (setf (cdr (first (clim3-clx-framebuffer::generations connection))) id)))

(define-planted-defect reader.keymap-changes-when-queued
    (:suite :clim3.properties.reader :function clim3-ext:post-event)
  (lambda (port event)
    (if (eq (first event) :mapping)
        (apply #'clim3-clx-framebuffer::change-keymap port (rest (rest event)))
        (call-original port event))))

(define-planted-defect reader.ends-silently
    (:suite :clim3.properties.reader :function clim3-clx-framebuffer::end-reader)
  (lambda (connection)
    (when (clim3-clx-framebuffer::reader-closes-p connection)
      (call-original connection))))

(define-planted-defect reader.close-forgets-that-the-reader-closes
    (:suite :clim3.properties.reader :function clim3-clx-framebuffer::end-reader)
  (lambda (connection)
    (setf (clim3-clx-framebuffer::reader-closes-p connection) nil)
    (call-original connection)))

(define-planted-defect reader.half-a-request-is-no-loss
    (:suite :clim3.properties.reader :function clim3-clx-framebuffer::mark-as-lost)
  (lambda (connection)
    (when (eq (bt:current-thread) (clim3-clx-framebuffer::reader connection))
      (call-original connection))))

(define-planted-defect reader.nobody-queues-for-the-lock
    (:suite :clim3.properties.reader :function clim3-clx-framebuffer::take-lock)
  (lambda (connection)
    (sb-thread:grab-mutex (clim3-clx-framebuffer::connection-lock connection))))

(define-planted-defect reader.icons-are-not-looked-at-in-time
    (:suite :clim3.properties.reader :function clim3-clx-framebuffer::icon-cardinals)
  (lambda (icon)
    icon))

(define-planted-defect session.the-baton-is-given-before-the-way-back-is-there
    (:suite :clim3.properties.session
     :function clim3-framebuffer::call-without-baton)
  (lambda (baton function)
    (clim3-framebuffer::give-baton baton)
    (clim3-framebuffer::transition :given)
    (unwind-protect (funcall function)
      (clim3-framebuffer::take-baton baton))))

(define-planted-defect session.a-loop-that-waits-keeps-the-baton
    (:suite :clim3.properties.session
     :function clim3-framebuffer::call-without-baton)
  (lambda (baton function)
    (declare (ignore baton))
    (funcall function)))

(define-planted-defect session.the-baton-stays-with-a-thread-that-has-ended
    (:suite :clim3.properties.session :function clim3-framebuffer::takeable-p)
  #'null)

(define-planted-defect session.the-baton-is-taken-while-another-thread-has-it
    (:suite :clim3.properties.session :function clim3-framebuffer::try-baton)
  (lambda (baton ticket now)
    (declare (ignore ticket now))
    (setf (clim3-framebuffer::baton-owner baton) (bt:current-thread))
    :taken))

(define-planted-defect session.a-thread-takes-the-events-of-another
    (:suite :clim3.properties.session :function clim3-framebuffer::claim-event)
  (constantly :take))

(define-planted-defect session.the-events-of-another-thread-are-dropped
    (:suite :clim3.properties.session :function clim3-framebuffer::claim-event)
  (lambda (port thread event token &optional take-p)
    (let ((answer (call-original port thread event token take-p)))
      (if (eq answer :leave) :drop answer))))

(define-planted-defect session.a-thread-waits-behind-the-events-of-another
    (:suite :clim3.properties.session :function clim3-port::find-own-event)
  (lambda (mailbox claim take-p)
    (let ((cell (clim3-port::mailbox-events mailbox)))
      (loop until (or (null cell) (not (null (car cell))))
            do (setf cell (cdr cell)))
      (if (and (not (null cell))
               (not (null claim))
               (eq (funcall claim (car (car cell)) (cdr (car cell))) :leave))
          nil
          (call-original mailbox claim take-p)))))

(define-planted-defect session.the-window-of-a-dead-thread-stays
    (:suite :clim3.properties.session
     :function clim3-framebuffer::disconnect-windows-of-dead-threads)
  (constantly nil))

(define-planted-defect session.a-window-without-a-runner-can-not-be-closed
    (:suite :clim3.properties.session
     :function clim3-framebuffer::close-event-p)
  (constantly nil))

(define-planted-defect session.a-thread-in-the-debugger-always-keeps-the-baton
    (:suite :clim3.properties.session
     :function clim3-framebuffer::keeps-baton-in-debugger-p)
  #'clim3-framebuffer::holds-baton-p)

(define-planted-defect session.a-thread-in-the-debugger-never-keeps-the-baton
    (:suite :clim3.properties.session
     :function clim3-framebuffer::keeps-baton-in-debugger-p)
  (constantly nil))

(define-planted-defect session.each-entry-of-the-debugger-counts
    (:suite :clim3.properties.session
     :function clim3-framebuffer::in-debugger-p)
  (constantly nil))

(define-planted-defect session.a-thread-that-does-not-run-the-loop-takes-no-turn
    (:suite :clim3.properties.session
     :function clim3-port:call-holding-baton)
  (lambda (port function)
    (declare (ignore port))
    (funcall function)))

(define-planted-defect session.the-baton-is-not-released
    (:suite :clim3.properties.session
     :function clim3-port:call-releasing-baton)
  (lambda (port function)
    (declare (ignore port))
    (funcall function)))

(define-planted-defect session.a-thread-waits-for-an-event-without-its-turn
    (:suite :clim3.properties.session
     :function clim3-framebuffer::check-may-wait)
  (constantly nil))
(define-planted-defect keyboard.a-scroller-around-a-field-is-a-stop
    (:suite :clim3.properties.keyboard
     :function clim3-gadgets::accepting-zone-inside-p)
  (constantly nil))

;;; What takes the place of a target that is gone was not chosen by the user.
(define-planted-defect keyboard.the-target-moves-by-itself
    (:suite :clim3.properties.keyboard
     :function clim3-framebuffer::current-target)
  (lambda (port)
    (let* ((target (clim3-framebuffer::target port))
           (good-p (and target (not (clim3-framebuffer::target-ended-p target)))))
      (or (call-original port)
          (progn
            (when (and good-p (clim3-framebuffer::target-ended-p target))
              (clim3-framebuffer::step-target
               (clim3-framebuffer::target-entry target) nil))
            (let ((target (clim3-framebuffer::target port)))
              (and target
                   (not (clim3-framebuffer::target-ended-p target))
                   (eq (clim3-framebuffer::target-state target) t)
                   target)))))))

(define-planted-defect keyboard.a-target-that-is-gone-stays
    (:suite :clim3.properties.keyboard
     :function clim3-framebuffer::target-state)
  (constantly t))

(define-planted-defect keyboard.hints-are-tried-only-in-the-middle
    (:suite :clim3.properties.keyboard
     :function clim3-framebuffer::area-difference)
  (constantly '()))

(define-planted-defect keyboard.a-submenu-does-not-cover-a-menu
    (:suite :clim3.properties.keyboard :function clim3-framebuffer::press-at-pixel)
  (lambda (entry hpos vpos)
    (declare (ignore hpos vpos))
    (call-original entry 1 1)))

(define-planted-defect keyboard.hints-cover-each-other
    (:suite :clim3.properties.keyboard :function clim3-framebuffer::free-area)
  (lambda (layer hpos vpos width height taken)
    (declare (ignore taken))
    (call-original layer hpos vpos width height '())))

(define-planted-defect keyboard.the-pointer-is-on-the-mark-of-a-scroller
    (:suite :clim3.properties.keyboard
     :method (clim3-ext:map-over-children-at-position
              (t clim3-gadgets:scroller t t)))
  (lambda (function zone hpos vpos)
    (dolist (child (reverse (clim3:children zone)))
      (funcall function child hpos vpos))))

(define-planted-defect keyboard.a-key-of-a-command-is-free-for-an-argument
    (:suite :clim3.properties.keyboard :function clim3-command::meaning-of-keystrokes)
  (lambda (sequence)
    (if (clim3-command::acquiring-action-p) (call-original sequence) nil)))

(define-planted-defect keyboard.two-hints-do-the-same
    (:suite :clim3.properties.keyboard :function clim3-ext:same-effect-p)
  (constantly nil))

(define-planted-defect keyboard.hints-cover-the-first-letters
    (:suite :clim3.properties.keyboard :function clim3-framebuffer::area-beside)
  (constantly nil))

(define-planted-defect keyboard.the-text-around-a-hint-does-not-count
    (:suite :clim3.properties.keyboard :function clim3-framebuffer::area-to-spare)
  (lambda (thing area text-p zone zone-hmin)
    (declare (ignore text-p))
    (call-original thing area nil zone zone-hmin)))

(define-planted-defect keyboard.a-hint-is-at-the-corner-of-all-lines
    (:suite :clim3.properties.keyboard :function clim3-framebuffer::area-to-label)
  (lambda (entry zone)
    (clim3-framebuffer::unit-area (clim3-framebuffer::visible-area entry zone)
                                  (clim3-framebuffer::window-scale entry))))

(define-planted-defect keyboard.hints-are-between-two-rows
    (:suite :clim3.properties.keyboard :function clim3-framebuffer::row-place)
  (lambda (vmin vmax height)
    (declare (ignore vmax))
    (- vmin (floor height 2))))

(define-planted-defect splits.minimum-sizes-do-not-count
    (:suite :clim3.properties.splits :function clim3-gadgets::divide-size)
  (lambda (size proportions minima)
    (call-original size proportions (mapcar (constantly 0) minima))))

(define-planted-defect splits.the-divider-moves-the-wrong-panes
    (:suite :clim3.properties.splits :function clim3-gadgets::value-for-start)
  (lambda (split divider start)
    (let ((value (call-original split divider start)))
      (if (equal value (clim3-gadgets:value split)) value (reverse value)))))

(define-planted-defect splits.giving-up-keeps-the-sizes
    (:suite :clim3.properties.splits :function clim3-gadgets::stop-dragging-divider)
  (lambda (split completed-p)
    (declare (ignore completed-p))
    (call-original split t)))

(define-planted-defect splits.a-disabled-split-can-be-moved
    (:suite :clim3.properties.splits
     :method (clim3-gadgets:active-p (clim3-gadgets::divider)))
  (constantly t))

(define-planted-defect splits.an-update-forgets-the-user
    (:suite :clim3.properties.splits :method (clim3-ext:take-over (clim3-gadgets:split t)))
  (lambda (old new)
    (setf (clim3-gadgets::current-proportions old) nil)
    (call-original old new)))

(define-planted-defect splits.an-update-does-not-hear-the-client
    (:suite :clim3.properties.splits :method (clim3-ext:take-over (clim3-gadgets:split t)))
  (lambda (old new)
    (declare (ignore new))
    (clim3-gadgets::note-proportions old)))

(define-planted-defect splits.the-heights-stay
    (:suite :clim3.properties.splits :function clim3-gadgets::note-proportions)
  (lambda (split)
    (clim3-zone::mark-changed split)))

(define-planted-defect splits.the-split-is-not-marked
    (:suite :clim3.properties.splits :function clim3-zone::mark-changed)
  (lambda (zone)
    (unless (typep zone 'clim3-gadgets:split)
      (call-original zone))))

(define-planted-defect marks.the-check-leaves-a-child-with-another-size
    (:suite :clim3.properties.marks :function clim3-framebuffer::same-answers-p)
  (lambda (entry skeleton width height)
    (declare (ignore width height))
    (and (clim3-framebuffer::call-without-vain-marks
          (lambda ()
            (let ((clim3-framebuffer::*fractional-p* nil))
              (clim3-framebuffer::ask-zones skeleton)))
          skeleton)
         (not (clim3-zone::changed-p (clim3-framebuffer:zone entry)))
         (equal (clim3-framebuffer::environment entry)
                (clim3-zone::display-environment)))))

(define-planted-defect session.taking-the-baton-back-can-be-interrupted
    (:suite :clim3.properties.session
     :function clim3-framebuffer::retake-baton)
  (lambda (baton)
    (let ((sb-sys:*allow-with-interrupts* t))
      (sb-sys:with-interrupts
        (clim3-framebuffer::take-baton baton :report-late-p t)))))

(define-planted-defect session.the-baton-is-released-by-a-thread-without-it
    (:suite :clim3.properties.session
     :function clim3-framebuffer::check-holds-baton)
  (constantly nil))

(define-planted-defect session.a-thread-without-a-loop-keeps-the-baton-in-the-debugger
    (:suite :clim3.properties.session
     :function clim3-framebuffer::call-with-debugger-hook)
  (lambda (baton function)
    (declare (ignore baton))
    (funcall function)))

(define-planted-defect application.an-application-that-is-killed-leaves-its-windows
    (:suite :clim3.properties.application
     :function clim3-application::close-windows)
  (constantly nil))

(define-planted-defect session.the-baton-is-not-kept-for-the-longest-waiter
    (:suite :clim3.properties.session
     :function clim3-framebuffer::turn-p)
  (lambda (baton ticket)
    (declare (ignore ticket))
    (clim3-framebuffer::takeable-p (clim3-framebuffer::baton-owner baton))))

(define-planted-defect session.the-baton-is-kept-for-a-thread-forever
    (:suite :clim3.properties.session
     :function clim3-framebuffer::settle-row)
  (lambda (baton now)
    (declare (ignore now))
    (let ((head (first (clim3-framebuffer::baton-row baton))))
      (setf (clim3-framebuffer::baton-row baton)
            (delete-if-not #'bt:thread-alive-p
                           (clim3-framebuffer::baton-row baton)
                           :key #'car))
      (not (eq (first (clim3-framebuffer::baton-row baton)) head)))))

(define-planted-defect session.a-thread-with-endless-work-keeps-the-baton
    (:suite :clim3.properties.session
     :function clim3-framebuffer::turn-p)
  (lambda (baton ticket)
    (and (clim3-framebuffer::takeable-p (clim3-framebuffer::baton-owner baton))
         (or (null ticket)
             (eq (first (clim3-framebuffer::baton-row baton)) ticket)))))

(define-planted-defect session.the-registry-is-asked-with-the-mailbox-locked
    (:suite :clim3.properties.session
     :function clim3-framebuffer::add-zone-entry)
  (lambda (port entry)
    (clim3-port:with-mailbox-locked ((clim3-ext:event-queue port))
      (funcall clim3-port:*application-thread-function*))
    (call-original port entry)))

(define-planted-defect session.any-thread-disconnects-any-window
    (:suite :clim3.properties.session
     :function clim3-framebuffer::check-may-disconnect)
  (constantly nil))

(define-planted-defect session.a-thread-updates-the-windows-of-others
    (:suite :clim3.properties.session
     :function clim3-framebuffer::own-entry-p)
  (constantly t))

(define-planted-defect session.a-timer-is-taken-by-whoever-finds-it
    (:suite :clim3.properties.session
     :function clim3-framebuffer::claim-event)
  (lambda (port thread event token &optional take-p)
    (let ((claim (call-original port thread event token take-p)))
      (if (and (eq claim :leave)
               (clim3-framebuffer::timer-event-p event)
               (not (null (second event))))
          :take
          claim))))

(define-planted-defect layers.the-anchor-is-covered
    (:suite :clim3.properties.layers :function clim3-layout::room-clear-of)
  (lambda (area max-height)
    (values max-height (nth-value 1 (call-original area max-height)))))

(define-planted-defect typed-input.the-list-stays-as-it-is
    (:suite :clim3.properties.typed-input :function clim3-application::follow-possibilities)
  (constantly nil))

(define-planted-defect typed-input.a-name-that-is-gone-is-taken
    (:suite :clim3.properties.typed-input :function clim3-application::still-possible-p)
  (constantly t))

(define-planted-defect typed-input.the-help-stays-as-it-is
    (:suite :clim3.properties.typed-input :function clim3-application::show-help)
  (lambda (possibilities)
    (when (null (clim3-application::help-lines possibilities))
      (call-original possibilities))))

(define-planted-defect input-history.each-line-is-the-newest-entry
    (:suite :clim3.properties.input-history :function clim3-application::insert-entry)
  (lambda (field entries index start end)
    (declare (ignore index))
    (call-original field entries 0 start end)))

(define-planted-defect typed-input.errors-in-the-help-are-signaled
    (:suite :clim3.properties.typed-input :function clim3-application::lines-or-error)
  (lambda (thunk &optional prefix)
    (declare (ignore prefix))
    (clim3-application::lines-of (funcall thunk))))

(define-planted-defect fields.a-press-counts-the-annotations
    (:suite :clim3.properties.fields :function clim3-gadgets::column-without-annotations)
  (lambda (column annotations)
    (declare (ignore annotations))
    column))

(define-planted-defect fields.a-range-contains-the-annotation-after-it
    (:suite :clim3.properties.fields :function clim3-gadgets::annotated-column)
  (lambda (column annotations &optional before-p)
    (declare (ignore before-p))
    (call-original column annotations)))

(define-planted-defect typed-input.a-part-in-a-part-has-its-own-prompt
    (:suite :clim3.properties.typed-input :function clim3-presentation::note-prompt)
  (lambda (buffer prompt type default)
    (push (list (clim3:buffer-position buffer) prompt type default)
          (clim3-presentation::prompts buffer))))

(define-planted-defect typed-input.every-reading-shows-its-status-again
    (:suite :clim3.properties.typed-input :function clim3-application::same-status-p)
  (lambda (status1 status2)
    (declare (ignore status1 status2))
    nil))

(define-planted-defect application.the-old-window-loses-the-focus
    (:suite :clim3.properties.application :function clim3-application::give-focus-back)
  (lambda (question)
    (unless (typep question 'clim3-application::session)
      (call-original question))))

(define-planted-defect pickers.the-picker-does-not-follow
    (:suite :clim3.properties.pickers :function clim3-application::same-places-p)
  (constantly t))

(define-planted-defect pickers.a-picker-takes-the-focus
    (:suite :clim3.properties.pickers :function clim3-application::inside-picker-p)
  (constantly nil))

(define-planted-defect pickers.a-picker-stays-for-ever
    (:suite :clim3.properties.pickers :function clim3-application::hide-picker)
  (lambda (field)
    (setf (clim3-application::picker field) nil)))

(define-planted-defect pickers.a-dismissed-picker-comes-back
    (:suite :clim3.properties.pickers :function clim3-application::dismiss-picker)
  (lambda (field)
    (clim3-application::hide-picker field)))

(define-planted-defect pickers.no-button-for-a-picker
    (:suite :clim3.properties.pickers :function clim3-application::has-picker-p)
  (constantly nil))

(define-planted-defect pickers.a-picker-begins-at-the-edge
    (:suite :clim3.properties.pickers
     :method (clim3-layout::anchor-indent (clim3-application::picker-zone)))
  (constantly 0))

(define-planted-defect scrolling.output-does-not-move-the-view
    (:suite :clim3.properties.scrolling :function clim3-layout::at-end-p)
  (constantly nil))

(define-planted-defect scrolling.output-moves-every-view
    (:suite :clim3.properties.scrolling :function clim3-layout::at-end-p)
  (constantly t))

(define-planted-defect typed-input.the-transcript-shows-what-is-secret
    (:suite :clim3.properties.typed-input :function clim3-application::secret-ranges)
  (constantly '()))

(define-planted-defect typed-input.the-parts-of-an-answer-are-plain-text
    (:suite :clim3.properties.typed-input :function clim3-application::write-parts)
  (lambda (stream string parts secrets)
    (declare (ignore parts))
    (call-original stream string '() secrets)))

(define-planted-defect typed-input.a-line-is-written-before-the-type-check
    (:suite :clim3.properties.typed-input :function clim3-ext:call-with-input-context)
  (lambda (thunk type &rest options &key prompt default &allow-other-keys)
    (multiple-value-bind (object label gesture) (apply #'call-original thunk type options)
      (unless (or (clim3:ptypep object type)
                  (and (consp default) (eql object (first default))))
        (clim3-ext:note-answer clim3:*application* type prompt object label gesture nil))
      (values object label gesture))))

(define-planted-defect typed-input.the-limit-drops-the-newest-line
    (:suite :clim3.properties.typed-input :function clim3-text::delete-first-lines)
  (lambda (transcript)
    (let ((limit (clim3-text::limit transcript)))
      (unless (null limit)
        (loop while (> (clim3:zone-count transcript) limit)
              do (clim3:delete-zone transcript (1- (clim3:zone-count transcript))))))))

(define-planted-defect listener.slots-are-just-text
    (:suite :clim3.properties.listener :function clim3-listener::write-part)
  (lambda (stream name value)
    (format stream "~&~A:  ~A~%" name (clim3-listener::short-text value))))

(define-planted-defect forms.a-block-comment-ends-at-the-first-sign
    (:suite :clim3.properties.forms :function clim3-presentation::skip-block-comment)
  (lambda (buffer start)
    (loop for last = nil then character
          for character = (clim3-presentation::next-character buffer start)
          until (and (eql last #\|) (char= character #\#)))))

(define-planted-defect forms.symbols-are-made-at-every-key
    (:suite :clim3.properties.forms :function clim3-presentation::skip-atom)
  (lambda (buffer start)
    (call-original buffer start)
    (intern (coerce (subseq (clim3-presentation::elements buffer) start
                            (clim3:buffer-position buffer))
                    'string))))

(define-planted-defect forms.an-object-is-evaluated
    (:suite :clim3.properties.forms :function clim3-presentation::form-for-object)
  #'identity)

(define-planted-defect forms.a-text-is-finished-at-every-key
    (:suite :clim3.properties.forms :function clim3-presentation::read-contents)
  (lambda (&rest arguments)
    (let ((reading (apply #'call-original arguments)))
      (when (null (clim3-presentation::failure reading))
        (clim3-presentation::finish-reading reading)
        (when (consp (clim3-presentation::object reading))
          (value-of-form (second (clim3-presentation::object reading)))))
      reading)))

(define-planted-defect forms.the-arguments-of-a-command-are-not-finished
    (:suite :clim3.properties.forms :function clim3-command::finish-argument)
  (lambda (parameter argument)
    (declare (ignore parameter))
    argument))

(define-planted-defect forms.reading-runs-forms
    (:suite :clim3.properties.forms :function clim3-presentation::read-elements)
  (lambda (form-text)
    (nth-value 0 (read-from-string (clim3:form-text-string form-text)))))

(define-planted-defect forms.an-object-is-several-expressions
    (:suite :clim3.properties.forms :function clim3-edit::expressions-from)
  (lambda (string start objects inside-p)
    (declare (ignore objects))
    (call-original string start '() inside-p)))

(define-planted-defect forms.transposing-forgets-objects
    (:suite :clim3.properties.forms :function clim3-edit::join-texts)
  (lambda (text1 text2)
    (concatenate 'string (clim3-edit:text-string text1) (clim3-edit:text-string text2))))

(define-planted-defect dialogs.a-form-is-returned-as-a-text
    (:suite :clim3.properties.dialogs :function clim3-application::finished-values)
  (lambda (dialog)
    (values (clim3-application::values-of-fields dialog) t)))

(define-planted-defect typed-input.the-status-line-begins-elsewhere
    (:suite :clim3.properties.typed-input :function clim3-application::status-margin)
  (lambda () (clim3:hbrick 0)))

(define-planted-defect edit.the-case-of-an-object-changes
    (:suite :clim3.properties.edit :function clim3-edit::object-bounds)
  (constantly '()))

(define-planted-defect edit.capitalizing-leaves-the-rest
    (:suite :clim3.properties.edit :function clim3-edit::capitalizer)
  (lambda ()
    (let ((inside-p nil))
      (lambda (char)
        (if (or inside-p (not (alphanumericp char)))
            char
            (progn (setf inside-p t) (char-upcase char)))))))

(define-planted-defect forms.an-unknown-name-is-evaluated
    (:suite :clim3.properties.forms :function clim3-command::check-variable)
  (constantly nil))

(define-planted-defect typein.a-drag-hides-the-output
    (:suite :clim3.properties.typein :function clim3-application::output-text-marked-p)
  (constantly nil))

(define-planted-defect typein.copying-hides-the-output
    (:suite :clim3.properties.typein :function clim3-application::copies-output-p)
  (constantly nil))

(define-planted-defect typein.the-output-takes-the-focus
    (:suite :clim3.properties.typein
     :method (clim3:accepts-focus-p (clim3-application::typeout-output)))
  (constantly t))

(define-planted-defect select-text.a-unit-inside-a-row-is-a-unit-outside
    (:suite :clim3.properties.select-text :function clim3-text::content-position)
  (lambda (item content)
    (multiple-value-bind (x y) (call-original item content)
      (values x y 1))))

(define-planted-defect select-text.only-one-zone-around-the-text-counts
    (:suite :clim3.properties.select-text :function clim3-text::content-position)
  (lambda (item content)
    (if (eq item content)
        (values 0 0 1)
        (values (clim3:hpos content) (clim3:vpos content) 1))))

(define-planted-defect select-text.what-is-next-to-the-text-is-marked
    (:suite :clim3.properties.select-text :function clim3-text::deep-content-p)
  (constantly nil))

(define-planted-defect typein.what-paints-the-mark-gets-the-press
    (:suite :clim3.properties.typein :function clim3-gadgets::below-pointer-p)
  (constantly t))

(define-planted-defect typed-input.a-transcript-never-grows
    (:suite :clim3.properties.typed-input
     :method (clim3-application::grow-transcript-p (clim3:interactor-pane)))
  (constantly nil))

(define-planted-defect typed-input.a-transcript-takes-all-room
    (:suite :clim3.properties.typed-input :function clim3-application::show-transcript)
  (lambda (pane)
    (call-original pane)
    (unless (null (clim3-application::transcript-lines pane))
      (setf (clim3:vsprawl (clim3-application::transcript-frame pane))
            (clim3-sprawl:sprawl 18 (* 18 (clim3-application::transcript-lines pane)) nil)))))

(define-planted-defect session.a-thread-that-leaves-stays-a-runner
    (:suite :clim3.properties.session :function clim3-framebuffer::count-runner)
  (lambda (port loop-p delta)
    (when (plusp delta)
      (call-original port loop-p delta))))

(define-planted-defect session.a-thread-that-waits-sleeps-through-its-turn
    (:suite :clim3.properties.session :function clim3-framebuffer::wake-row)
  (constantly nil))

(define-planted-defect select-text.lines-of-a-zone-are-joined
    (:suite :clim3.properties.select-text :function clim3-text::join-texts)
  (lambda (texts separator)
    (declare (ignore separator))
    (call-original texts #\Space)))

(define-planted-defect select-text.the-text-in-a-zone-is-not-copied
    (:suite :clim3.properties.select-text :function clim3-text::texts-of-children)
  (constantly '()))

(define-planted-defect select-text.a-mark-is-pale-without-the-focus
    (:suite :clim3.properties.select-text :function clim3-gadgets::copy-takes-output-p)
  (lambda (surface) (clim3-gadgets::focused-p surface)))

(define-planted-defect select-text.each-mark-is-strong
    (:suite :clim3.properties.select-text :function clim3-gadgets::copy-takes-output-p)
  (constantly t))

(define-planted-defect forms.the-last-list-counts-although-it-is-closed
    (:suite :clim3.properties.forms :function clim3-presentation::operator-at)
  (lambda (reading caret)
    (declare (ignore caret))
    (loop for (nil nil first) in (clim3-presentation::form-lists reading)
          thereis (clim3-presentation::find-operator
                   (let ((elements (clim3-presentation::elements reading)))
                     (coerce (subseq elements first
                                     (position-if #'clim3-presentation::form-delimiter-p
                                                  elements :start first))
                             'string))))))

(define-planted-defect forms.the-parameters-are-not-shown
    (:suite :clim3.properties.forms :function clim3-application::operator-hint)
  (constantly nil))

(define-planted-defect select-text.what-is-not-shown-is-copied
    (:suite :clim3.properties.select-text :function clim3-text::text-of-children)
  (lambda (zone)
    (if (typep zone 'clim3-gadgets::option-deck)
        (clim3-text::join-texts (clim3-text::texts-of-children zone) #\Space)
        (call-original zone))))

(define-planted-defect command-dialogs.a-default-is-for-ever
    (:suite :clim3.properties.command-dialogs :function clim3-application::take-offer)
  (lambda (entry offer)
    (when (or (null (clim3-application::placeholder entry))
              (null offer))
      (call-original entry offer))))

(define-planted-defect command-dialogs.a-wrong-text-is-lost
    (:suite :clim3.properties.command-dialogs
     :function clim3-application::argument-field-style)
  (lambda (argument)
    (clim3:field-style (clim3-ext:parameter-type (clim3-application::parameter argument)))))

(define-planted-defect command-dialogs.a-gap-is-nil
    (:suite :clim3.properties.command-dialogs
     :function clim3-application::complain-about-gap)
  (constantly '()))

(define-planted-defect command-dialogs.giving-up-goes-on
    (:suite :clim3.properties.command-dialogs :function clim3-command::arguments-missing-p)
  (constantly nil))

(define-planted-defect command-dialogs.a-default-is-computed-again
    (:suite :clim3.properties.command-dialogs :function clim3-application::default-after)
  (lambda (argument earlier)
    (clim3-command::argument-default (clim3-application::parameter argument) earlier)))

(define-planted-defect command-dialogs.an-unknown-default-is-nil
    (:suite :clim3.properties.command-dialogs :function clim3-application::offered-argument)
  (lambda (offer)
    (if (consp offer) (first offer) nil)))

(define-planted-defect update.a-view-at-the-end-was-moved
    (:suite :clim3.properties.update
     :method (clim3-layout::view-moved-p (clim3:following-vscroll t)))
  (lambda (zone child)
    (declare (ignore zone))
    (/= 0 (clim3:vpos child))))

(define-planted-defect application.a-place-that-is-gone-can-be-claimed
    (:suite :clim3.properties.application
     :function clim3-application::claim-entry)
  (lambda (entry)
    (setf (clim3-application::entry-thread entry) (bt:current-thread))
    t))

(define-planted-defect application.a-place-that-is-claimed-is-given-back
    (:suite :clim3.properties.application
     :function clim3-application::release-unclaimed-entry)
  (lambda (entry)
    (clim3-application::release-entry entry)))

(define-planted-defect application.a-call-goes-to-whoever-takes-it
    (:suite :clim3.properties.application
     :function clim3:call-in-application)
  (lambda (application function)
    (let ((clim3-port:*call-thread* nil)
          (port (clim3:port application)))
      (if (or (null port)
              (null (clim3-application::find-entry application)))
          nil
          (clim3:call-in-event-loop
           port
           (lambda ()
             (clim3-application::call-as-application application function)))))))

(define-planted-defect session.a-connect-that-is-left-keeps-its-entry
    (:suite :clim3.properties.session
     :function clim3-framebuffer::roll-back-zone-entry)
  (constantly nil))

(define-planted-defect session.an-entry-without-a-debtor-stays
    (:suite :clim3.properties.session
     :function clim3-framebuffer::entry-duty)
  (lambda (port entry)
    (let ((duty (call-original port entry)))
      (if (eq duty :roll-back) nil duty))))

(define-planted-defect session.a-window-of-a-thread-that-does-not-run-is-taken
    (:suite :clim3.properties.session
     :function clim3-framebuffer::check-may-disconnect)
  (lambda (port zone)
    (let* ((entry (clim3-framebuffer::find-zone-entry port zone))
           (owner (if (null entry) nil (clim3-framebuffer::owner entry))))
      (or (null owner)
          (null (assoc owner (clim3-framebuffer::runners port)))
          (call-original port zone)))))

(define-planted-defect session.input-for-a-window-that-is-being-connected-is-taken
    (:suite :clim3.properties.session
     :function clim3-framebuffer::add-zone-entry)
  (lambda (port entry)
    (call-original port entry)
    (setf (clim3-framebuffer::entry-state entry) :live)))

(define-planted-defect session.a-disconnect-that-is-left-keeps-its-window
    (:suite :clim3.properties.session
     :function clim3-framebuffer::begin-close)
  (lambda (port entry)
    (declare (ignore port))
    (setf (clim3-framebuffer::entry-state entry) :closing)))

(define-planted-defect keyboard.what-covers-an-obstacle-is-not-looked-at
    (:suite :clim3.properties.keyboard :function clim3-framebuffer::zones-to-look-at)
  (constantly '()))

(define-planted-defect scaled.the-size-of-the-part-chooses-the-order
    (:suite :clim3.properties.scaled :function clim3-color::resample)
  (lambda (pixels column-weights row-weights &optional rows-first-p)
    (declare (ignore rows-first-p))
    (call-original pixels column-weights row-weights
                   (> (* (array-dimension pixels 0) (length column-weights))
                      (* (array-dimension pixels 1) (length row-weights))))))

(define-planted-defect focus.a-text-forgets-its-press
    (:suite :clim3.properties.focus :function clim3-framebuffer::take-press-of-text)
  (constantly nil))

(define-planted-defect focus.an-unwanted-text-forgets-its-key
    (:suite :clim3.properties.focus :function clim3-framebuffer::key-data)
  (constantly '()))

(define-planted-defect focus.the-case-of-a-text-must-be-the-same
    (:suite :clim3.properties.focus :function clim3-framebuffer::text-of-press-p)
  (lambda (text press)
    (string= text (string (first (clim3:event-keystroke press))))))

(define-planted-defect focus.the-text-of-a-sequence-is-never-repeated
    (:suite :clim3.properties.focus :function clim3-framebuffer::take-press-of-text)
  (lambda (entry text)
    (multiple-value-bind (press repeat-p field pending-p) (call-original entry text)
      (values press (and press repeat-p) field pending-p))))

(define-planted-defect focus.the-case-of-a-text-never-matters
    (:suite :clim3.properties.focus :function clim3-framebuffer::text-of-press-p)
  (lambda (text press)
    (string-equal text (string (first (clim3:event-keystroke press))))))

(define-planted-defect sdl.text-input-changes-before-the-keys-are-read
    (:suite :clim3.properties.sdl :function clim3-sdl::drain-input-events)
  (constantly nil))

(define-planted-defect sdl.an-early-key-waits-for-text
    (:suite :clim3.properties.sdl :function clim3-sdl::text-follows-p)
  (constantly t))

(define-planted-defect sdl.the-new-focus-gets-the-commit
    (:suite :clim3.properties.sdl :function clim3-framebuffer::deliver-late-text)
  (lambda (entry field event)
    (declare (ignore field))
    (clim3-framebuffer::offer-text-event entry event)))

(define-planted-defect sdl.the-key-forgets-its-field
    (:suite :clim3.properties.sdl :function clim3-framebuffer::take-press-of-text)
  (lambda (entry text)
    (multiple-value-bind (press repeat-p field pending-p) (call-original entry text)
      (declare (ignore field))
      (values press repeat-p (clim3-framebuffer::focused-zone entry) pending-p))))

(define-planted-defect sdl.the-drain-consumes-the-wake
    (:suite :clim3.properties.sdl :function clim3-sdl::read-input-prefix)
  (lambda (driver) (call-original driver) nil))

(define-planted-defect sdl.a-composed-letter-forgets-its-field
    (:suite :clim3.properties.sdl :function clim3-framebuffer::take-press-of-text)
  (lambda (entry text)
    (multiple-value-bind (press repeat-p field) (call-original entry text)
      (values press repeat-p field (not (null press))))))

(define-planted-defect sdl.wayland-keeps-composing
    (:suite :clim3.properties.sdl :function clim3-sdl::cancel-text-composition)
  (lambda (window kind composing-p)
    (declare (ignore kind composing-p))
    (clim3-sdl::sdl-clear-composition window)))

(define-planted-defect sdl.wayland-forgets-a-dead-key
    (:suite :clim3.properties.sdl :function clim3-sdl::cancel-text-composition)
  (lambda (window kind composing-p)
    (declare (ignore composing-p))
    (call-original window kind t)))

(define-planted-defect sdl.level-5-selects-no-character
    (:suite :clim3.properties.sdl :function clim3-sdl::level-modifiers)
  (lambda (modifiers)
    (logandc2 (call-original modifiers) clim3-sdl::+mod-level-5+)))

(define-planted-defect sdl.the-locks-are-not-told
    (:suite :clim3.properties.sdl :function clim3-sdl::held-modifier-names)
  #'clim3-sdl::modifier-names)

(define-planted-defect sdl.altgr-is-taken-for-alt
    (:suite :clim3.properties.sdl :function clim3-sdl::key-data)
  (lambda (scancode plain shifted modifiers)
    (call-original scancode (if (= plain #x40000101) #x400000e6 plain)
                   shifted modifiers)))

(define-planted-defect mailbox.a-move-replaces-one-behind-other-input
    (:suite :clim3.properties.mailbox :function clim3-port::append-record)
  (lambda (mailbox event token)
    (if (or (not (clim3-port::input-p event))
            (member (first event) clim3-port::*replaceable-kinds*))
        (call-original mailbox event token)
        (let ((saved (copy-alist (clim3-port::mailbox-last-inputs mailbox))))
          (call-original mailbox event token)
          (setf (clim3-port::mailbox-last-inputs mailbox) saved)))))

(define-planted-defect session.a-close-that-was-left-is-never-settled
    (:suite :clim3.properties.session
     :function clim3-framebuffer::settle-close)
  (constantly nil))

(define-planted-defect session.a-close-that-was-left-comes-again
    (:suite :clim3.properties.session
     :function clim3-framebuffer::settle-close)
  (lambda (port entry)
    (clim3-port:with-mailbox-locked ((clim3-ext:event-queue port))
      (when (eq (clim3-framebuffer::decider entry) (bt:current-thread))
        (setf (clim3-framebuffer::reserved-close entry) nil)
        (setf (clim3-framebuffer::decider entry) nil)))))

(define-planted-defect session.a-window-that-is-decided-gets-no-input
    (:suite :clim3.properties.session
     :function clim3-framebuffer::claim-event)
  (lambda (port thread event token &optional take-p)
    (let ((entry (if (null (second event))
                     nil
                     (clim3-framebuffer::event-entry port event))))
      (if (and (typep entry 'clim3-framebuffer:zone-entry)
               (not (null (clim3-framebuffer::asked entry))))
          :leave
          (call-original port thread event token take-p)))))

;;; What keeps a further request from being taken is the reservation of the
;;; one that is being decided.
(define-planted-defect session.a-close-is-taken-while-one-is-decided
    (:suite :clim3.properties.session
     :function clim3-framebuffer::claim-event)
  (lambda (port thread event token &optional take-p)
    (let* ((entry (if (null (second event))
                      nil
                      (clim3-framebuffer::event-entry port event)))
           (reserved (if (typep entry 'clim3-framebuffer:zone-entry)
                         (clim3-framebuffer::reserved-close entry)
                         nil)))
      (if (or (null reserved)
              (eq reserved event)
              (not (clim3-framebuffer::close-event-p event))
              (not (eq (clim3-framebuffer::decider entry) thread)))
          (call-original port thread event token take-p)
          (let ((asked (clim3-framebuffer::asked entry)))
            (setf (clim3-framebuffer::reserved-close entry) nil)
            (setf (clim3-framebuffer::asked entry) nil)
            (unwind-protect (call-original port thread event token take-p)
              (setf (clim3-framebuffer::asked entry) asked)
              (when (null (clim3-framebuffer::reserved-close entry))
                (setf (clim3-framebuffer::reserved-close entry) reserved))))))))

(define-planted-defect session.closes-that-came-meanwhile-are-new-requests
    (:suite :clim3.properties.session
     :function clim3-framebuffer::end-deciding)
  (constantly nil))

(define-planted-defect session.a-window-is-closed-whatever-happened-meanwhile
    (:suite :clim3.properties.session
     :function clim3-framebuffer::still-to-close-p)
  (constantly t))

(define-planted-defect session.a-timer-whose-window-is-closed-still-waits
    (:suite :clim3.properties.session
     :function clim3-port::remove-record)
  (lambda (mailbox previous cell)
    (let ((event (car (car cell))))
      (call-original mailbox previous cell)
      (when (eq (first event) :timer)
        (setf (clim3-port:timer-listed-p (third event)) t)))))

(define-planted-defect session.a-timer-that-is-due-again-gives-a-second-event
    (:suite :clim3.properties.session
     :function clim3-port::fire-timer)
  (lambda (mailbox now timer window)
    (setf (clim3-port:timer-listed-p timer) nil)
    (call-original mailbox now timer window)))

(define-planted-defect session.a-cancelled-timer-leaves-its-event
    (:suite :clim3.properties.session
     :function clim3-port:cancel-timer)
  (lambda (mailbox timer)
    (let ((listed-p (clim3-port:timer-listed-p timer)))
      (setf (clim3-port:timer-listed-p timer) nil)
      (call-original mailbox timer)
      (setf (clim3-port:timer-listed-p timer) listed-p))))

(define-planted-defect session.a-timer-without-a-window-is-for-any-thread
    (:suite :clim3.properties.session
     :function clim3-port::fire-timer)
  (lambda (mailbox now timer window)
    (prog1 (call-original mailbox now timer window)
      (when (null window)
        (let ((record (find timer (clim3-port::mailbox-events mailbox)
                            :key (lambda (record) (third (car record))))))
          (unless (null record)
            (setf (cdr record) nil)))))))

(define-planted-defect session.a-timer-overtakes-what-was-there
    (:suite :clim3.properties.session
     :function clim3-port::fire-timer)
  (lambda (mailbox now timer window)
    (call-original mailbox now timer window)
    (let* ((events (clim3-port::mailbox-events mailbox))
           (end (last events 2)))
      (when (and (= (length end) 2)
                 (not (null (car (second end))))
                 (eq (third (car (second end))) timer))
        (let ((cell (cdr end)))
          (setf (cdr end) nil
                (cdr cell) events
                (clim3-port::mailbox-events mailbox) cell
                (clim3-port::mailbox-last mailbox) end))))))

(define-planted-defect session.a-timer-that-nobody-handles-is-reported-again
    (:suite :clim3.properties.session
     :function clim3-framebuffer::report-waiting-timers)
  (lambda (port now timers)
    (dolist (timer timers)
      (setf (clim3-port:timer-reported-p timer) nil))
    (call-original port now timers)))

(define-planted-defect session.the-timers-of-a-thread-that-has-ended-stay
    (:suite :clim3.properties.session
     :function clim3-port:cancel-timers-if)
  (constantly nil))

(define-planted-defect session.the-timers-of-a-run-stay-when-it-is-over
    (:suite :clim3.properties.session
     :function clim3-port:cancel-timers-since)
  (constantly nil))

(define-planted-defect session.a-thread-that-leaves-takes-every-timer-along
    (:suite :clim3.properties.session
     :function clim3-port:cancel-timers-since)
  (lambda (mailbox thread mark)
    (declare (ignore mark))
    (call-original mailbox thread 0)))

(define-planted-defect session.a-port-left-half-destroyed-stays-so
    (:suite :clim3.properties.session
     :function clim3-framebuffer::begin-destruction)
  (lambda (port)
    (if (clim3-ext:destroyed-p port)
        nil
        (call-original port))))

(define-planted-defect session.the-mailbox-of-a-port-that-is-destroyed-takes-events
    (:suite :clim3.properties.session
     :function clim3-port:close-mailbox)
  (lambda (mailbox)
    (clim3-port:wake-waiters mailbox)))

(define-planted-defect session.a-window-half-connected-outlives-its-port
    (:suite :clim3.properties.session
     :function clim3-framebuffer::disconnect-every-zone)
  (lambda (port)
    (unless (some (lambda (entry)
                    (eq (clim3-framebuffer::entry-state entry) :provisional))
                  (clim3-framebuffer::zone-entries port))
      (call-original port))))

(define-planted-defect session.a-window-is-taken-by-a-port-that-is-marked
    (:suite :clim3.properties.session
     :function clim3-framebuffer::add-zone-entry)
  (lambda (port entry)
    (let ((destroyed-p (clim3-ext:destroyed-p port)))
      (setf (clim3-ext:destroyed-p port) nil)
      (unwind-protect (call-original port entry)
        (setf (clim3-ext:destroyed-p port) destroyed-p)))))

(define-planted-defect session.a-port-is-never-done
    (:suite :clim3.properties.session
     :function clim3-framebuffer::end-destruction)
  (constantly nil))

(define-planted-defect session.a-thread-that-left-stays-the-destroyer
    (:suite :clim3.properties.session
     :function clim3-framebuffer::leave-destruction)
  (constantly nil))

(define-planted-defect session.a-handler-of-any-port-keeps-a-loop-from-finishing
    (:suite :clim3.properties.session
     :function clim3-framebuffer::finish-destruction)
  (lambda (port)
    (when (null clim3-framebuffer::*processing-ports*)
      (call-original port))))

(define-planted-defect session.a-loop-leaves-a-port-half-destroyed
    (:suite :clim3.properties.session
     :function clim3-framebuffer::finish-destruction)
  (constantly nil))

(define-planted-defect session.a-call-further-in-destroys-the-port-too
    (:suite :clim3.properties.session
     :function clim3-framebuffer::begin-destruction)
  (lambda (port)
    (let ((clim3-framebuffer::*draining-ports* '()))
      (call-original port))))

(define-planted-defect session.a-window-that-is-not-disconnected-keeps-its-native-window
    (:suite :clim3.properties.session
     :function clim3-framebuffer::roll-back-zone-entry)
  (lambda (port entry)
    (if (clim3-ext:destroyed-p port)
        (clim3-framebuffer::remove-zone-entry port entry)
        (call-original port entry))))

(define-planted-defect session.a-timer-that-nobody-handles-is-not-reported
    (:suite :clim3.properties.session
     :function clim3-framebuffer::report-waiting-timers)
  (constantly nil))

(define-planted-defect runtime.the-lock-is-not-taken-again-after-a-timeout
    (:suite :clim3.properties.runtime :function clim3-runtime:wait-with-lock)
  (lambda (place lock seconds)
    (sb-thread:condition-wait place lock :timeout seconds)))

(define-planted-defect runtime.a-call-wakes-one-thread
    (:suite :clim3.properties.runtime :function clim3-runtime:wake-all)
  (lambda (place)
    (sb-thread:condition-notify place)))

(define-planted-defect mailbox.a-call-for-the-window-does-not-end-the-merging
    (:suite :clim3.properties.mailbox :function clim3-port::input-p)
  (lambda (event)
    (not (eq (first event) :call))))

(define-planted-defect runtime.a-deadline-leaves-a-wait-without-the-lock
    (:suite :clim3.properties.runtime :function clim3-runtime:wait-with-lock)
  (lambda (place lock seconds)
    (or (sb-thread:condition-wait place lock :timeout seconds)
        (progn (sb-thread:grab-mutex lock) nil))))

(define-planted-defect session.a-thread-in-the-debugger-does-not-wait-for-the-baton
    (:suite :clim3.properties.session :function clim3-framebuffer::take-baton)
  (lambda (baton &key timeout report-late-p)
    (if (clim3-framebuffer::in-debugger-p)
        t
        (call-original baton :timeout timeout :report-late-p report-late-p))))

(define-planted-defect session.a-critical-section-gives-the-baton
    (:suite :clim3.properties.session
     :function clim3-framebuffer::check-not-critical)
  (constantly nil))

(define-planted-defect session.a-connect-does-not-look-again
    (:suite :clim3.properties.session :function clim3-framebuffer::connecting-p)
  (lambda (port entry)
    (declare (ignore port))
    (list entry)))

(define-planted-defect session.a-window-that-was-not-connected-takes-the-parent
    (:suite :clim3.properties.session
     :function clim3-framebuffer::only-entry-of-its-zone-p)
  (constantly t))

(define-planted-defect session.who-has-the-baton-asks-the-threads-that-run
    (:suite :clim3.properties.session
     :function clim3-framebuffer::destroys-itself-p)
  (lambda (port)
    (or (clim3-ext:destroyed-p port)
        (let ((runners (clim3-framebuffer::live-runners port)))
          (or (null runners)
              (eq (first runners) (bt:current-thread)))))))

(define-planted-defect session.a-runner-without-the-baton-asks-itself
    (:suite :clim3.properties.session
     :function clim3-framebuffer::destroys-itself-p)
  (lambda (port)
    (or (clim3-ext:destroyed-p port)
        (clim3-framebuffer::holds-baton-p (clim3-framebuffer::baton port))
        (null (clim3-framebuffer::live-runners port)))))

(define-planted-defect session.a-timer-event-stays-with-the-window-it-left
    (:suite :clim3.properties.session
     :function clim3-framebuffer::retarget-firings)
  (constantly nil))

(define-planted-defect session.who-left-a-destruction-is-at-it-until-the-baton-went
    (:suite :clim3.properties.session
     :function clim3-framebuffer::leave-destruction)
  (lambda (port)
    (unless (clim3-framebuffer::holds-baton-p (clim3-framebuffer::baton port))
      (call-original port))))

;;; A look happens outside of the frame that settles a request; with one,
;;; the look reserves the request, and nobody settles it.
(define-planted-defect session.a-look-notes-a-request-to-close
    (:suite :clim3.properties.session :function clim3-framebuffer::claim-event)
  (lambda (port thread event token &optional take-p)
    (if take-p
        (call-original port thread event token t)
        (let ((clim3-framebuffer::*close-frame* (list port)))
          (call-original port thread event token t)))))

(define-planted-defect session.a-run-inside-of-a-call-counts-as-the-call
    (:suite :clim3.properties.session
     :function clim3-framebuffer::call-as-counted-runner)
  (lambda (port loop-p function &key (strict-p t))
    (call-original
     port loop-p function
     :strict-p (and strict-p
                    (null (clim3-framebuffer::find-runner
                           port (bt:current-thread)))))))

(define-planted-defect session.the-event-of-a-timer-is-taken-and-not-delivered
    (:suite :clim3.properties.session :function clim3-framebuffer::take-firing)
  (lambda (port thread event)
    (call-original port thread event)
    nil))

(define-planted-defect session.a-move-is-taken-and-not-handled
    (:suite :clim3.properties.session
     :function clim3-framebuffer::dispatch-event)
  (lambda (port event)
    (unless (eq (first event) :motion)
      (call-original port event))))

(define-planted-defect session.a-window-that-could-not-be-destroyed-is-forgotten
    (:suite :clim3.properties.session
     :function clim3-framebuffer::destroy-left-windows)
  (constantly nil))

(define-planted-defect session.a-window-that-could-not-be-destroyed-is-tried-in-every-turn
    (:suite :clim3.properties.session
     :function clim3-framebuffer::destroy-noted)
  (lambda (port entry)
    (clim3-port:with-mailbox-locked ((clim3-ext:event-queue port))
      (setf (clim3-framebuffer::undestroyed port)
            (remove entry (clim3-framebuffer::undestroyed port))))
    (call-original port entry)))

(define-planted-defect session.the-frame-of-a-close-is-in-force-in-the-handler
    (:suite :clim3.properties.session
     :function clim3-framebuffer::handle-next-event)
  (lambda (port)
    (let ((clim3-framebuffer::*close-frame* (list port)))
      (call-original port))))

(define-planted-defect session.a-thread-stands-in-the-row-twice
    (:suite :clim3.properties.session
     :function clim3-framebuffer::stands-in-row-p)
  (constantly nil))

(define-planted-defect session.a-frame-can-be-left-before-it-is-settled
    (:suite :clim3.properties.session
     :function clim3-framebuffer::handle-next-event)
  (lambda (port)
    (let ((frame (list port)))
      (unwind-protect
           (let ((event (let ((clim3-framebuffer::*close-frame* frame))
                          (clim3-ext:next-event port))))
             (cond ((null event)
                    nil)
                   (t
                    (clim3-framebuffer::dispatch-event port event)
                    t)))
        (dolist (entry (rest frame))
          (clim3-framebuffer::settle-close port entry))))))

(define-planted-defect session.deciding-can-be-left-before-the-requests-are-merged
    (:suite :clim3.properties.session
     :function clim3-framebuffer::call-deciding)
  (lambda (port entry function)
    (unwind-protect
         (progn
           (clim3-framebuffer::begin-deciding port entry)
           (funcall function))
      (clim3-framebuffer::end-deciding port entry))))

(define-planted-defect session.the-windows-that-could-not-be-destroyed-leave-the-port-first
    (:suite :clim3.properties.session
     :function clim3-framebuffer::destroy-left-windows)
  (lambda (port)
    (let ((entries (clim3-port:with-mailbox-locked
                       ((clim3-ext:event-queue port))
                     (shiftf (clim3-framebuffer::undestroyed port) '()))))
      (clim3-port:with-mailbox-locked ((clim3-ext:event-queue port))
        (setf (clim3-framebuffer::undestroyed port) entries))
      (unwind-protect (call-original port)
        (clim3-port:with-mailbox-locked ((clim3-ext:event-queue port))
          (setf (clim3-framebuffer::undestroyed port) '()))))))

(define-planted-defect session.the-error-of-the-row-is-signaled-in-the-look
    (:suite :clim3.properties.session
     :function clim3-framebuffer::signal-waits-already)
  (lambda (&rest arguments)
    (clim3-runtime:without-leaving
      (apply #'call-original arguments))))

(define-planted-defect session.a-timer-is-delivered-twice
    (:suite :clim3.properties.session
     :function clim3-framebuffer::deliver-timer)
  (lambda (port timer)
    (call-original port timer)
    (call-original port timer)))

(define-planted-defect session.a-request-to-close-is-not-put-to-the-handlers
    (:suite :clim3.properties.session
     :function clim3-framebuffer::handle-close-request)
  (lambda (entry &optional condition)
    (declare (ignore entry condition))
    (clim3-framebuffer::transition :decided)
    nil))

(define-planted-defect session.a-thread-that-takes-the-baton-back-reports-while-it-waits
    (:suite :clim3.properties.session
     :function clim3-framebuffer::retake-baton)
  (lambda (baton)
    (clim3-runtime:without-deadline
      (clim3-framebuffer::take-baton baton))))

(define-planted-defect mailbox.what-is-taken-out-refers-to-the-rest
    (:suite :clim3.properties.mailbox :function clim3-port::unlink-cell)
  (lambda (mailbox previous cell)
    (let ((next (cdr cell)))
      (call-original mailbox previous cell)
      (setf (cdr cell) next))))

(define-planted-defect fields.a-marked-text-is-always-replaced
    (:suite :clim3.properties.fields :function clim3-gadgets::make-place)
  #'clim3-gadgets::delete-selection)

(define-planted-defect fields.a-marked-text-is-never-replaced
    (:suite :clim3.properties.fields :function clim3-gadgets::make-place)
  (lambda (control)
    (unless (eq (clim3-gadgets::selection-kind control) :mark)
      (call-original control))))

(define-planted-defect measuring.long-words-are-remembered
    (:suite :clim3.properties.measuring :function clim3-fonts:word-metrics)
  (lambda (metrics word)
    (let ((clim3-fonts::*maximum-known-length* (length word)))
      (call-original metrics word))))

(define-planted-defect measuring.the-length-of-remembered-words-does-not-count
    (:suite :clim3.properties.measuring :function clim3-fonts::word-size)
  (constantly 1))

(define-planted-defect fallback.forgotten-questions-keep-running
    (:suite :clim3.properties.fallback :function clim3-fonts::forget-questions)
  (lambda ()
    (bt:with-lock-held (clim3-fonts::*questions-lock*)
      (clrhash clim3-fonts::*questions*))))

(define-planted-defect fallback.children-of-a-program-go-on
    (:suite :clim3.properties.fallback :function clim3-runtime:kill-program)
  #'kill-only-program)

(define-planted-defect limits.a-sequence-asks-secret-type-for-every-element
    (:suite :clim3.properties.limits
     :function clim3-presentation::plain-element-type-p)
  (constantly nil))

(define-planted-defect limits.a-subclass-is-taken-for-a-standard-type
    (:suite :clim3.properties.limits
     :function clim3-presentation::plain-element-type-p)
  (lambda (type)
    (some (lambda (class) (typep type class))
          clim3-presentation::*plain-element-types*)))

(define-planted-defect limits.only-the-first-element-is-checked
    (:suite :clim3.properties.limits
     :function clim3-presentation::plain-element-type-p)
  (constantly t))

(define-planted-defect input-combinations.only-the-objects-count
    (:suite :clim3.properties.input-combinations :function clim3-application::put-text-into-entry)
  (lambda (entry text)
    (call-original entry text)
    (unless (stringp text)
      (setf (clim3-application::entry-elements entry)
            (map 'simple-vector #'third (clim3-edit:text-extents text))))))

(define-planted-defect input-combinations.only-a-dialog-can-move-the-focus
    (:suite :clim3.properties.input-combinations
     :method (clim3-presentation::resume-input-context (clim3-application::dialog-request t)))
  (lambda (request returned-p) (declare (ignore request returned-p)) nil))

(define-planted-defect input-combinations.display-during-an-unwind
    (:suite :clim3.properties.input-combinations :function clim3-application::set-dialog-requests)
  (lambda (dialog field parts &optional notify-p)
    (declare (ignore notify-p))
    (call-original dialog field parts t)))

(define-planted-defect input-combinations.describe-during-an-unwind
    (:suite :clim3.properties.input-combinations :function clim3-application::part-requests)
  (lambda (field parts indices &optional defer-p)
    (declare (ignore defer-p))
    (call-original field parts indices nil)))

(define-planted-defect input-combinations.look-up-the-picker-too-late
    (:suite :clim3.properties.input-combinations
     :method (clim3-presentation::supply-source (clim3:zone)))
  #'identity)

(define-planted-defect input-combinations.choices-are-only-labels
    (:suite :clim3.properties.input-combinations :function clim3-application::same-picker-type-p)
  (lambda (a b)
    (if (and (typep a 'clim3:member-type) (typep b 'clim3:member-type))
        (equal (clim3:choices a) (clim3:choices b))
        (call-original a b))))

(define-planted-defect input-combinations.forget-the-suspended-help
    (:suite :clim3.properties.input-combinations :function clim3-application::note-request-over)
  (lambda (window &optional (outer (rest clim3-ext:*input-context*)))
    (let ((clim3-application::*typeouts-behind-modal-zones* nil))
      (call-original window outer))))

(define-planted-defect input-combinations.returning-the-focus-reads-the-field
    (:suite :clim3.properties.input-combinations
     :method (clim3:focus-gained :around (clim3-application::dialog-field)))
  (lambda (field)
    (call-original field)
    (when (null clim3-ext:*input-context*)
      (clim3-application::show-contents field))))

(define-planted-defect input-combinations.a-picker-is-done-after-one-answer
    (:suite :clim3.properties.input-combinations
     :method (clim3-presentation::supply-to (clim3-application::picker-request t t t)))
  (lambda (request object label gesture)
    (prog1 (call-original request object label gesture)
      (clim3-application::hide-picker (clim3-application::field request)))))

(define-planted-defect input-combinations.a-presentation-is-its-own-destination
    (:suite :clim3.properties.input-combinations
     :method (clim3-presentation::supply-source (clim3:zone)))
  (lambda (zone)
    (if (typep zone 'clim3:standard-presentation) zone (call-original zone))))

(define-planted-defect input-combinations.all-help-in-a-modal-zone-stays
    (:suite :clim3.properties.input-combinations :function clim3-application::note-request-over)
  (lambda (window &optional (outer (rest clim3-ext:*input-context*)))
    (unless clim3-application::*typeouts-behind-modal-zones*
      (call-original window outer))))

(define-planted-defect fallback.bad-octets-are-question-marks
    (:suite :clim3.properties.fallback :function clim3-fonts::decode-utf-8)
  (lambda (octets)
    (substitute #\? (code-char #xfffd) (call-original octets))))

(define-planted-defect dialogs.equal-designators-offer-the-same-objects
    (:suite :clim3.properties.dialogs :function clim3-application::type-for-entry)
  (lambda (entry designator)
    (if (and entry (equal designator (clim3-application::designator entry)))
        (clim3-application::entry-type entry)
        (call-original entry designator))))

(define-planted-defect dialogs.keep-the-old-selection
    (:suite :clim3.properties.dialogs :function clim3-application::current-selection)
  (lambda (objects before after &optional text-p)
    (declare (ignore before after text-p))
    objects))

(define-planted-defect options.only-the-objects-matter
    (:suite :clim3.properties.options :function clim3-gadgets::offer-stands-p)
  (lambda (layer)
    (let ((pane (clim3-gadgets::pane layer)))
      (or (and (eq (clim3-ext:root-zone pane) (clim3-gadgets::offer-window layer))
               (equal (clim3-gadgets:items pane) (clim3-gadgets::offered-items layer)))
          (call-original layer)))))

(define-planted-defect command-dialogs.an-equivalent-offer-is-good-enough
    (:suite :clim3.properties.command-dialogs :function clim3-application::take-offer)
  (lambda (entry offer)
    (if (or (null offer) (clim3-application::text-entry-p entry) (clim3-application::touched-p entry))
        (call-original entry offer)
        (setf (clim3-application::entry-objects entry) offer))))

(define-planted-defect dialogs.a-fresh-designator-always-needs-reading
    (:suite :clim3.properties.dialogs :function clim3-application::type-for-entry)
  (lambda (entry designator)
    (if (and entry (typep (clim3-application::entry-type entry) 'clim3:member-type)
             (not (eq designator (clim3-application::designator entry))))
        (clim3:ptype designator)
        (call-original entry designator))))

(define-planted-defect dialogs.fresh-objects-always-change-the-selection
    (:suite :clim3.properties.dialogs :function clim3-application::same-selection-p)
  (constantly nil))

(define-planted-defect dialogs.a-typed-subset-follows-the-rows
    (:suite :clim3.properties.dialogs :function clim3-application::current-selection)
  (lambda (objects before after &optional text-p)
    (declare (ignore text-p))
    (call-original objects before after nil)))

(define-planted-defect session.a-zone-that-is-rendered-is-listed-without-the-lock
    (:suite :clim3.properties.session
     :function clim3-framebuffer::call-with-temporary-connection)
  (lambda (function zone port scale)
    (let ((entry (make-instance 'clim3-framebuffer::zone-entry
                                :port port :zone zone))
          (clim3:*port* port))
      (setf (clim3-framebuffer::window-scale entry) scale)
      (push entry (clim3-framebuffer::zone-entries port))
      (unwind-protect
           (progn (setf (clim3-ext:parent zone) port)
                  (funcall function))
        (setf (clim3-framebuffer::zone-entries port)
              (remove entry (clim3-framebuffer::zone-entries port)))
        (setf (clim3-ext:parent zone) nil)))))

(define-planted-defect session.a-window-that-is-gone-is-not-let-go-of
    (:suite :clim3.properties.session
     :function clim3-framebuffer::let-go-of-window)
  (lambda (entry)
    (declare (ignore entry))
    nil))

(define-planted-defect session.a-lost-connection-is-put-again-further-in
    (:suite :clim3.properties.session
     :function clim3-framebuffer::lost-entry-p)
  (lambda (port entry)
    (and (member entry (clim3-framebuffer::zone-entries port) :test #'eq)
         (clim3-framebuffer::own-entry-p entry)
         (clim3-framebuffer::lost-p entry))))

(define-planted-defect session.a-lost-connection-is-put-to-a-second-thread-meanwhile
    (:suite :clim3.properties.session
     :function clim3-framebuffer::lost-entry-p)
  (lambda (port entry)
    (and (member entry (clim3-framebuffer::zone-entries port) :test #'eq)
         (clim3-framebuffer::own-entry-p entry)
         (clim3-framebuffer::lost-p entry)
         (not (eq (clim3-framebuffer::asked entry) (bt:current-thread))))))

(define-planted-defect session.only-the-first-lost-window-is-asked-about
    (:suite :clim3.properties.session
     :function clim3-framebuffer::lost-entries)
  (lambda (port)
    (let ((entries (call-original port)))
      (if (null entries)
          '()
          (list (first entries))))))

(define-planted-defect session.a-request-for-a-window-of-nobody-is-taken-while-it-is-decided
    (:suite :clim3.properties.session
     :function clim3-framebuffer::claim-event)
  (lambda (port thread event token &optional take-p)
    (let ((entry (if (null (second event))
                     nil
                     (clim3-framebuffer::event-entry port event))))
      (if (and (typep entry 'clim3-framebuffer:zone-entry)
               (null (clim3-framebuffer::owner entry))
               (clim3-framebuffer::close-event-p event))
          :take
          (call-original port thread event token take-p)))))

(define-planted-defect session.a-zone-that-is-rendered-is-told-where-the-thread-can-not-be-left
    (:suite :clim3.properties.session
     :function clim3-framebuffer::call-with-temporary-connection)
  (lambda (function zone port scale)
    (let ((entry (make-instance 'clim3-framebuffer::zone-entry
                                :port port :zone zone))
          (mailbox (clim3-ext:event-queue port))
          (clim3:*port* port))
      (setf (clim3-framebuffer::window-scale entry) scale)
      (clim3-runtime:without-leaving
        (unwind-protect
             (progn
               (clim3-port:with-mailbox-locked (mailbox)
                 (push entry (clim3-framebuffer::zone-entries port)))
               (setf (clim3-ext:parent zone) port)
               (clim3-runtime:with-leaving-allowed
                 (funcall function)))
          (unwind-protect
               (when (and (eq (clim3-ext:parent zone) port)
                          (clim3-framebuffer::only-entry-of-its-zone-p
                           port entry))
                 (setf (clim3-ext:parent zone) nil))
            (clim3-port:with-mailbox-locked (mailbox)
              (setf (clim3-framebuffer::zone-entries port)
                    (remove entry
                            (clim3-framebuffer::zone-entries port))))))))))

(define-planted-defect session.a-zone-that-was-rendered-loses-the-parent-it-got-meanwhile
    (:suite :clim3.properties.session
     :function clim3-framebuffer::call-with-temporary-connection)
  (lambda (function zone port scale)
    (let ((entry (make-instance 'clim3-framebuffer::zone-entry
                                :port port :zone zone))
          (mailbox (clim3-ext:event-queue port))
          (clim3:*port* port))
      (setf (clim3-framebuffer::window-scale entry) scale)
      (clim3-runtime:without-leaving
        (unwind-protect
             (progn
               (clim3-port:with-mailbox-locked (mailbox)
                 (push entry (clim3-framebuffer::zone-entries port)))
               (clim3-runtime:with-leaving-allowed
                 (setf (clim3-ext:parent zone) port)
                 (funcall function)))
          (unwind-protect
               (setf (clim3-ext:parent zone) nil)
            (clim3-port:with-mailbox-locked (mailbox)
              (setf (clim3-framebuffer::zone-entries port)
                    (remove entry
                            (clim3-framebuffer::zone-entries port))))))))))

(define-planted-defect session.what-a-window-showed-is-forgotten-before-its-zones-are-done
    (:suite :clim3.properties.session
     :function clim3-framebuffer::give-up-hierarchy)
  (lambda (entry)
    (let ((skeleton (shiftf (clim3-framebuffer::hierarchy entry) nil)))
      (unless (null skeleton)
        (clim3-framebuffer::take-nodes skeleton)))))
