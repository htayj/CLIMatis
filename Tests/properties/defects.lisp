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
