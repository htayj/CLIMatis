(cl:in-package #:clim3-properties)

;;; Pinned cases. Paste the `pin` line of a failure report here.

(define-regression sprawl.sizes-respect-the-limits.pin-1 sprawl.sizes-respect-the-limits
  ((:sprawl 0 1 0) (:sprawl 2 0 0) (:sprawl 0 8 0)) 6)

(define-regression sprawl.sizes-fill-the-space.nothing-can-grow sprawl.sizes-fill-the-space
  ((:sprawl 0 0 0) (:sprawl 0 0 0)) 7)

(define-regression sprawl.sizes-fill-the-space.exactly-max sprawl.sizes-fill-the-space
  ((:sprawl 0 1 2) (:sprawl 0 1 0)) 4)

(define-regression sprawl.combinations-are-ordered.empty sprawl.combinations-are-ordered
  nil)

(define-regression render.matches-reference.empty-box render.matches-reference
  (:vbox nil) 0 0)

(define-regression render.recolored-zone-is-shown.pin-1 render.recolored-zone-is-shown
  (:opaque 0) ((0 1)))

;;; Cases that catch the planted defects.

(define-regression keys.buttons-keep-their-number.pin-1
  keys.buttons-keep-their-number 1 1)

(define-regression keys.surrogates-and-zero-give-no-keystroke.pin-1
  keys.surrogates-and-zero-give-no-keystroke 55296 0)

(define-regression mailbox.drops-only-superseded-events.pin-1
  mailbox.drops-only-superseded-events ((:push :motion 1 0) (:push :motion 0 0)))

(define-regression mailbox.drops-only-superseded-events.pin-2
  mailbox.drops-only-superseded-events ((:push :key-press 0 0) (:push :key-press 0 1)))

(define-regression mailbox.matches-model.pin-1
  mailbox.matches-model ((:push :resize 1 0) (:push :resize 1 0)))

(define-regression pointer.disconnecting-leaves-the-zone.pin-1
  pointer.disconnecting-leaves-the-zone (:probe 0) ((:move 0 0)))

(define-regression pointer.enter-and-leave-follow-the-pointer.overlapping
  pointer.enter-and-leave-follow-the-pointer
  (:pile ((:probe 0) (:probe 1))) 10 10 ((:move 5 5)))

(define-regression pointer.motion-is-reported-in-zone-coordinates.pin-1
  pointer.motion-is-reported-in-zone-coordinates
  (:bboard ((7 3 (:motion 0)))) ((:move 9 9)))

(define-regression render.unchanged-window-is-not-presented-again.pin-1
  render.unchanged-window-is-not-presented-again (:opaque 1) 1 1)

(define-regression render.matches-reference.pin-1
  render.matches-reference (:bboard ((-5 0 (:brick 5 1 (:opaque 0))))) 1 1)

(define-regression sprawl.tree-offsets.off-screen sprawl.tree-offsets
  ((1 0) (7 0)) -7)

(define-regression sprawl.tree-offsets-after-changes.insert
  sprawl.tree-offsets-after-changes (1 1 1) ((:insert 5 0)))

(define-regression sprawl.tree-offsets-after-changes.delete
  sprawl.tree-offsets-after-changes (1 2 3 4 5) ((:delete 0 4)))

(define-regression sprawl.tree-offsets-after-changes.change
  sprawl.tree-offsets-after-changes (1 1 1) ((:change 5 0)))

(define-regression render.paths-stay-inside-the-clipping-region.scrolled
  render.paths-stay-inside-the-clipping-region -10 -10)

(define-regression text.painting-does-not-clip.overhang
  text.painting-does-not-clip 1 "f")

(define-regression text.widths-add-up.overhang
  text.widths-add-up 0 "f" "i")

(define-regression text.positions-are-widths-of-prefixes.kerning
  text.positions-are-widths-of-prefixes 4 "xo")

(define-regression text.prefix-is-the-longest-that-fits.nothing-fits
  text.prefix-is-the-longest-that-fits 0 "a" 0)

(define-regression text.painting-does-not-clip.blank
  text.painting-does-not-clip 4 " ")

(define-regression text.merging-styles.relative-size
  text.merging-styles (nil nil :smaller) (:sans :roman 12))

(define-regression text.merging-styles.below-the-minimum
  text.merging-styles (nil nil :smaller) (:sans :roman 3))

(define-regression text.every-style-has-a-font.order-of-face
  text.every-style-has-a-font (:serif (:italic :bold) 12) (:sans :roman 12))

(define-regression text.missing-family-is-replaced.roman
  text.missing-family-is-replaced :serif 1)

(define-regression text.every-style-has-a-font.small-camfer
  text.every-style-has-a-font ("Camfer" nil 3) (:sans :roman 12))

(define-regression edit.commands-match-the-model.joined-kills
  edit.commands-match-the-model "ab ab a"
  (:beginning-of-buffer :kill-word :kill-word :yank :yank))

(define-regression edit.commands-match-the-model.goal-column
  edit.commands-match-the-model #.(format nil "ab~%~%ab") (:previous-line :previous-line))

(define-regression edit.changes-cover-what-differs.far-apart
  edit.changes-cover-what-differs #.(format nil "a~%~%b")
  ((:delete-backward-char :beginning-of-buffer (:type 0))))

(define-regression edit.marks-stay-between-the-same-characters.insertion
  edit.marks-stay-between-the-same-characters "a" 0 0 ((0 0 "b")))

(define-regression transcript.lines-match-the-model.empty-line
  transcript.lines-match-the-model ((:string #.(format nil "a~%~%b"))))

(define-regression transcript.lines-match-the-model.column
  transcript.lines-match-the-model ((:string "abc") (:column 6)))

(define-regression transcript.appending-leaves-other-lines-alone.open-line
  transcript.appending-leaves-other-lines-alone ((:string "a")) "b")

(define-regression transcript.pixels-match-the-reference.growing-line
  transcript.pixels-match-the-reference ((:string "a") (:zone 5 20)) 1
  ((:string "b") (:zone 3 3)))
