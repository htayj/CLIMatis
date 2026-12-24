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

(define-regression drawing.coverage-is-exact.hole drawing.coverage-is-exact
  (((0 0) (24 0) (24 24) (0 24)) ((8 8) (16 8) (16 16) (8 16))) :even-odd 0 0)

(define-regression drawing.coverage-is-exact.crossing-edges drawing.coverage-is-exact
  (((0 0) (24 24) (24 0) (0 24))) :nonzero 1 1)

(define-regression drawing.triangles-are-painted.corner-between-pixels
  drawing.triangles-are-painted (92 44) (80 132) (212 32))

(define-regression drawing.degenerate-polygons-paint-nothing.no-polygon
  drawing.degenerate-polygons-paint-nothing (0 0) 0 0 0)

(define-regression drawing.degenerate-polygons-paint-nothing.line
  drawing.degenerate-polygons-paint-nothing (0 0) 3 4 0)

(define-regression drawing.moving-by-whole-pixels-moves-the-pixels.rounding
  drawing.moving-by-whole-pixels-moves-the-pixels ((7 15) (3 0) (0 0)) 1 0)

(define-regression color.opacity-zero-changes-nothing.black
  color.opacity-zero-changes-nothing (0 0 0 5))

(define-regression color.compose-over-is-associative.translucent
  color.compose-over-is-associative (5 0 0 2) (0 5 0 3) (0 0 5 1))

(define-regression color.rectangles-fill-the-clipping-region.moved-origin
  color.rectangles-fill-the-clipping-region (0 0 0 2) 5 5)

(define-regression color.scaling-keeps-the-mean-and-the-range.one-pixel
  color.scaling-keeps-the-mean-and-the-range 4 4 1 1)

(define-regression color.names-ignore-case-spaces-and-hyphens.hyphen
  color.names-ignore-case-spaces-and-hyphens 1 12345)

(define-regression path.curves-are-near-their-lines.arch
  path.curves-are-near-their-lines ((0 0) (0 40) (40 40) (40 0)) 32)

(define-regression path.bounds-are-those-of-the-points.arch
  path.bounds-are-those-of-the-points ((:curve 0 40 40 40 40 0)))

(define-regression path.containment-agrees-with-the-pixels.after-closing
  path.containment-agrees-with-the-pixels
  ((:line 40 0) (:line 40 40) (:close) (:line 0 40) (:arc 20 20 12 8 0 8)) :even-odd)

(define-regression stroke.rectangles-have-corners.thicker-than-the-side
  stroke.rectangles-have-corners 40 40 24 24 40)

(define-regression stroke.dashes-follow-the-pattern.phase
  stroke.dashes-follow-the-pattern (4 8) 5 100)

(define-regression stroke.dashes-follow-the-pattern.odd-number
  stroke.dashes-follow-the-pattern (4 8 2) -3 100)

(define-regression stroke.circles-lose-no-ink.small
  stroke.circles-lose-no-ink 12 24)

(define-regression transformation.composition-is-application-in-sequence.order
  transformation.composition-is-application-in-sequence
  ((:translation 3 4)) ((:scaling 2 -1)) (1 1))

(define-regression figures.all-ink-is-inside-the-zone.thick-line
  figures.all-ink-is-inside-the-zone
  (:line 8 8 40 30) (12 nil 0 :miter :square) nil :exact)

(define-regression figures.the-pointer-is-inside-near-the-ink.beside-a-line
  figures.the-pointer-is-inside-near-the-ink ((:line 40 12)) nil 1 5 5)

(define-regression figures.outlines-stay-inside-the-bounds.thick
  figures.outlines-stay-inside-the-bounds 6 9 4 0)

(define-regression figures.all-ink-is-inside-the-zone.short-side-disappears
  figures.all-ink-is-inside-the-zone
  (:polygon ((0 4) (4 4) (4 5) (0 5))) (3 nil 0 :miter :butt) nil :snap)

(define-regression stroke.alignment-keeps-the-pieces-together.closed-curve
  stroke.alignment-keeps-the-pieces-together
  ((:move 8 8) (:line 40 8) (:curve 48 16 16 40 8 8) (:close)) 4 :snap)

(define-regression stroke.alignment-keeps-directions.short-sides
  stroke.alignment-keeps-directions 19 0 11 11 5 9)

(define-regression stroke.alignment-keeps-directions.small
  stroke.alignment-keeps-directions 0 0 4 4 1 1)
