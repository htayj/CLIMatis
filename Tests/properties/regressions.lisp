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

(define-regression mailbox.matches-model.motion-behind-a-function
  mailbox.matches-model ((:push :motion 1 0) (:push :call 0 0) (:push :motion 1 1)))

(define-regression calls.are-made-once-and-in-order.exit
  calls.are-made-once-and-in-order :sdl ((:post :throw) (:post :return) (:run)))

(define-regression calls.do-not-starve-the-display.pin-1
  calls.do-not-starve-the-display (3 0 20))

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
  :vertical ((1 0) (7 0)) -7)

(define-regression sprawl.tree-offsets-after-changes.insert
  sprawl.tree-offsets-after-changes :vertical (1 1 1) ((:insert 5 0)))

(define-regression sprawl.tree-offsets-after-changes.delete
  sprawl.tree-offsets-after-changes :vertical (1 2 3 4 5) ((:delete 0 4)))

(define-regression sprawl.tree-offsets-after-changes.change
  sprawl.tree-offsets-after-changes :vertical (1 1 1) ((:change 5 0)))

(define-regression render.paths-stay-inside-the-clipping-region.scrolled
  render.paths-stay-inside-the-clipping-region -10 -10)

(define-regression children.parents-agree-with-children.taken
  children.parents-agree-with-children ((:set 0 (0)) (:set 1 (0)) (:set 1 (15 14))))

(define-regression children.parents-agree-with-children.refused-row
  children.parents-agree-with-children
  ((:insert 0 3 0) (:insert 0 4 1) (:insert 0 3 0)))

(define-regression children.parents-agree-with-children.refused-constructor
  children.parents-agree-with-children ((:set 0 (9)) (:construct 0 (10))))

(define-regression children.sprawls-equal-those-of-a-new-hierarchy.bboard
  children.sprawls-equal-those-of-a-new-hierarchy ((:set 3 (5)) (:resize 1 20)))

(define-regression children.staying-children-are-left-alone.same
  children.staying-children-are-left-alone :hbox (1 2) (2 1))

(define-regression children.replacing-a-row-is-cheap.pin-1
  children.replacing-a-row-is-cheap 100 (50))

(define-regression children.motion-zones-work-in-a-new-window.reconnected
  children.motion-zones-work-in-a-new-window (:reconnect))

(define-regression children.motion-zones-work-in-a-new-window.moved
  children.motion-zones-work-in-a-new-window (:move))

(define-regression sprawl.tree-offsets.horizontal sprawl.tree-offsets
  :horizontal ((1 0) (7 0)) -7)

(define-regression sprawl.tree-rows-fill-the-tree.wide sprawl.tree-rows-fill-the-tree
  :vertical (((:sprawl 10 0 0) (:sprawl 5 0 0)) ((:sprawl 20 0 0) (:sprawl 5 0 0)))
  30 40)

(define-regression sprawl.tree-rows-fill-the-tree.one-row sprawl.tree-rows-fill-the-tree
  :horizontal (((:sprawl 10 0 0) (:sprawl 5 0 0))) 5 40)

(define-regression borders.outline-paints-a-band.thick
  borders.outline-paints-a-band 6 1 11 30)

(define-regression borders.outline-paints-a-band.thin
  borders.outline-paints-a-band 2 1 9 7)

(define-regression borders.framed-content-gets-the-rest.elastic
  borders.framed-content-gets-the-rest
  (:sprawl 0 60 nil) (:sprawl 0 40 nil) 3 2 t 40 30)

(define-regression borders.shadow-is-beside-the-content.pin-1
  borders.shadow-is-beside-the-content (:sprawl 9 0 0) (:sprawl 9 0 0) 4 2 20 15)

(define-regression borders.label-has-its-natural-size.long-label
  borders.label-has-its-natural-size (:sprawl 20 0 0) (:sprawl 10 0 0) 50 8 :top 0)

(define-regression borders.new-theme-is-shown.pin-1
  borders.new-theme-is-shown 1 2 3 3)

(define-regression borders.shadow-is-beside-the-content.empty
  borders.shadow-is-beside-the-content (:sprawl 0 0 0) (:sprawl 0 0 0) 1 1 2 1)

(define-regression tables.cells-are-where-a-reference-puts-them.unequal-widths
  tables.cells-are-where-a-reference-puts-them
  (((:sprawl 8 0 0) (:sprawl 10 0 0)) ((:sprawl 140 0 0) (:sprawl 10 0 0)))
  ((:right 0)) nil 8 2)

(define-regression tables.columns-fill-the-table.pin-1
  tables.columns-fill-the-table
  (((:sprawl 8 0 0) (:sprawl 10 0 0)) ((:sprawl 20 0 0) (:sprawl 10 0 0)))
  ((:left 0) (:fill 30)) 8 2 100 50)

(define-regression tables.refused-table-changes-nothing.connected
  tables.refused-table-changes-nothing 2 2 3 :connected)

(define-regression tables.refused-table-changes-nothing.twice
  tables.refused-table-changes-nothing 2 2 1 :twice)

(define-regression tables.items-fill-one-row-after-the-other.pin-1
  tables.items-fill-one-row-after-the-other (5 20 10 7 3) 2 8 2)

(define-regression follow.matches-model.locked follow.matches-model
  ((:append 900) (:append 900) (:append 900) (:draw) (:scroll -20) (:draw)
   (:append 60) (:draw) (:remove) (:draw)))

(define-regression wrap.chunks-make-no-difference.pin-1 wrap.chunks-make-no-difference
  ((#\a) (#\a)) 0 100)
