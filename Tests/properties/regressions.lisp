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

(define-regression pointer.enter-and-leave-follow-the-pointer.leaving-the-window
  pointer.enter-and-leave-follow-the-pointer (:probe 0) 10 10 ((:move 5 5) (:leave)))

(define-regression pointer.enter-and-leave-follow-the-pointer.nested
  pointer.enter-and-leave-follow-the-pointer
  (:area 0 :none :all (:probe 1)) 10 10 ((:move 5 5)))

(define-regression pointer.events-go-to-the-innermost-acceptor.wheel-in-a-row
  pointer.events-go-to-the-innermost-acceptor
  (:area 0 :wheel :all (:area 1 :buttons :all (:empty)))
  ((:move 5 5) (:wheel 0 1) (:press 1)))

(define-regression pointer.events-go-to-the-innermost-acceptor.both-accept
  pointer.events-go-to-the-innermost-acceptor
  (:area 0 :all :all (:area 1 :all :all (:empty))) ((:move 5 5) (:press 1)))

(define-regression pointer.a-press-is-followed-by-one-end.released-elsewhere
  pointer.a-press-is-followed-by-one-end
  (:hbox ((:brick 9 9 (:area 0 :all :all (:empty)))
          (:brick 9 9 (:area 1 :all :all (:empty)))))
  ((1000 (:move 2 2)) (1000 (:press 1)) (1000 (:move 12 2)) (1000 (:release 1))))

(define-regression pointer.a-press-is-followed-by-one-end.exit-from-the-press
  pointer.a-press-is-followed-by-one-end
  (:area 0 :all :all (:empty)) ((1000 (:move 5 5)) (0 (:press 1)) (1000 (:release 1))))

(define-regression pointer.a-press-is-followed-by-one-end.zone-is-removed
  pointer.a-press-is-followed-by-one-end
  (:area 0 :all :all (:empty)) ((1000 (:move 5 5)) (1000 (:press 1)) (1000 (:clear 0))))

(define-regression pointer.each-entered-zone-is-left-once.nested
  pointer.each-entered-zone-is-left-once
  (:area 0 :none :all (:area 1 :none :all (:empty))) ((4 (:move 5 5))))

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

(define-regression sdl.events-keep-their-contents.click
  sdl.events-keep-their-contents
  ((:button-release 1 1 0 0) (:button-press 5 2 0 0) (:button-release 5 2 0 0)))

(define-regression events.clx-buttons-are-decoded.beyond-the-table
  events.clx-buttons-are-decoded 10 0)

(define-regression events.clx-clicks-are-counted.far-apart
  events.clx-clicks-are-counted 0 ((0 1 0 0 0) (0 1 10 12 0)))

(define-regression events.clx-clicks-are-counted.time-starts-again
  events.clx-clicks-are-counted 4294967295 ((0 1 0 0 0) (0 1 10 0 0)))

(define-regression sensitivity.follows-the-context.pointer-at-rest
  sensitivity.follows-the-context
  (:gem 1 (:empty)) ((:move 5 5) (:context integer) (:click) (:context nil)))

(define-regression sensitivity.follows-the-context.nested
  sensitivity.follows-the-context
  (:gem 1 (:gem 1 (:gem "a" (:empty)))) ((:move 5 5) (:context integer) (:click)))

(define-regression focus.stays-in-the-window.zone-is-removed
  focus.stays-in-the-window
  ((:field t (:hbox ((:field nil (:empty)) (:field t (:empty))))) (:empty))
  ((nil (:focus 1)) (nil (:key)) (nil (:clear 1)) (nil (:tab))))

(define-regression focus.survives-exits.pin-1
  focus.survives-exits (:field t (:empty)) ((0 0 nil)))
