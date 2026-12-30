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

(define-regression inspect.secrets-are-absent.command-and-field
  inspect.secrets-are-absent 7251)

(define-regression inspect.a-person-can-be-described.undo-is-disabled
  inspect.a-person-can-be-described "Ada" 5/4)

(define-regression inspect.a-dialog-shows-its-fields.in-another-window
  inspect.a-dialog-shows-its-fields :window)

(define-regression inspect.a-dialog-shows-its-fields.above-the-window
  inspect.a-dialog-shows-its-fields :modal)

(define-regression keys.buttons-keep-their-number.pin-1
  keys.buttons-keep-their-number 1 1)

(define-regression keys.surrogates-and-zero-give-no-keystroke.pin-1
  keys.surrogates-and-zero-give-no-keystroke 55296 0)

(define-regression keys.hyper-is-down-as-long-as-its-keys.both-keys
  keys.hyper-is-down-as-long-as-its-keys
  ((:hyper 0 1 t) (:hyper 1 2 t) (:hyper 0 1 nil)) 0)

(define-regression keys.hyper-is-down-as-long-as-its-keys.on-the-modifier-of-super
  keys.hyper-is-down-as-long-as-its-keys ((:hyper 0 1 t)) #xc00)

(define-regression keys.hyper-is-down-as-long-as-its-keys.other-layout-when-released
  keys.hyper-is-down-as-long-as-its-keys ((:hyper 0 1 t) (:other 0 1 nil)) 0)

(define-regression keys.keypad-follows-num-lock.home
  keys.keypad-follows-num-lock 7 0)

(define-regression keys.keypad-follows-num-lock.shift-with-num-lock
  keys.keypad-follows-num-lock 7 #x1001)

(define-regression keys.caps-lock-is-not-for-shortcuts.control
  keys.caps-lock-is-not-for-shortcuts #x2040)

(define-regression keys.caps-lock-is-not-for-shortcuts.typed
  keys.caps-lock-is-not-for-shortcuts #x2000)

(define-regression gadgets.a-held-button-is-sunk.leave-and-return
  gadgets.a-held-button-is-sunk :button
  ((:move t) (:press 1) (:move nil) (:move t) (:release 1)))

(define-regression gadgets.a-held-button-is-sunk.while-another-one-is-held
  gadgets.a-held-button-is-sunk :button ((:press 3) (:move t) (:press 1)))

(define-regression gadgets.a-held-button-is-sunk.flat
  gadgets.a-held-button-is-sunk :butcon ((:move t) (:press 1) (:lose)))

(define-regression scrolling.view-matches-a-model.shift-and-wheel
  scrolling.view-matches-a-model clim3:scroll (300 300)
  ((:shift-wheel 0 2) (:shift-wheel 1 0) (:wheel 0 1)))

(define-regression gadgets.a-slider-shows-its-value.key-and-drag
  gadgets.a-slider-shows-its-value :horizontal (0 1 1/4)
  ((:key :right) (:drag 150 nil) (:drag 10 t) (:set 100)))

(define-regression menus.the-focus-comes-back-without-scrolling.after-a-menu
  menus.the-focus-comes-back-without-scrolling nil 0 200 nil nil)

(define-regression menus.the-focus-comes-back-without-scrolling.after-a-modal-zone
  menus.the-focus-comes-back-without-scrolling t 11 240 0 t)

(define-regression fields.a-key-shows-what-it-is-for.text-below-the-view
  fields.a-key-shows-what-it-is-for :field 1 300 0 ((0 :text) (0 :f1) (0 #\a)))

(define-regression fields.a-key-shows-what-it-is-for.caret-in-a-long-editor
  fields.a-key-shows-what-it-is-for :editor 2 100 100 ((900 :end) (0 #\a)))

(define-regression fields.a-key-shows-what-it-is-for.caret-of-a-field-partly-in-view
  fields.a-key-shows-what-it-is-for :field 2 0 19 ((1 :text)))

(define-regression fields.a-key-shows-what-it-is-for.slider
  fields.a-key-shows-what-it-is-for :slider 1 0 300 ((300 :end)))

(define-regression fields.the-caret-is-not-on-the-prompt.field
  fields.the-caret-is-not-on-the-prompt nil "Mine")

(define-regression typein.a-request-moves-no-view.interactor-out-of-view
  typein.a-request-moves-no-view t 0 0 nil nil :supply)

(define-regression typein.a-request-moves-no-view.gives-back-out-of-view
  typein.a-request-moves-no-view nil 0 240 t t :supply)

(define-regression focus.is-scrolled-into-view.tab
  focus.is-scrolled-into-view 3 (30 30 30) ((:tab) (:tab) (:back-tab) (:focus 2)))

(define-regression focus.is-scrolled-into-view.click
  focus.is-scrolled-into-view 1 (30 30 30 30) ((:scroll 10) (:click 1) (:click 69)))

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

(define-regression timers.match-a-model.late-and-repeating
  timers.match-a-model
  ((:schedule 1 1 nil) (:schedule 0 nil nil) (:advance 5) (:run 1000) (:run 1000)))

(define-regression timers.match-a-model.exit
  timers.match-a-model
  ((:schedule 1 nil nil) (:schedule 1 nil nil) (:advance 1) (:run 0) (:run 1000)))

(define-regression timers.match-a-model.client-is-gone
  timers.match-a-model ((:schedule 0 1 t) (:detach) (:run 1000)))

(define-regression gestures.match-exactly-the-modifiers.pin-1
  gestures.match-exactly-the-modifiers (:button-press :button-1 :clicks 2) :shift)

(define-regression gestures.are-inherited-unless-redefined.hidden
  gestures.are-inherited-unless-redefined
  ((1 :first ((:key #\a))) (0 :first nil)) (:key #\a))

(define-regression gestures.refuse-what-makes-no-sense.clicks-without-count
  gestures.refuse-what-makes-no-sense (:button-press :button-1 :clicks))

(define-regression cursors.follow-the-pointer.captured
  cursors.follow-the-pointer
  (:shape :move (:shape nil (:empty))) ((:move 5 5) (:press) (:release)))

(define-regression ports.destroying-leaves-nothing.exit
  ports.destroying-leaves-nothing
  ((:area 0 :all :all (:empty)) (:probe 1)) ((:move 5 5) (:press 1)) 0)

(define-regression ports.a-window-is-not-missed-by-a-thread-that-enters.nobody-runs
  ports.a-window-is-not-missed-by-a-thread-that-enters 0)

(define-regression ports.a-window-is-not-missed-by-a-thread-that-enters.one-runs
  ports.a-window-is-not-missed-by-a-thread-that-enters 1)

(define-regression ports.a-window-belongs-to-a-runner.nobody-runs
  ports.a-window-belongs-to-a-runner 0 nil :stranger nil)

(define-regression ports.a-window-belongs-to-a-runner.adopted
  ports.a-window-belongs-to-a-runner 1 t :stranger nil)

(define-regression ports.a-window-belongs-to-a-runner.the-only-runner
  ports.a-window-belongs-to-a-runner 1 nil :stranger nil)

(define-regression ports.a-window-belongs-to-a-runner.a-guess-is-refused
  ports.a-window-belongs-to-a-runner 2 nil :stranger nil)

(define-regression ports.a-window-belongs-to-a-runner.the-runner-that-connects
  ports.a-window-belongs-to-a-runner 2 nil :runner nil)

(define-regression ports.a-window-belongs-to-a-runner.the-thread-of-the-application
  ports.a-window-belongs-to-a-runner 2 nil :application nil)

(define-regression ports.a-window-belongs-to-a-runner.adopted-by-the-first
  ports.a-window-belongs-to-a-runner 2 t :stranger nil)

(define-regression ports.another-thread-can-destroy.pin-1
  ports.another-thread-can-destroy 2 nil)

(define-regression clipboard.has-what-was-copied-last.other-program
  clipboard.has-what-was-copied-last
  t ((:copy :clipboard 0 (:object 1)) (:other-program :clipboard "x")))

(define-regression clipboard.has-what-was-copied-last.empty-text-comes-back
  clipboard.has-what-was-copied-last
  t ((:copy :clipboard 0 (:string)) (:other-program :clipboard "x")
     (:other-program :clipboard nil)))

(define-regression clipboard.has-what-was-copied-last.selections
  clipboard.has-what-was-copied-last
  nil ((:copy :clipboard 0 (:object 1)) (:copy :primary 1 (:string #\a))))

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
  :vertical ((1 0) (7 0)) -7)

(define-regression sprawl.tree-offsets-after-changes.insert
  sprawl.tree-offsets-after-changes :vertical (1 1 1) ((:insert 5 0)))

(define-regression sprawl.tree-offsets-after-changes.delete
  sprawl.tree-offsets-after-changes :vertical (1 2 3 4 5) ((:delete 0 4)))

(define-regression sprawl.tree-offsets-after-changes.change
  sprawl.tree-offsets-after-changes :vertical (1 1 1) ((:change 5 0)))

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

(define-regression color.a-pixel-takes-an-ink-or-four-components.translucent
  color.a-pixel-takes-an-ink-or-four-components (0 5 0 2) 1 2)

(define-regression color.opacity-zero-changes-nothing.black
  color.opacity-zero-changes-nothing (0 0 0 5))

(define-regression color.compose-over-is-associative.translucent
  color.compose-over-is-associative (5 0 0 2) (0 5 0 3) (0 0 5 1))

(define-regression color.rectangles-fill-the-clipping-region.moved-origin
  color.rectangles-fill-the-clipping-region (0 0 0 2) 5 5)

(define-regression color.scaling-keeps-the-mean-and-the-range.one-pixel
  color.scaling-keeps-the-mean-and-the-range 4 4 1 1)

(define-regression color.contrasting-colors-differ.all
  color.contrasting-colors-differ 12)

(define-regression image-files.large-images-are-refused.pin-1
  image-files.large-images-are-refused :png 150 150)

(define-regression image-files.large-images-are-refused.pnm-dimension
  image-files.large-images-are-refused :pnm 142 20001)

(define-regression image-files.reads-every-kind-of-png.two-bits
  image-files.reads-every-kind-of-png (0 2) 5 3 nil)

(define-regression pixels.show-what-the-zone-shows-on-any-color.translucent
  pixels.show-what-the-zone-shows-on-any-color (:translucent 1 2) 3 3 2)

(define-regression image-files.an-unchecked-jpeg-decoder-is-not-used.unchecked
  image-files.an-unchecked-jpeg-decoder-is-not-used 8 8 3 :unchecked)

(define-regression stroke.the-work-for-dense-dashes-is-limited.crossings
  stroke.the-work-for-dense-dashes-is-limited
  ((:curve 30 0 -10 20 18 18) (:curve 20 60 60 0 12 12) (:curve 60 0 0 60 70 70))
  (18 (1 1) 0 :miter :round) 1)

;;; Many edges go through the same pixel, so the strips differ by more than 1/64.
(define-regression stroke.strips-are-nearly-exact.dense-curve
  stroke.strips-are-nearly-exact
  ((:arc 2 25 0 12 2 -3)) (4 nil 0 :miter :butt) 2)

(define-regression stroke.dashes-without-gaps-are-a-solid-line.curve
  stroke.dashes-without-gaps-are-a-solid-line
  ((:curve 19 6 3 17 13 0)) (18 (1 0) 19 :round :round) 1)

(define-regression stroke.painting-through-a-clip.no-gaps
  stroke.painting-through-a-clip
  ((:curve 19 6 3 17 13 0) (:arc 47 40 22 8 -7 -7) (:curve 41 44 37 26 47 16)
   (:curve 3 10 8 44 19 20) (:line 4 32) (:curve 12 48 21 40 40 5))
  (18 (1 0) 19 :round :round) 0 3 5 8)

(define-regression stroke.the-number-of-dashes-is-limited.thousandths
  stroke.the-number-of-dashes-is-limited (1 1) 3 10 :butt)

(define-regression stroke.short-dashes-cover-their-fraction.very-short
  stroke.short-dashes-cover-their-fraction (1 1) 5 0 1)

(define-regression pdf.tiles-look-the-same.moved
  pdf.tiles-look-the-same 5 4 3 2 0 0 nil)

(define-regression pdf.pages-end-between-rows.no-rows
  pdf.pages-end-between-rows () 1 t)

(define-regression pdf.pages-end-between-rows.lower-border
  pdf.pages-end-between-rows (5) 10 t)

(define-regression pdf.figures-look-the-same.thin-dash
  pdf.figures-look-the-same (:line 0 7 0 0) (1 (3 9 7) 19 :miter :round) nil)

(define-regression pdf.figures-look-the-same.dot
  pdf.figures-look-the-same (:polygon ((0 2))) (3 nil 0 :miter :square) nil)

(define-regression pdf.figures-look-the-same.empty-dash
  pdf.figures-look-the-same (:line 6 23 20 12) (6 (2 4 0 17) -25 :miter :square) nil)

(define-regression pdf.figures-look-the-same.dash-ends-at-the-start
  pdf.figures-look-the-same (:polyline ((38 41) (3 21)))
  (8 (20 3 4 10) -10 :miter :square) nil)

(define-regression pdf.readers-agree-on-dashes.odd
  pdf.readers-agree-on-dashes (3 9 7) 19)

(define-regression pdf.text-looks-the-same.small
  pdf.text-looks-the-same ("fjord") 8)

(define-regression pdf.pages-show-what-the-screen-shows.narrow-image
  pdf.pages-show-what-the-screen-shows
  (:pile ((:hbox ((:bboard ((0 0 (:image 1 1 0 1)))))))) 2 1)

(define-regression placement.the-anchor-is-at-the-point.three-quarters
  placement.the-anchor-is-at-the-point (:brick 3 4) (:brick 4 4) 43 43 :left :top)

(define-regression tiles.a-tile-moves-with-its-zone.pin-1
  tiles.a-tile-moves-with-its-zone 5 5 2 1)

(define-regression tiles.a-rectangle-shows-copies-of-the-image.pin-1
  tiles.a-rectangle-shows-copies-of-the-image 5 4 -1 2)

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

(define-regression regions.rectangles-agree-with-sets-of-pixels.hole
  regions.rectangles-agree-with-sets-of-pixels
  ((-4 -2 0 4) (4 4 0 -2)) ((-1 2 3 0)))

(define-regression regions.paths-agree-with-winding-and-area.bow-tie
  regions.paths-agree-with-winding-and-area
  (((0 0) (32 32) (0 32) (32 0))) :even-odd 3 3)

(define-regression regions.paths-agree-with-winding-and-area.twice
  regions.paths-agree-with-winding-and-area
  (((0 0) (8 0) (0 8)) ((0 0) (8 0) (0 8))) :even-odd 0 0)

(define-regression regions.transforming-a-frame-moves-the-hole-too.shear
  regions.transforming-a-frame-moves-the-hole-too 1 -2 1 2)

(define-regression regions.mask-and-pointer-use-the-same-origin.fractional
  regions.mask-and-pointer-use-the-same-origin 5 -2 3)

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

(define-regression figures.zones-are-not-larger-than-the-ink.gap-at-a-side
  figures.zones-are-not-larger-than-the-ink
  (:rectangle 1 0 20 1 0) (1 (13) -12 :miter :butt) nil)

(define-regression figures.zones-are-not-larger-than-the-ink.dash-without-length
  figures.zones-are-not-larger-than-the-ink
  (:line 0 12 1 0) (1 (11 0 0) 11 :miter :butt) nil)

(define-regression stroke.containment-agrees-with-the-pixels.between-polygons
  stroke.containment-agrees-with-the-pixels
  ((:line 14 14) (:curve 21 3 16 21 37 7)) (20 nil 0 :miter :butt))

(define-regression stroke.alignment-keeps-directions.side-disappears
  stroke.alignment-keeps-directions 0 0 5 6 2 1)

(define-regression stroke.alignment-keeps-the-pieces-together.closed-curve
  stroke.alignment-keeps-the-pieces-together
  ((:move 8 8) (:line 40 8) (:curve 48 16 16 40 8 8) (:close)) 4 :snap)

(define-regression stroke.alignment-keeps-directions.short-sides
  stroke.alignment-keeps-directions 19 0 11 11 5 9)

(define-regression stroke.alignment-keeps-directions.small
  stroke.alignment-keeps-directions 0 0 4 4 1 1)

(define-regression sdl.events-keep-their-contents.click
  sdl.events-keep-their-contents
  ((:button-release 1 1 0 0) (:button-press 5 2 0 0) (:button-release 5 2 0 0)))

(define-regression sdl.every-event-knows-about-hyper.one-of-two-keys-is-released
  sdl.every-event-knows-about-hyper
  ((:hyper 0 t) (:hyper 1 t) (:hyper 0 nil) (:click) (:wheel) (:key)))

(define-regression sdl.hyper-of-a-real-keymap.text
  sdl.hyper-of-a-real-keymap "Hyper_L" "Mod2" t ((0 t) (0 nil) (2 t) (2 nil)))

(define-regression sdl.commands-arrive-during-a-batch
  sdl.a-drain-leaves-one-wake-for-the-next-batch 3)
(define-regression sdl.wayland-cancels
  sdl.a-cancellation-reaches-the-input-method "wayland" nil :open)
(define-regression sdl.wayland-commit-then-empty-preedit
  sdl.a-cancellation-reaches-the-input-method "wayland" nil :ended)
(define-regression sdl.wayland-preedit-before-commit
  sdl.a-cancellation-reaches-the-input-method "wayland" nil :preedit-commit)
(define-regression sdl.wayland-preedit-after-commit
  sdl.a-cancellation-reaches-the-input-method "wayland" nil :commit-preedit)
(define-regression sdl.wayland-keeps-a-dead-key
  sdl.a-cancellation-reaches-the-input-method "wayland" nil nil)
(define-regression sdl.wayland-cancels-hidden
  sdl.a-cancellation-reaches-the-input-method "wayland" t :open)
(define-regression sdl.x11-cancels
  sdl.a-cancellation-reaches-the-input-method "x11" nil :open)
(define-regression sdl.wake-before-text-in-sdl
  sdl.the-real-queue-skips-wakes-but-not-keys nil)
(define-regression sdl.key-before-text-in-sdl
  sdl.the-real-queue-skips-wakes-but-not-keys t)
(define-regression sdl.removed-address-in-sdl
  sdl.the-port-releases-an-inactive-address "abc")
(define-regression sdl.wake-inside-a-repeat
  sdl.a-press-keeps-the-state-in-which-it-was-pumped :wake)
(define-regression sdl.removed-address
  sdl.a-removed-read-only-field-is-forgotten "abc")
(define-regression sdl.commit-on-read-only
  sdl.a-commit-is-not-a-command-but-a-key-can-be :read-only)
(define-regression sdl.no-focus-then-focus
  sdl.a-commit-is-not-a-command-but-a-key-can-be :new-focus)
(define-regression sdl.no-focus-at-all
  sdl.a-commit-is-not-a-command-but-a-key-can-be :no-focus)
(define-regression sdl.dead-key-after-tab
  sdl.a-commit-is-not-a-command-but-a-key-can-be :accent)
(define-regression sdl.compose-after-tab
  sdl.a-commit-is-not-a-command-but-a-key-can-be :compose)
(define-regression sdl.drain-with-more-coming
  sdl.the-drain-is-bounded-by-the-pumped-prefix 3)
(define-regression sdl.press-before-start
  sdl.a-press-keeps-the-state-in-which-it-was-pumped :start)
(define-regression sdl.press-before-stop
  sdl.a-press-keeps-the-state-in-which-it-was-pumped :stop)
(define-regression sdl.press-after-start
  sdl.a-press-keeps-the-state-in-which-it-was-pumped :after)
(define-regression sdl.held-across-start
  sdl.a-press-keeps-the-state-in-which-it-was-pumped :repeat)
(define-regression sdl.held-across-start-with-text
  sdl.a-press-keeps-the-state-in-which-it-was-pumped :modified)
(define-regression sdl.commit-after-removal
  sdl.a-commit-belongs-to-the-field-that-was-composing :removed)
(define-regression sdl.letter-after-tab
  sdl.the-text-of-a-key-goes-where-the-key-went :tab)
(define-regression sdl.letter-after-click
  sdl.the-text-of-a-key-goes-where-the-key-went :click)
(define-regression sdl.focus-between-press-and-text
  sdl.the-text-of-a-key-goes-where-the-key-went :between)
(define-regression sdl.letter-tab-letter
  sdl.the-text-of-a-key-goes-where-the-key-went :both)
(define-regression sdl.command-moves-focus
  sdl.the-text-of-a-key-goes-where-the-key-went :command)
(define-regression sdl.press-before-removal
  sdl.the-text-of-a-key-goes-where-the-key-went :removed)
(define-regression sdl.commit-in-mailbox
  sdl.a-commit-belongs-to-the-field-that-was-composing :queued)
(define-regression sdl.commit-in-driver
  sdl.a-commit-belongs-to-the-field-that-was-composing :pumped)
(define-regression sdl.commit-no-longer-wanted
  sdl.a-commit-belongs-to-the-field-that-was-composing :read-only)
(define-regression sdl.late-preedit
  sdl.a-commit-belongs-to-the-field-that-was-composing :preedit)
(define-regression sdl.preedit-after-return
  sdl.a-commit-belongs-to-the-field-that-was-composing :back)

(define-regression sdl.keypad-of-a-real-keymap.text
  sdl.keypad-of-a-real-keymap t
  ((7 nil nil) (7 t nil) (7 nil t) (7 t t) (5 nil nil) (10 nil nil) (10 t nil)))

(define-regression sdl.caps-lock-of-a-real-keymap.shortcuts
  sdl.caps-lock-of-a-real-keymap nil
  ((:control nil t) (:control t t) (:meta nil t) (:super nil t) (:control nil nil)))

(define-regression sdl.caps-lock-of-a-real-keymap.with-shift
  sdl.caps-lock-of-a-real-keymap nil ((:none t t) (:none nil t)))

(define-regression sdl.caps-lock-of-a-real-keymap.text
  sdl.caps-lock-of-a-real-keymap t
  ((:none nil t) (:none t t) (:none t nil) (:none nil nil) (:control nil t)))

(define-regression sdl.hyper-of-a-real-keymap.modifier-of-super
  sdl.hyper-of-a-real-keymap "Hyper_L" "Mod4" t ((0 t) (2 t) (4 t) (3 nil)))

(define-regression events.clx-buttons-are-decoded.beyond-the-table
  events.clx-buttons-are-decoded 10 0)

(define-regression events.clx-modifiers-follow-the-keymap.hyper-on-mod-2
  events.clx-modifiers-follow-the-keymap ((4 :hyper 0)) #x10)

(define-regression events.clx-modifiers-follow-the-keymap.super-and-hyper-together
  events.clx-modifiers-follow-the-keymap ((6 :super 0) (6 :hyper 0)) #x40)

(define-regression events.clx-modifiers-follow-the-keymap.hyper-with-num-lock
  events.clx-modifiers-follow-the-keymap ((4 :num-lock 0) (4 :hyper 0)) #x10)

(define-regression events.clx-keypad-follows-num-lock.home
  events.clx-keypad-follows-num-lock 7 4 0)

(define-regression events.clx-keypad-follows-num-lock.shift-with-num-lock
  events.clx-keypad-follows-num-lock 7 4 #x11)

(define-regression events.clx-caps-lock-is-not-for-shortcuts.control
  events.clx-caps-lock-is-not-for-shortcuts 25 #x06)

(define-regression events.clx-caps-lock-is-not-for-shortcuts.typed
  events.clx-caps-lock-is-not-for-shortcuts 0 #x02)

(define-regression events.clx-caps-lock-is-not-for-shortcuts.typed-with-shift
  events.clx-caps-lock-is-not-for-shortcuts 0 #x03)

(define-regression backends.no-call-after-a-memory-fault.while-advancing
  backends.no-call-after-a-memory-fault :advance :memory-fault)

(define-regression backends.no-call-after-a-memory-fault.while-preparing
  backends.no-call-after-a-memory-fault :prepare :memory-fault)

(define-regression backends.no-call-after-a-memory-fault.error-while-waiting
  backends.no-call-after-a-memory-fault :wait :error)

(define-regression backends.no-cleanup-in-a-library-after-a-memory-fault.while-preparing
  backends.no-cleanup-in-a-library-after-a-memory-fault :prepare :memory-fault)

(define-regression backends.no-cleanup-in-a-library-after-a-memory-fault.command
  backends.no-cleanup-in-a-library-after-a-memory-fault :command :memory-fault)

(define-regression backends.window-of-a-caller-that-left-is-closed.reopening
  backends.window-of-a-caller-that-left-is-closed :while-opening t)

(define-regression sdl.window-of-an-interrupted-caller-is-closed.reopening
  sdl.window-of-an-interrupted-caller-is-closed t)

(define-regression backends.no-window-is-destroyed-after-a-memory-fault.fault
  backends.no-window-is-destroyed-after-a-memory-fault :memory-fault)

(define-regression backends.failed-reopening-is-not-tried-again.two-updates
  backends.failed-reopening-is-not-tried-again 2)

(define-regression backends.commands-are-for-the-same-live-window.replaced
  backends.commands-are-for-the-same-live-window :replaced)

(define-regression backends.reopened-window-has-no-old-input.with-the-keyboard
  backends.reopened-window-has-no-old-input t)

(define-regression backends.paste-reads-once.object
  backends.paste-reads-once (:object 2) nil)

(define-regression backends.clx-character-keysyms.dead-acute
  backends.clx-character-keysyms (#xfe51 nil) nil 0)

(define-regression backends.clx-character-keysyms.lambda
  backends.clx-character-keysyms (#x010003bb #x3bb) nil 0)

(define-regression backends.clx-character-keysyms.volume-up
  backends.clx-character-keysyms (#x1008ff13 nil) nil 0)

(define-regression backends.clx-character-keysyms.cyrillic-a
  backends.clx-character-keysyms (#x6c1 #x430) nil 0)

(define-regression backends.clx-character-keysyms.shift-without-a-second-keysym
  backends.clx-character-keysyms (#x20 #x20) t 1)

(define-regression events.clx-keys-without-a-character.scroll-lock
  events.clx-keys-without-a-character (#(#xff14 #xff14) nil) 0)

(define-regression events.clx-keys-without-a-character.shift-with-pause
  events.clx-keys-without-a-character (#(#xff13 #xff6b) :pause) 1)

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

(define-regression tables.printed-rows-form-one-block.empty-column
  tables.printed-rows-form-one-block 3 ((:left 0) (:fill 10) (:right 0)) t 1 7 4)

(define-regression tables.printed-items-fill-across.short-last-row
  tables.printed-items-fill-across 5 3 :center)

(define-regression tables.cells-keep-what-was-printed.nested
  tables.cells-keep-what-was-printed 42 t)

(define-regression tables.unfinished-reports-leave-the-stream-alone.nested
  tables.unfinished-reports-leave-the-stream-alone :nested t)

(define-regression tables.refused-reports-insert-nothing.short-row
  tables.refused-reports-insert-nothing :ragged)

(define-regression tables.cells-are-where-a-reference-puts-them.unequal-widths
  tables.cells-are-where-a-reference-puts-them
  (((:sprawl 8 0 0) (:sprawl 10 0 0)) ((:sprawl 140 0 0) (:sprawl 10 0 0)))
  ((:right 0)) nil 8 2)

(define-regression tables.cells-are-where-a-reference-puts-them.unequal-maxima
  tables.cells-are-where-a-reference-puts-them
  (((:sprawl 0 1 nil) (:sprawl 0 0 nil))) ((:left 0)) nil 0 0)

(define-regression follow.resizing-keeps-the-first-line.narrower-twice
  follow.resizing-keeps-the-first-line
  ("a" "paragraph paragraph" "a" "a" "a") 40 (159 20))

(define-regression wrapping.natural-dimensions-follow-sprawl-changes.narrower
  wrapping.natural-dimensions-follow-sprawl-changes 60 6 3)

(define-regression wrapping.flow-is-where-a-reference-puts-it.wider-than-the-flow
  wrapping.flow-is-where-a-reference-puts-it ((0 0) (1 0)) 0 0 1 :top)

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

(define-regression command.missing-arguments-are-acquired.bare-name
  command.missing-arguments-are-acquired probe-one nil t)

(define-regression command.missing-arguments-are-acquired.optional
  command.missing-arguments-are-acquired probe-one (1 2) nil)

(define-regression command.missing-arguments-are-acquired.asked-optional
  command.missing-arguments-are-acquired probe-none (:ask) nil)

(define-regression command.loop-continues-after-abort.pin-1
  command.loop-continues-after-abort (probe-abort probe-none))

(define-regression command-table.names-match-model.two-paths
  command-table.names-match-model
  ((:standard (undo) nil nil nil) (:standard nil (0) nil nil)
   (:standard nil (0) nil nil) (:standard nil (1 2) nil nil)))

(define-regression command-table.only-typable-names-are-read.nearest-declaration
  command-table.only-typable-names-are-read
  ((:standard (undo) nil nil nil (redo))
   (:standard nil (0) nil nil)
   (:standard (redo) nil nil nil (undo))
   (:standard nil (1 0) nil nil)
   (:standard (undo) (0) nil nil (redo))) nil)

(define-regression command-table.only-typable-names-are-read.disabled
  command-table.only-typable-names-are-read
  ((:standard (undo) nil nil nil (redo))) (undo redo))

(define-regression command-table.an-untypable-action-can-be-supplied.by-key-or-menu
  command-table.an-untypable-action-can-be-supplied 7)

(define-regression command-table.an-untypable-action-keeps-its-secrets.nested
  command-table.an-untypable-action-keeps-its-secrets 5)

(define-regression command-table.keystrokes-match-model.inherited
  command-table.keystrokes-match-model
  ((:standard (undo) nil ((((#\s)) undo)) nil) (:standard nil (0) nil nil))
  ((#\s)))

(define-regression command-table.keystrokes-match-model.action-hides-sequence
  command-table.keystrokes-match-model
  ((:standard (undo redo) nil ((((#\s) (#\s)) undo)) nil)
   (:standard nil (0) ((((#\s)) redo)) nil))
  ((#\s) (#\s)))

(define-regression command-table.keystrokes-match-model.sequence-hides-action
  command-table.keystrokes-match-model
  ((:standard (undo redo) nil ((((#\s)) undo)) nil)
   (:standard nil (0) ((((#\s) (#\s)) redo)) nil))
  ((#\s)))

(define-regression command-table.keystrokes-match-model.nearest-table-wins
  command-table.keystrokes-match-model
  ((:standard (undo redo) nil ((((#\s)) undo)) nil)
   (:standard nil (0) ((((#\s)) redo)) nil)
   (:standard nil (0) nil nil))
  ((#\s)))

(define-regression command-table.menu-matches-model.two-paths
  command-table.menu-matches-model
  ((:standard (undo) nil nil (("One" undo))) (:standard nil (0) nil nil)
   (:standard nil (0) nil nil) (:standard nil (0 1) nil nil)))

(define-regression command-table.mistakes-are-refused.pin-1
  command-table.mistakes-are-refused
  ((:standard nil nil nil nil)) ((#\s)) nil undo)

(define-regression key-processor.actions-match-model.sequence
  key-processor.actions-match-model
  ((:standard (undo) nil ((((#\s) (#\s)) undo)) nil))
  ((:key (#\s)) (:key nil) (:key (#\s)) (:key (#\s)) (:key (#\s))))

(define-regression key-processor.actions-match-model.unbound
  key-processor.actions-match-model
  ((:standard (undo) nil ((((#\s) (#\s)) undo)) nil))
  ((:key (#\s)) (:key (#\x :control)) (:key (#\s))))

(define-regression key-processor.actions-match-model.other-source
  key-processor.actions-match-model
  ((:standard (undo) nil ((((#\s) (#\s)) undo)) nil))
  ((:key (#\s)) (:other) (:key (#\s))))

(define-regression key-processor.actions-match-model.argument
  key-processor.actions-match-model
  ((:standard (undo) nil ((((#\s)) undo)) nil))
  ((:argument-key (#\s)) (:argument-key (#\Esc))))

(define-regression key-processor.disabled-commands-do-not-run.pin-1
  key-processor.disabled-commands-do-not-run
  ((:disable probe-a) (:key probe-a) (:click probe-a) (:supply probe-a)
   (:enable probe-a) (:click probe-a) (:disable probe-a) (:press)))

(define-regression application.exit-during-disconnect.focus-lost
  application.exit-during-disconnect 0)

(define-regression application.runs-and-exits-like-model.close-while-asking
  application.runs-and-exits-like-model ((:ask 0) (:close 0)) nil nil)

(define-regression application.runs-and-exits-like-model.veto
  application.runs-and-exits-like-model
  ((:close 0) (:run 0) (:quit 0) (:run 0) (:exit 0)) (2) nil)

(define-regression application.runs-and-exits-like-model.failure
  application.runs-and-exits-like-model ((:fail 0) (:run 0) (:exit 0)) nil t)

(define-regression application.runs-and-exits-like-model.unhandled-failure
  application.runs-and-exits-like-model ((:fail 0) (:run 0) (:exit 0)) nil nil)

(define-regression application.runs-and-exits-like-model.leave-both
  application.runs-and-exits-like-model
  ((:nest 0) (:nest 0) (:close 1) (:run 0) (:close 0)) (0 1) nil)

(define-regression follow.gesture-reaches-the-bottom.pin-1
  follow.gesture-reaches-the-bottom
  (400 400 400) 60 20 (1/2) ((900)) 0 30)

(define-regression follow.slow-scrolls-move-by-one-notch.pin-1
  follow.slow-scrolls-move-by-one-notch
  (400 400 400) 60 20 1 (nil (900) (900) (900)))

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

(define-regression transcript.lines-match-the-model.block
  transcript.lines-match-the-model ((:string "ab") (:block 5 5) (:string "c")))

(define-regression transcript.lines-match-the-model.block-first
  transcript.lines-match-the-model ((:block 5 5) (:terpri)))

(define-regression transcript.lines-match-the-model.collected
  transcript.lines-match-the-model
  ((:collect ((:string "ab") (:zone 3 4)))
   (:collect ((:zone 3 4) (:terpri) (:string "c")))
   (:inside-block ((:string "d")))))

(define-regression transcript.collected-output-is-one-row-if-it-can-be.line
  transcript.collected-output-is-one-row-if-it-can-be ((:string "ab")) nil)

(define-regression transcript.collected-output-is-one-row-if-it-can-be.nothing
  transcript.collected-output-is-one-row-if-it-can-be () t)

(define-regression transcript.collected-output-is-one-row-if-it-can-be.zone-and-newline
  transcript.collected-output-is-one-row-if-it-can-be ((:zone 3 4) (:terpri)) t)

(define-regression transcript.leaving-restores-the-stream.collect
  transcript.leaving-restores-the-stream :collect "a")

(define-regression transcript.a-block-keeps-its-own-children.cleared
  transcript.a-block-keeps-its-own-children :clear nil t)

(define-regression transcript.a-block-keeps-its-own-children.evicted
  transcript.a-block-keeps-its-own-children :limit t t)

(define-regression transcript.a-block-keeps-its-own-children.generated-row
  transcript.a-block-keeps-its-own-children :clear t nil)

(define-regression transcript.blocks-fill-the-width.used-again
  transcript.blocks-fill-the-width ("a") 100 t)

(define-regression transcript.leaving-restores-the-stream.margins
  transcript.leaving-restores-the-stream :margins "")

(define-regression transcript.lines-match-the-model.margins
  transcript.lines-match-the-model
  ((:margins 5 6 ((:string "ab") (:margins 1 2 ((:terpri) (:string "c") (:block 5 5)))
                  (:collect ((:string "d")))))))

(define-regression select-text.every-gap-round-trips-after-insertion.fractional
  select-text.every-gap-round-trips-after-insertion 5/4 t "Wi" 17)

(define-regression select-text.every-gap-round-trips-after-insertion.double
  select-text.every-gap-round-trips-after-insertion 2 nil "abc" 4)

(define-regression select-text.an-unseen-object-has-its-width.open-line
  select-text.an-unseen-object-has-its-width 80 nil nil)

(define-regression select-text.gaps-follow-the-paint.midpoint
  select-text.gaps-follow-the-paint 3/2 nil "Wi" 7)

(define-regression select-text.gaps-follow-the-paint.combining
  select-text.gaps-follow-the-paint 5/4 t "ạb" 4)

(define-regression select-text.a-nested-trim-clips-only-places-in-the-deleted-row.before
  select-text.a-nested-trim-clips-only-places-in-the-deleted-row :before 1)

(define-regression select-text.a-nested-trim-clips-only-places-in-the-deleted-row.backward
  select-text.a-nested-trim-clips-only-places-in-the-deleted-row :backward 2)

(define-regression select-text.a-nested-transcript-starts-after-the-previous-block.brick
  select-text.a-nested-transcript-starts-after-the-previous-block 25)

(define-regression select-text.each-row-owns-its-top.zero-height
  select-text.each-row-owns-its-top (3 0 5 0 1 6))

(define-regression select-text.a-scale-inside-a-row-scales-the-gaps-and-the-mark.double
  select-text.a-scale-inside-a-row-scales-the-gaps-and-the-mark 2 0 2)

(define-regression select-text.hit-inside-a-presentation.red
  select-text.hit-inside-a-presentation t 3/2)

(define-regression select-text.soft-line-end-keeps-its-side.spaces
  select-text.soft-line-end-keeps-its-side :center 32)

(define-regression select-text.shift-reserves-text-not-the-click.wildcard
  select-text.shift-reserves-text-not-the-click t nil)

(define-regression select-text.shift-reserves-text-not-the-click.block
  select-text.shift-reserves-text-not-the-click :extend-selection t)

(define-regression select-text.question-is-local-to-the-window.here
  select-text.question-is-local-to-the-window t nil)

(define-regression select-text.question-is-local-to-the-window.elsewhere
  select-text.question-is-local-to-the-window t t)

(define-regression select-text.mark-without-interrupting-a-command.keep-typing
  select-text.mark-without-interrupting-a-command nil :f7)

(define-regression select-text.mark-without-interrupting-a-command.field-first
  select-text.mark-without-interrupting-a-command t :tab)

(define-regression select-text.only-copy-reports-refusal.missing-primary
  select-text.only-copy-reports-refusal :primary nil)

(define-regression select-text.only-copy-reports-refusal.no-clipboard
  select-text.only-copy-reports-refusal :clipboard nil)

(define-regression select-text.only-copy-reports-refusal.driver-fault
  select-text.only-copy-reports-refusal :primary t)

(define-regression select-text.notice-has-visible-lettering.covered
  select-text.notice-has-visible-lettering 1)

(define-regression select-text.primary-is-one-complete-snapshot.exact
  select-text.primary-is-one-complete-snapshot 0 t nil)

(define-regression select-text.primary-is-one-complete-snapshot.over
  select-text.primary-is-one-complete-snapshot -1 nil nil)

(define-regression select-text.primary-is-one-complete-snapshot.abort
  select-text.primary-is-one-complete-snapshot 1 nil t)

(define-regression select-text.scroll-by-elapsed-time.fractional
  select-text.scroll-by-elapsed-time 1440 19 1 60)

(define-regression select-text.stationary-pointer.far
  select-text.stationary-pointer 100 :release)

(define-regression select-text.stationary-pointer.stale
  select-text.stationary-pointer 1 :clear)

(define-regression select-text.release-and-abort.last-event
  select-text.release-and-abort 2 t)

(define-regression select-text.release-and-abort.whole-line
  select-text.release-and-abort 3 nil)

(define-regression select-text.drag-through-output.reversed
  select-text.drag-through-output t t :chord)

(define-regression select-text.drag-through-output.trim
  select-text.drag-through-output nil nil :trim)

(define-regression select-text.presentation-drag-keeps-its-threshold.drag
  select-text.presentation-drag-keeps-its-threshold 5)

(define-regression select-text.update-keeps-only-live-places.inner
  select-text.update-keeps-only-live-places t t)

(define-regression select-text.keyboard-and-pixels.through-a-presentation
  select-text.keyboard-and-pixels t 3/2 8)

(define-regression select-text.a-mark-survives-only-its-output.trim
  select-text.a-mark-survives-only-its-output nil 3)

(define-regression select-text.motion-reads-each-unit-once.over-a-line
  select-text.motion-reads-each-unit-once (:split :nested :blank :deep :letters) t)

(define-regression select-text.slices-in-reading-order.closed-inside
  select-text.slices-in-reading-order (:closed :split :deep :word) nil)

(define-regression select-text.places-stay-with-their-row.trim
  select-text.places-stay-with-their-row 2 t)

(define-regression select-text.slices-in-reading-order.terminal-newline
  select-text.slices-in-reading-order (:letters :word :icon :blank :blank) t)

(define-regression select-text.slices-in-reading-order.no-columns
  select-text.slices-in-reading-order (:empty :letters) nil)

(define-regression select-text.slices-in-reading-order.nested
  select-text.slices-in-reading-order (:stop :nested :block :letters) nil)

(define-regression text-streams.margins-move-the-output.wrapped
  text-streams.margins-move-the-output
  ((:string "abff ab. fbffa ab. fbfa ab.") (:block 20 5)) 5 7 60 t 3/2)

(define-regression text-streams.margins-move-the-output.lines
  text-streams.margins-move-the-output
  ((:zone 5 5) (:string "ab")) 5 7 60 nil 2)

(define-regression text-streams.an-update-shows-what-a-new-transcript-shows.margin
  text-streams.an-update-shows-what-a-new-transcript-shows
  ((:string "ab")) ((3 0) (9 0)) nil)

(define-regression transcript.lines-match-the-model.filled
  transcript.lines-match-the-model
  ((:fill 80 ((:string "ab") (:terpri) (:margins 3 4 ((:string "c")))))
   (:fill nil ((:terpri) (:string "ab") (:collect ((:string "d"))))) (:string "e")))

(define-regression text-streams.filled-output-is-like-that-of-a-narrower-window.words
  text-streams.filled-output-is-like-that-of-a-narrower-window
  ((:string "abff ab. fbffa ab. fbfa ab.") (:string " ab ab")) 40 90 nil 1)

(define-regression transcript.lines-match-the-model.stops
  transcript.lines-match-the-model
  ((:tab 9) (:string "ab") (:tab 40) (:column 6)
   (:collect ((:string "ab") (:tab 30) (:string "c") (:terpri) (:tab 9)))))

(define-regression transcript.pixels-match-the-reference.stops
  transcript.pixels-match-the-reference ((:string "ab") (:tab 40) (:string "c")) 1
  ((:tab 7)))

(define-regression text-streams.a-stop-is-a-place-on-the-line.overhang
  text-streams.a-stop-is-a-place-on-the-line (("f" 60) ("j" 5) ("a" 90)) 1 4 :line 1 nil)

(define-regression text-streams.a-stop-is-a-place-on-the-line.wrapped-overhang
  text-streams.a-stop-is-a-place-on-the-line (("f" 60) ("j" 5) ("a" 90)) 1 4 :wrapped 1 nil)

(define-regression text-streams.a-stop-is-a-place-on-the-line.rounded-margin
  text-streams.a-stop-is-a-place-on-the-line (("fy " 0)) 1 0 :wrapped 3/2 nil)

(define-regression text-streams.a-stop-is-a-place-on-the-line.half-a-pixel
  text-streams.a-stop-is-a-place-on-the-line (("" 2)) 0 13 :wrapped 3/2 nil)

(define-regression text-streams.a-stop-is-a-place-on-the-line.leading
  text-streams.a-stop-is-a-place-on-the-line (("" 60) ("j" 5) ("a" 90)) 1 4 :filled 3/2 nil)

(define-regression text-streams.a-stop-is-a-place-on-the-line.margin-before-overhang
  text-streams.a-stop-is-a-place-on-the-line (("f" 60)) 1 0 :wrapped 1 t)

(define-regression text-streams.a-place-behind-a-stop-is-where-the-zone-is.gap
  text-streams.a-place-behind-a-stop-is-where-the-zone-is (("" 40) ("ab" 120) ("" 180)) 0 1)

(define-regression text-streams.filled-lines-are-as-wide-as-they-may-be.wide-word
  text-streams.filled-lines-are-as-wide-as-they-may-be
  (20 20 20 300 20 20 20 20) 70 0 0 nil nil 800)

(define-regression text-streams.filled-lines-are-as-wide-as-they-may-be.zero
  text-streams.filled-lines-are-as-wide-as-they-may-be (10 20 40) 0 0 0 t nil 800)

(define-regression text-streams.filled-lines-are-as-wide-as-they-may-be.margins-inside
  text-streams.filled-lines-are-as-wide-as-they-may-be
  (50 50 50 50 50 50 50) 300 40 40 nil t 800)

(define-regression text-streams.filled-lines-are-as-wide-as-they-may-be.default-width
  text-streams.filled-lines-are-as-wide-as-they-may-be
  (150 150 150 150 150) nil 40 40 nil t 900)

(define-regression text-streams.half-of-each-space-is-left.stop-behind-a-space
  text-streams.half-of-each-space-is-left (10 10) 200 0 335 3/2)

(define-regression text-streams.the-view-stays-when-lines-are-deleted.scrolled
  text-streams.the-view-stays-when-lines-are-deleted
  (20 30 20 20 20 20) (20 5) 6 60 :nothing nil 0 1)

(define-regression text-streams.the-view-stays-when-lines-are-deleted.border
  text-streams.the-view-stays-when-lines-are-deleted
  (20 30 20 20 20 20) (20 5) 6 60 :border t 0 1)

(define-regression text-streams.the-view-stays-when-lines-are-deleted.scaled
  text-streams.the-view-stays-when-lines-are-deleted
  (21 21 21 20 20 20 20) (21 21 5) 7 100 :scaled nil 0 1)

(define-regression text-streams.the-view-stays-when-lines-are-deleted.zone-above
  text-streams.the-view-stays-when-lines-are-deleted
  (20 30 20 20 20 20) (20 5) 6 60 :below-a-zone nil 0 1)

(define-regression text-streams.the-view-stays-when-lines-are-deleted.at-the-end
  text-streams.the-view-stays-when-lines-are-deleted
  (20 30 20 20 20 20) (20 5) 6 300 :border nil 0 1)

(define-regression transcript.lines-match-the-model.stop-and-fresh-line
  transcript.lines-match-the-model
  ((:tab 40) (:fresh-line) (:fresh-line) (:string "a") (:tab 9) (:block 5 5)))

(define-regression text-streams.a-sprawl-that-a-client-has-set-stays.scaled
  text-streams.a-sprawl-that-a-client-has-set-stays :paragraph :both 2 3/2)

(define-regression text-streams.a-stop-begins-a-line.transcript
  text-streams.a-stop-begins-a-line :transcript 40)

(define-regression text-streams.a-highlight-lays-nothing-out.fourth
  text-streams.a-highlight-lays-nothing-out 10 3)

(define-regression wide-values.the-text-flows-with-its-neighbors.long-name
  wide-values.the-text-flows-with-its-neighbors 56 1 "ID: " "oneverylongunbrokenname" "!" nil)

(define-regression text-streams.zones-in-a-deleted-presentation-can-be-used-again.line
  text-streams.zones-in-a-deleted-presentation-can-be-used-again :clear :line)

(define-regression text-streams.zones-in-a-deleted-presentation-can-be-used-again.block
  text-streams.zones-in-a-deleted-presentation-can-be-used-again :limit :block)

(define-regression text-streams.zones-in-a-deleted-presentation-can-be-used-again.filled
  text-streams.zones-in-a-deleted-presentation-can-be-used-again :limit :fill)

(define-regression text-streams.a-drag-stays-in-its-layer.deleted
  text-streams.a-drag-stays-in-its-layer 3)

(define-regression graphs.a-graph-that-is-the-same-is-not-changed.small
  graphs.a-graph-that-is-the-same-is-not-changed 3)

(define-regression text-streams.a-typeout-shows-what-a-transcript-shows.margins
  text-streams.a-typeout-shows-what-a-transcript-shows
  ((:string "ab") (:margins 5 7 ((:string "a b") (:terpri) (:block 5 6))))
  ((:fill 60 ((:string "ab ab")))) :clear)

(define-regression text-streams.a-typeout-shows-what-a-transcript-shows.stops
  text-streams.a-typeout-shows-what-a-transcript-shows
  ((:tab 40) (:fresh-line) (:present 1 ((:string "ab"))) (:tab 80) (:string "f"))
  ((:tab 9) (:block 5 5)) :dismiss)

(define-regression text-streams.a-typeout-shows-what-a-transcript-shows.closed
  text-streams.a-typeout-shows-what-a-transcript-shows
  ((:string "ab") (:collect ((:string "a") (:zone 3 4))))
  ((:string "ab") (:margins 5 7 ((:block 5 6)))) :close)

(define-regression graphs.any-test-finds-the-same-nodes.numbers
  graphs.any-test-finds-the-same-nodes ((0 1) (1 2) (2 0)) nil (0) 4)

(define-regression text-streams.a-stop-behind-a-break-is-a-space.many
  text-streams.a-stop-behind-a-break-is-a-space 8 45 100)

(define-regression transcript.lines-match-the-model.presentations
  transcript.lines-match-the-model
  ((:present 1 ((:string "ab") (:present 2 ((:tab 9) (:string "c")))))
   (:present 3 ((:string "ab") (:terpri)))
   (:present 4 ((:fill 60 ((:string "ab")))))))

(define-regression text-streams.the-innermost-presentation-gets-the-click.nested
  text-streams.the-innermost-presentation-gets-the-click
  ((:present 1 ((:string "ab") (:present 2 ((:string "cd"))))))
  ((0 1 3) (1 1 3)))

(define-regression text-streams.a-highlight-is-a-rectangle-behind-the-text.text
  text-streams.a-highlight-is-a-rectangle-behind-the-text "ab" "cd" "ef" 1)

(define-regression text-streams.margins-are-part-of-the-natural-size.line
  text-streams.margins-are-part-of-the-natural-size "ab" 5 7 nil nil)

(define-regression text-streams.margins-are-part-of-the-natural-size.wrapped
  text-streams.margins-are-part-of-the-natural-size "ab" 5 7 t nil)

(define-regression text-streams.margins-are-part-of-the-natural-size.block
  text-streams.margins-are-part-of-the-natural-size "ab" 5 7 t t)

(define-regression scrolling.view-matches-a-model.past-the-end
  scrolling.view-matches-a-model clim3:scroll (100 100) ((:set 400 400)))

(define-regression scrolling.view-matches-a-model.room-again
  scrolling.view-matches-a-model clim3:vscroll (0 0)
  ((:contents 0 51) (:to nil 1) (:window 1 51) (:window 2 0)))

(define-regression scrolling.only-the-needed-bars.one-brings-the-other
  scrolling.only-the-needed-bars :both
  ((100 100 99 10100) (100 100 100 10000) (100 100 101 10000) (100 100 40 8000)))

(define-regression scrolling.only-the-needed-bars.smaller-than-a-bar
  scrolling.only-the-needed-bars :both ((0 0 50 200) (5 6 80 0) (9 40 20 5000) (80 4 0 0)))

(define-regression scrolling.the-clients-sprawl-does-not-decide-about-bars.opposite
  scrolling.the-clients-sprawl-does-not-decide-about-bars 90 200)

(define-regression scrolling.a-shorter-flow-beside-a-bar-keeps-it.two-tall-bricks
  scrolling.a-shorter-flow-beside-a-bar-keeps-it 90)

(define-regression scrolling.only-the-needed-bars.wrap-beside-the-bar
  scrolling.only-the-needed-bars :vertical ((100 100 40 11000) (100 100 40 10000)))

(define-regression scrolling.a-page-fills-and-comes-back-to-its-place.taller-window
  scrolling.a-page-fills-and-comes-back-to-its-place 180 35 20)

(define-regression scrolling.bars-do-not-lag.larger-window
  scrolling.bars-do-not-lag (10 300) t t ((200 200)))

(define-regression scrolling.contents-that-change-do-not-move-the-view.growth
  scrolling.contents-that-change-do-not-move-the-view 1000 300
  ((0 3) (2000 3) (2000 3)))

(define-regression scrolling.wheel-goes-to-the-innermost-zone-with-room.inner-at-end
  scrolling.wheel-goes-to-the-innermost-zone-with-room 70 200 (4 1))

(define-regression tables.rows-contain-their-cells.one-cell
  tables.rows-contain-their-cells (10) (10) nil 6 0 ((5 5)))

(define-regression gadgets.an-outline-uses-the-current-theme.nonlocal-exit
  gadgets.an-outline-uses-the-current-theme 2 t)

(define-regression gadgets.buttons-are-dimmed-and-dead-when-inactive.disabled
  gadgets.buttons-are-dimmed-and-dead-when-inactive clim3-gadgets:button nil
  ((:enable nil) (:click)))

(define-regression gadgets.a-slider-tells-its-client.release
  gadgets.a-slider-tells-its-client nil :horizontal nil ((:press 100) (:release)))

(define-regression gadgets.a-slider-tells-its-client.closed-while-dragging
  gadgets.a-slider-tells-its-client nil :horizontal t ((:press 41)))

(define-regression gadgets.the-value-replaces-each-question-mark-once.nested
  gadgets.the-value-replaces-each-question-mark-once
  (clim3:? (:a clim3:?)) (clim3:? 1) (clim3:command) t)

(define-regression choices.match-a-model.order-of-items
  choices.match-a-model :check t 5 ((:set (3 1))))

(define-regression choices.match-a-model.last-row
  choices.match-a-model :list t 12 ((:key :end nil)))

(define-regression choices.match-a-model.items-that-are-not-next-to-each-other
  choices.match-a-model :multiple-list t 12
  ((:key :home nil) (:key :down (:control)) (:key :end (:control))
   (:key :space (:control))))

(define-regression gadgets.a-slider-tells-its-client.set-while-dragging
  gadgets.a-slider-tells-its-client 5/2 :horizontal nil
  ((:press-bar 0) (:set 1) (:release)))

(define-regression follow.dragging-the-bar-to-the-end-follows.new-rows
  follow.dragging-the-bar-to-the-end-follows
  (600)
  ((:move 50) (:rows 600 5) (:end) (:rows 600 2)))
(define-regression path.containment-agrees-with-the-pixels.no-width
  path.containment-agrees-with-the-pixels ((:arc 2 2 0 3 -4 0)) :nonzero)

(define-regression gadgets.the-bar-of-a-slider-is-visible.next-to-a-label
  gadgets.the-bar-of-a-slider-is-visible :horizontal "x" 200 200)

(define-regression gadgets.the-focus-can-be-seen.button
  gadgets.the-focus-can-be-seen :button nil)

(define-regression gadgets.the-focus-can-be-seen.something-is-wrong
  gadgets.the-focus-can-be-seen :wrong-field nil)

(define-regression gadgets.the-focus-can-be-seen.in-a-menu-bar
  gadgets.the-focus-can-be-seen :bar-action nil)

(define-regression gadgets.the-focus-is-no-selection.rows
  gadgets.the-focus-is-no-selection :long-list)

(define-regression gadgets.a-new-focus-color-is-shown.thickness
  gadgets.a-new-focus-color-is-shown :list-box :thickness 4)

(define-regression gadgets.a-slider-tells-its-client.press-while-disabled
  gadgets.a-slider-tells-its-client 1 :horizontal nil
  ((:enable nil) (:press 100) (:enable t) (:key :right) (:move 20) (:release)))

(define-regression gadgets.a-slider-tells-its-client.press-outside
  gadgets.a-slider-tells-its-client nil :horizontal nil
  ((:resize 60) (:press 60) (:key :right)))

(define-regression tables.rows-contain-their-cells.high-table
  tables.rows-contain-their-cells (10 12 5 14 11 15) (1) nil 0 5 ((0 60)))

(define-regression gadgets.a-slider-tells-its-client.set-to-the-dragged-value
  gadgets.a-slider-tells-its-client 1 :horizontal nil
  ((:press-bar 0) (:move 73) (:set 5) (:enable nil) (:release)))

(define-regression command.actions-interrupt-arguments.pin-1
  command.actions-interrupt-arguments ((:action probe-one) (:action probe-none)))

(define-regression presentation-types.classes-are-types.integer
  presentation-types.classes-are-types 3 real)

(define-regression presentation-types.admission-matches-reference.unrelated-class
  presentation-types.admission-matches-reference (dog integer dog))

(define-regression syntax.objects-can-be-read-back.space
  syntax.objects-can-be-read-back string 2)

;;; A string is a sequence of characters, too.
(define-regression syntax.objects-can-be-read-back.string-as-sequence
  syntax.objects-can-be-read-back (or :types ((sequence :element character) string)) 5)

(define-regression syntax.objects-can-be-read-back.empty-string-as-sequence
  syntax.objects-can-be-read-back (or :types ((sequence :element character) string)) 1)

(define-regression syntax.objects-can-be-read-back.string-first
  syntax.objects-can-be-read-back (or :types (string (sequence :element character))) 4)

(define-regression syntax.objects-can-be-read-back.vector-of-vectors
  syntax.objects-can-be-read-back (sequence :element (sequence :element integer)) 6)

(define-regression syntax.a-prefix-is-incomplete.sign
  syntax.a-prefix-is-incomplete integer 5)

(define-regression syntax.actions-can-be-read-back.integer-as-anything
  syntax.actions-can-be-read-back probe-three (-1 -1))

(define-regression syntax.each-beginning-has-its-completions.backslash
  syntax.each-beginning-has-its-completions (1 0 2 5) 3 3 t)

(define-regression syntax.the-common-beginning-is-the-longest.space
  syntax.the-common-beginning-is-the-longest (3 4) 0 0)

(define-regression syntax.an-application-can-signal-errors.order
  syntax.an-application-can-signal-errors 1 0 "to" 1 nil)

(define-regression input-contexts.innermost-request-is-answered.both-match
  input-contexts.innermost-request-is-answered ((animal nil) (dog nil)) 0 :supply)

(define-regression input-contexts.translators-match-reference.priority
  input-contexts.translators-match-reference
  ((integer integer :select 0 t 5) (integer integer :select 1 t 5))
  ((integer nil)) 3 t)

(define-regression input-contexts.checking-translator-bodies.drop-has-no-value
  input-contexts.checking-translator-bodies :no-values t t)

(define-regression input-contexts.checking-translator-bodies.different-labels
  input-contexts.checking-translator-bodies :label t nil)

(define-regression input-contexts.the-requesting-table-counts.command-disabled
  input-contexts.the-requesting-table-counts t t nil)

(define-regression input-contexts.translators-belong-to-tables.diamond
  input-contexts.translators-belong-to-tables
  ((3 :a 2 :select) (2 :a 1 nil) (1 :a 0 :select) (1 :b 0 nil)
   (1 :a 0 nil) (0 :c 0 :select) (4 :a 2 :select) (1 :a nil nil) (2 :a nil nil)) nil)

(define-regression input-contexts.translators-belong-to-tables.interrupted
  input-contexts.translators-belong-to-tables
  ((3 :a 0 :select) (3 :a 1 nil)) t)

(define-regression input-contexts.translators-match-reference.tester
  input-contexts.translators-match-reference
  ((integer integer :select 0 nil 5)) ((integer nil)) 3 t)

(define-regression pointer-documentation.changes-are-noted-once.nothing-happens
  pointer-documentation.changes-are-noted-once (:empty) () ((:nothing)))

(define-regression pointer-documentation.changes-are-noted-once.request
  pointer-documentation.changes-are-noted-once (:empty) () ((:context integer)))

;;; The pointer stays on a presentation that a gesture is for.
(define-regression pointer-documentation.changes-are-noted-once.request-under-gestures
  pointer-documentation.changes-are-noted-once
  (:gem 5 (:empty)) ((t t :select 0 t :action))
  ((:move 5 5) (:context string)))

(define-regression presentation-types.admission-matches-reference.keyword
  presentation-types.admission-matches-reference (keyword symbol real))

(define-regression input-contexts.presenting-an-object.pin-1
  input-contexts.presenting-an-object integer 1)

(define-regression input-contexts.characters-have-the-standard-type.standard
  input-contexts.characters-have-the-standard-type #\x)
(define-regression input-contexts.characters-have-the-standard-type.newline
  input-contexts.characters-have-the-standard-type #\Newline)
(define-regression input-contexts.characters-have-the-standard-type.base
  input-contexts.characters-have-the-standard-type #\Tab)
(define-regression input-contexts.characters-have-the-standard-type.wide
  input-contexts.characters-have-the-standard-type #\λ)

(define-regression input-contexts.translators-match-reference.registry-is-kept
  input-contexts.translators-match-reference
  ((creature creature :select 0 nil 5) (creature integer :select 1 t :action)
   (creature creature :select 0 nil 5))
  ((integer nil)) 0 t)

;;; A dog in a presentation of an integer, which is what is asked for last.
(define-regression pointing.highlight-documentation-and-press-agree.request-first
  pointing.highlight-documentation-and-press-agree
  (:gem 3 (:gem 0 (:empty))) () ((dog nil) (integer nil)) (5 5))

;;; The same with a button between them.
(define-regression pointing.highlight-documentation-and-press-agree.boundary
  pointing.highlight-documentation-and-press-agree
  (:gem 3 (:action probe-none (:gem 0 (:empty)))) ()
  ((clim3:command nil) (dog nil) (integer nil)) (5 5))

(define-regression pointing.highlight-documentation-and-press-agree.button-inside
  pointing.highlight-documentation-and-press-agree
  (:gem 3 (:action probe-none (:empty))) ()
  ((clim3:command nil) (integer nil)) (5 5))

(define-regression pointing.highlight-documentation-and-press-agree.hidden
  pointing.highlight-documentation-and-press-agree
  (:gem 3 (:field (:empty))) () ((integer nil)) (5 5))

(define-regression pointing.either-method-makes-a-zone-take-a-press.handles-only
  pointing.either-method-makes-a-zone-take-a-press (:nothing :handles :accepts))

(define-regression pointing.what-is-on-top-is-hit.equal-depths
  pointing.what-is-on-top-is-hit :pile (0 0 0) nil)

(define-regression pointing.what-is-on-top-is-hit.another-order
  pointing.what-is-on-top-is-hit :bboard (1 0 0 0) ((:first 3 0) (:depth 1 0)))

(define-regression gadgets.a-slider-tells-its-client.dragged-back
  gadgets.a-slider-tells-its-client 5/2 :horizontal nil
  ((:resize 207) (:set 4) (:press-bar 5) (:move 0) (:move 73)))

(define-regression gadgets.a-slider-tells-its-client.dragged-back-after-set
  gadgets.a-slider-tells-its-client 5/2 :horizontal nil
  ((:set 4) (:key :right) (:press-bar 0) (:move 140) (:set 10) (:move 101) (:lose)))

(define-regression gadgets.a-presentation-around-a-gadget-is-not-highlighted.button
  gadgets.a-presentation-around-a-gadget-is-not-highlighted :button () (integer))

(define-regression gadgets.a-presentation-around-a-gadget-is-not-highlighted.scrollbar
  gadgets.a-presentation-around-a-gadget-is-not-highlighted :scrollbar () (integer))

(define-regression tracking.matches-a-model.lost-keyboard
  tracking.matches-a-model
  ((:accept t) (:accept t) (:accept t))
  ((:move 12 12) (:press 1) (:move 40 40) (:focus-out)))

(define-regression tracking.matches-a-model.removed-tile
  tracking.matches-a-model
  ((:accept t) (:accept t) (:accept t))
  ((:move 12 12) (:press 1) (:move 40 40) (:remove 0) (:release 1)))

(define-regression tracking.matches-a-model.two-buttons
  tracking.matches-a-model
  ((:accept nil) (:accept t) (:accept t))
  ((:move 12 12) (:press 1) (:press 2) (:release 1) (:move 40 40) (:release 2)))

(define-regression tracking.matches-a-model.held-escape
  tracking.matches-a-model
  ((:accept t) (:accept t) (:accept t))
  ((:move 12 12) (:press 1) (:move 40 40) (:escape nil) (:escape t) (:release 1)
   (:escape nil)))

(define-regression tracking.matches-a-model.silent-tile
  tracking.matches-a-model
  ((:silent t) (:accept t) (:accept t))
  ((:move 12 12) (:press 1) (:move 40 40) (:release 1)))

(define-regression tracking.matches-a-model.silent-tile-and-dialog
  tracking.matches-a-model
  ((:silent t) (:accept t) (:accept t))
  ((:move 12 12) (:arm :start ((:move 40 40) (:release 1))) (:press 1)))

(define-regression tracking.matches-a-model.release-in-a-dialog
  tracking.matches-a-model
  ((:accept t) (:accept t) (:accept t))
  ((:move 12 12) (:press 1) (:arm :motion ((:release 1) (:press 1))) (:move 40 40)
   (:release 1)))

(define-regression tracking.matches-a-model.closed-in-a-dialog
  tracking.matches-a-model
  ((:accept t) (:accept t) (:accept t))
  ((:move 12 12) (:press 1) (:arm :motion ((:close))) (:move 40 40)))

(define-regression tracking.matches-a-model.end-starts-another
  tracking.matches-a-model
  ((:accept t) (:accept t) (:accept t))
  ((:move 12 12) (:press 1) (:arm :end ((:grab 2))) (:grab 1) (:release 1)))

(define-regression tracking.matches-a-model.exit-from-the-end
  tracking.matches-a-model
  ((:accept t) (:accept t) (:accept t))
  ((:move 12 12) (:press 1) (:arm :end :throw) (:release 1) (:press 1) (:release 1)))

(define-regression gadgets.a-slider-tells-its-client.escape
  gadgets.a-slider-tells-its-client nil :horizontal nil
  ((:press-bar 0) (:move 100) (:escape)))

(define-regression scrolling.contents-that-change-do-not-move-the-view.back-to-the-end
  scrolling.contents-that-change-do-not-move-the-view 500 313 ((1 3) (0 -3)))

(define-regression gadgets.a-slider-tells-its-client.escape-to-another-value
  gadgets.a-slider-tells-its-client 5/2 :horizontal nil
  ((:set 6) (:resize 134) (:press 56) (:set 5) (:escape)))

(define-regression gadgets.a-slider-tells-its-client.set-twice-while-dragging
  gadgets.a-slider-tells-its-client 1 :vertical nil
  ((:press 124) (:set 0) (:set 3) (:escape)))

(define-regression gadgets.a-slider-tells-its-client.set-twice-with-steps
  gadgets.a-slider-tells-its-client 5/2 :horizontal nil
  ((:resize 82) (:set 1) (:press 45) (:set 0) (:set 5) (:escape)))

(define-regression gadgets.a-slider-tells-its-client.after-a-disabled-drag
  gadgets.a-slider-tells-its-client nil :horizontal nil
  ((:press 41) (:enable nil) (:escape) (:enable t) (:press-bar 0) (:escape)))

(define-regression wrapping.nothing-is-cut.two-boxes wrapping.nothing-is-cut
  (:vbox ((:border 0 (:vbox ((:puddle 2 2)))))) 1)

(define-regression wrapping.missing-method-is-an-error.alone
  wrapping.missing-method-is-an-error nil ((:puddle 0 0)) nil)

;;; The hbrick does not care about the horizontal sprawl of the row, but its
;;; height changes when the puddles divide the width in another way.
(define-regression wrapping.layout-does-not-depend-on-history.row-in-hbrick
  wrapping.layout-does-not-depend-on-history
  (:hbrick 100 (:hbox ((:puddle 1000 50) (:puddle 1000 50))))
  ((:width 100) (:change 0 1000 10)) 100)

(define-regression sprawl.nothing-is-smaller-than-it-can-be.text-beside-a-button
  sprawl.nothing-is-smaller-than-it-can-be ((:sprawl 80 0 nil) (:sprawl 32 0 0)))

;;; A view that has never been shown has nothing at its top that could stay there.
(define-regression wrapping.layout-does-not-depend-on-history.first-layout
  wrapping.layout-does-not-depend-on-history
  (:vbox ((:border 0 (:puddle 2 0)) (:vbox ((:vbox ((:puddle 119 0))))))) ((:scroll 1)) 2)

(define-regression wrapping.nothing-is-cut.in-a-column wrapping.nothing-is-cut
  (:edge-column 0 (:puddle 8000 50)) 150)

(define-regression wrapping.nothing-is-cut.beside-a-button wrapping.nothing-is-cut
  (:hbox ((:puddle 8000 50) (:rigid 50 32))) 150)

(define-regression paragraph.lines-equal-those-of-a-naive-breaker.wide-word
  paragraph.lines-equal-those-of-a-naive-breaker
  ((:text "a WWWWWWWWWWWWWWWW b" 0 0)) 60)

(define-regression paragraph.lines-equal-those-of-a-naive-breaker.word-of-two-styles
  paragraph.lines-equal-those-of-a-naive-breaker
  ((:text "aaaa bb" 0 0) (:text "bb cc" 1 0)) 45)

(define-regression paragraph.height-does-not-depend-on-history.one-pixel
  paragraph.height-does-not-depend-on-history
  ((:text "aaaa bbbb aaaa" 0 0)) (90 60 59 58 57 56 40 30 100))

(define-regression paragraph.height-does-not-depend-on-history.append
  paragraph.height-does-not-depend-on-history
  ((:text "aaaa" 0 0)) (100 (:text " bbbb aaaa bbbb aaaa" 0 0)))

(define-regression paragraph.pixels-match-the-reference.two-heights
  paragraph.pixels-match-the-reference
  ((:text "aaaa " 0 0) (:zone 20 40) (:text " fj~%x bbbb bbbb" 1 1)) 80 :right)

(define-regression paragraph.words-move-when-a-zone-changes.paragraph
  paragraph.words-move-when-a-zone-changes
  :paragraph ((:zone 7 0) (:text "WWW" 0 0)) 100 8 ((0 30 0)))

(define-regression paragraph.words-move-when-a-zone-changes.line
  paragraph.words-move-when-a-zone-changes
  :line ((:text "aa" 2 0) (:zone 0 19)) 20 10 ((0 0 0)))

(define-regression paragraph.characters-are-found.second-line
  paragraph.characters-are-found ((:text "aaaa bbbb" 0 0)) 40 :center 6)

(define-regression transcript.a-limit-keeps-the-last-lines.zones
  transcript.a-limit-keeps-the-last-lines
  ((:zone 5 5) (:terpri) (:string "a") (:block 5 6) (:margins 1 2 ((:block 5 7)))
   (:terpri) (:string "b")) 2)

(define-regression text-streams.a-line-can-be-deleted-under-the-pointer.pressed
  text-streams.a-line-can-be-deleted-under-the-pointer 2 3 t 0)

(define-regression limits.one-line-costs-the-same-in-a-long-transcript.append
  limits.one-line-costs-the-same-in-a-long-transcript :append)

(define-regression graphs.merged-objects-have-one-node-each.diamond
  graphs.merged-objects-have-one-node-each
  ((0 1) (1 2) (0 2)) ((5 5) (6 6) (7 7) (5 5) (5 5) (5 5)) (0) :horizontal nil 10)

(define-regression graphs.merged-objects-have-one-node-each.cycle
  graphs.merged-objects-have-one-node-each
  ((0 1) (1 2) (2 0) (2 2)) ((5 5) (6 6) (7 7) (5 5) (5 5) (5 5)) (0 1) :vertical 2 10)

(define-regression graphs.a-tree-is-where-a-reference-puts-it.large-parent
  graphs.a-tree-is-where-a-reference-puts-it
  ((0 1) (0 2) (1 0)) ((9 20) (6 3) (7 4) (5 5) (5 5) (5 5)) (0 3) :horizontal 10 2 3)

(define-regression graphs.a-tree-is-where-a-reference-puts-it.no-roots
  graphs.a-tree-is-where-a-reference-puts-it
  () ((0 0) (0 0) (0 0) (0 0) (0 0) (0 0)) () :horizontal 1 0 0)

(define-regression graphs.a-tree-is-where-a-reference-puts-it.no-width
  graphs.a-tree-is-where-a-reference-puts-it
  () ((0 0) (0 0) (0 0) (0 0) (0 0) (0 0)) (0 0) :horizontal 0 1 0)

(define-regression graphs.a-tree-is-where-a-reference-puts-it.child-twice
  graphs.a-tree-is-where-a-reference-puts-it
  ((2 5) (5 0) (5 0)) ((3 4) (0 0) (5 5) (0 0) (0 0) (6 7)) (2) :horizontal 10 2 2)

(define-regression graphs.merged-objects-have-one-node-each.found-twice-in-a-cycle
  graphs.merged-objects-have-one-node-each
  ((5 3) (2 5) (3 3) (4 5)) ((2 12) (10 6) (14 4) (6 5) (29 5) (6 4)) (4 0 0) :vertical nil 10)

(define-regression graphs.no-edge-touches-another-node.generation-between
  graphs.no-edge-touches-another-node
  ((0 1) (1 2) (0 2)) ((5 5) (6 6) (7 7) (5 5) (5 5) (5 5)) (0) :horizontal t 1 8)

(define-regression graphs.no-edge-touches-another-node.cycles
  graphs.no-edge-touches-another-node
  ((0 1) (1 2) (2 0) (1 1) (2 1) (0 3)) ((5 5) (6 6) (7 7) (20 5) (5 5) (5 5)) (0)
  :vertical t 2 8)

(define-regression graphs.no-edge-touches-another-node.wide-neighbor
  graphs.no-edge-touches-another-node
  ((0 3) (2 3)) ((5 5) (30 20) (2 2) (5 5) (5 5) (5 5)) (0 1 2) :horizontal t 1 1)

(define-regression graphs.lines-join-only-at-a-common-node.several-back
  graphs.lines-join-only-at-a-common-node
  ((0 1) (0 2) (1 3) (1 4) (2 5) (3 0) (4 0) (4 1) (5 2))
  ((20 9) (20 9) (20 9) (20 9) (20 9) (20 9)) (0) :horizontal 1 32)

(define-regression graphs.pixels-are-lines-and-nodes.arrowheads
  graphs.pixels-are-lines-and-nodes
  ((0 1) (1 0) (1 1) (0 2)) ((9 20) (9 20) (9 20) (9 20) (9 20) (9 20)) :vertical 2 1 32
  (10 30))

(define-regression graphs.a-line-with-nothing-beside-it-is-straight.even-height
  graphs.a-line-with-nothing-beside-it-is-straight
  ((5 5) (5 5) (5 20) (5 5) (5 5) (5 5)) 1)

(define-regression graphs.places-are-as-many-as-generations-that-are-skipped.two
  graphs.places-are-as-many-as-generations-that-are-skipped
  ((0 1) (1 2) (2 3) (0 3)) (0))

(define-regression graphs.places-are-as-many-as-generations-that-are-skipped.not-reached
  graphs.places-are-as-many-as-generations-that-are-skipped ((0 0)) ())

(define-regression graphs.pixels-are-lines-and-nodes.thick-line
  graphs.pixels-are-lines-and-nodes
  ((0 2)) ((0 0) (0 0) (10 0) (0 0) (0 0) (0 0)) :vertical 3 3/2 32 ())

(define-regression graphs.pixels-are-lines-and-nodes.line-at-the-edge
  graphs.pixels-are-lines-and-nodes
  ((1 2)) ((0 0) (0 0) (0 0) (0 0) (0 0) (0 0)) :horizontal 1 1 32 ())

(define-regression graphs.pixels-are-lines-and-nodes.scrolled
  graphs.pixels-are-lines-and-nodes
  ((0 2) (0 3) (0 4) (0 5) (1 5)) ((9 20) (6 20) (7 20) (5 20) (5 20) (5 20))
  :horizontal 1 1 32 (20 60))

(define-regression graphs.merged-objects-have-one-node-each.no-space
  graphs.merged-objects-have-one-node-each
  ((0 1) (0 2)) ((19 9) (19 9) (19 9) (5 5) (5 5) (5 5)) (0) :horizontal nil 0)

(define-regression graphs.pixels-are-lines-and-nodes.no-space
  graphs.pixels-are-lines-and-nodes
  ((0 2) (0 3)) ((2 10) (2 10) (2 10) (2 10) (0 0) (0 0)) :horizontal 1 1 0 ())

(define-regression graphs.arrowheads-have-room.low-node
  graphs.arrowheads-have-room
  ((0 0)) ((20 2) (20 2) (0 0) (0 0) (0 0) (0 0)) :horizontal 1 32 0)

(define-regression graphs.arrowheads-have-room.thick-line
  graphs.arrowheads-have-room
  ((0 0) (1 0)) ((15 30) (15 30) (0 0) (0 0) (0 0) (0 0)) :vertical 3 32 8)

(define-regression wrapping.a-uniform-flow-has-columns.two-rows
  wrapping.a-uniform-flow-has-columns ((20 10) (5 5) (10 10)) 45 5 3 :top)

(define-regression wrapping.flow-is-where-a-reference-puts-it.space-does-not-fit
  wrapping.flow-is-where-a-reference-puts-it
  ((20 10) (20 5) (20 10)) 42 5 3 :bottom)

(define-regression follow.resizing-keeps-the-first-line.back-and-forth
  follow.resizing-keeps-the-first-line
  ("a" "of the paragraph of the width the sprawl of the paragraph of the width of the sprawl"
   "the paragraph of the width of the sprawl of the paragraph" "a" "a" "a" "a" "a")
  35 (290 40 100 45))

;;; The center of a pixel is on an edge, in a gap that has no area.
(define-regression path.containment-agrees-with-the-pixels.gap
  path.containment-agrees-with-the-pixels
  ((:line 0 0) (:arc 2 14 10 0 -3 3) (:curve 0 0 0 0 0 18)) :nonzero)

(define-regression syntax.quotes-make-a-string.boolean
  syntax.quotes-make-a-string boolean nil "yes")

(define-regression syntax.quotes-make-a-string.null
  syntax.quotes-make-a-string null nil "none")

(define-regression buffers.last-pixels-win.still-read
  buffers.last-pixels-win
  ((:present 0 0) (:frame) (:present 0 0) (:frame) (:present 0 0)))

;;; A window of 4 by 3 pixels, and 5 pixels in each step.
(define-regression buffers.last-pixels-win.half-prepared
  buffers.last-pixels-win
  ((:present 0 0) (:frame) (:present 0 0) (:prepare 3) (:frame) (:prepare 5)
   (:change 0 0 1 1) (:frame) (:prepare 1) (:change 3 2 1 1) (:frame)))

(define-regression buffers.last-pixels-win.changed-while-preparing
  buffers.last-pixels-win
  ((:present 0 0) (:prepare 9) (:change 0 0 1 1) (:frame) (:prepare 1)
   (:change 3 0 1 1) (:frame) (:prepare 1) (:change 0 2 1 1) (:frame) (:prepare 2)
   (:change 2 1 1 1) (:release 1) (:frame) (:prepare 1) (:change 1 1 1 1) (:frame)))

(define-regression buffers.last-pixels-win.hidden-while-allocating
  buffers.last-pixels-win
  ((:present 0 0) (:prepare 2) (:hide) (:notice) (:prepare 2) (:show) (:prepare 1)
   (:resize 6 6)))

(define-regression buffers.a-change-of-a-prepared-window-is-cheap.two-are-kept
  buffers.a-change-of-a-prepared-window-is-cheap
  () ((0 0 1 1 t) (3 2 1 1 t) (1 1 1 1 nil)))

;;; Two steps for the memory, and one each to open, to seal, and to map the file, for
;;; the pool, the buffer, and the listener.
(define-regression buffers.failed-allocations-leave-nothing.no-file
  buffers.failed-allocations-leave-nothing
  2 2 0)

(define-regression buffers.failed-allocations-leave-nothing.half-of-the-memory
  buffers.failed-allocations-leave-nothing
  2 2 2)

(define-regression buffers.failed-allocations-leave-nothing.not-sealed
  buffers.failed-allocations-leave-nothing
  2 2 3)

(define-regression buffers.failed-allocations-leave-nothing.not-mapped
  buffers.failed-allocations-leave-nothing
  2 2 4)

(define-regression buffers.failed-allocations-leave-nothing.no-pool
  buffers.failed-allocations-leave-nothing
  2 2 5)

(define-regression buffers.failed-allocations-leave-nothing.no-buffer
  buffers.failed-allocations-leave-nothing
  2 2 6)

(define-regression buffers.failed-allocations-leave-nothing.no-listener
  buffers.failed-allocations-leave-nothing
  2 2 7)

(define-regression buffers.failed-allocations-leave-nothing.nothing-fails
  buffers.failed-allocations-leave-nothing
  2 2 8)

(define-regression buffers.last-pixels-win.no-frame-yet
  buffers.last-pixels-win
  ((:present 0 0) (:present 0 0)))

(define-regression buffers.last-pixels-win.hidden-before-the-frame
  buffers.last-pixels-win
  ((:present 0 0) (:hide) (:present 0 0)))

(define-regression buffers.last-pixels-win.shown-again-at-once
  buffers.last-pixels-win
  ((:present 0 0) (:frame) (:hide) (:show) (:release 0) (:notice)))

(define-regression buffers.last-pixels-win.many-sizes
  buffers.last-pixels-win
  ((:present 0 0)
   (:resize 1 1) (:present 0 0) (:release 0) (:frame) (:release 0)
   (:resize 2 2) (:present 0 0) (:release 0) (:frame) (:release 0)
   (:resize 3 3) (:present 0 0) (:release 0) (:frame) (:release 0)
   (:resize 4 4) (:present 0 0) (:release 0) (:frame) (:release 0)
   (:resize 5 5) (:present 0 0) (:release 0) (:frame) (:release 0)
   (:resize 6 6) (:present 0 0) (:release 0) (:frame) (:release 0)))

(define-regression buffers.last-pixels-win.larger-window
  buffers.last-pixels-win
  ((:present 0 0) (:frame) (:resize 7 8)))

(define-regression buffers.last-pixels-win.released-at-once
  buffers.last-pixels-win
  ((:present 0 0) (:release 0) (:present 0 0)))

(define-regression buffers.last-pixels-win.buffer-is-two-frames-old
  buffers.last-pixels-win
  ((:present 0 0) (:frame) (:change 0 0 1 1) (:release 1) (:frame) (:change 3 2 1 1)
   (:frame)))

(define-regression buffers.last-pixels-win.changed-while-hidden
  buffers.last-pixels-win
  ((:present 0 0) (:frame) (:hide) (:change 0 0 1 1)))

(define-regression buffers.last-pixels-win.larger-before-the-frame
  buffers.last-pixels-win
  ((:present 0 0) (:resize 7 8)))

(define-regression sdl.screen-shows-the-last-pixels.smaller-as-soon-as-shown
  sdl.screen-shows-the-last-pixels
  ((:hide) (:show) (:resize 80 60)))

(define-regression pdf.paragraphs-have-the-lines-of-the-screen.several-pages
  pdf.paragraphs-have-the-lines-of-the-screen
  ("Wave" "in" "fjord" "Tavern" "50%" "(a)" "Wave" "λx" "<<end>>" "1,234.5" "Wave" "in"
   "fjord" "äöü" "Tavern" "in" "50%" "Wave" "fjord" "(a)" "Tavern" "in" "Wave")
  14 :center 130 50)

(define-regression pdf.mixed-text-looks-the-same.small-dot
  pdf.mixed-text-looks-the-same "̣" 15)

;;; The marks are a dot below twice, and an acute accent with a circumflex.
(define-regression pdf.mixed-text-looks-the-same.dot-twice
  pdf.mixed-text-looks-the-same "̣̣" 8)

(define-regression pdf.mixed-text-looks-the-same.overlapping-accents
  pdf.mixed-text-looks-the-same "́̂" 10)

(define-regression pdf.pages-are-as-high-as-their-paragraphs.two-words
  pdf.pages-are-as-high-as-their-paragraphs ("Wave" "Wave") 6 130)

(define-regression pdf.words-are-measured-with-the-fonts-of-the-port.there-and-back
  pdf.words-are-measured-with-the-fonts-of-the-port ((:text "aaaa bbbb WAVo" 0 0)) 60
  (nil t nil t))

(define-regression scrolling.contents-have-the-height-for-their-width.narrow
  scrolling.contents-have-the-height-for-their-width
  :vbox ((:puddle 3000 90) (:rigid 20 30)) nil ((200 80 3000 t) (60 80 3000 nil)))

(define-regression pdf.gadgets-can-be-printed.list-box
  pdf.gadgets-can-be-printed :list-box 200 150)

;;; The line is one pixel higher than the page.
(define-regression pdf.paragraphs-have-the-lines-of-the-screen.line-higher-than-a-page
  pdf.paragraphs-have-the-lines-of-the-screen ("Wave") 19 :left 130 30)

(define-regression pdf.text-can-be-extracted.line-higher-than-a-page
  pdf.text-can-be-extracted (("Wave") ("in" "fjord")) 20 40)

(define-regression pdf.lines-of-text-are-not-divided.each-kind
  pdf.lines-of-text-are-not-divided
  ((:text ("Wave") 19) (:line ("fjord") 19) (:paragraph ("Wave" "Tavern" "fjord") 19)) 7 25)

;;; The ink of the W and of the b sticks out beyond the zone after it.
(define-regression paragraph.pixels-match-the-reference.ink-over-a-zone
  paragraph.pixels-match-the-reference ((:text "b" 1 0) (:zone 0 0)) 70 :right)

(define-regression paragraph.lines-equal-those-of-a-naive-breaker.rest-of-a-word-fits
  paragraph.lines-equal-those-of-a-naive-breaker ((:text "aaAW" 1 0) (:zone 0 0)) 43)

(define-regression paragraph.height-does-not-depend-on-history.rest-of-a-word-fits
  paragraph.height-does-not-depend-on-history ((:text "aaAW" 1 0) (:zone 0 0))
  (42 43 44 45 44 42))

(define-regression paragraph.height-does-not-depend-on-history.ink-inside-a-line
  paragraph.height-does-not-depend-on-history
  ((:text "AW" 1 0) (:zone 0 0) (:text "WWa" 1 0)) (47 46 45 44 43 42))

(define-regression scaled.pixels-belong-to-the-zone-at-their-center.neighbours
  scaled.pixels-belong-to-the-zone-at-their-center
  (:scaled 5/4 (:bboard ((0 0 (:brick 2 9 (:opaque 1))) (2 0 (:brick 1 9 (:opaque 2)))
                         (3 0 (:brick 3 9 (:opaque 3))))))
  12 12)

(define-regression scaled.pixels-belong-to-the-zone-at-their-center.nested
  scaled.pixels-belong-to-the-zone-at-their-center
  (:scaled 3/2 (:bboard ((1 1 (:scaled 7/3 (:hbox ((:brick 1 2 (:opaque 1))
                                                   (:brick 1 2 (:opaque 2)))))))))
  12 12)

(define-regression scaled.pointer-is-in-the-zone-that-shows-it.neighbours
  scaled.pointer-is-in-the-zone-that-shows-it
  (:scaled 5/4 (:bboard ((0 0 (:brick 2 9 (:area 1 :none :all (:opaque 1))))
                         (2 0 (:brick 2 9 (:area 2 :none :all (:opaque 2)))))))
  ((1 1) (2 1) (3 1) (4 1) (5 1)))

(define-regression scaled.pointer-is-in-the-zone-that-shows-it.half
  scaled.pointer-is-in-the-zone-that-shows-it
  (:scaled 2 (:bboard ((1 1 (:brick 3 3 (:area 1 :none :all (:opaque 1)))))))
  ((1 1) (2 2) (3 3) (7 7) (8 8)))

(define-regression scaled.exact-places-decide-what-is-inside.pin-1
  scaled.exact-places-decide-what-is-inside 5/4 1 1)

(define-regression scaled.attached-zones-are-measured-again.pin-1
  scaled.attached-zones-are-measured-again 1 2 nil "a" 0)

(define-regression scaled.attached-zones-are-measured-again.pin-2
  scaled.attached-zones-are-measured-again 2 5/4 t "ag" 1)

(define-regression scaled.modified-factors-are-shown.pin-1
  scaled.modified-factors-are-shown ((0 2) (1 5/4) (0 1)))

(define-regression scaled.text-is-sharp-and-not-clipped.pin-1
  scaled.text-is-sharp-and-not-clipped 0 "ag" 2)

(define-regression scaled.text-is-sharp-and-not-clipped.descender
  scaled.text-is-sharp-and-not-clipped 2 "j" 1/2)

(define-regression scaled.straight-strokes-have-the-edges-times-the-factor.pin-1
  scaled.straight-strokes-have-the-edges-times-the-factor 2 1 0 10 5 t)

(define-regression scaled.fine-hatches-average-to-coarse-ones.pin-1
  scaled.fine-hatches-average-to-coarse-ones :rising 6 1 2 1 0 0)

(define-regression scaled.natural-sizes-are-kept.pin-1
  scaled.natural-sizes-are-kept 5/4 39 13)

(define-regression scaled.short-bars-do-not-disappear.pin-1
  scaled.short-bars-do-not-disappear 5/4)

(define-regression scaled.lines-are-divided-where-they-are-at-scale-one.pin-1
  scaled.lines-are-divided-where-they-are-at-scale-one
  ((:text "Tyg abfj WAVo i iabf Tyg jjj" 1 0)) 70 2)

(define-regression scaled.lines-are-divided-where-they-are-at-scale-one.kerning
  scaled.lines-are-divided-where-they-are-at-scale-one
  ((:text "..A.Tba" 1 0)) 82 5/4)

(define-regression scaled.lines-that-fit-still-fit.pin-1
  scaled.lines-that-fit-still-fit ((:text "Tyg abfj WAVo i iabf Tyg jjj" 1 0)) 70 2)

(define-regression scaled.lines-that-fit-still-fit.closed-up
  scaled.lines-that-fit-still-fit
  ((:text "AaV.V" 2 0) (:text ".jAWTo" 1 0)) 143 5/4)

(define-regression scaled.fine-hatches-average-to-coarse-ones.pin-2
  scaled.fine-hatches-average-to-coarse-ones :horizontal 2 1 2 4/5 0 0)

(define-regression scaled.windows-can-have-a-scale.pin-1
  scaled.windows-can-have-a-scale
  (:brick 9 9 (:area 1 :none :all (:opaque 1))) 1 ((2 30 30 5 5) (5/4 30 30 11 11)))

(define-regression pdf.the-scale-of-the-window-is-not-printed.pin-1
  pdf.the-scale-of-the-window-is-not-printed 5/4)

(define-regression pdf.scaled-zones-have-the-scale-of-a-document.pin-1
  pdf.scaled-zones-have-the-scale-of-a-document 3/2)

(define-regression update.shows-what-a-new-window-shows.tree-loses-a-zone
  update.shows-what-a-new-window-shows
  (:hbox 0 nil (:hbox 0 nil (:vtree 0 nil (:figure 0 nil)))) ((:remove 3 0)) 120)

;;; Two new rows without a key are not both the same old one.
(define-regression update.shows-what-a-new-window-shows.rows-with-and-without-keys
  update.shows-what-a-new-window-shows
  (:hbox 0 nil (:table 2 nil (:hbox 0 nil) (:hbox 0 nil) (:wrap 0 0 (:opaque 0 nil))))
  ((:permute 1 2)) 120)

;;; The zone of a row has the same key as the cells of the row.
(define-regression update.any-two-hierarchies.table-with-keys
  update.any-two-hierarchies
  ((:wrap 0 nil) (:hbox 0 nil (:table 2 nil (:opaque 0 0))) (:table 3 nil (:opaque 1 0))))

(define-regression update.each-kind-can-change.text update.each-kind-can-change
  :text (0 1 2 2 5))

(define-regression update.each-kind-can-change.list-box update.each-kind-can-change
  :list-box (0 5 1 4))

(define-regression update.state-stays-with-its-item.rows-go-and-come
  update.state-stays-with-its-item :vbox nil
  ((:note 2 5) (:scroll 2 40) (:focus 2) (:show (3 2 0) 1) (:show (5 2) 1) (:click 2)))

(define-regression update.state-stays-with-its-item.rows-of-a-table
  update.state-stays-with-its-item :table nil
  ((:note 3 5) (:show (3 1) 3) (:show (1 3) 3)))

(define-regression update.state-stays-with-its-item.cells-without-keys
  update.state-stays-with-its-item :rows-with-keys nil
  ((:note 3 5) (:show (3 1) 3) (:show (1 3) 3)))

(define-regression update.state-stays-with-its-item.memo-zones
  update.state-stays-with-its-item :vtree t
  ((:note 3 5) (:show (3 1 0) 0) (:show (1 3) 0) (:show (3 1) 4)))

(define-regression update.an-error-changes-nothing.duplicate-key
  update.an-error-changes-nothing (:text 1 nil) (:text 2 nil) :duplicate-key)

(define-regression update.an-error-changes-nothing.inside-a-memo-zone
  update.an-error-changes-nothing (:text 1 nil) (:text 2 nil) :memo)

(define-regression update.memo-zones-are-like-new-ones.inner-value
  update.memo-zones-are-like-new-ones
  (((0 1 (0 1) (1 2))) ((0 1 (0 1) (1 3))) ((1 1 (0 1)) (0 1 (1 3) (0 1)))))

(define-regression update.a-captured-zone-is-left-alone.dragged-twice
  update.a-captured-zone-is-left-alone ((90 1) (120 2)) 3 nil)

(define-regression update.a-captured-zone-is-left-alone.removed
  update.a-captured-zone-is-left-alone ((90 1)) 3 t)

(define-regression update.missing-keys-are-reported-once.two-zones
  update.missing-keys-are-reported-once (0 1) nil 0 (1 1))

(define-regression update.highlights-follow-the-pointer.button
  update.highlights-follow-the-pointer (:button 0 nil) 80 60 ((:variant 0 1)))

;;; The rows above the view, some of which are removed, have not been laid out.
(define-regression update.a-locked-view-does-not-move.rows-removed-twice
  update.a-locked-view-does-not-move
  ((:add 1) (:remove 1) (:scroll 105) (:remove 1) (:remove 1)))

(define-regression update.kept-zones-stay-themselves.in-a-new-box
  update.kept-zones-stay-themselves ((:vbox 0 (0 1)) (:hbox 0 (1 0)) (:nothing 0 nil) (:vbox 0 (0))))

;;; The image is below the window, and the words next to it move.
(define-regression update.shows-what-a-new-window-shows.words-beside-a-hidden-zone
  update.shows-what-a-new-window-shows
  (:paragraph 2 nil (:radio-box 1 nil) (:vsponge 0 nil (:hbox 0 nil (:image 0 nil))))
  ((:become 3 (:opaque 0 nil))) 120)

(define-regression update.shows-what-a-new-window-shows.figure-in-a-scroll-zone
  update.shows-what-a-new-window-shows
  (:hbox 0 nil (:hbox 0 nil) (:opaque 0 nil))
  ((:insert 7 0 (:grid 0 nil (:opaque 0 nil) (:image 0 nil) (:opaque 0 nil) (:opaque 0 nil)))
   (:insert 10 0 (:scroll 0 nil (:figure 3 nil))) (:insert 2 1 (:hbox 0 nil)))
  120)

(define-regression update.shows-what-a-new-window-shows.keyless-follow-scrolls-swap
  update.shows-what-a-new-window-shows
  (:vbox 0 nil (:follow-scroll 0 nil (:text 1 nil)) (:follow-scroll 0 nil (:text 2 nil)))
  ((:permute 0 1)) 120)

(define-regression update.a-failed-update-can-be-repeated.memo-zone-inside
  update.a-failed-update-can-be-repeated :memo :vbox 0 1)

(define-regression update.a-failed-update-can-be-repeated.memo-zone-in-two-places
  update.a-failed-update-can-be-repeated :memo-twice :vbox 0 1)

(define-regression update.a-failed-update-can-be-repeated.duplicate-key-inside
  update.a-failed-update-can-be-repeated :duplicate-key :vbox 1 1)

(define-regression update.scaled-zones-look-like-new-ones.larger
  update.scaled-zones-look-like-new-ones
  (:border 2 nil (:text 1 nil)) ((1 (:nothing 0)) (4 (:nothing 0))) nil)

(define-regression update.scaled-zones-look-like-new-ones.memo-zone
  update.scaled-zones-look-like-new-ones
  (:border 2 nil (:text 1 nil)) ((1 (:nothing 0)) (3 (:variant 1 2))) t)

(define-regression update.scaled-zones-look-like-new-ones.siblings-move
  update.scaled-zones-look-like-new-ones
  (:hbox 0 nil (:text 1 nil) (:raise 0 nil) (:text 2 nil))
  ((1 (:nothing 0)) (1 (:permute 0 1))) nil)

(define-regression update.another-factor-keeps-the-state.pin-1
  update.another-factor-keeps-the-state (1 3 0) 40 5 2 nil)

(define-regression update.another-factor-keeps-the-state.memo-zone
  update.another-factor-keeps-the-state (1 4) 40 5 1 t)

(define-regression update.a-drag-goes-on-inside-a-scaled-zone.pin-1
  update.a-drag-goes-on-inside-a-scaled-zone ((90 4 1) (120 1 2)) 1 3)

(define-regression scaled.thin-lines-do-not-vanish.box
  scaled.thin-lines-do-not-vanish 1/2 (7 7 8 9) 0 t :box)

(define-regression scaled.thin-lines-do-not-vanish.table
  scaled.thin-lines-do-not-vanish 3/4 (7 8 7 9) 1 nil :table)

(define-regression scaled.frames-have-four-sides.outline
  scaled.frames-have-four-sides 1/2 1 1 20 21 :outline)

(define-regression scaled.frames-have-four-sides.mark
  scaled.frames-have-four-sides 1/2 1 0 13 13 :mark)

(define-regression scaled.thin-lines-stay-in-their-view.pin-1
  scaled.thin-lines-stay-in-their-view 1/2 7 0)

(define-regression scaled.thin-lines-stay-in-their-view.pin-2
  scaled.thin-lines-stay-in-their-view 1/2 8 0)

(define-regression pixels.show-what-the-zone-shows-on-any-color.scrolled
  pixels.show-what-the-zone-shows-on-any-color
  (:pile ((:scroll 1 0 (:brick 2 1 (:image 2 1 1 0))))) 1 1 0)

;;; The compositor is gone before the first window asks it for shared memory.
(define-regression connection.loss-while-opening-is-survived.at-once
  connection.loss-while-opening-is-survived 0)

(define-regression connection.loss-while-opening-is-survived.soon
  connection.loss-while-opening-is-survived 3)

(define-regression figures.zones-are-not-larger-than-the-ink.part-without-area
  figures.zones-are-not-larger-than-the-ink
  (:polygon ((44 0) (44 13) (44 1) (0 0))) (1 nil 0 :miter :butt) t)

(define-regression windows.agree-with-model.retitle
  windows.agree-with-model
  ((:open t "a") (:title 0 "") (:title 1 "Main") (:icon 1 2) (:icon 1 0)))

(define-regression application.a-window-has-one-owner.same-port
  application.a-window-has-one-owner t)

(define-regression application.a-window-has-one-owner.twice
  application.a-window-has-one-owner nil)

(define-regression application.a-close-is-for-one-opening.reopened
  application.a-close-is-for-one-opening t)

(define-regression application.a-close-is-for-one-opening.still-open
  application.a-close-is-for-one-opening nil)

(define-regression windows.agree-with-model.close-while-asking
  windows.agree-with-model
  ((:open nil "") (:ask) (:request 1) (:late-input 0) (:answer) (:reopen 0) (:close 1)))

(define-regression windows.agree-with-model.refuse
  windows.agree-with-model
  ((:open t "a") (:refuse 1) (:request 1) (:refuse 0) (:ask) (:request 0) (:answer)))

(define-regression windows.come-back-if-the-application-refuses.pin-1
  windows.come-back-if-the-application-refuses t "a")

(define-regression gadgets.a-slider-tells-its-client.disabled-while-dragging
  gadgets.a-slider-tells-its-client nil :horizontal nil
  ((:press 100) (:enable nil) (:release)))

(define-regression gadgets.the-focus-goes-to-active-gadgets.disabled
  gadgets.the-focus-goes-to-active-gadgets (:toggle :button :slider)
  ((:enable 0 nil) (:focus 0) (:click 0) (:tab) (:tab)))

(define-regression gadgets.the-focus-goes-to-active-gadgets.keys
  gadgets.the-focus-goes-to-active-gadgets (:button)
  ((:tab) (:key :return nil) (:key :space nil) (:key :space t)))

(define-regression gadgets.buttons-are-dimmed-and-dead-when-inactive.lit-after-a-click
  gadgets.buttons-are-dimmed-and-dead-when-inactive clim3-gadgets:butcon t
  ((:click) (:requests (clim3:command)) (:commands (first-command))))

(define-regression edit.undo-and-redo-match-the-model.a-word
  edit.undo-and-redo-match-the-model ""
  ((:type 0) (:type 1) (:type 3) (:type 0) (:undo 1) (:undo 1) (:redo 2)))

(define-regression edit.undo-and-redo-match-the-model.modified-after-undo
  edit.undo-and-redo-match-the-model "a"
  (:delete-backward-char (:undo 1) :newline (:redo 1)))

(define-regression edit.history-keeps-what-was-inserted.longer-input
  edit.history-keeps-what-was-inserted "" nil t)

(define-regression edit.history-keeps-what-was-inserted.fragment
  edit.history-keeps-what-was-inserted "bc" t nil)

(define-regression edit.a-refused-kill-leaves-the-ring-alone.expression
  edit.a-refused-kill-leaves-the-ring-alone :kill-expression "b")

(define-regression edit.commands-do-not-modify-a-read-only-buffer.undo
  edit.commands-do-not-modify-a-read-only-buffer "a" (:newline) ((:undo 1)))

(define-regression fields.match-the-model.motion
  fields.match-the-model "" ((:type 0 :key) (:command :backward-char nil 0)))

(define-regression fields.match-the-model.long-text
  fields.match-the-model "aB. aB. aB. aB. aB. aB. " ((:command :end-of-line nil 0)))

(define-regression fields.match-the-model.replaced-selection
  fields.match-the-model "aB" ((:command :select-all nil 0) (:type 0 :text)))

(define-regression fields.match-the-model.pasted-lines
  fields.match-the-model "" ((:paste #.(format nil "a~%~%B~%"))))

(define-regression fields.keep-a-hidden-text-secret.killed-line
  fields.keep-a-hidden-text-secret "a"
  ((:command :beginning-of-line nil 0) (:command :kill-line nil 0)))

(define-regression fields.undo-everything.corrected
  fields.undo-everything "" t ((:type 0 :text)))

(define-regression fields.the-caret-blinks-when-typing-is-possible.no-keyboard
  fields.the-caret-blinks-when-typing-is-possible ((:focus t) (:pass 60)))

(define-regression fields.scroll-while-the-pointer-is-outside.released
  fields.scroll-while-the-pointer-is-outside 5 10 5 t 2)

;; There is nothing between the two marks.
(define-regression fields.show-what-is-wrong.empty-range
  fields.show-what-is-wrong "" 0 0 0 "a")

(define-regression focus.the-port-knows-who-wants-text.read-only
  focus.the-port-knows-who-wants-text (:read-only) ((0 "a")))

(define-regression fields.match-the-model.nothing-to-paste
  fields.match-the-model "a" ((:command :select-all nil 0) (:paste "")))

(define-regression fields.match-the-model.only-newlines-to-paste
  fields.match-the-model "a"
  ((:command :select-all nil 0) (:paste #.(format nil "~%"))))

(define-regression fields.undo-everything.same-character
  fields.undo-everything "" nil
  ((:type 3 :key) (:command :set-mark nil 0) (:command :backward-char nil 0)
   (:type 3 :key)))

(define-regression fields.match-the-model.kills-around-return
  fields.match-the-model ""
  ((:type 0 :key) (:command :backward-char nil 0) (:type 0 :key)
   (:command :kill-word nil 0) (:return) (:command :backward-kill-line nil 0)))

(define-regression fields.match-the-model.equal-characters
  fields.match-the-model ""
  ((:type 1 :key) (:type 1 :key) (:command :set-mark nil 0)
   (:command :transpose-chars nil 0)))

(define-regression editors.match-the-model.composed-over-two-lines
  editors.match-the-model #.(format nil "~%")
  ((:paste "acaaaaaaa") (:command :next-line t) (:compose "aa" 2)))

(define-regression editors.match-the-model.all-lines-equal
  editors.match-the-model #.(format nil "~%") ((:command :newline nil)))

(define-regression editors.match-the-model.command-while-composing
  editors.match-the-model "a" ((:compose "bb" 1) (:command :end-of-line nil)))

(define-regression editors.selecting-lines-does-not-move-the-view.last-visible-line
  editors.selecting-lines-does-not-move-the-view 20 65)

(define-regression editors.match-the-model.new-lines
  editors.match-the-model #.(format nil "a~%b")
  ((:command :newline nil) (:command :newline nil) (:command :newline nil)
   (:command :newline nil) (:command :newline nil)))

(define-regression editors.match-the-model.goal-position
  editors.match-the-model #.(format nil "aBaB~%.~%aBaB")
  ((:command :end-of-line nil) (:command :next-line nil) (:command :next-line nil)))

(define-regression editors.match-the-model.growing-line
  editors.match-the-model "aaaaaaaaaa" ((:type 0) (:command :end-of-line nil)))

(define-regression editors.a-visible-caret-stays-visible.lower-window
  editors.a-visible-caret-stays-visible 20 1 ((:key (:end :control)) (:size 200 60)))

(define-regression editors.a-visible-caret-stays-visible.narrower-window
  editors.a-visible-caret-stays-visible 1 20 ((:key (:end)) (:size 100 120)))

(define-regression editors.a-visible-caret-stays-visible.larger-scale
  editors.a-visible-caret-stays-visible 20 1 ((:key (:end :control)) (:scale 2)))

(define-regression editors.a-visible-caret-stays-visible.scrolled-away
  editors.a-visible-caret-stays-visible 25 1 ((:wheel 0 8) (:size 200 60)))

(define-regression editors.a-visible-caret-stays-visible.key-before-the-layout
  editors.a-visible-caret-stays-visible 25 1 ((:wheel 0 8) (:scale-and-key 2 (:down))))

(define-regression fields.keep-their-state-during-updates.deaf-client
  fields.keep-their-state-during-updates nil :deaf 1 ((:type 0)))

(define-regression fields.keep-their-state-during-updates.corrected
  fields.keep-their-state-during-updates nil :corrects 1
  ((:type 0) (:type 0) (:undo) (:undo)))

(define-regression fields.keep-their-state-during-updates.composing
  fields.keep-their-state-during-updates t :listens 3/2
  ((:type 0) (:newline) (:compose "ab") (:compose "")))

(define-regression fields.work-inside-a-scaled-zone.empty-field
  fields.work-inside-a-scaled-zone "" 3/2 nil 0)

(define-regression displays.scale-is-found-in-spite-of-rounding.quotient-is-another-scale
  displays.scale-is-found-in-spite-of-rounding
  5/4 7 1)

(define-regression displays.each-pixel-can-be-pointed-at.points-are-not-pixels
  displays.each-pixel-can-be-pointed-at
  121/120 60 1)

(define-regression displays.windows-keep-their-natural-size.narrower-at-the-next-scale
  displays.windows-keep-their-natural-size
  1 "a" 1 (31/15 43/40) nil)

(define-regression displays.windows-keep-their-natural-size.chosen-size
  displays.windows-keep-their-natural-size
  0 "" 1 (121/120) (400 300))

(define-regression scaled.children-can-be-taken-away.by-an-update
  scaled.children-can-be-taken-away
  3 88 4488 :update)

(define-regression scaled.children-can-be-taken-away.by-the-client
  scaled.children-can-be-taken-away
  1/2 20 600 :child)

(define-regression scaled.rows-are-painted-again.asked-before-the-layout
  scaled.rows-are-painted-again
  :paragraph ((:text "a" 3 0)) 1 20 6 ((:window 5/4)) t)

(define-regression scaled.rows-are-painted-again.invisible-zone-gets-wider
  scaled.rows-are-painted-again
  :line ((:zone 7 2) (:text "aTi" 3 1)) 2 155 14 ((:zone 0 30 2)) nil)

(define-regression scaled.rows-are-painted-again.only-the-factor-changes
  scaled.rows-are-painted-again
  :line ((:text "aTi" 3 1) (:zone 7 2) (:text "y" 2 1)) 3/2 155 14 ((:factor 2) (:window 5/4)) nil)

(define-regression update.shows-what-a-new-window-shows.another-class-in-the-same-place
  update.shows-what-a-new-window-shows
  (:hbox 0 nil (:opaque 0 nil) (:opaque 0 nil) (:canvas 3 nil) (:canvas 3 nil) (:opaque 0 nil))
  ((:insert 0 0 (:hbox 0 nil))) 30)

(define-regression damage.single-rows-of-a-paragraph.letter-below-its-line
  damage.single-rows-of-a-paragraph (("j" 1 0 nil)) :left 0 ((2 1)))

(define-regression damage.single-rows-of-a-paragraph.another-width
  damage.single-rows-of-a-paragraph (("g" 0 0 nil)) :center 0 ((1 2) (11 1)))

(define-regression damage.single-rows-of-a-paragraph.another-width-at-the-same-scale
  damage.single-rows-of-a-paragraph (("g" 0 0 nil)) :right 0 ((60 1) (40 1)))

(define-regression limits.a-key-looks-only-at-the-adjacent-character.middle
  limits.a-key-looks-only-at-the-adjacent-character 100000 1)

(define-regression limits.motion-ignores-style-changes-but-not-newlines.closed
  limits.motion-ignores-style-changes-but-not-newlines t 2)

(define-regression limits.motion-uses-the-characters-of-a-flowing-value.changed
  limits.motion-uses-the-characters-of-a-flowing-value "abc" :flowing)

(define-regression limits.motion-uses-the-characters-of-a-flowing-value.fence
  limits.motion-uses-the-characters-of-a-flowing-value "x" :zone)

(define-regression limits.a-reordering-only-detaches-the-children-that-left.inline
  limits.a-reordering-only-detaches-the-children-that-left :paragraph 12)

(define-regression limits.a-reordering-only-detaches-the-children-that-left.backgrounds
  limits.a-reordering-only-detaches-the-children-that-left :table 12)

(define-regression limits.one-search-finds-a-whole-run-of-expressions.backwards
  limits.one-search-finds-a-whole-run-of-expressions 100 t)

(define-regression limits.changing-case-replaces-a-region-once.long-word
  limits.changing-case-replaces-a-region-once 100 nil)

(define-regression limits.changing-case-replaces-a-region-once.many-lines
  limits.changing-case-replaces-a-region-once 100 t)

(define-regression limits.a-caret-paints-its-line.middle
  limits.a-caret-paints-its-line 20 10 1)

(define-regression damage.crowded-zones.color
  damage.crowded-zones
  (:bboard ((0 0 (:brick 4 4 (:opaque 0))))) ((:color 0 1) (:color 0 2)) 6 6 1)

(define-regression damage.crowded-zones.moved
  damage.crowded-zones
  (:bboard ((0 0 (:brick 3 3 (:opaque 0))))) ((:move 0 3 3) (:move 0 1 0)) 6 6 1)

(define-regression damage.crowded-zones.moved-by-less-than-a-pixel
  damage.crowded-zones
  (:hbox ((:brick 0 0 (:scaled 1 (:bboard ((0 0 (:brick 0 0 (:translucent 0 1)))))))))
  ((:move 0 0 0) (:move 0 0 1)) 1 1 1/2)

(define-regression damage.crowded-zones.outside-but-in-the-same-pixel
  damage.crowded-zones
  (:hbox ((:brick 0 0 (:bboard ((0 0 (:brick 1 1 (:bboard ((0 1 (:brick 1 1 (:translucent 0 1))))))))))))
  ((:color 0 0) (:color 0 1)) 1 1 1/2)

(define-regression damage.crowded-zones.other-order
  damage.crowded-zones
  (:bboard ((0 0 (:brick 6 6 (:opaque 0))) (2 2 (:brick 6 6 (:opaque 1)))))
  ((:depth 0 2) (:depth 0 -2) (:depth 1 2) (:depth 1 -2)
   (:depth 2 2) (:depth 2 -2) (:depth 3 2) (:depth 3 -2))
  10 10 1)

;;; The pattern moves, but the part of the window that it fills does not.
(define-regression damage.crowded-zones.pattern-moves-behind-its-frame
  damage.crowded-zones
  (:bboard ((0 0 (:brick 6 6 (:bboard ((-2 -2 (:brick 14 14 (:opaque 0)))))))))
  ((:ink 0 4) (:move 0 -3 -3) (:move 1 -4 -3) (:move 2 -3 -4) (:move 3 -1 -2))
  6 6 1)

;;; The narrow zone is from 5/3 to 7/3, and has the pixel at 2. The other one
;;; ends at 2.
(define-regression damage.crowded-zones.thin-next-to-the-damage
  damage.crowded-zones
  (:bboard ((0 0 (:brick 6 6 (:opaque 0))) (5 0 (:brick 2 6 (:opaque 1)))))
  ((:depth 1 1) (:color 0 2) (:color 1 3)
   (:depth 1 2) (:color 0 4) (:color 1 5)
   (:depth 2 3) (:color 0 2) (:color 1 3)
   (:depth 2 4) (:color 0 4) (:color 1 5)
   (:depth 3 5) (:color 0 2) (:color 1 3)
   (:depth 3 6) (:color 0 4) (:color 1 5)
   (:depth 4 7) (:color 0 2) (:color 1 3)
   (:depth 4 8) (:color 0 4) (:color 1 5))
  4 4 1/3)

(define-regression damage.regions-contain-their-areas.more-than-the-limit
  damage.regions-contain-their-areas
  ((0 0 1 1) (0 2 1 3) (0 1 2 2) (0 4 1 5) (0 3 2 4) (2 0 3 1) (0 5 2 6) (0 6 3 7)
   (0 7 1 8)))

(define-regression damage.unknown-looks-are-painted-again.lamp
  damage.unknown-looks-are-painted-again
  0 0 nil nil (1))

(define-regression damage.equals-a-complete-repaint.text-in-a-paragraph
  damage.equals-a-complete-repaint
  (:hbox 0 nil (:vtree 0 nil (:paragraph 2 nil (:spacer 4 nil))
                       (:paragraph 0 nil (:figure 3 nil))))
  nil 90 80 121/120)

(define-regression damage.equals-a-complete-repaint.text-at-scale-2
  damage.equals-a-complete-repaint
  (:grid 0 nil (:hbox 0 nil (:hbox 0 nil (:canvas 0 nil)))
         (:hbox 0 nil (:paragraph 0 nil (:text 1 nil))))
  nil 60 80 2)

(define-regression layers.floating-zones-stay-in-the-window.above-the-anchor
  layers.floating-zones-stay-in-the-window
  (1 7) (0 6 1 1) (1 1) :below nil (1 1))

(define-regression layers.closing-the-window-dismisses-the-menus.one-menu
  layers.closing-the-window-dismisses-the-menus
  (nil) nil)

(define-regression layers.leave-nothing-behind.key-for-the-menu
  layers.leave-nothing-behind
  ((:key :tab) (:menu nil 0 0) (:key :down)))

(define-regression layers.leave-nothing-behind.drag-when-a-layer-opens
  layers.leave-nothing-behind
  ((:move 5 10) (:press 1) (:plain nil) (:move 50 50) (:release 1)))

(define-regression layers.leave-nothing-behind.capture-behind-a-layer
  layers.leave-nothing-behind
  ((:plain nil) (:capture 0) (:move 5 10)))

(define-regression menus.every-entry-can-be-reached.by-keys
  menus.every-entry-can-be-reached
  2 1 (20 10) :keys)

(define-regression menus.agree-with-model.disabled-entry
  menus.agree-with-model
  ((:menu nil "a" nil)) ((:key :down)))

(define-regression menus.agree-with-model.another-submenu
  menus.agree-with-model
  ((:menu t "a" nil) (:menu t "a" nil) (:leaf t "a") (:leaf t "a"))
  ((:point 0 4) (:point 2 1)))

(define-regression menus.a-bar-has-one-open-menu.back-to-the-start
  menus.a-bar-has-one-open-menu
  (1 4 1 1)
  ((:press 5) (:key :right) (:key :right) (:key :left) (:key :left) (:release)
   (:choose 11) (:key :left) (:press 13)))

(define-regression menus.a-bar-has-one-open-menu.release-on-another-heading
  menus.a-bar-has-one-open-menu
  (1 1) ((:press 1) (:over 0) (:key :left) (:release)))

(define-regression modal.nothing-behind-reacts.another-window
  modal.nothing-behind-reacts
  ((:open nil :leave) (:move t 0 133)))

(define-regression modal.nothing-behind-reacts.drag-of-a-slider
  modal.nothing-behind-reacts
  ((:move nil 90 141) (:press nil 1) (:open nil :leave) (:move nil 120 141)
   (:move nil 150 141) (:release nil 1)))

(define-regression modal.nothing-behind-reacts.button-with-a-command
  modal.nothing-behind-reacts
  ((:open nil :leave) (:move nil 84 129) (:press nil 1) (:release nil 1)))

(define-regression modal.nothing-behind-reacts.menu-behind
  modal.nothing-behind-reacts
  ((:move nil 0 0) (:press nil 1) (:open nil :leave) (:close)))

(define-regression modal.nothing-behind-reacts.focus-in-the-modal-zone
  modal.nothing-behind-reacts
  ((:open t :leave) (:key t :tab) (:key t :space) (:release nil 1)))

(define-regression modal.panes-show-the-documentation.request
  modal.panes-show-the-documentation
  (:action first-command (:gem 1 (:gem 1 (:pile nil)))) nil ((:context integer)))

(define-regression modal.nothing-behind-reacts.drag-in-a-modal-zone
  modal.nothing-behind-reacts
  ((:open nil :leave) (:move nil 12 147) (:press nil 1) (:open nil :leave)
   (:move nil 0 0)))

(define-regression fields.are-right-on-a-display-with-a-scale.three-halves
  fields.are-right-on-a-display-with-a-scale "aB" 1 3/2 100)

(define-regression edit.extents-match-the-model.changed-and-undone
  edit.extents-match-the-model "" ((:object 0 "ab") (:insert 2 "c") (:undo 1)))

(define-regression edit.extents-match-the-model.deleted-and-undone
  edit.extents-match-the-model "" ((:object 0 "ab") (:delete 0 3) (:undo 1) (:undo 1) (:redo 1)))

(define-regression edit.extents-match-the-model.killed-in-two-parts
  edit.extents-match-the-model "a" ((:object 1 "b") (:kill 0 1 3) (:yank 0)))

(define-regression edit.objects-keep-the-text-that-fits-on-one-line.newlines
  edit.objects-keep-the-text-that-fits-on-one-line
  ((#.(format nil "~%~%a") nil) (#.(format nil "~%b~%~%c") t)))

(define-regression text-objects.match-the-model.pasted
  text-objects.match-the-model nil "" ((:object 0 0 12) (:copy 0 2 0)))

(define-regression text-objects.match-the-model.undone
  text-objects.match-the-model t "a" ((:object 1 0 12) (:backspace 3) (:undo)))

(define-regression text-objects.have-a-background.two
  text-objects.have-a-background (("a" 10) ("" 20)) nil)

(define-regression text-objects.are-not-in-a-hidden-text.hidden-later
  text-objects.are-not-in-a-hidden-text 10 :hide)

(define-regression text-objects.are-not-in-a-hidden-text.yanked
  text-objects.are-not-in-a-hidden-text 10 :yank)

(define-regression text-objects.the-client-knows-the-selection.typed
  text-objects.the-client-knows-the-selection nil "" nil ((:type 0 :key)))

(define-regression text-objects.a-drag-starts-where-the-press-was.composed
  text-objects.a-drag-starts-where-the-press-was nil "a" 40 10 1
  ((:command :backward-char t) (:compose "x") (:move 5 10)))

(define-regression text-objects.a-drag-starts-where-the-press-was.killed
  text-objects.a-drag-starts-where-the-press-was t "ab" 40 10 1
  ((:command :backward-kill-word nil) (:move 5 10)))

(define-regression text-objects.a-drag-starts-where-the-press-was.typed-before
  text-objects.a-drag-starts-where-the-press-was nil "ab" 40 10 1
  ((:command :beginning-of-line nil) (:type 0) (:move 5 10)))

(define-regression text-objects.a-drag-starts-where-the-press-was.yanked
  text-objects.a-drag-starts-where-the-press-was nil "a" 4 4 2
  ((:command :backward-kill-word nil) (:command :yank nil)))

(define-regression fields.nothing-is-typed-behind-a-layer.another-window
  fields.nothing-is-typed-behind-a-layer (:field :field) ((nil nil)) "ab")

(define-regression pointer.events-go-to-the-innermost-acceptor.scroll-zone
  pointer.events-go-to-the-innermost-acceptor
  (:scroll 0 0 (:border 3 (:bboard ((0 69 (:image 0 6 0 0))))))
  ((:move 0 0) (:wheel 0 1)))

(define-regression fields.work-inside-a-scaled-zone.editor-connected-at-a-scale
  fields.work-inside-a-scaled-zone "ab" 2 t 1)

(define-regression update.scaled-zones-look-like-new-ones.field-with-a-wrong-range
  update.scaled-zones-look-like-new-ones
  (:hbox 0 nil (:wrap 0 nil (:opaque 0 nil)) (:opaque 0 nil)
         (:hbox 0 nil (:opaque 0 nil) (:opaque 0 nil) (:text-field 5 nil))
         (:wrap 0 nil (:opaque 0 nil)))
  ((0 (:become 15 (:hbox 0 0)))) nil)

(define-regression fields.only-a-used-field-needs-a-key.wrong-range
  fields.only-a-used-field-needs-a-key nil t nil nil :insert)

(define-regression fields.only-a-used-field-needs-a-key.typed
  fields.only-a-used-field-needs-a-key nil nil t nil :insert)

(define-regression update.unused-zones-can-change-places.field-with-a-wrong-range
  update.unused-zones-can-change-places (:text-field 5 nil) t)

(define-regression update.unused-zones-can-change-places.at-the-end
  update.unused-zones-can-change-places (:brick 0 nil (:following-vscroll 0 nil (:canvas 0 nil))) t)

(define-regression update.unused-zones-can-change-places.a-table-at-the-end
  update.unused-zones-can-change-places
  (:following-vscroll 0 nil (:table 0 nil (:mixer 0 nil) (:opaque 0 nil) (:opaque 0 nil)
                             (:opaque 0 nil)))
  nil)

(define-regression modal.return-presses-the-framed-button.first
  modal.return-presses-the-framed-button 2 nil)

(define-regression modal.return-presses-the-framed-button.focus
  modal.return-presses-the-framed-button 3 (nil nil))

(define-regression fields.only-a-used-field-needs-a-key.another-class
  fields.only-a-used-field-needs-a-key nil nil t nil :brick)

(define-regression fields.only-a-used-field-needs-a-key.removed-sibling
  fields.only-a-used-field-needs-a-key nil nil t nil :remove)

(define-regression damage.layers.closed
  damage.layers
  ((:bboard ((0 0 (:brick 20 20 (:opaque 0))))) (:bboard nil))
  (((nil (:add)) (nil (:float (2 2 4 4) nil :below (:brick 6 6 (:bboard ((0 0 (:brick 6 6 (:opaque 1)))))))))
   ((nil (:remove 0))))
  20 20 1)

(define-regression damage.layers.closed-while-something-behind-changes
  damage.layers
  ((:bboard ((0 0 (:brick 20 20 (:opaque 0))))) (:bboard nil))
  (((nil (:add)) (nil (:float (2 2 4 4) nil :below (:brick 6 6 (:bboard ((0 0 (:brick 6 6 (:opaque 1)))))))))
   ((nil (:remove 0)) (nil (:change (:color 0 2)))))
  20 20 1)

(define-regression damage.layers.scrolled
  damage.layers
  ((:bboard ((0 0 (:brick 20 20 (:opaque 0))))) (:bboard nil))
  (((nil (:add)) (nil (:float (2 2 4 4) nil :below (:brick 6 40 (:bboard ((0 0 (:brick 6 9 (:opaque 1)))))))))
   ((nil (:scroll 0 1))) ((nil (:scroll 0 -1))))
  20 20 1)

(define-regression damage.layers.reopened-after-a-refusal
  damage.layers
  ((:bboard ((0 0 (:brick 20 20 (:opaque 0))))) (:bboard nil))
  (((nil (:refuse-to-close))) ((nil (:add)))) 20 20 1)

(define-regression damage.layers.only-the-title
  damage.layers
  ((:bboard ((0 0 (:brick 20 20 (:opaque 0))))) (:bboard nil))
  (((nil (:title "a"))) ((t (:icon 2)))) 20 20 1)

(define-regression typed-input.nothing-but-the-contents-matters.caret
  typed-input.nothing-but-the-contents-matters 3 nil
  ((:type 18) (:type 9) (:type 6) (:key (:home)) (:key (:end))))

(define-regression typed-input.nothing-but-the-contents-matters.object-and-undo
  typed-input.nothing-but-the-contents-matters 3 nil
  ((:type 18) (:supply 0) (:supply 8) (:key (#\Backspace)) (:key (#\z :control)) (:update)))

(define-regression typed-input.return-completes-a-single-name.ambiguous
  typed-input.return-completes-a-single-name ((#\a #\b) (#\a #\a)) (#\a))

(define-regression typed-input.return-completes-a-single-name.right-as-it-is
  typed-input.return-completes-a-single-name ((#\a #\b) (#\a)) (#\a))

(define-regression typed-input.each-key-is-parsed-once.command
  typed-input.each-key-is-parsed-once 3 ((:type 18) (:type 9) (:type 6) (:key (:left))))

(define-regression typed-input.an-object-replaces-one-word.first
  typed-input.an-object-replaces-one-word (1 2) 0 0 nil)

(define-regression typed-input.an-object-replaces-one-word.wrong-word
  typed-input.an-object-replaces-one-word (1 1) 1 3 t)

(define-regression typed-input.missing-arguments-are-asked-for.none-given
  typed-input.missing-arguments-are-asked-for 0 (t nil) t 7)

(define-regression typed-input.a-default-is-for-an-empty-field.wrong-text
  typed-input.a-default-is-for-an-empty-field "x" nil)

(define-regression typed-fields.the-client-knows-the-object.caret
  typed-fields.the-client-knows-the-object 0 -1 ((:type 6) (:key (:left)) (:key (#\Return))))

(define-regression typed-fields.the-client-knows-the-object.given-back
  typed-fields.the-client-knows-the-object 0 -1 ((:type 6) (:type 9) (:give-back)))

(define-regression typed-fields.the-client-knows-the-object.wrong-given-back
  typed-fields.the-client-knows-the-object 0 0 ((:type 17) (:give-back)))

(define-regression typed-fields.the-client-knows-the-object.another-type
  typed-fields.the-client-knows-the-object 0 0 ((:type 17) (:change-type 1)))

(define-regression typed-fields.the-client-knows-the-object.same-name
  typed-fields.the-client-knows-the-object 3 0 ((:give 8) (:give 10)))

(define-regression typed-fields.show-any-object.same-name
  typed-fields.show-any-object 1 5)

(define-regression typed-fields.show-any-object.no-text
  typed-fields.show-any-object 2 0)

(define-regression outlines.are-those-in-the-file.curves
  outlines.are-those-in-the-file :truetype ((97 600 0 (:blob 0 0 60 60))) 400)

(define-regression outlines.are-those-in-the-file.between-two-weights
  outlines.are-those-in-the-file :cff2 ((97 600 30 (:box 0 0 60 60))) 700)

(define-regression outlines.any-program-ends.a-point-far-away
  outlines.any-program-ends nil ((28 127 255 21 139 139 5 139 200 5 14)))

(define-regression outlines.any-program-ends.a-subroutine-calls-itself
  outlines.any-program-ends nil ((32 10)))

(define-regression outlines.any-program-ends.two-calls-in-each-subroutine
  outlines.any-program-ends nil ((33 10 33 10) (34 10 34 10) (35 10 35 10) (35 10 35 10)))

(define-regression outlines.any-components-end.a-glyph-contains-itself
  outlines.any-components-end ((1 1 1)))

(define-regression outlines.damaged-files-do-no-harm.nothing-left
  outlines.damaged-files-do-no-harm :cff ((0 0 0)) 1/3)

(define-regression fallback.widths-are-those-of-the-font.one-character
  fallback.widths-are-those-of-the-font (0 9) 0)

(define-regression fallback.looked-for-once.nobody-has-it
  fallback.looked-for-once "二" (6 7))

(define-regression fallback.order-of-use-does-not-matter.two-fonts-have-it
  fallback.order-of-use-does-not-matter 0 "鬱" "漢")

(define-regression fallback.a-font-has-one-size.sans
  fallback.a-font-has-one-size 0)

(define-regression fallback.fontconfig-can-fail.it-hangs
  fallback.fontconfig-can-fail "sleep 20")

(define-regression fallback.fontconfig-can-fail.it-never-ends
  fallback.fontconfig-can-fail "cat /dev/zero")

(define-regression fallback.endless-answers-cost-little.lines
  fallback.endless-answers-cost-little "yes x")

(define-regression fallback.long-answers-are-read.divided-characters
  fallback.long-answers-are-read 40000 "字")

(define-regression fallback.fontconfig-can-fail.it-is-not-there
  fallback.fontconfig-can-fail nil)

(define-regression fallback.found-again-after-a-restart.kanji
  fallback.found-again-after-a-restart (28450))

(define-regression fallback.accents-are-where-they-belong.not-composed
  fallback.accents-are-where-they-belong 0 #\x 769)

(define-regression fallback.measured-like-painted.accent
  fallback.measured-like-painted 3 "á")

(define-regression damage.mixed-text.raised-accent
  damage.mixed-text ((:text "f́" 0 0 5)) ((0 6 12 1)) ((:move 0 40 6)) 1)

(define-regression paragraph.lines-of-chinese-and-japanese.punctuation
  paragraph.lines-of-chinese-and-japanese ((:text "漢字。「かカ、한" 0 0)) 36)

(define-regression paragraph.accents-stay-with-their-letters.narrow
  paragraph.accents-stay-with-their-letters "gạ" 3 1 ((3 3)))

(define-regression edit.accents-belong-to-their-letters.back-and-forth
  edit.accents-belong-to-their-letters "ab" (:beginning-of-buffer :forward-char :forward-char) 1)

(define-regression pdf.mixed-text-can-be-extracted.several-fonts
  pdf.mixed-text-can-be-extracted (("Wave" "語text" "「カ」" "end。")) t)

(define-regression edit.a-space-keeps-its-accents.acute
  edit.a-space-keeps-its-accents 0 0 1)

(define-regression edit.accents-belong-to-their-letters.word-after-an-accent
  edit.accents-belong-to-their-letters ".a" nil 2)

(define-regression pdf.mixed-text-can-be-extracted.smaller-font
  pdf.mixed-text-can-be-extracted (("漢字") ("a😀b" "漢字")) nil)

(define-regression fallback.measured-like-painted.accent-without-a-letter
  fallback.measured-like-painted 0 "́")

(define-regression fallback.late-glyphs-are-shown.after-three-seconds
  fallback.late-glyphs-are-shown :text "a漢字b" 1 (1 3) :nothing)

(define-regression fallback.late-glyphs-are-shown.editor
  fallback.late-glyphs-are-shown :editor "a漢字b" 3/2 (1/10 3/10) :nothing)

(define-regression fallback.late-glyphs-are-shown.before-the-event-loop
  fallback.late-glyphs-are-shown :text "e漢́" 2 (1/10 3/10) :wait)

(define-regression fallback.late-glyphs-are-shown.already-in-the-first-look
  fallback.late-glyphs-are-shown :text "e漢́" 2 (1/10 3/10) :update)

(define-regression fallback.fonts-of-styles-are-waited-for.three-seconds
  fallback.fonts-of-styles-are-waited-for (1 3) nil)

(define-regression fallback.fonts-of-styles-are-waited-for.other-program-failed
  fallback.fonts-of-styles-are-waited-for (1/10 3/10) t)

(define-regression pdf.late-fonts-are-waited-for.window
  pdf.late-fonts-are-waited-for t 3/2)

(define-regression pdf.late-fonts-are-waited-for.no-window
  pdf.late-fonts-are-waited-for nil 3/2)

(define-regression typed-input.an-update-describes-the-pane.wider
  typed-input.an-update-describes-the-pane 5 14 nil)

(define-regression image-files.inflates-what-was-compressed.nothing
  image-files.inflates-what-was-compressed 0 1 :fixed)

(define-regression borders.raised-edges-are-lit-from-the-upper-left.pin-1
  borders.raised-edges-are-lit-from-the-upper-left t 3 12 9)

(define-regression borders.raised-edges-are-lit-from-the-upper-left.thicker-than-the-zone
  borders.raised-edges-are-lit-from-the-upper-left nil 8 5 20)

(define-regression pdf.shaded-zones-look-the-same.raise
  pdf.shaded-zones-look-the-same clim3-gadgets:raise 40 30 3)

(define-regression pdf.shaded-zones-look-the-same.smaller-than-its-edges
  pdf.shaded-zones-look-the-same clim3-gadgets:sink 3 2 3)

(define-regression pdf.shaded-zones-look-the-same.vertical-bar
  pdf.shaded-zones-look-the-same clim3-gadgets-default::vbar 13 60 3)

(define-regression pdf.shaded-zones-look-the-same.horizontal-ditch
  pdf.shaded-zones-look-the-same clim3-gadgets-default::hditch 60 13 3)

(define-regression pdf.shaded-zones-are-short.long-bar
  pdf.shaded-zones-are-short clim3-gadgets-default::vbar 13 200 1)

(define-regression options.agree-with-model.removed-items
  options.agree-with-model 5 2 ((:open :click) (:items 0 3) (:open :down) (:key :end)))

(define-regression options.agree-with-model.the-same-items
  options.agree-with-model 5 2
  ((:open :space) (:same-items) (:key :down) (:key :return) (:open :return)))

(define-regression options.agree-with-model.disabled-meanwhile
  options.agree-with-model 5 2 ((:open :click) (:enable nil) (:pick 0) (:open :click)))

(define-regression options.agree-with-model.removed-meanwhile
  options.agree-with-model 5 2 ((:open :up) (:remove)))

(define-regression options.agree-with-model.long-list
  options.agree-with-model 40 38 ((:open :click) (:pick 1) (:open :down) (:key :end)))

(define-regression options.keep-their-size.widest-label-is-not-the-first
  options.keep-their-size 5 2)

(define-regression update.each-kind-can-change.option-pane update.each-kind-can-change
  :option-pane (0 5 1 4))

(define-regression pdf.gadgets-can-be-printed.option-pane
  pdf.gadgets-can-be-printed :option-pane 200 150)

(define-regression presentation-menus.the-choice-can-go-away.replacement
  presentation-menus.the-choice-can-go-away :replace)

(define-regression presentation-menus.agree-with-reference.disabled-command
  presentation-menus.agree-with-reference
  ((integer clim3:command :select 0 t probe-none) (integer clim3:command :describe 1 t :action))
  () 3 (probe-none) 1 :click)

(define-regression presentation-menus.agree-with-reference.two-requests
  presentation-menus.agree-with-reference
  ((integer clim3:command :select 0 t probe-none))
  ((t nil) (integer nil)) 3 () 1 :keys)

(define-regression presentation-menus.agree-with-reference.nothing-enabled
  presentation-menus.agree-with-reference
  ((integer clim3:command :select 0 t probe-none))
  () 3 (probe-none) 0 :click)

(define-regression dragging.feedback-leaves-the-focus-alone.release
  dragging.feedback-leaves-the-focus-alone nil)

(define-regression dragging.feedback-leaves-the-focus-alone.escape
  dragging.feedback-leaves-the-focus-alone t)

(define-regression dragging.agrees-with-reference.inner-destination
  dragging.agrees-with-reference
  ((3 0) (0 0) (0 0) (0 0)) () ((integer creature clim3:command 0 t probe-none)) ()
  (0 :inner) ((:move (1 :outer)) (:move (1 :inner))) :release)

(define-regression dragging.agrees-with-reference.not-onto-itself
  dragging.agrees-with-reference
  ((0 3) (0 0) (0 0) (0 0)) () ((integer integer clim3:command 0 t probe-none)) ()
  (0 :inner) ((:move (1 :outer)) (:move (0 :inner))) :release)

(define-regression dragging.agrees-with-reference.press-is-a-click
  dragging.agrees-with-reference
  ((3 3) (0 0) (0 0) (0 0)) ((integer clim3:command :select 0 t probe-one))
  ((integer creature clim3:command 0 t probe-none)) ()
  (0 :inner) () :release)

(define-regression dragging.agrees-with-reference.from-one-to-another
  dragging.agrees-with-reference
  ((3 3) (0 0) (1 1) (0 0)) () ((integer creature clim3:command 0 t probe-none)) ()
  (0 :inner) ((:move (1 :outer)) (:move (2 :outer))) :release)

(define-regression dragging.agrees-with-reference.escape
  dragging.agrees-with-reference
  ((3 3) (0 0) (0 0) (0 0)) () ((integer creature clim3:command 0 t probe-none)) ()
  (0 :inner) ((:move (1 :outer))) :escape)

(define-regression dragging.agrees-with-reference.onto-the-container
  dragging.agrees-with-reference
  ((0 0) (0 0) (0 0) (0 0)) () ((t t clim3:command 0 t probe-none)) ()
  (2 :inner) ((:move (2 :outer))) :release)

(define-regression editors.wrapped-lines-match-the-model.end-of-a-row
  editors.wrapped-lines-match-the-model "aBBa. aBBa. aBBa. aBBa. aBBa. aBBa."
  ((:command :end-of-line nil) (:command :end-of-line nil) (:command :beginning-of-line t)))

(define-regression editors.wrapped-lines-match-the-model.down-inside-a-line
  editors.wrapped-lines-match-the-model "aBBa. aBBa. aBBa. aBBa. aBBa. aBBa. aBBa. aBBa."
  ((:command :next-line nil) (:command :next-line t) (:command :previous-line nil)))

(define-regression editors.wrapped-lines-match-the-model.composed-text-needs-a-row
  editors.wrapped-lines-match-the-model "aBBa. aBBa. aBBa."
  ((:command :end-of-line nil) (:compose "aB. aB. aB." 3) (:resize 80 100)))

(define-regression editors.rows-agree-with-reference.accent-after-a-space
  editors.rows-agree-with-reference #.(format nil "aa  ~cb" (code-char #x301)) 0)

(define-regression editors.rows-agree-with-reference.words-and-ideographs
  editors.rows-agree-with-reference
  #.(map 'string (lambda (item) (if (integerp item) (code-char item) item))
         '(#\a #\a #\Space #\a #\a #\a #x65e5 #x672c #x3002 #x65e5 #x300c #x672c)) 40)

(define-regression editors.the-topmost-row-stays-when-the-width-changes.narrower
  editors.the-topmost-row-stays-when-the-width-changes 20 (90 300))

(define-regression editors.the-topmost-row-stays-when-the-width-changes.two-widths
  editors.the-topmost-row-stays-when-the-width-changes 3 (94 60))

(define-regression editors.the-topmost-row-stays-when-the-width-changes.wide-and-narrow
  editors.the-topmost-row-stays-when-the-width-changes 3 (154 60))

(define-regression pdf.subsets-of-fonts-look-like-the-fonts.composed
  pdf.subsets-of-fonts-look-like-the-fonts
  #.(map 'string #'code-char '(#xe9 #xc5 #xf1 #x17e)) :sans :roman)

(define-regression editors.rows-agree-with-reference.accent-on-a-space-that-hangs
  editors.rows-agree-with-reference #.(format nil "a  ~c" (code-char #x301)) 15)

(define-regression editors.rows-agree-with-reference.accent-on-an-ideograph
  editors.rows-agree-with-reference
  #.(format nil "~c~caBBa." (code-char #x65e5) (code-char #x301)) 30)

(define-regression marks.an-idle-window-is-not-looked-at.twice
  marks.an-idle-window-is-not-looked-at 2)

(define-regression marks.the-check-finds-each-fault.none
  marks.the-check-finds-each-fault :none 1 2)

(define-regression marks.the-check-finds-each-fault.layout
  marks.the-check-finds-each-fault :layout 1 2)

(define-regression marks.the-check-finds-each-fault.damage
  marks.the-check-finds-each-fault :damage 1 2)

(define-regression marks.the-check-finds-each-fault.unknown
  marks.the-check-finds-each-fault :unknown 1 2)

(define-regression marks.the-check-finds-each-fault.slot
  marks.the-check-finds-each-fault :slot 1 2)

(define-regression marks.the-check-finds-each-fault.node
  marks.the-check-finds-each-fault :node 1 2)

(define-regression marks.the-check-finds-each-fault.place
  marks.the-check-finds-each-fault :place 1 2)

(define-regression marks.the-check-finds-each-fault.asked
  marks.the-check-finds-each-fault :asked 1 2)

(define-regression marks.the-check-finds-each-fault.due
  marks.the-check-finds-each-fault :due 1 2)

(define-regression marks.no-zone-keeps-a-node-that-is-given-up.interruption
  marks.no-zone-keeps-a-node-that-is-given-up :interruption 1 t nil)

(define-regression marks.no-zone-keeps-a-node-that-is-given-up.disconnection
  marks.no-zone-keeps-a-node-that-is-given-up :disconnection 0 nil nil)

;; Nobody has updated a window since the tile moved from the first one to the second one.
(define-regression marks.a-node-belongs-to-one-window.not-updated
  marks.a-node-belongs-to-one-window ((1 nil nil)))

(define-regression marks.a-node-belongs-to-one-window.back-again
  marks.a-node-belongs-to-one-window ((1 nil t) (1 t nil)))

(define-regression marks.sizes-are-computed-again-after-a-definition.larger
  marks.sizes-are-computed-again-after-a-definition 20)

(define-regression marks.reviewed-programs-show-what-is-new.layout-that-is-defined-later
  marks.reviewed-programs-show-what-is-new :layout-that-is-defined-later)

(define-regression marks.reviewed-programs-show-what-is-new.slider-with-another-range
  marks.reviewed-programs-show-what-is-new :slider-with-another-range)

(define-regression marks.reviewed-programs-show-what-is-new.slider-that-decides-about-its-value
  marks.reviewed-programs-show-what-is-new :slider-that-decides-about-its-value)

(define-regression marks.reviewed-programs-show-what-is-new.toggle-while-something-else-changes
  marks.reviewed-programs-show-what-is-new :toggle-while-something-else-changes)

(define-regression marks.reviewed-programs-show-what-is-new.check-box-while-something-else-changes
  marks.reviewed-programs-show-what-is-new :check-box-while-something-else-changes)

(define-regression marks.reviewed-programs-show-what-is-new.toggle-updated-twice
  marks.reviewed-programs-show-what-is-new :toggle-updated-twice)

(define-regression marks.reviewed-programs-show-what-is-new.text-field-while-a-label-changes
  marks.reviewed-programs-show-what-is-new :text-field-while-a-label-changes)

(define-regression marks.reviewed-programs-show-what-is-new.depths-that-change-places
  marks.reviewed-programs-show-what-is-new :depths-that-change-places)

(define-regression marks.reviewed-programs-show-what-is-new.child-that-is-removed
  marks.reviewed-programs-show-what-is-new :child-that-is-removed)

(define-regression marks.reviewed-programs-show-what-is-new.box-between-edges-of-pixels
  marks.reviewed-programs-show-what-is-new :box-between-edges-of-pixels)

(define-regression marks.reviewed-programs-show-what-is-new.zones-in-a-paragraph-one-after-the-other
  marks.reviewed-programs-show-what-is-new :zones-in-a-paragraph-one-after-the-other)

(define-regression marks.reviewed-programs-show-what-is-new.child-that-gets-a-baseline
  marks.reviewed-programs-show-what-is-new :child-that-gets-a-baseline)

(define-regression marks.reviewed-programs-show-what-is-new.row-zones-that-change-places
  marks.reviewed-programs-show-what-is-new :row-zones-that-change-places)

(define-regression marks.reviewed-programs-show-what-is-new.outside-while-something-else-changes
  marks.reviewed-programs-show-what-is-new :outside-while-something-else-changes)

(define-regression marks.reviewed-programs-show-what-is-new.scrollbar-that-comes-into-view
  marks.reviewed-programs-show-what-is-new :scrollbar-that-comes-into-view)

(define-regression marks.reviewed-programs-show-what-is-new.button-that-becomes-another-class
  marks.reviewed-programs-show-what-is-new :button-that-becomes-another-class)

(define-regression marks.reviewed-programs-show-what-is-new.unmarked-zone-that-moves-to-another-parent
  marks.reviewed-programs-show-what-is-new :unmarked-zone-that-moves-to-another-parent)

(define-regression marks.a-mark-without-a-difference-paints-nothing.masked-and-not-believed
  marks.a-mark-without-a-difference-paints-nothing 1 1 t nil)

(define-regression marks.zones-that-always-mark-themselves-paint-nothing.not-believed
  marks.zones-that-always-mark-themselves-paint-nothing 2 1 nil)

(define-regression marks.no-zone-keeps-a-node-that-is-given-up.replaced-before-the-interruption
  marks.no-zone-keeps-a-node-that-is-given-up :interruption 1 nil t)

(define-regression marks.reviewed-programs-show-what-is-new.zone-that-looks-like-its-contents
  marks.reviewed-programs-show-what-is-new :zone-that-looks-like-its-contents)

(define-regression marks.reviewed-programs-show-what-is-new.declared-zone-with-an-unknown-look
  marks.reviewed-programs-show-what-is-new :declared-zone-with-an-unknown-look)

(define-regression marks.reviewed-programs-show-what-is-new.zone-moved-without-its-parent
  marks.reviewed-programs-show-what-is-new :zone-moved-without-its-parent)

(define-regression marks.a-zone-comes-back-from-another-window.same-size
  marks.a-zone-comes-back-from-another-window 30 nil nil)

(define-regression marks.a-zone-comes-back-from-another-window.another-size
  marks.a-zone-comes-back-from-another-window 25 nil nil)

(define-regression marks.a-zone-comes-back-from-another-window.same-place
  marks.a-zone-comes-back-from-another-window 25 nil t)

(define-regression marks.a-window-can-be-disturbed-during-an-update.reconnected-in-paint
  marks.a-window-can-be-disturbed-during-an-update :paint :reconnect)

(define-regression marks.a-window-can-be-disturbed-during-an-update.reconnected-in-enter
  marks.a-window-can-be-disturbed-during-an-update :enter :reconnect)

(define-regression marks.a-window-can-be-disturbed-during-an-update.updated-in-paint
  marks.a-window-can-be-disturbed-during-an-update :paint :update)

(define-regression marks.a-window-can-be-disturbed-during-an-update.closed-in-appearance
  marks.a-window-can-be-disturbed-during-an-update :appearance :disconnect)

(define-regression marks.a-zone-can-change-others-when-asked.reparent
  marks.a-zone-can-change-others-when-asked :reparent 0 t nil)

(define-regression marks.a-zone-can-change-others-when-asked.swap-depths-in-the-check
  marks.a-zone-can-change-others-when-asked :swap-depths 4 nil t)

(define-regression marks.a-zone-can-change-others-when-asked.swap-depths-in-the-check-at-once
  marks.a-zone-can-change-others-when-asked :swap-depths 1 nil t)

(define-regression marks.given-up-nodes-lead-to-nothing.scrolled
  marks.given-up-nodes-lead-to-nothing (:scroll :scroll :caret :scroll) 1000)

(define-regression marks.an-interruption-without-marks-is-not-hidden.bare
  marks.an-interruption-without-marks-is-not-hidden t 0)

(define-regression marks.an-interruption-without-marks-is-not-hidden.scrolled
  marks.an-interruption-without-marks-is-not-hidden nil 3)

(define-regression marks.a-zone-moves-after-its-node-was-made.beside
  marks.a-zone-moves-after-its-node-was-made nil 5)

(define-regression marks.a-zone-moves-after-its-node-was-made.same-place
  marks.a-zone-moves-after-its-node-was-made t 500)

(define-regression marks.a-zone-leaves-a-parent-that-loses-its-marks.gone
  marks.a-zone-leaves-a-parent-that-loses-its-marks nil 0)

(define-regression marks.a-zone-leaves-a-parent-that-loses-its-marks.still-there
  marks.a-zone-leaves-a-parent-that-loses-its-marks t 5)

(define-regression marks.a-zone-moves-to-another-window-while-it-is-built.updated
  marks.a-zone-moves-to-another-window-while-it-is-built :update 500)

(define-regression marks.a-zone-moves-to-another-window-while-it-is-built.wrapped
  marks.a-zone-moves-to-another-window-while-it-is-built :wrap 500)

(define-regression marks.somebody-goes-on-after-an-interruption.after-a-child
  marks.somebody-goes-on-after-an-interruption 7)

(define-regression marks.somebody-goes-on-after-an-interruption.between-children
  marks.somebody-goes-on-after-an-interruption 3)

(define-regression marks.nothing-is-painted-for-many-nodes.never
  marks.nothing-is-painted-for-many-nodes 12 nil)

(define-regression marks.nothing-is-painted-for-many-nodes.after-a-large-update
  marks.nothing-is-painted-for-many-nodes 12 t)

(define-regression marks.the-check-is-not-deceived.marks
  marks.the-check-is-not-deceived t)

(define-regression marks.the-check-is-not-deceived.stale-list
  marks.the-check-is-not-deceived nil)

(define-regression marks.the-other-way-is-tried-again.often
  marks.the-other-way-is-tried-again 5)

(define-regression marks.anything-can-happen-in-the-middle-of-a-round.updated-from-inside
  marks.anything-can-happen-in-the-middle-of-a-round
  (clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard)
  4
  ((nil :appearance 0 ((:update 1)) 1)))

(define-regression marks.anything-can-happen-in-the-middle-of-a-round.updated-from-inside-in-the-walk
  marks.anything-can-happen-in-the-middle-of-a-round
  (clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard)
  1000
  ((nil :appearance 0 ((:update 1)) 1)))

(define-regression marks.anything-can-happen-in-the-middle-of-a-round.updated-from-inside-while-marked
  marks.anything-can-happen-in-the-middle-of-a-round
  (clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard)
  4
  ((((:class 2 acts)) :appearance 0 nil 0)
   (((:reverse 7) (:note 6)) :appearance 0 ((:update 0)) 0)))

(define-regression marks.anything-can-happen-in-the-middle-of-a-round.updated-from-inside-while-marked-in-the-walk
  marks.anything-can-happen-in-the-middle-of-a-round
  (clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard)
  1000
  ((((:class 2 acts)) :appearance 0 nil 0)
   (((:reverse 7) (:note 6)) :appearance 0 ((:update 0)) 0)))

(define-regression marks.anything-can-happen-in-the-middle-of-a-round.opened-again-while-asked
  marks.anything-can-happen-in-the-middle-of-a-round
  (clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard)
  4
  ((((:class 2 acts)) :appearance 0 nil 0)
   (nil :appearance 0 ((:reconnect 0) (:color 6 0)) 0)))

(define-regression marks.anything-can-happen-in-the-middle-of-a-round.opened-again-while-asked-in-the-walk
  marks.anything-can-happen-in-the-middle-of-a-round
  (clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard)
  1000
  ((((:class 2 acts)) :appearance 0 nil 0)
   (nil :appearance 0 ((:reconnect 0) (:color 6 0)) 0)))

(define-regression marks.anything-can-happen-in-the-middle-of-a-round.other-window-updated-while-painted
  marks.anything-can-happen-in-the-middle-of-a-round
  (clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard)
  4
  ((nil :paint 0 ((:update 0)) 1)))

(define-regression marks.anything-can-happen-in-the-middle-of-a-round.other-window-updated-while-painted-in-the-walk
  marks.anything-can-happen-in-the-middle-of-a-round
  (clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard)
  1000
  ((nil :paint 0 ((:update 0)) 1)))

(define-regression marks.anything-can-happen-in-the-middle-of-a-round.a-zone-loses-its-marks
  marks.anything-can-happen-in-the-middle-of-a-round
  (clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard)
  4
  ((nil :appearance 0 ((:class 4 bare-wrap)) 1)))

(define-regression marks.anything-can-happen-in-the-middle-of-a-round.a-zone-loses-its-marks-in-the-walk
  marks.anything-can-happen-in-the-middle-of-a-round
  (clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard)
  1000
  ((nil :appearance 0 ((:class 4 bare-wrap)) 1)))

(define-regression marks.anything-can-happen-in-the-middle-of-a-round.a-listed-zone-loses-its-marks
  marks.anything-can-happen-in-the-middle-of-a-round
  (clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard)
  4
  ((nil :appearance 1 ((:class 5 bare-wrap)) 1)))

(define-regression marks.anything-can-happen-in-the-middle-of-a-round.a-listed-zone-loses-its-marks-in-the-walk
  marks.anything-can-happen-in-the-middle-of-a-round
  (clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard)
  1000
  ((nil :appearance 1 ((:class 5 bare-wrap)) 1)))

(define-regression marks.anything-can-happen-in-the-middle-of-a-round.a-zone-moves-itself-to-the-other-window
  marks.anything-can-happen-in-the-middle-of-a-round
  (clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard)
  4
  ((nil :appearance 1 ((:move 5 0) (:update 0)) 1)))

(define-regression marks.anything-can-happen-in-the-middle-of-a-round.a-zone-moves-itself-to-the-other-window-in-the-walk
  marks.anything-can-happen-in-the-middle-of-a-round
  (clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard)
  1000
  ((nil :appearance 1 ((:move 5 0) (:update 0)) 1)))

(define-regression marks.anything-can-happen-in-the-middle-of-a-round.a-container-moves-to-the-other-window
  marks.anything-can-happen-in-the-middle-of-a-round
  (clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard)
  4
  ((((:move 6 4)) :appearance 0 ((:move 6 0) (:update 0)) 1)))

(define-regression marks.anything-can-happen-in-the-middle-of-a-round.a-container-moves-to-the-other-window-in-the-walk
  marks.anything-can-happen-in-the-middle-of-a-round
  (clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard)
  1000
  ((((:move 6 4)) :appearance 0 ((:move 6 0) (:update 0)) 1)))

(define-regression marks.anything-can-happen-in-the-middle-of-a-round.a-new-zone-moves
  marks.anything-can-happen-in-the-middle-of-a-round
  (clim3:bboard clim3:hbox clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard)
  4
  ((((:move 4 7)) :appearance 0 ((:move 2 1)) 0)))

(define-regression marks.anything-can-happen-in-the-middle-of-a-round.a-new-zone-moves-in-the-walk
  marks.anything-can-happen-in-the-middle-of-a-round
  (clim3:bboard clim3:hbox clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard)
  1000
  ((((:move 4 7)) :appearance 0 ((:move 2 1)) 0)))

(define-regression marks.anything-can-happen-in-the-middle-of-a-check.opened-again-while-painted
  marks.anything-can-happen-in-the-middle-of-a-check
  (clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard)
  4
  ((nil :paint 0 ((:reconnect 0)) 1)))

(define-regression marks.anything-can-happen-in-the-middle-of-a-check.opened-again-while-painted-in-the-walk
  marks.anything-can-happen-in-the-middle-of-a-check
  (clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard)
  1000
  ((nil :paint 0 ((:reconnect 0)) 1)))

(define-regression marks.anything-can-happen-in-the-middle-of-a-check.other-window-updated-while-asked
  marks.anything-can-happen-in-the-middle-of-a-check
  (clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard)
  4
  ((nil :appearance 0 ((:update 0)) 1)))

(define-regression marks.anything-can-happen-in-the-middle-of-a-check.other-window-updated-while-asked-in-the-walk
  marks.anything-can-happen-in-the-middle-of-a-check
  (clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard)
  1000
  ((nil :appearance 0 ((:update 0)) 1)))

(define-regression marks.anything-can-happen-in-the-middle-of-a-check.opened-again-while-laid-out
  marks.anything-can-happen-in-the-middle-of-a-check
  (clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard)
  4
  ((((:move 4 6)) :appearance 0 nil 0)
   (nil :layout 1 ((:reconnect 0)) 0)))

(define-regression marks.anything-can-happen-in-the-middle-of-a-check.opened-again-while-laid-out-in-the-walk
  marks.anything-can-happen-in-the-middle-of-a-check
  (clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard)
  1000
  ((((:move 4 6)) :appearance 0 nil 0)
   (nil :layout 1 ((:reconnect 0)) 0)))

(define-regression marks.anything-can-happen-in-the-middle-of-a-check.a-zone-moves-while-laid-out
  marks.anything-can-happen-in-the-middle-of-a-check
  (clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard)
  4
  ((((:move 5 6)) :appearance 0 ((:space 6 500)) 0)
   (nil :layout 1 ((:move 5 1)) 0)))

(define-regression marks.anything-can-happen-in-the-middle-of-a-check.a-zone-moves-while-laid-out-in-the-walk
  marks.anything-can-happen-in-the-middle-of-a-check
  (clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard)
  1000
  ((((:move 5 6)) :appearance 0 ((:space 6 500)) 0)
   (nil :layout 1 ((:move 5 1)) 0)))

(define-regression marks.anything-can-happen-in-the-middle-of-a-check.a-zone-is-placed-while-laid-out
  marks.anything-can-happen-in-the-middle-of-a-check
  (clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard)
  4
  ((nil :layout 2 ((:place 3 3)) 1)))

(define-regression marks.anything-can-happen-in-the-middle-of-a-check.a-zone-is-placed-while-laid-out-in-the-walk
  marks.anything-can-happen-in-the-middle-of-a-check
  (clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard)
  1000
  ((nil :layout 2 ((:place 3 3)) 1)))

(define-regression marks.anything-can-happen-in-the-middle-of-a-check.a-spacer-grows-while-laid-out
  marks.anything-can-happen-in-the-middle-of-a-check
  (clim3:bboard clim3:bboard clim3:vbox clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard)
  4
  ((((:move 4 6)) :layout 1 ((:space 2 5)) 0)))

(define-regression marks.anything-can-happen-in-the-middle-of-a-check.a-spacer-grows-while-laid-out-in-the-walk
  marks.anything-can-happen-in-the-middle-of-a-check
  (clim3:bboard clim3:bboard clim3:vbox clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard)
  1000
  ((((:move 4 6)) :layout 1 ((:space 2 5)) 0)))

(define-regression marks.anything-can-happen-in-the-middle-of-a-check.a-zone-loses-its-marks-while-laid-out
  marks.anything-can-happen-in-the-middle-of-a-check
  (clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard)
  4
  ((nil :appearance 0 ((:move 4 0)) 1)
   (nil :layout 1 ((:class 2 bare-wrap)) 0)))

(define-regression marks.anything-can-happen-in-the-middle-of-a-check.a-zone-loses-its-marks-while-laid-out-in-the-walk
  marks.anything-can-happen-in-the-middle-of-a-check
  (clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard)
  1000
  ((nil :appearance 0 ((:move 4 0)) 1)
   (nil :layout 1 ((:class 2 bare-wrap)) 0)))

(define-regression marks.anything-can-happen-in-the-middle-of-a-check.updated-from-inside
  marks.anything-can-happen-in-the-middle-of-a-check
  (clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard)
  4
  ((((:move 4 0)) :appearance 3 ((:place 5 3) (:update 1)) 1)))

(define-regression marks.anything-can-happen-in-the-middle-of-a-check.updated-from-inside-in-the-walk
  marks.anything-can-happen-in-the-middle-of-a-check
  (clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard)
  1000
  ((((:move 4 0)) :appearance 3 ((:place 5 3) (:update 1)) 1)))

(define-regression marks.anything-can-happen-in-the-middle-of-a-check.a-bboard-grows-while-laid-out
  marks.anything-can-happen-in-the-middle-of-a-check
  (clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard)
  4
  ((((:move 4 0)) :appearance 0 nil 0)
   (nil :layout 1 ((:space 7 500)) 0)))

(define-regression marks.anything-can-happen-in-the-middle-of-a-check.a-bboard-grows-while-laid-out-in-the-walk
  marks.anything-can-happen-in-the-middle-of-a-check
  (clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard)
  1000
  ((((:move 4 0)) :appearance 0 nil 0)
   (nil :layout 1 ((:space 7 500)) 0)))

(define-regression marks.anything-can-happen-in-the-middle-of-a-check.updated-from-inside-after-growing
  marks.anything-can-happen-in-the-middle-of-a-check
  (clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard)
  4
  ((((:detach 4)) :appearance 3 ((:space 3 5) (:update 1)) 1)))

(define-regression marks.anything-can-happen-in-the-middle-of-a-check.updated-from-inside-after-growing-in-the-walk
  marks.anything-can-happen-in-the-middle-of-a-check
  (clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard)
  1000
  ((((:detach 4)) :appearance 3 ((:space 3 5) (:update 1)) 1)))

(define-regression marks.anything-can-happen-in-the-middle-of-a-check.a-zone-loses-its-marks-while-painted
  marks.anything-can-happen-in-the-middle-of-a-check
  (clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard)
  4
  ((nil :appearance 0 nil 0) (nil :paint 0 ((:class 3 bare-wrap) (:update 1)) 1)))

(define-regression marks.anything-can-happen-in-the-middle-of-a-check.a-zone-loses-its-marks-while-painted-in-the-walk
  marks.anything-can-happen-in-the-middle-of-a-check
  (clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard)
  1000
  ((nil :appearance 0 nil 0) (nil :paint 0 ((:class 3 bare-wrap) (:update 1)) 1)))

(define-regression marks.anything-can-happen-in-the-middle-of-a-round.a-zone-without-marks-moves
  marks.anything-can-happen-in-the-middle-of-a-round
  (clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard)
  4
  ((((:class 3 bare-wrap)) :appearance 0 nil 0)
   (((:detach 4)) :appearance 0 ((:move 3 0) (:update 0)) 1)))

(define-regression marks.anything-can-happen-in-the-middle-of-a-round.a-zone-without-marks-moves-in-the-walk
  marks.anything-can-happen-in-the-middle-of-a-round
  (clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard)
  1000
  ((((:class 3 bare-wrap)) :appearance 0 nil 0)
   (((:detach 4)) :appearance 0 ((:move 3 0) (:update 0)) 1)))

(define-regression marks.anything-can-happen-in-the-middle-of-a-round.a-child-is-painted-before-it-has-a-place
  marks.anything-can-happen-in-the-middle-of-a-round
  (clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:hbox clim3:bboard clim3:bboard)
  4
  ((nil :appearance 0 nil 0) (((:detach 3) (:move 6 5)) :appearance 0 ((:move 3 5)) 1)))

(define-regression marks.anything-can-happen-in-the-middle-of-a-round.a-child-is-painted-before-it-has-a-place-in-the-walk
  marks.anything-can-happen-in-the-middle-of-a-round
  (clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:hbox clim3:bboard clim3:bboard)
  1000
  ((nil :appearance 0 nil 0) (((:detach 3) (:move 6 5)) :appearance 0 ((:move 3 5)) 1)))

(define-regression marks.anything-can-happen-in-the-middle-of-a-round.a-tile-is-painted-before-it-has-a-place
  marks.anything-can-happen-in-the-middle-of-a-round
  (clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:hbox)
  4
  ((nil :appearance 0 ((:update 0) (:detach 0)) 1) (((:move 4 0)) :appearance 0 nil 0)
   (((:move 1 1)) :appearance 0 ((:move 0 7)) 0)))

(define-regression marks.anything-can-happen-in-the-middle-of-a-round.a-tile-is-painted-before-it-has-a-place-in-the-walk
  marks.anything-can-happen-in-the-middle-of-a-round
  (clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:hbox)
  1000
  ((nil :appearance 0 ((:update 0) (:detach 0)) 1) (((:move 4 0)) :appearance 0 nil 0)
   (((:move 1 1)) :appearance 0 ((:move 0 7)) 0)))

(define-regression marks.anything-can-happen-in-the-middle-of-a-round.a-tile-is-painted-before-it-has-a-height
  marks.anything-can-happen-in-the-middle-of-a-round
  (clim3:hbox clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:vbox clim3:bboard clim3:bboard)
  4
  ((((:move 2 0)) :appearance 0 nil 0) (((:move 1 5)) :appearance 0 nil 0)
   (((:detach 1)) :appearance 0 nil 0) (((:move 4 0)) :appearance 0 ((:move 1 6)) 0)))

(define-regression marks.anything-can-happen-in-the-middle-of-a-round.a-tile-is-painted-before-it-has-a-height-in-the-walk
  marks.anything-can-happen-in-the-middle-of-a-round
  (clim3:hbox clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:vbox clim3:bboard clim3:bboard)
  1000
  ((((:move 2 0)) :appearance 0 nil 0) (((:move 1 5)) :appearance 0 nil 0)
   (((:detach 1)) :appearance 0 nil 0) (((:move 4 0)) :appearance 0 ((:move 1 6)) 0)))

(define-regression marks.anything-can-happen-in-the-middle-of-a-round.a-container-is-painted-before-it-has-a-place
  marks.anything-can-happen-in-the-middle-of-a-round
  (clim3:vbox clim3:bboard clim3:bboard clim3:bboard clim3:hbox clim3:bboard clim3:hbox clim3:bboard)
  4
  ((nil :appearance 0 nil 0) (((:move 4 0) (:detach 6)) :appearance 0 ((:move 6 4)) 1)))

(define-regression marks.anything-can-happen-in-the-middle-of-a-round.a-container-is-painted-before-it-has-a-place-in-the-walk
  marks.anything-can-happen-in-the-middle-of-a-round
  (clim3:vbox clim3:bboard clim3:bboard clim3:bboard clim3:hbox clim3:bboard clim3:hbox clim3:bboard)
  1000
  ((nil :appearance 0 nil 0) (((:move 4 0) (:detach 6)) :appearance 0 ((:move 6 4)) 1)))

(define-regression marks.anything-can-happen-in-the-middle-of-a-check.laid-out-after-a-disturbance
  marks.anything-can-happen-in-the-middle-of-a-check
  (clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard)
  4
  ((nil :appearance 2 ((:class 3 bare-wrap) (:update 1) (:color 3 0)) 1)))

(define-regression marks.anything-can-happen-in-the-middle-of-a-check.laid-out-after-a-disturbance-in-the-walk
  marks.anything-can-happen-in-the-middle-of-a-check
  (clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard)
  1000
  ((nil :appearance 2 ((:class 3 bare-wrap) (:update 1) (:color 3 0)) 1)))

(define-regression marks.anything-can-happen-in-the-middle-of-a-check.a-zone-that-is-not-visible-loses-its-marks
  marks.anything-can-happen-in-the-middle-of-a-check
  (clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard)
  4
  ((((:place 5 500)) :appearance 0 nil 0) (nil :layout 1 ((:class 5 bare-wrap)) 1)))

(define-regression marks.anything-can-happen-in-the-middle-of-a-check.a-zone-that-is-not-visible-loses-its-marks-in-the-walk
  marks.anything-can-happen-in-the-middle-of-a-check
  (clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard)
  1000
  ((((:place 5 500)) :appearance 0 nil 0) (nil :layout 1 ((:class 5 bare-wrap)) 1)))

(define-regression marks.the-walk-goes-on-when-a-zone-becomes-visible.pinned
  marks.the-walk-goes-on-when-a-zone-becomes-visible 3 t)

(define-regression limits.ordinary-windows-paint-nothing-again.cell
  limits.ordinary-windows-paint-nothing-again :cell t 20)

(define-regression limits.ordinary-windows-paint-nothing-again.scroll
  limits.ordinary-windows-paint-nothing-again :scroll t 20)

(define-regression limits.ordinary-windows-paint-nothing-again.chat
  limits.ordinary-windows-paint-nothing-again :chat t 20)

(define-regression limits.ordinary-windows-paint-nothing-again.typing
  limits.ordinary-windows-paint-nothing-again :typing t 20)

(define-regression limits.ordinary-windows-paint-nothing-again.slider
  limits.ordinary-windows-paint-nothing-again :slider t 20)

(define-regression limits.ordinary-windows-paint-nothing-again.buttons
  limits.ordinary-windows-paint-nothing-again :buttons t 20)

(define-regression marks.a-mark-in-another-window-paints-nothing-again.three-times
  marks.a-mark-in-another-window-paints-nothing-again 3)

(define-regression marks.the-check-finds-a-place-that-nobody-can-see.not-noted
  marks.the-check-finds-a-place-that-nobody-can-see 1 nil nil)

(define-regression marks.the-check-finds-a-place-that-nobody-can-see.in-a-hidden-zone
  marks.the-check-finds-a-place-that-nobody-can-see 1 nil t)

(define-regression marks.whatever-comes-into-view-is-laid-out.changed-out-of-view
  marks.whatever-comes-into-view-is-laid-out
  ((:row 20 9 t) (:scroll 20 1 t)))

(define-regression marks.whatever-comes-into-view-is-laid-out.asked-row
  marks.whatever-comes-into-view-is-laid-out
  ((:outside 3 1 nil) (:scroll 20 1 t)))

(define-regression marks.whatever-comes-into-view-is-laid-out.only-moved
  marks.whatever-comes-into-view-is-laid-out
  ((:row 20 9 nil) (:panel 2 5 t) (:scroll 20 1 nil) (:panel 2 9 t)))

(define-regression marks.whatever-comes-into-view-is-laid-out.interrupted
  marks.whatever-comes-into-view-is-laid-out
  ((:row 2 9 nil) (:interrupt 0 1 nil) (:panel 2 5 t)))

(define-regression marks.whatever-comes-into-view-is-laid-out.interrupted-and-scrolled
  marks.whatever-comes-into-view-is-laid-out
  ((:row 20 9 nil) (:interrupt 0 1 nil) (:scroll 20 1 t)))

(define-regression limits.one-change-costs-the-same-among-many.layouts
  limits.one-change-costs-the-same-among-many :vbox 0 :child)

(define-regression marks.anything-can-happen-in-the-middle-of-a-check.two-readers
  marks.anything-can-happen-in-the-middle-of-a-check
  (clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard)
  4
  ((((:move 4 0) (:reconnect 0)) :appearance 0 nil 0)
   (((:move 3 0)) :layout 1
    ((:move 2 6) (:class 3 reads-what-is-before) (:class 2 reads-what-is-before)) 0)))

(define-regression marks.anything-can-happen-in-the-middle-of-a-check.two-readers-in-a-row
  marks.anything-can-happen-in-the-middle-of-a-check
  (clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard)
  4
  ((((:update 1) (:move 2 4)) :appearance 0 nil 0)
   (nil :layout 2 ((:class 3 reads-what-is-before) (:class 2 reads-what-is-before)) 1)))

(define-regression marks.an-image-does-not-hide-who-must-be-asked.zone
  marks.an-image-does-not-hide-who-must-be-asked :zone ((t 5)))

(define-regression marks.an-image-does-not-hide-who-must-be-asked.slider
  marks.an-image-does-not-hide-who-must-be-asked :slider ((t 5)))

(define-regression marks.an-image-does-not-hide-who-must-be-asked.child
  marks.an-image-does-not-hide-who-must-be-asked :child ((t 5)))

(define-regression marks.anything-can-happen-in-the-middle-of-a-round.reads-what-is-before
  marks.anything-can-happen-in-the-middle-of-a-round
  (clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard)
  4
  ((((:class 4 reads-what-is-before)) :appearance 0 nil 0)))

(define-regression marks.anything-can-happen-in-the-middle-of-a-check.another-class-in-a-layout
  marks.anything-can-happen-in-the-middle-of-a-check
  (clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard)
  4
  ((nil :layout 0 ((:class 5 clim3:wrap)) 1)))

(define-regression marks.anything-can-happen-in-the-middle-of-a-check.updated-while-laid-out
  marks.anything-can-happen-in-the-middle-of-a-check
  (clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard clim3:bboard)
  4
  ((nil :appearance 0 nil 0)
   (nil :layout 2 ((:move 7 3) (:update 1) (:move 7 6) (:image 1)) 1)))

(define-regression marks.an-undeclared-layout-comes-after-the-zones-before-it.sibling
  marks.an-undeclared-layout-comes-after-the-zones-before-it (9) 0 0 0 :vbox)

(define-regression marks.an-undeclared-layout-comes-after-the-zones-before-it.deeper
  marks.an-undeclared-layout-comes-after-the-zones-before-it (9) 2 0 1 :vbox)

(define-regression marks.an-undeclared-layout-comes-after-the-zones-before-it.less-deep
  marks.an-undeclared-layout-comes-after-the-zones-before-it (9 3) 0 2 1 :vbox)

(define-regression marks.an-undeclared-layout-comes-after-the-zones-before-it.on-top
  marks.an-undeclared-layout-comes-after-the-zones-before-it (9) 0 0 1 :pile)

(define-regression marks.an-undeclared-layout-comes-after-the-zones-before-it.in-a-layer
  marks.an-undeclared-layout-comes-after-the-zones-before-it (9) 0 0 1 :window)

(define-regression marks.new-contents-are-noticed.changed
  marks.new-contents-are-noticed :changed 3)

(define-regression marks.new-contents-are-noticed.replaced
  marks.new-contents-are-noticed :replaced 3)

(define-regression marks.new-contents-are-noticed.all-new
  marks.new-contents-are-noticed :all-new 3)

(define-regression marks.the-way-of-updating-changes.interrupted
  marks.the-way-of-updating-changes (:scroll :scroll :scroll :interrupt :scroll :caret :caret) 28)

(define-regression marks.the-way-of-updating-changes.detached
  marks.the-way-of-updating-changes (:scroll :scroll :scroll :detach :caret :detach :scroll :row)
  70)

(define-regression marks.scrolling-is-noticed.narrow
  marks.scrolling-is-noticed 28 4)

(define-regression marks.scrolling-below-the-pointer-is-noticed-once.one-row
  marks.scrolling-below-the-pointer-is-noticed-once 5 nil)

(define-regression marks.scrolling-below-the-pointer-is-noticed-once.chat
  marks.scrolling-below-the-pointer-is-noticed-once 5 t)

(define-regression marks.many-children-change-at-once.more-than-are-entered
  marks.many-children-change-at-once 17 0 (:all) nil)

(define-regression marks.new-zones-have-no-node-after-an-interruption.on-both-sides
  marks.new-zones-have-no-node-after-an-interruption 1 1 1)

(define-regression marks.zones-lead-to-their-nodes.out-of-the-window
  marks.zones-lead-to-their-nodes ((:move 1 3 nil)))

(define-regression marks.zones-lead-to-their-nodes.detached
  marks.zones-lead-to-their-nodes ((:attach 2 0 nil) (:attach 2 0 nil)))

;; Tile 1 leaves the window in an update that is interrupted, so nobody takes the node
;; of the skeleton that is given up.
(define-regression marks.zones-lead-to-their-nodes.interrupted
  marks.zones-lead-to-their-nodes ((:move 1 3 0)))

(define-regression marks.undeclared-classes-are-asked.looks
  marks.undeclared-classes-are-asked (:library-look :look :mixed) 2 (3 4))

(define-regression marks.undeclared-classes-are-asked.children
  marks.undeclared-classes-are-asked (:sprawl :place) 1 (3 5))

(define-regression marks.undeclared-classes-are-asked.places
  marks.undeclared-classes-are-asked (:place) 0 (3))

(define-regression marks.undeclared-classes-are-asked.layouts
  marks.undeclared-classes-are-asked (:layout :children) 0 (3))

(define-regression marks.what-must-be-asked-can-change.method-after-function
  marks.what-must-be-asked-can-change (:function :method) 1)

(define-regression marks.what-must-be-asked-can-change.class-after-function
  marks.what-must-be-asked-can-change (:command :function :class) 3)

(define-regression marks.a-menu-bar-is-dimmed-when-it-changes.once
  marks.a-menu-bar-is-dimmed-when-it-changes nil (nil))

(define-regression color.equal-inks-look-unchanged.first-color
  color.equal-inks-look-unchanged 0 0)

(define-regression marks.changes-made-while-asking-are-shown.color-elsewhere
  marks.changes-made-while-asking-are-shown ((0 :appearance 6 4)))

(define-regression marks.changes-made-while-asking-are-shown.color-before
  marks.changes-made-while-asking-are-shown ((3 :appearance 0 4)))

(define-regression marks.changes-during-an-update-are-shown.late-layout
  marks.changes-during-an-update-are-shown ((0 0 2 :before-layout 2 1 :change 0 0)))

(define-regression marks.a-mark-without-a-difference-paints-nothing.masked
  marks.a-mark-without-a-difference-paints-nothing 0 0 t t)

(define-regression marks.only-marked-hierarchies-are-built.follow-scroll
  marks.only-marked-hierarchies-are-built (:follow-scroll 0 nil))

(define-regression marks.only-marked-hierarchies-are-built.marks-that-stay
  marks.only-marked-hierarchies-are-built
  (:hbox 0 nil (:shadowed 0 nil (:paragraph 0 nil (:spacer 0 nil)))))

(define-regression marks.only-marked-hierarchies-are-built.marked-when-asked
  marks.only-marked-hierarchies-are-built
  (:brick 0 nil (:square 0 nil (:paragraph 0 nil (:spacer 0 nil)))))

(define-regression damage.equals-a-complete-repaint.masked-in-a-follow-scroll
  damage.equals-a-complete-repaint
  (:hbox 0 nil (:hbox 0 nil (:follow-scroll 0 nil (:masked 0 nil)))) nil 60 40 1)

(define-regression marks.what-must-be-asked-can-change.command
  marks.what-must-be-asked-can-change (:command) 1)

(define-regression marks.what-must-be-asked-can-change.method
  marks.what-must-be-asked-can-change (:method) 1)

(define-regression marks.what-must-be-asked-can-change.class
  marks.what-must-be-asked-can-change (:class :disable) 1)

(define-regression marks.the-check-finds-a-change-that-was-not-noted.deep
  marks.the-check-finds-a-change-that-was-not-noted 1 3 nil)

;;; The arguments of a step: a change and its number, the hooked zone, the moment,
;;; the change that it makes and its number, the effect, the pointer.
(define-regression marks.changes-during-an-update-are-shown.in-paint
  marks.changes-during-an-update-are-shown
  ((0 1 1 :before-paint 6 2 :change 1 1) (0 2 1 :after-paint 6 3 :change 1 1)
   (0 3 1 :after-paint 0 4 :change 1 1)))

(define-regression marks.changes-during-an-update-are-shown.in-a-look
  marks.changes-during-an-update-are-shown
  ((0 1 2 :appearance 0 2 :change 1 1) (0 2 4 :appearance 8 3 :change 1 1)
   (0 3 2 :appearance 5 3 :change 1 1) (0 4 1 :appearance 2 5 :change 1 1)))

(define-regression marks.changes-during-an-update-are-shown.in-a-layout
  marks.changes-during-an-update-are-shown
  ((0 1 2 :before-layout 0 2 :change 1 1) (0 2 4 :after-layout 2 3 :change 1 1)))

(define-regression marks.changes-during-an-update-are-shown.in-a-layout-that-has-passed-by
  marks.changes-during-an-update-are-shown ((3 1 0 :before-layout 0 2 :change 1 1)))

(define-regression marks.changes-during-an-update-are-shown.after-an-error
  marks.changes-during-an-update-are-shown
  ((0 1 0 :before-layout 0 0 :error 1 1) (6 2 0 :appearance 0 0 :error 1 1)
   (3 3 0 :before-paint 0 0 :error 1 1) (9 1 5 :active 0 0 :error 1 1)))

(define-regression marks.nothing-is-kept.list
  marks.nothing-is-kept :vbox t 100000)

(define-regression marks.nothing-is-kept.tree
  marks.nothing-is-kept :vtree nil 100000)

(define-regression marks.nothing-is-kept.invisible-tree
  marks.nothing-is-kept :vtree t 20000)

(define-regression marks.nothing-is-kept.wrap
  marks.nothing-is-kept :wrap nil 100000)

(define-regression marks.reviewed-programs-show-what-is-new.place-outside-the-window
  marks.reviewed-programs-show-what-is-new :place-outside-the-window)

(define-regression marks.reviewed-programs-show-what-is-new.method-for-integers
  marks.reviewed-programs-show-what-is-new :method-for-integers)

(define-regression marks.reviewed-programs-show-what-is-new.method-for-functions
  marks.reviewed-programs-show-what-is-new :method-for-functions)

(define-regression marks.reviewed-programs-show-what-is-new.ink
  marks.reviewed-programs-show-what-is-new :ink)

(define-regression marks.reviewed-programs-show-what-is-new.scale-factor
  marks.reviewed-programs-show-what-is-new :scale-factor)

(define-regression marks.reviewed-programs-show-what-is-new.color
  marks.reviewed-programs-show-what-is-new :color)

(define-regression marks.reviewed-programs-show-what-is-new.pixels
  marks.reviewed-programs-show-what-is-new :pixels)

(define-regression marks.reviewed-programs-show-what-is-new.baseline-in-a-tree
  marks.reviewed-programs-show-what-is-new :baseline-in-a-tree)

(define-regression marks.reviewed-programs-show-what-is-new.baseline-in-a-scroller
  marks.reviewed-programs-show-what-is-new :baseline-in-a-scroller)

(define-regression marks.reviewed-programs-show-what-is-new.root-without-marks
  marks.reviewed-programs-show-what-is-new :root-without-marks)

(define-regression marks.reviewed-programs-show-what-is-new.theme-changed-by-a-layout
  marks.reviewed-programs-show-what-is-new :theme-changed-by-a-layout)

(define-regression marks.reviewed-programs-show-what-is-new.theme-changed-by-painting
  marks.reviewed-programs-show-what-is-new :theme-changed-by-painting)

(define-regression marks.reviewed-programs-show-what-is-new.theme-reinitialized
  marks.reviewed-programs-show-what-is-new :theme-reinitialized)

(define-regression marks.reviewed-programs-show-what-is-new.theme-of-another-class
  marks.reviewed-programs-show-what-is-new :theme-of-another-class)

(define-regression marks.reviewed-programs-show-what-is-new.another-function
  marks.reviewed-programs-show-what-is-new :another-function)

(define-regression marks.reviewed-programs-show-what-is-new.class-without-marks
  marks.reviewed-programs-show-what-is-new :class-without-marks)

(define-regression marks.reviewed-programs-show-what-is-new.layers-in-another-order
  marks.reviewed-programs-show-what-is-new :layers-in-another-order)

(define-regression marks.reviewed-programs-show-what-is-new.opacities
  marks.reviewed-programs-show-what-is-new :opacities)

(define-regression marks.reviewed-programs-show-what-is-new.pixels-of-an-image
  marks.reviewed-programs-show-what-is-new :pixels-of-an-image)

(define-regression marks.reviewed-programs-show-what-is-new.pixels-of-a-tile
  marks.reviewed-programs-show-what-is-new :pixels-of-a-tile)

(define-regression marks.reviewed-programs-show-what-is-new.path-of-a-figure
  marks.reviewed-programs-show-what-is-new :path-of-a-figure)

(define-regression marks.reviewed-programs-show-what-is-new.default-style-of-a-text
  marks.reviewed-programs-show-what-is-new :default-style-of-a-text)

(define-regression marks.reviewed-programs-show-what-is-new.default-style-of-a-paragraph
  marks.reviewed-programs-show-what-is-new :default-style-of-a-paragraph)

(define-regression marks.reviewed-programs-show-what-is-new.default-style-in-a-box
  marks.reviewed-programs-show-what-is-new :default-style-in-a-box)

(define-regression typed-input.a-removed-pane-is-not-used.at-once
  typed-input.a-removed-pane-is-not-used 0)

(define-regression typein.nothing-is-left-behind.pointing-inside-typing
  typein.nothing-is-left-behind ((:ask 0) (:ask 2) (:list 0)))

(define-regression typein.nothing-is-left-behind.modal
  typein.nothing-is-left-behind
  ((:ask 0) (:modal) (:ask 1) (:list 3) (:key (#\Esc)) (:ask 0) (:throw)))

(define-regression typein.nothing-is-left-behind.long-output
  typein.nothing-is-left-behind ((:list 30) (:ask 0) (:resize 200 60) (:answer 0)))

(define-regression typein.gives-the-focus-back.two-questions
  typein.gives-the-focus-back t (0 1) :type)

(define-regression typein.every-answer-can-be-reached.last-row
  typein.every-answer-can-be-reached 40 39 150 1)

(define-regression dialogs.only-the-contents-matter.a-field-comes-back
  dialogs.only-the-contents-matter t nil
  ((:set 1) (:focus 1) (:type 1) (:set 0) (:set 1) (:finish)))

(define-regression dialogs.only-the-contents-matter.supplied-objects
  dialogs.only-the-contents-matter t nil
  ((:supply 0) (:focus 1) (:supply 6) (:key (#\Tab)) (:supply 7)))

(define-regression dialogs.only-the-contents-matter.keys-in-a-flat-dialog
  dialogs.only-the-contents-matter nil nil ((:type 6) (:type 7) (:key (#\Tab)) (:type 6)))

(define-regression dialogs.only-the-contents-matter.moving-the-caret
  dialogs.only-the-contents-matter t nil ((:type 6) (:key (:left)) (:key (:left))))

(define-regression dialogs.only-the-contents-matter.a-new-field-after-done
  dialogs.only-the-contents-matter t nil ((:finish) (:set 2)))

(define-regression dialogs.only-the-contents-matter.refused
  dialogs.only-the-contents-matter nil t ((:set 2) (:focus 1) (:type 6) (:finish)))

(define-regression dialogs.only-the-contents-matter.fields-that-a-default-calls-for
  dialogs.only-the-contents-matter t nil ((:key (:left))))

(define-regression dialogs.only-the-contents-matter.no-field-has-the-focus
  dialogs.only-the-contents-matter nil nil ((:key (#\Tab :shift)) (:key (:left))))

(define-regression dialogs.only-the-contents-matter.return-on-the-cancel-button
  dialogs.only-the-contents-matter nil nil
  ((:key (#\Tab)) (:key (#\Tab :shift)) (:key (#\Tab :shift)) (:key (#\Return))))

(define-regression dialogs.new-objects-for-the-same-text.same-type
  dialogs.new-objects-for-the-same-text (1 2) nil)

(define-regression dialogs.new-objects-for-the-same-text.another-type
  dialogs.new-objects-for-the-same-text (1 2) t)

(define-regression dialogs.each-style-shows-the-value.nothing-chosen
  dialogs.each-style-shows-the-value 1 0 t ())

(define-regression dialogs.each-style-shows-the-value.operating-a-gadget
  dialogs.each-style-shows-the-value 0 0 t ((:key (#\Space))))

(define-regression dialogs.each-style-shows-the-value.the-menu-of-an-old-gadget
  dialogs.each-style-shows-the-value 1 1 nil
  ((:key (:down)) (:key (:down)) (:style 6) (:key (#\Space))))

(define-regression dialogs.each-style-shows-the-value.from-a-gadget-to-a-text
  dialogs.each-style-shows-the-value 1 0 t ((:set 1) (:style 3) (:style 1)))

(define-regression dialogs.the-hint-has-the-prompt.text
  dialogs.the-hint-has-the-prompt "Age" nil)

(define-regression dialogs.the-hint-has-the-prompt.gadget
  dialogs.the-hint-has-the-prompt "Age:" t)

(define-regression dialogs.a-gadget-with-several-parts.second-part
  dialogs.a-gadget-with-several-parts t t)

(define-regression dialogs.return-goes-to-what-is-missing.before-it
  dialogs.return-goes-to-what-is-missing (t nil t nil) 3)

(define-regression dialogs.return-goes-to-what-is-missing.nothing
  dialogs.return-goes-to-what-is-missing (nil nil) 0)

(define-regression dialogs.every-place-is-left-clean.left-alone
  dialogs.every-place-is-left-clean :edge :escape nil)

(define-regression dialogs.every-place-is-left-clean.window-closed
  dialogs.every-place-is-left-clean :edge :lost nil)

(define-regression dialogs.every-place-is-left-clean.nested-windows
  dialogs.every-place-is-left-clean :window :lost t)

(define-regression dialogs.every-place-is-left-clean.place-removed
  dialogs.every-place-is-left-clean :place :lost nil)

(define-regression dialogs.every-place-is-left-clean.nested-in-a-place
  dialogs.every-place-is-left-clean :place :cancel t)

(define-regression dialogs.every-place-is-left-clean.return-in-a-place
  dialogs.every-place-is-left-clean :place :finish nil)

(define-regression dialogs.every-place-is-left-clean.outer-request
  dialogs.every-place-is-left-clean :edge :supply nil)

(define-regression dialogs.every-place-is-left-clean.outer-request-from-a-window
  dialogs.every-place-is-left-clean :window :supply t)

(define-regression dialogs.an-update-leaves-the-place-alone.twice
  dialogs.an-update-leaves-the-place-alone (1 2))

(define-regression dialogs.the-parts-stay-together.edge
  dialogs.the-parts-stay-together :edge 5120 1440)

(define-regression dialogs.the-parts-stay-together.window
  dialogs.the-parts-stay-together :window 5120 1440)

(define-regression dialogs.the-parts-stay-together.place
  dialogs.the-parts-stay-together :place 5120 1440)

(define-regression dialogs.only-the-contents-matter.fields-go-away
  dialogs.only-the-contents-matter t nil ((:focus 11) (:key (#\Tab)) (:set 0)))

(define-regression dialogs.what-has-the-focus-can-be-seen.first-field
  dialogs.what-has-the-focus-can-be-seen :edge 1 (100))

(define-regression dialogs.what-has-the-focus-can-be-seen.window
  dialogs.what-has-the-focus-can-be-seen :window 8 (:next :next :next :next :next 200 :next))

(define-regression dialogs.what-has-the-focus-can-be-seen.buttons
  dialogs.what-has-the-focus-can-be-seen :window 6 (200 :previous :previous 150 600 120))

(define-regression dialogs.what-has-the-focus-can-be-seen.place
  dialogs.what-has-the-focus-can-be-seen :place 12 (150 :previous :next :next))

(define-regression dialogs.an-edge-moves-with-its-texts.nothing-typed
  dialogs.an-edge-moves-with-its-texts ())

(define-regression dialogs.an-edge-moves-with-its-texts.something-typed
  dialogs.an-edge-moves-with-its-texts (0 1))

(define-regression dialogs.nothing-is-left-behind.nested
  dialogs.nothing-is-left-behind :finish t)

(define-regression dialogs.nothing-is-left-behind.window-closed
  dialogs.nothing-is-left-behind :close nil)

(define-regression dialogs.nothing-is-left-behind.error
  dialogs.nothing-is-left-behind :error t)

(define-regression typein.goes-to-another-window.typed-text
  typein.goes-to-another-window "42" nil)

(define-regression typein.shows-what-is-needed.prompt-in-a-pane
  typein.shows-what-is-needed 2 :documentation nil)

(define-regression typein.shows-what-is-needed.prompt-pane
  typein.shows-what-is-needed 2 :prompt nil)

(define-regression typein.shows-what-is-needed.prompt-pane-of-another-application
  typein.shows-what-is-needed 2 :other-prompt nil)

(define-regression typein.the-next-input-hides-the-output.space
  typein.the-next-input-hides-the-output 1 nil (:key (#\Space)))

(define-regression typein.the-next-input-hides-the-output.held-key
  typein.the-next-input-hides-the-output 1 nil (:repeat (#\x)))

(define-regression typein.the-next-input-hides-the-output.scrolled
  typein.the-next-input-hides-the-output 30 nil (:key (#\Space)))

(define-regression typein.the-output-helps-to-answer.after-typing
  typein.the-output-helps-to-answer 3 1 ("A") :click)

(define-regression typein.the-output-is-as-high-as-needed.hidden-meanwhile
  typein.the-output-is-as-high-as-needed (3 2) (t nil) nil)

(define-regression typein.the-output-is-as-high-as-needed.left
  typein.the-output-is-as-high-as-needed (3) (nil) t)

(define-regression typein.a-press-in-the-output-is-for-what-is-there.dragged
  typein.a-press-in-the-output-is-for-what-is-there 2 2)

(define-regression application.runs-and-exits-like-model.question
  application.runs-and-exits-like-model ((:ask 0) (:supply 0) (:ask 0) (:escape 0)) nil nil)

(define-regression application.runs-and-exits-like-model.key-of-a-command-while-asking
  application.runs-and-exits-like-model ((:ask 0) (:fail 0)) nil nil)

(define-regression damage.equals-a-complete-repaint.pane-without-a-field
  damage.equals-a-complete-repaint
  (:hbox 0 nil (:sponge 0 nil (:hbox 0 nil (:interactor-pane 0 nil))))
  ((:hide 26) (:edit (:insert 0 1 (:paragraph 0 nil (:spacer 0 nil))))) 60 40 1)

(define-regression update.a-change-of-both-sprawls-forgets-the-height-once.new-width
  update.a-change-of-both-sprawls-forgets-the-height-once 60)

(define-regression update.a-flow-forgets-the-height-for-the-old-spacing.same-width
  update.a-flow-forgets-the-height-for-the-old-spacing 50 20)

(define-regression update.the-length-of-a-vector-is-part-of-the-description.fill-pointer
  update.the-length-of-a-vector-is-part-of-the-description 1 2)

(define-regression update.a-description-can-be-circular.one-cons
  update.a-description-can-be-circular 0 1)

(define-regression update.successor-finds-the-last-zone-of-a-long-list.first-missed
  update.successor-finds-the-last-zone-of-a-long-list 1000 :proper)

(define-regression update.successor-finds-the-last-zone-of-a-long-list.circular
  update.successor-finds-the-last-zone-of-a-long-list 1001 :circular)

(define-regression update.successor-replaces-zones-in-sequences.adjustable-vector
  update.successor-replaces-zones-in-sequences :adjustable (:zone :atom) :nil 0)

(define-regression update.successor-replaces-zones-in-sequences.dotted-tail
  update.successor-replaces-zones-in-sequences :simple (:atom :zone) :zone 0)

(define-regression update.successor-replaces-zones-in-sequences.zone-only-in-tail
  update.successor-replaces-zones-in-sequences :simple (:atom) :zone 0)

(define-regression update.successor-replaces-zones-in-sequences.circular
  update.successor-replaces-zones-in-sequences :fill-pointer (:atom :zone :atom) :cycle 1)

(define-regression pdf.clipped-and-scaled-zones-are-single-rows.vscroll
  pdf.clipped-and-scaled-zones-are-single-rows :vscroll 10 30 15 40 20 3/2)

(define-regression pdf.clipped-and-scaled-zones-are-single-rows.window
  pdf.clipped-and-scaled-zones-are-single-rows :window 10 30 15 40 0 3/2)

(define-regression pdf.clipped-and-scaled-zones-are-single-rows.scaled
  pdf.clipped-and-scaled-zones-are-single-rows :scaled 10 30 15 20 0 3/2)

(define-regression update.memo-stand-in-keeps-position-in-new-bboard.from-bboard
  update.memo-stand-in-keeps-position-in-new-bboard :bboard 5 8 25 30 -1 t)

(define-regression update.memo-stand-in-keeps-position-in-new-bboard.from-vbox
  update.memo-stand-in-keeps-position-in-new-bboard :vbox 0 0 25 30 1 t)

(define-regression menus.disabled-menu-bar-is-dimmed-and-inert.horizontal
  menus.disabled-menu-bar-is-dimmed-and-inert :horizontal nil nil :return)

(define-regression menus.disabled-menu-bar-is-dimmed-and-inert.vertical-disabled-command
  menus.disabled-menu-bar-is-dimmed-and-inert :vertical t t :down)

(define-regression listener.a-slot-keeps-its-object.cons
  listener.a-slot-keeps-its-object 17 25)

(define-regression modal.disconnect-dismisses-transient-above-other-layers.below-and-nested
  modal.disconnect-dismisses-transient-above-other-layers 1 1 t)

(define-regression input-contexts.accept-default-outside-type.string-nil
  input-contexts.accept-default-outside-type string nil)

(define-regression input-contexts.accept-default-outside-type.sequence-keyword
  input-contexts.accept-default-outside-type sequence :none)

(define-regression presentation-menus.sensitive-p-matches-press-or-menu.menu-only-without-menu
  presentation-menus.sensitive-p-matches-press-or-menu nil t nil nil)

(define-regression presentation-menus.sensitive-p-matches-press-or-menu.menu-only-with-menu
  presentation-menus.sensitive-p-matches-press-or-menu nil t t nil)

(define-regression modal.panes-made-with-make-instance-update.default-omitted
  modal.panes-made-with-make-instance-update :omitted (:empty) ((:context integer)))

(define-regression scaled.zero-size-zones-are-not-thin-and-stay-invisible.zero-width-unit-scale
  scaled.zero-size-zones-are-not-thin-and-stay-invisible 0 4 1)

(define-regression scaled.zero-size-zones-are-not-thin-and-stay-invisible.zero-height-half-scale
  scaled.zero-size-zones-are-not-thin-and-stay-invisible 3 0 1/2)

(define-regression damage.demo-monochrome-zones-have-known-appearance.lamp
  damage.demo-monochrome-zones-have-known-appearance :lamp t)

(define-regression damage.demo-monochrome-zones-have-known-appearance.waves
  damage.demo-monochrome-zones-have-known-appearance :waves t)

(define-regression damage.demo-monochrome-zones-have-known-appearance.measured-text
  damage.demo-monochrome-zones-have-known-appearance :measured-text t)

(define-regression damage.demo-monochrome-zones-have-known-appearance.cut-line
  damage.demo-monochrome-zones-have-known-appearance :cut-line t)

(define-regression cover.equals-painting-everything.translucent
  cover.equals-painting-everything
  (:empty) ((0 0 10 10 (:translucent 1 2))) ((0 0 5 5)) 10 10 1)

(define-regression cover.equals-painting-everything.pattern
  cover.equals-painting-everything
  (:empty) ((0 0 10 10 (:ink 1))) ((0 0 5 5)) 10 10 1)

(define-regression cover.equals-painting-everything.edge-between-pixels
  cover.equals-painting-everything
  (:empty) ((0 0 5 5 (:opaque 1))) ((0 0 7 7)) 10 10 5/4)

(define-regression cover.equals-painting-everything.part-of-the-damage
  cover.equals-painting-everything
  (:empty) ((0 0 4 4 (:opaque 1))) ((0 0 8 8)) 10 10 1)

(define-regression cover.equals-painting-everything.half
  cover.equals-painting-everything
  (:empty) ((0 0 10 10 (:half 1))) ((0 0 8 8)) 10 10 1)

(define-regression cover.equals-painting-everything.shutter
  cover.equals-painting-everything
  (:empty) ((0 0 10 10 (:shutter (:opaque 1)))) ((0 0 8 8)) 10 10 1)

;;; The other child has the pixel, but the narrow one is painted after it.
(define-regression cover.equals-painting-everything.thin
  cover.equals-painting-everything
  (:empty) ((0 0 9 8 (:hbox ((:brick 1 8 (:opaque 1)) (:brick 8 8 (:opaque 2))))))
  ((0 0 1 1) (0 0 2 2)) 4 4 1/2)

(define-regression cover.nothing-hidden-is-painted.nested
  cover.nothing-hidden-is-painted
  (:bboard ((0 0 (:brick 8 8 (:bboard ((0 0 (:brick 9 9 (:opaque 1)))
                                       (0 0 (:brick 9 9 (:opaque 2)))))))
            (0 0 (:brick 9 9 (:opaque 3)))))
  t ((1 1 5 5) (0 0 20 20)) 8 8 1)

(define-regression cover.rows-are-filled-once.two-rows
  cover.rows-are-filled-once
  2 3 t 1)

(define-regression runs.equal-the-glyphs.kerning
  runs.equal-the-glyphs
  ("AVaaa") 0 20)

(define-regression runs.equal-the-glyphs.little-kerning
  runs.equal-the-glyphs
  ("aja") 4 0)

(define-regression runs.equal-the-glyphs.other-fonts
  runs.equal-the-glyphs
  ("漢") 0 0)

(define-regression runs.parts-equal-the-whole.begins-before-the-damage
  runs.parts-equal-the-whole
  "aa" 3 -3 ((8 0 9 2)) 5 3/2)

(define-regression runs.blended-like-the-formula.ties
  runs.blended-like-the-formula
  2048 4096 0)

(define-regression cover.equals-painting-everything.image-with-holes
  cover.equals-painting-everything
  (:empty) ((0 0 9 9 (:image 9 9 1 2))) ((0 0 8 8)) 10 10 1)

(define-regression cover.equals-painting-everything.image-in-a-larger-zone
  cover.equals-painting-everything
  (:empty) ((0 0 9 9 (:image 4 4 1 4))) ((0 0 8 8)) 10 10 1)

(define-regression cover.updated-images.solid-and-then-not
  cover.updated-images
  ((9 9 1 4) (9 9 1 2)))

(define-regression cover.images-reach-every-pixel.edges-between-pixels
  cover.images-reach-every-pixel
  5 5 0 0 1 2 3 3/2)

(define-regression runs.methods-of-other-ports-are-called.two-letters
  runs.methods-of-other-ports-are-called
  "a f" 0)

(define-regression runs.methods-that-come-later-are-called.around
  runs.methods-that-come-later-are-called
  "af" t)

(define-regression runs.masks-of-the-client-stay-in-their-place.not-a-number
  runs.masks-of-the-client-stay-in-their-place
  (5 1 2 3 4 6 7) t 4)

(define-regression buffers.a-copy-past-the-cache-is-exact.both-ends
  buffers.a-copy-past-the-cache-is-exact
  700 5 2)

;;; The second buffer lacks both changes when it is used again.
(define-regression buffers.what-is-not-stale-is-the-newest.two-areas
  buffers.what-is-not-stale-is-the-newest
  ((:present 0 0) (:frame) (:present 0 0) (:frame) (:release 1) (:change 0 0 1 1)
   (:frame) (:release 1) (:change 3 2 1 1) (:frame) (:release 1) (:change 0 2 1 1))
  1)

(define-regression marks.reviewed-programs-show-what-is-new.command-while-the-pointer-is-captured
  marks.reviewed-programs-show-what-is-new :command-while-the-pointer-is-captured)

(define-regression marks.methods-for-one-object-are-noticed.ink
  marks.methods-for-one-object-are-noticed (:opaque clim3:ink 0))

(define-regression marks.methods-for-one-object-are-noticed.red
  marks.methods-for-one-object-are-noticed (:color clim3:red 0))

(define-regression marks.methods-for-one-object-are-noticed.red-of-a-text
  marks.methods-for-one-object-are-noticed (:color-in-a-text clim3:red 0))

(define-regression marks.methods-for-one-object-are-noticed.size-of-a-style
  marks.methods-for-one-object-are-noticed (:text-style clim3:size 0))

(define-regression marks.methods-for-one-object-are-noticed.pixels
  marks.methods-for-one-object-are-noticed (:image clim3:pixels 0))

(define-regression marks.methods-for-one-object-are-noticed.tile-part
  marks.methods-for-one-object-are-noticed (:tile clim3-color:tile-part 0))

(define-regression marks.methods-for-one-object-are-noticed.height
  marks.methods-for-one-object-are-noticed (:pile (setf clim3-ext:height) 1))

(define-regression marks.methods-for-one-object-are-noticed.width
  marks.methods-for-one-object-are-noticed (:opaque (setf clim3-ext:width) 1))

(define-regression marks.reviewed-programs-show-what-is-new.method-that-says-the-same-at-first
  marks.reviewed-programs-show-what-is-new :method-that-says-the-same-at-first)

(define-regression marks.reviewed-programs-show-what-is-new.position-that-is-the-same-at-first
  marks.reviewed-programs-show-what-is-new :position-that-is-the-same-at-first)

(define-regression marks.reviewed-programs-show-what-is-new.internal-function
  marks.reviewed-programs-show-what-is-new :internal-function)

(define-regression marks.reviewed-programs-show-what-is-new.another-class-with-an-unknown-look
  marks.reviewed-programs-show-what-is-new :another-class-with-an-unknown-look)

(define-regression marks.reviewed-programs-show-what-is-new.slider-that-does-not-move
  marks.reviewed-programs-show-what-is-new :slider-that-does-not-move)

(define-regression marks.reviewed-programs-show-what-is-new.appearance-with-the-scale
  marks.reviewed-programs-show-what-is-new :appearance-with-the-scale)

(define-regression marks.gadgets-show-what-they-are-told.a-function-that-paints
  marks.gadgets-show-what-they-are-told ((:update 0 0 1)))

(define-regression marks.gadgets-show-what-they-are-told.a-part-of-a-gadget
  marks.gadgets-show-what-they-are-told ((:enable nil)))

(define-regression marks.scales-of-applications-are-noticed.child-scale
  marks.scales-of-applications-are-noticed scales-its-child (2) 4 1)

(define-regression marks.scales-of-applications-are-noticed.scale-factor
  marks.scales-of-applications-are-noticed chooses-any-factor (5 6) 10 1)

;;; The pen never moves to the left, and characters are not the same with an accent.
(define-regression measuring.texts-equal-the-plain-way.kerning
  measuring.texts-equal-the-plain-way
  "a fjgyAV" 0 ((0 1 -2000) (2 3 -300) (3 4 500) (7 8 -200)) 30 nil)

(define-regression measuring.texts-equal-the-plain-way.marks
  measuring.texts-equal-the-plain-way
  #.(map 'string #'code-char '(#x301 #x67 #x301 #x323 #x6a #x6f22 #x302 #x20 #x301))
  1 () 40 t)

(define-regression measuring.words-equal-the-plain-way.overlapping
  measuring.words-equal-the-plain-way
  ("fj" "gjA" "jgy") 0 ((2 3 -2000) (3 4 -2000) (4 5 700)) 2)

(define-regression measuring.words-equal-the-plain-way.marks
  measuring.words-equal-the-plain-way
  (#.(map 'string #'code-char '(#x301 #x67))
   #.(map 'string #'code-char '(#x6a #x301 #x323)))
  0 () 6)

(define-regression measuring.methods-of-other-ports-are-called.text
  measuring.methods-of-other-ports-are-called "ab" 0 nil 1)

;;; The lines go to and fro, so there is an outline without any area.
(define-regression measuring.truetype-edges-equal-the-points.no-area
  measuring.truetype-edges-equal-the-points (((0 0 nil) (1 -16 nil))) 5)

(define-regression measuring.truetype-edges-equal-the-points.curve
  measuring.truetype-edges-equal-the-points
  (((0 0 t) (900 0 nil) (900 900 t) (0 700 t))) 40)

(define-regression measuring.foreign-edges-equal-the-points.curve
  measuring.foreign-edges-equal-the-points
  (0 0) ((900 0 900 900 0 700)) (nil) 40)

(define-regression threads.fonts-are-the-same-for-all.many-letters
  threads.fonts-are-the-same-for-all
  ((0 1 #.(coerce (loop for code from #xa1 to #x24f collect (code-char code)) 'string))
   (0 2 "abc") (3 1 "abc"))
  4)

(define-regression threads.types-are-the-same-for-all.each
  threads.types-are-the-same-for-all (0 1 2 3 4 5 6 7 8) 4)

(define-regression threads.names-of-colors-are-kept.many
  threads.names-of-colors-are-kept 300 4)

(define-regression threads.new-font-tables-can-be-shared.forgotten
  threads.new-font-tables-can-be-shared clim3-fonts::forget-fonts)

(define-regression measuring.the-open-file-is-that-of-the-font.two-boxes
  measuring.the-open-file-is-that-of-the-font
  ((65 500 0 (:box 0 0 60 600))) ((65 700 0 (:box 60 0 600 600))) (:truetype :truetype))

(define-regression measuring.font-files-are-found-by-their-names.similar
  measuring.font-files-are-found-by-their-names
  ("xSearched.ttf" "Other[wght].ttf") 6 t)

(define-regression buffers.sizes-in-succession.three-sizes
  buffers.sizes-in-succession
  ((5 5 1) (6 4 1) (3 9 3) (9 3 1) (4 4 5)) nil 20)

(define-regression buffers.a-new-size-needs-no-new-memory.smaller-and-larger
  buffers.a-new-size-needs-no-new-memory
  ((9 9) (2 2) (12 12) (5 1)))

(define-regression buffers.a-new-size-waits-for-its-pixels.in-time
  buffers.a-new-size-waits-for-its-pixels
  6 5 nil nil)

(define-regression buffers.a-new-size-waits-for-its-pixels.too-late
  buffers.a-new-size-waits-for-its-pixels
  6 2 t nil)

(define-regression buffers.shared-memory-is-used-again.smaller-and-larger
  buffers.shared-memory-is-used-again
  ((100 100 nil) (10 10 t) (120 120 t)) nil)

(define-regression buffers.shared-memory-is-used-again.refused
  buffers.shared-memory-is-used-again
  ((100 100 nil) (10 10 t) (120 120 t)) :lengthen)

(define-regression buffers.files-stay-below-the-limit.a-little-more
  buffers.files-stay-below-the-limit
  1000 1500)

(define-regression damage.resized-arrays-keep-their-pixels.wider-and-narrower
  damage.resized-arrays-keep-their-pixels
  6 6 ((7 5 t) (5 7 t) (6 5 t)) t)

;;; At this scale the window has the same size in units each time.
(define-regression damage.a-few-pixels-more-or-less.odd-width
  damage.a-few-pixels-more-or-less
  101 101 ((1 0) (-1 0) (0 1) (1 -1)) 2 nil)

(define-regression damage.a-few-pixels-more-or-less.opaque
  damage.a-few-pixels-more-or-less
  101 100 ((1 0) (-1 1)) 3/2 t)

(define-regression buffers.sizes-in-succession.refused-while-preparing
  buffers.sizes-in-succession
  ((1 1 2) (1 2 5)) 1 0)

(define-regression damage.interrupted-resizing.larger-and-smaller
  damage.interrupted-resizing
  ((40 20 nil) (40 30 :while-painting) (25 31 :presenting) (26 31 nil)) 1 :brick)

(define-regression damage.strips-of-any-new-size.narrower-and-higher
  damage.strips-of-any-new-size
  7 3 4 8)

(define-regression buffers.new-sizes-without-a-release.many
  buffers.new-sizes-without-a-release
  ((5 5 9) (6 6 0) (7 7 0) (8 8 0) (9 9 0) (3 3 0) (4 4 9) (5 5 9)) nil)

(define-regression damage.interrupted-resizing.nothing-to-paint
  damage.interrupted-resizing
  ((1 1 :before-painting)) 1 :nothing)

(define-regression buffers.a-new-size-waits-for-its-pixels.larger
  buffers.a-new-size-waits-for-its-pixels
  7 6 t nil)

(define-regression buffers.last-pixels-win.the-edge-changes
  buffers.last-pixels-win ((:present 0 0) (:resize 1 4) (:change 0 1 1 2)))

(define-regression buffers.what-is-not-stale-is-the-newest.the-edge-changes
  buffers.what-is-not-stale-is-the-newest
  ((:present -1 0) (:frame) (:change 0 0 3 1)) 0)

(define-regression update.highlights-follow-the-pointer.table-without-rows
  update.highlights-follow-the-pointer (:table 0 nil (:opaque 0 nil)) 0 0 ((:remove 2 0)))

(define-regression marks.applications-leave-no-methods.on-masks
  marks.applications-leave-no-methods :color 2 nil)

(define-regression damage.closed-windows-let-go.between-updates
  damage.closed-windows-let-go :between-updates nil nil nil)

(define-regression damage.closed-windows-let-go.twice-with-a-layer
  damage.closed-windows-let-go :between-updates nil t t)

(define-regression damage.closed-windows-let-go.while-presenting
  damage.closed-windows-let-go :presenting nil nil nil)

(define-regression damage.closed-windows-let-go.interrupted
  damage.closed-windows-let-go :painting t nil nil)

(define-regression marks.reviewed-programs-show-what-is-new.default-style-changed-by-a-layout
  marks.reviewed-programs-show-what-is-new :default-style-changed-by-a-layout)

(define-regression marks.reviewed-programs-show-what-is-new.default-style-while-detached
  marks.reviewed-programs-show-what-is-new :default-style-while-detached)

(define-regression marks.reviewed-programs-show-what-is-new.default-style-while-detached-in-a-new-box
  marks.reviewed-programs-show-what-is-new :default-style-while-detached-in-a-new-box)

(define-regression marks.reviewed-programs-show-what-is-new.text-style-of-the-theme
  marks.reviewed-programs-show-what-is-new :text-style-of-the-theme)

(define-regression marks.reviewed-programs-show-what-is-new.changes-passed-on-by-painting
  marks.reviewed-programs-show-what-is-new :changes-passed-on-by-painting)

(define-regression marks.reviewed-programs-show-what-is-new.same-list-of-children
  marks.reviewed-programs-show-what-is-new :same-list-of-children)

(define-regression marks.reviewed-programs-show-what-is-new.equal-copy-of-a-modified-list-of-children
  marks.reviewed-programs-show-what-is-new :equal-copy-of-a-modified-list-of-children)

(define-regression marks.a-registered-font-is-shown.twenty
  marks.a-registered-font-is-shown 20)

(define-regression marks.the-same-child-is-no-change.two
  marks.the-same-child-is-no-change 2 nil)

(define-regression marks.children-that-come-back-are-laid-out.higher
  marks.children-that-come-back-are-laid-out 2 0 10 25 nil)

(define-regression marks.children-that-come-back-are-laid-out.single
  marks.children-that-come-back-are-laid-out 1 0 10 25 t)

(define-regression marks.zones-that-always-mark-themselves-paint-nothing.framed
  marks.zones-that-always-mark-themselves-paint-nothing 3 1 t)

(define-regression cover.images-show-the-newest-pixels.a-hole-in-the-pixels
  cover.images-show-the-newest-pixels
  ((:modify :clear) (:same) (:modify :one-hole)) 2 nil)

(define-regression cover.images-show-the-newest-pixels.another-source
  cover.images-show-the-newest-pixels
  ((:same) (:update (1 nil 12 nil)) (:same) (:modify :nothing)) 2 t)

(define-regression cover.images-of-captured-zones.three-variants
  cover.images-of-captured-zones
  (1 2 3) 2)

(define-regression children.must-be-a-proper-list.circular-after-others
  children.must-be-a-proper-list 2 :circular 0 :others)

(define-regression children.must-be-a-proper-list.circular-with-the-same-zones
  children.must-be-a-proper-list 2 :circular 1 :same)

(define-regression children.must-be-a-proper-list.dotted-with-the-same-zones
  children.must-be-a-proper-list 3 :dotted 0 :same)

(define-regression modal.panes-are-listed-while-they-are-in-a-window.detached
  modal.panes-are-listed-while-they-are-in-a-window
  ((:new-pane 0) (:detach 0)))

(define-regression modal.panes-are-listed-while-they-are-in-a-window.attached-after-a-change
  modal.panes-are-listed-while-they-are-in-a-window
  ((:new-pane 0) (:detach 0) (:prompt integer) (:attach 0)))

(define-regression modal.panes-are-listed-while-they-are-in-a-window.closed
  modal.panes-are-listed-while-they-are-in-a-window
  ((:new-pane 0) (:close 0 nil) (:prompt integer) (:open 0)))

(define-regression modal.panes-are-listed-while-they-are-in-a-window.lost
  modal.panes-are-listed-while-they-are-in-a-window
  ((:new-pane 0) (:close 0 t) (:prompt string) (:open 0)))

(define-regression modal.panes-are-listed-while-they-are-in-a-window.moved-to-another-port
  modal.panes-are-listed-while-they-are-in-a-window
  ((:new-pane 0) (:move-pane 0 2) (:prompt integer) (:move-pane 2 1)))

(define-regression modal.panes-are-listed-while-they-are-in-a-window.many-descriptions
  modal.panes-are-listed-while-they-are-in-a-window
  ((:new-pane 1) (:update 1 40)))

(define-regression modal.panes-are-listed-while-they-are-in-a-window.many-panes-one-after-the-other
  modal.panes-are-listed-while-they-are-in-a-window
  ((:replace 0 40)))

(define-regression pointer-documentation.each-port-has-its-own-state.two-ports
  pointer-documentation.each-port-has-its-own-state :port :other-port)

(define-regression pointer-documentation.each-port-has-its-own-state.no-port
  pointer-documentation.each-port-has-its-own-state :no-port :port)

(define-regression marks.texts-of-detached-zones-are-measured-again.taken-out-of-a-detached-zone
  marks.texts-of-detached-zones-are-measured-again
  ((:take 0) (:style 1) (:take 2) (:update) (:put 2 4)))

(define-regression marks.texts-of-detached-zones-are-measured-again.a-pane-in-between
  marks.texts-of-detached-zones-are-measured-again
  ((:take 1) (:list-panes 1) (:take 3) (:style 1) (:update) (:put 3 5)))

(define-regression marks.texts-of-detached-zones-are-measured-again.another-style-just-before
  marks.texts-of-detached-zones-are-measured-again
  ((:style 1) (:take 0) (:update) (:put 0 4)))

(define-regression marks.texts-of-detached-zones-are-measured-again.given-to-a-detached-zone
  marks.texts-of-detached-zones-are-measured-again
  ((:take 0) (:style 1) (:update) (:take 3) (:put 3 0) (:style 2) (:update) (:put 0 5)))

(define-regression damage.joining-costs-the-pixels-between.side-by-side
  damage.joining-costs-the-pixels-between
  (0 0 4 10) (4 0 9 10))

(define-regression damage.joining-costs-the-pixels-between.apart-in-both-directions
  damage.joining-costs-the-pixels-between
  (0 0 2 3) (10 20 14 25))

(define-regression damage.joining-costs-the-pixels-between.one-in-the-other
  damage.joining-costs-the-pixels-between
  (0 0 20 20) (5 6 7 9))

(define-regression damage.joining-costs-the-pixels-between.the-second-one-comes-first
  damage.joining-costs-the-pixels-between
  (10 20 14 25) (0 0 2 3))

(define-regression marks.zones-that-begin-or-cease-to-paint-are-shown.begins
  marks.zones-that-begin-or-cease-to-paint-are-shown
  (((:class 2 wrap-with-a-look))))

(define-regression marks.zones-that-begin-or-cease-to-paint-are-shown.ceases
  marks.zones-that-begin-or-cease-to-paint-are-shown
  (((:class 2 wrap-with-a-look)) ((:class 2 clim3:wrap))))

(define-regression marks.zones-that-begin-or-cease-to-paint-are-shown.its-class-gets-a-method
  marks.zones-that-begin-or-cease-to-paint-are-shown
  (((:class 2 wrap-with-late-methods)) ((:methods :paint))))

(define-regression marks.zones-that-begin-or-cease-to-paint-are-shown.its-class-gets-both-methods
  marks.zones-that-begin-or-cease-to-paint-are-shown
  (((:class 0 wrap-with-late-methods)) ((:methods :paint :appearance))))

(define-regression marks.zones-that-begin-or-cease-to-paint-are-shown.ceases-while-a-child-changes
  marks.zones-that-begin-or-cease-to-paint-are-shown
  (((:class 0 wrap-with-a-look)) ((:class 0 clim3:wrap) (:color 4))))

(define-regression marks.zones-that-begin-or-cease-to-paint-are-shown.after-a-child-has-changed
  marks.zones-that-begin-or-cease-to-paint-are-shown
  (((:color 1)) ((:color 0) (:class 0 clim3:wrap))))

(define-regression marks.zones-that-begin-or-cease-to-paint-are-shown.without-marks-from-now-on
  marks.zones-that-begin-or-cease-to-paint-are-shown
  (((:color 1) (:class 0 bare-root))))

(define-regression marks.zones-that-begin-or-cease-to-paint-are-shown.unknown-and-without-marks-in-between
  marks.zones-that-begin-or-cease-to-paint-are-shown
  (((:class 0 wrap-with-late-methods) (:methods :paint))
   ((:class 0 bare-root) (:class 0 wrap-of-unknown-look))))

(define-regression marks.zones-that-begin-or-cease-to-paint-are-shown.without-marks-in-between
  marks.zones-that-begin-or-cease-to-paint-are-shown
  (((:color 1)) ((:color 0) (:class 0 bare-root) (:class 0 clim3:wrap))))

(define-regression marks.zones-that-begin-or-cease-to-paint-are-shown.unknown-before-and-after
  marks.zones-that-begin-or-cease-to-paint-are-shown
  (((:class 3 wrap-of-unknown-look)) ((:class 3 wrap-with-late-methods) (:methods :paint))))

(define-regression transformation.paths-move-with-their-points.on-the-line-that-closes-a-curve
  transformation.paths-move-with-their-points
  ((:curve 0 0 0 2 45 45)) ((:scaling -3 -3)) (21 21))

(define-regression marks.methods-defined-again-are-shown.primary
  marks.methods-defined-again-are-shown t ((:paint () 2)))

(define-regression marks.methods-defined-again-are-shown.before
  marks.methods-defined-again-are-shown t ((:paint (:before) 2)))

(define-regression marks.methods-defined-again-are-shown.after
  marks.methods-defined-again-are-shown t ((:paint (:after) 2)))

(define-regression marks.methods-defined-again-are-shown.around
  marks.methods-defined-again-are-shown t ((:paint (:around) 2)))

(define-regression marks.methods-defined-again-are-shown.taken-away
  marks.methods-defined-again-are-shown t ((:paint (:before) 2) (:no-paint (:before))))

(define-regression marks.methods-defined-again-are-shown.thickness
  marks.methods-defined-again-are-shown t ((:thickness 4)))

(define-regression marks.methods-defined-again-are-shown.painted-ink
  marks.methods-defined-again-are-shown t ((:painted-ink 2)))

(define-regression marks.methods-defined-again-are-shown.without-marks
  marks.methods-defined-again-are-shown nil ((:paint () 2) (:thickness 4)))

(define-regression ports.definitions-of-another-thread-are-shown.before
  ports.definitions-of-another-thread-are-shown (:before) 2)

(define-regression marks.zones-that-begin-or-cease-to-paint-are-shown.begins-and-never-had-marks
  marks.zones-that-begin-or-cease-to-paint-are-shown
  (((:class 3 bare-root)) ((:class 3 bare-root-with-a-look))))

(define-regression damage.equals-a-complete-repaint.press-on-a-heading-of-a-menu
  damage.equals-a-complete-repaint
  (:hbox 0 nil (:hbox 0 nil (:command-menu 2 nil))) ((:point 20 0) (:press)) 30 40 1)

(define-regression damage.equals-a-complete-repaint.press-on-an-option-pane
  damage.equals-a-complete-repaint
  (:option-pane 2 nil) ((:point 10 10) (:press)) 60 40 1)

(define-regression damage.equals-a-complete-repaint.space-for-an-option-pane
  damage.equals-a-complete-repaint
  (:option-pane 2 nil) ((:focus) (:insert "a b")) 60 40 1)

(define-regression pointer.a-path-that-is-kept-is-the-right-one.moved-while-asked
  pointer.a-path-that-is-kept-is-the-right-one ((:cursor 0 (:shift 0 1))) ((0 0)))

(define-regression pointer.a-path-that-is-kept-is-the-right-one.not-inside-after-entering
  pointer.a-path-that-is-kept-is-the-right-one ((:enter 0 (:open 0))) ((0 0)))

(define-regression pointer.a-path-that-is-kept-is-the-right-one.pointer-moves-while-entering
  pointer.a-path-that-is-kept-is-the-right-one ((:enter 0 (:point 70 5))) ((0 0)))

(define-regression limits.a-motion-searches-once-before-the-update-and-once-in-it.one-zone
  limits.a-motion-searches-once-before-the-update-and-once-in-it 1 0 nil 1)

(define-regression damage.rows-of-trees-that-split.thin-rows-share-a-pixel
  damage.rows-of-trees-that-split
  clim3:vtree (0 2) (((:insert nil 3 0 1)) ((:scroll nil -1)) ((:insert nil 11 0 2))) 1/3)

(define-regression damage.rows-of-trees-that-split.a-leaf-paints-something
  damage.rows-of-trees-that-split
  tree-with-painted-leaves (0 1) (((:insert nil 0 0 3)) ((:delete nil 1) (:leaf nil 0 0))) 1)

(define-regression damage.rows-of-trees-that-split.trees-change-their-order
  damage.rows-of-trees-that-split
  clim3:vtree (0 1) (((:depth nil 0))) 1)

(define-regression damage.rows-of-trees-that-split.rows-are-only-changed
  damage.rows-of-trees-that-split
  clim3:htree (0 2) (((:depth nil 0))) 3/2)

(define-regression moves.new-answers-are-noticed.the-answer-before-is-kept
  moves.new-answers-are-noticed
  t)

(define-regression moves.even-parts-are-even.a-mark-is-only-a-band
  moves.even-parts-are-even
  (:button 0) t 1)

(define-regression moves.even-parts-are-even.a-text-field-has-a-band
  moves.even-parts-are-even
  (:text-field 1) nil 1)

(define-regression moves.answers-for-paint.an-application-has-its-own-ink
  moves.answers-for-paint
  0 7)

(define-regression moves.answers-for-paint.a-subclass-paints-itself
  moves.answers-for-paint
  2 6)

(define-regression moves.answers-for-paint.a-hatch
  moves.answers-for-paint
  0 1)

(define-regression moves.classes-of-the-library.a-mask
  moves.classes-of-the-library
  (:masked 0))

(define-regression moves.classes-of-the-library.a-figure
  moves.classes-of-the-library
  (:figure 0))

(define-regression moves.even-parts-of-bands.a-hatch-fills-everything
  moves.even-parts-of-bands
  8 1 0 1)

(define-regression moves.even-parts-of-bands.a-hatch-below-a-band
  moves.even-parts-of-bands
  1 0 1 1)

(define-regression moves.of-one-view.still-zones-swap-their-order
  moves.of-one-view
  ((:text 0) (:text 0) (:text 0)) :pair ((0 0 ((:move-around 6) (:swap-around)))) 3/2)

(define-regression moves.of-one-view.an-outline-moves
  moves.of-one-view
  ((:text 0) (:text 0) (:place 0)) :outline ((0 0 ((:move-around 4)))) 1)

(define-regression moves.equal-a-complete-repaint.cut-rows-below-the-scale-one
  moves.equal-a-complete-repaint
  (((:text 0) (:text 0) (:text 0)) ((:figure 4) (:button 4) (:masked 0) (:button 4) (:plain 4) (:paragraph 2) (:text-field 2) (:text 0))) nil (((:scroll nil 0 9))) 1/3)

(define-regression moves.of-one-view.a-button-changes-its-color
  moves.of-one-view
  ((:text 0) (:button 0) (:text 0)) :half ((0 1 ((:color 2 0)))) 1)

(define-regression moves.of-one-view.a-container-of-what-depends-on-its-place
  moves.of-one-view
  ((:container 0) (:text 0) (:button 0)) :half ((0 0 ((:insert 0 (:text 0)))) (0 1 nil)) 1)

(define-regression moves.of-one-view.the-view-leaves-an-edge
  moves.of-one-view
  ((:text 0) (:text 0) (:text 0)) :half ((0 1 nil)) 2)

(define-regression moves.of-one-view.an-outline-to-the-edge
  moves.of-one-view
  ((:text 0) (:text 0) (:text 0)) :outline ((0 0 ((:move-around 0)))) 1)

(define-regression moves.of-one-view.two-pixels-for-three-units
  moves.of-one-view
  ((:text 0) (:text 0) (:text 0)) :nothing ((0 3 nil)) 3/2)

(define-regression moves.of-one-view.one-row-down
  moves.of-one-view
  ((:text 0) (:text 0) (:text 0)) :nothing ((0 1 nil)) 2)

(define-regression moves.of-one-view.a-color-moves-below-a-button
  moves.of-one-view
  ((:button 2) (:text 0) (:text 0)) :color ((0 0 ((:move-around 1))) (1 0 nil)) 1)

(define-regression moves.of-one-view.down-and-up
  moves.of-one-view
  ((:text 0) (:text 0) (:text 0)) :half ((0 3 nil) (0 -2 nil)) 2)

(define-regression moves.cut-units-keep-their-pixels.the-focus-by-its-side
  moves.cut-units-keep-their-pixels
  (:button 2) t 1 (4 4) (0 -2) (2 4 8 126) (4 48 4 2))

(define-regression moves.cut-units-keep-their-pixels.a-raise-by-its-side
  moves.cut-units-keep-their-pixels
  (:button 2) nil 1 (2 0) (0 13) (4 -4 6 312) (6 232 2 170))


(define-regression modal.frames-can-be-noted.once
  modal.frames-can-be-noted
  0 1)

(define-regression damage.mixins-that-paint-are-noticed.painted-afterwards
  damage.mixins-that-paint-are-noticed
  badge-after-mixin clim3:opaque nil (1))

(define-regression damage.mixins-that-paint-are-noticed.painted-before
  damage.mixins-that-paint-are-noticed
  badge-before-mixin clim3:translucent nil (1))

(define-regression damage.mixins-that-paint-are-noticed.painted-instead
  damage.mixins-that-paint-are-noticed
  badge-instead-mixin clim3:opaque nil (0))
(define-regression moves.even-parts-of-bands.a-band-is-thinner-than-a-pixel
  moves.even-parts-of-bands
  1/3 0 0 1)

(define-regression moves.of-one-view.an-answer-depends-on-the-scale
  moves.of-one-view
  ((:return-mark 0) (:button 4) (:by-scale 0) (:text 4) (:button 0)) :nothing ((0 2 nil)) 1/2)

(define-regression moves.of-high-zones.to-the-other-end
  moves.of-high-zones
  1000 nil (1))

(define-regression moves.of-high-zones.just-below-the-largest-fixnum
  moves.of-high-zones
  -1000 t (1))

(define-regression moves.of-one-view.a-mixin-paints-on-a-color
  moves.of-one-view
  ((:framed 5) (:text 0) (:text 0)) :badge ((1 0 nil)) 2)

(define-regression ports.have-one-thread-for-the-event-loop.nested
  ports.have-one-thread-for-the-event-loop 2)

(define-regression application.an-idle-port-forgets-its-application.reused
  application.an-idle-port-forgets-its-application 2)

(define-regression application.running-applications-are-listed.nested
  application.running-applications-are-listed
  (((nil :exit) (t :error)) ((t :throw) (nil :exit) (t :exit))))

(define-regression application.a-new-thread-has-its-place-first.own-port
  application.a-new-thread-has-its-place-first :runs nil)

(define-regression application.a-new-thread-has-its-place-first.given-port
  application.a-new-thread-has-its-place-first :runs t)

(define-regression application.a-new-thread-has-its-place-first.no-port
  application.a-new-thread-has-its-place-first :no-port nil)

(define-regression application.a-new-thread-has-its-place-first.no-thread
  application.a-new-thread-has-its-place-first :no-thread t)

(define-regression application.a-new-thread-has-the-variables-of-its-caller.base-16
  application.a-new-thread-has-the-variables-of-its-caller 16 t)

(define-regression application.a-new-thread-has-its-place-first.killed-at-once
  application.a-new-thread-has-its-place-first :killed-at-once t)

(define-regression application.a-new-thread-has-its-place-first.killed-claiming
  application.a-new-thread-has-its-place-first :killed-claiming nil)

(define-regression application.a-new-thread-has-its-place-first.killed-without-port
  application.a-new-thread-has-its-place-first :killed-without-port nil)

(define-regression application.a-port-belongs-to-one-thread.command
  application.a-port-belongs-to-one-thread nil)

(define-regression application.a-port-belongs-to-one-thread.event-loop
  application.a-port-belongs-to-one-thread t)

(define-regression frames.the-focus-goes-with-a-moved-zone.moved
  frames.the-focus-goes-with-a-moved-zone ((:move 0 0) (:focus 0) (:move 0 1) (:refresh)))

(define-regression frames.the-focus-goes-with-a-moved-zone.removed-behind-a-layer
  frames.the-focus-goes-with-a-moved-zone
  ((:move 0 2) (:focus 0) (:refresh) (:open) (:detach 0) (:refresh) (:close)))

(define-regression frames.the-focus-goes-with-a-moved-zone.moved-behind-a-layer
  frames.the-focus-goes-with-a-moved-zone
  ((:move 0 0) (:focus 0) (:refresh) (:open) (:move 0 1) (:close) (:detach 0) (:refresh)))

(define-regression frames.a-moved-text-field-keeps-its-state.composing
  frames.a-moved-text-field-keeps-its-state
  ((:type "aB. aB. aB. aB. aB.") (:command :backward-word t) (:pass 60) (:move t) (:pass 60)
   (:compose "Ba" 1) (:move nil) (:pass 20) (:away t 70) (:type "a") (:pass 60)))

(define-regression frames.layouts-match-a-model.back-and-forth
  frames.layouts-match-a-model (:scroll :field) ((0 1) (1) ())
  ((:scroll-slot 0 7) (:scroll 0 50) (:switch 1) (:type 0) (:switch 0) (:switch 2)
   (:switch 0) (:run-again 1) (:run-again 0)))

(define-regression frames.layouts-match-a-model.typing-out-of-view
  frames.layouts-match-a-model (:field) ((0) ())
  ((:type 0) (:type 0) (:scroll-slot 0 10) (:type 0) (:scroll-slot 0 0) (:type 0) (:switch 1)
   (:switch 0)))

(define-regression frames.layouts-match-a-model.trouble
  frames.layouts-match-a-model (:scroll :field :field) ((0) (0 1) (2))
  ((:trouble :pane 1 :error 1) (:trouble :layout 1 :throw 1) (:trouble :layout 1 :switch 1)
   (:switch 1) (:trouble :pane 2 :throw 2) (:switch 2) (:switch 0)))

(define-regression frames.a-switch-does-not-lay-out-the-panes.many-zones
  frames.a-switch-does-not-lay-out-the-panes 40)

(define-regression frames.a-switch-ends-a-drag.pin-1 frames.a-switch-ends-a-drag 5)

(define-regression frames.what-is-wrong-changes-nothing.pin-1
  frames.what-is-wrong-changes-nothing "a")

(define-regression frames.a-moved-text-field-keeps-its-state.scrolled-text
  frames.a-moved-text-field-keeps-its-state
  ((:type "aaaaaaaa") (:command :backward-char nil) (:away nil 0)))

(define-regression frames.panes-are-displayed-when-they-are-seen.switches
  frames.panes-are-displayed-when-they-are-seen
  ((:command) (:switch number-only) (:command) (:switch others) (:redisplay number)
   (:redisplay asked) (:switch number-only) (:run-again) (:switch all)))

(define-regression frames.panes-are-displayed-when-they-are-seen.failures
  frames.panes-are-displayed-when-they-are-seen
  ((:switch number-only) (:command) (:fail half :error) (:switch others) (:switch all)
   (:repair) (:switch others) (:fail half :throw) (:command) (:repair) (:command)))

(define-regression frames.following-panes-follow.the-same-again
  frames.following-panes-follow
  ((:status "a") (:status "a") (:title "b") (:title "b") (:view 1) (:view 2) (:switch status-only)
   (:view 0) (:status nil) (:title nil) (:run-again) (:switch all)))

(define-regression frames.typed-commands-stay-with-their-application.posted
  frames.typed-commands-stay-with-their-application 7 4 12 nil)

(define-regression frames.typed-commands-stay-with-their-application.foreign-pointer
  frames.typed-commands-stay-with-their-application 7 4 12 t)

(define-regression frames.an-update-changes-the-limit-of-the-output.fewer
  frames.an-update-changes-the-limit-of-the-output 5 1)

(define-regression frames.an-update-changes-the-limit-of-the-output.all
  frames.an-update-changes-the-limit-of-the-output 2 nil)

(define-regression frames.only-a-shown-output-pane-gets-the-output.back-and-forth
  frames.only-a-shown-output-pane-gets-the-output
  ((t 2) (nil 3) (t 4) (t 5) (t 6) (nil 7)))

(define-regression update.each-kind-can-change.command-pane update.each-kind-can-change
  :command-pane (0 3 1 0))

(define-regression update.each-kind-can-change.output-pane update.each-kind-can-change
  :output-pane (0 2 1))

(define-regression update.each-kind-can-change.title-pane update.each-kind-can-change
  :title-pane (1 0))

(define-regression update.each-kind-can-change.menu-bar-pane update.each-kind-can-change
  :menu-bar-pane (0 1 0))

(define-regression update.each-kind-can-change.status-pane update.each-kind-can-change
  :status-pane (0 1 0))

(define-regression update.scaled-zones-look-like-new-ones.title-pane
  update.scaled-zones-look-like-new-ones
  (:title-pane 0 nil) ((0 (:variant 0 1))) nil)

(define-regression frames.a-switch-leaves-other-drags-alone.own-window
  frames.a-switch-leaves-other-drags-alone t 5 (0))

(define-regression frames.a-switch-leaves-other-drags-alone.other-window
  frames.a-switch-leaves-other-drags-alone nil 5 (0))

(define-regression application.errors-are-for-their-application.command
  application.errors-are-for-their-application 2 ((t 0)))

(define-regression application.errors-are-for-their-application.posted-function
  application.errors-are-for-their-application 3 ((nil 1)))

(define-regression application.a-posted-abort-is-local.nested
  application.a-posted-abort-is-local nil nil 81)

(define-regression application.a-posted-abort-is-local.exit
  application.a-posted-abort-is-local nil t 81)

(define-regression application.a-posted-abort-is-local.close
  application.a-posted-abort-is-local t nil 81)

(define-regression application.a-posted-abort-is-local.exit-during-close
  application.a-posted-abort-is-local t t 81)

(define-regression application.a-close-asks-about-one-opening.reopened
  application.a-close-asks-about-one-opening t)

(define-regression application.a-question-while-a-command-waits.close
  application.a-question-while-a-command-waits :close string nil 3)

(define-regression application.a-question-while-a-command-waits.same-type
  application.a-question-while-a-command-waits :close integer nil 3)

(define-regression application.a-question-while-a-command-waits.call-in-the-outer-one
  application.a-question-while-a-command-waits :call string t 3)

(define-regression pointer.a-layer-hears-of-a-press-before-the-path-is-found.known-before
  pointer.a-layer-hears-of-a-press-before-the-path-is-found
  t 0)

(define-regression moves.are-made.one-unit
  moves.are-made
  :rows 1 1)

(define-regression moves.save-painting.a-few-rows
  moves.save-painting
  :rows t 20)

(define-regression moves.silent-zones-are-painted.in-front-of-the-view
  moves.silent-zones-are-painted
  40 -9 1 1)

(define-regression moves.nothing-is-walked-without-a-distance.one-color
  moves.nothing-is-walked-without-a-distance
  1 1)

(define-regression moves.are-made-from-the-first-step.once
  moves.are-made-from-the-first-step
  5 20)

(define-regression modal.a-pane-does-not-keep-its-layer.in-a-closed-window
  modal.a-pane-does-not-keep-its-layer
  t t)

(define-regression frames.each-layout-keeps-its-proportions.there-and-back
  frames.each-layout-keeps-its-proportions
  ((:drag 0 40) (:switch 1) (:drag 1 150) (:switch 0) (:switch 1)))

(define-regression frames.each-layout-keeps-its-proportions.in-a-drag
  frames.each-layout-keeps-its-proportions
  ((:drag 0 40) (:switch-in-drag 0 120 2) (:switch 0)))

(define-regression frames.prompts-follow-the-requests.answers-and-aborts
  frames.prompts-follow-the-requests
  ((:ask) (:answer) (:ask) (:abort) (:ask) (:ask) (:question 1) (:answer)))

(define-regression frames.prompts-follow-the-requests.inside-each-other
  frames.prompts-follow-the-requests
  ((:ask) (:question 1) (:part) (:leave) (:reply) (:question 2) (:leave) (:abort)))

(define-regression frames.prompts-follow-the-requests.while-something-is-pointed-at
  frames.prompts-follow-the-requests
  ((:ask) (:point t) (:question 1) (:reply) (:point nil) (:answer)))

(define-regression frames.prompts-follow-the-requests.two-applications
  frames.prompts-follow-the-requests
  ((:ask) (:run) (:ask) (:post 1) (:reply) (:answer) (:exit) (:answer)))

(define-regression frames.prompts-follow-the-requests.both-ask
  frames.prompts-follow-the-requests ((:ask) (:run) (:ask)))

(define-regression frames.prompts-follow-the-requests.command-loop
  frames.prompts-follow-the-requests
  ((:post 0) (:reply) (:command "What next?") (:ask)))

(define-regression frames.prompts-follow-the-requests.abort-of-a-posted-question
  frames.prompts-follow-the-requests ((:ask) (:post 0) (:abort)))

(define-regression typein.nothing-is-left-behind.output-in-a-modal-zone-of-a-closed-window
  typein.nothing-is-left-behind
  ((:click t 0 0) (:modal) (:ask 0) (:list 1) (:close)))

(define-regression update.an-error-changes-nothing.memo-with-other-contents
  update.an-error-changes-nothing (:grid 0 4) (:grid 0 3) :memo)

(define-regression typein.contents-leave-room.it-grows
  typein.contents-leave-room (((:typein 10)) ((:grow :bottom 0 25))) 1)

(define-regression typein.contents-leave-room.removed-and-shown-in-one-update
  typein.contents-leave-room
  (((:typeout 60)) ((:remove :top 0) (:typein 20)) ((:remove :bottom 0) (:typeout 30))) 1)

(define-regression typein.contents-leave-room.resized-with-both
  typein.contents-leave-room (((:typein 20) (:typeout 40)) ((:resize 50 30)) ((:resize 80 90))) 1)

(define-regression typein.the-highest-layer-counts.two
  typein.the-highest-layer-counts (10 20) (30 5 1))

(define-regression typein.marks-stay-believable.everything
  typein.marks-stay-believable (:pane :typein :typeout))

(define-regression typein.an-overlay-knows-when-it-must-be-asked.beside-an-anchor
  typein.an-overlay-knows-when-it-must-be-asked (:top :below))

(define-regression typein.candidates-keep-their-zones.one-less
  typein.candidates-keep-their-zones "ab")

(define-regression typein.a-candidate-stays-highlighted.the-second
  typein.a-candidate-stays-highlighted 1)

(define-regression typein.the-port-forgets-what-is-gone.window-open
  typein.the-port-forgets-what-is-gone 2 nil)

(define-regression typein.the-port-forgets-what-is-gone.window-closed
  typein.the-port-forgets-what-is-gone 1 t)

(define-regression typein.a-press-on-output-of-a-window-that-is-closed.closed
  typein.a-press-on-output-of-a-window-that-is-closed t)

(define-regression limits.a-key-in-a-typein-paints-the-typein.forty-lines
  limits.a-key-in-a-typein-paints-the-typein 40 "a")

(define-regression limits.contents-are-laid-out-for-another-height.the-same-one
  limits.contents-are-laid-out-for-another-height (5 5 3))

(define-regression typein.nothing-is-left-behind.long-output-in-a-tiny-window
  typein.nothing-is-left-behind ((:list 19) (:resize 3 3) (:list 21)))

(define-regression modal.a-layer-leaves-the-port-that-it-was-shown-on.opened-on-another-port
  modal.a-layer-leaves-the-port-that-it-was-shown-on
  nil t)

(define-regression modal.zones-around-a-pane-keep-their-client.detached
  modal.zones-around-a-pane-keep-their-client
  0 0 nil nil nil)

(define-regression modal.zones-around-a-pane-keep-their-client.inner-part-first
  modal.zones-around-a-pane-keep-their-client
  0 0 t nil nil)

(define-regression modal.zones-around-a-pane-keep-their-client.listed-in-between
  modal.zones-around-a-pane-keep-their-client
  1 1 t t nil)

(define-regression modal.zones-around-a-pane-keep-their-client.to-another-port
  modal.zones-around-a-pane-keep-their-client
  0 0 t nil t)

(define-regression modal.a-menu-in-a-closed-window-is-dismissed.with-a-pane
  modal.a-menu-in-a-closed-window-is-dismissed
  t)

(define-regression modal.the-feedback-of-a-drag-can-close-the-window.closed
  modal.the-feedback-of-a-drag-can-close-the-window
  nil t)

(define-regression children.motion-zones-are-found-wherever-they-are.from-window-to-window
  children.motion-zones-are-found-wherever-they-are
  (:put :part-to-second))

(define-regression children.motion-zones-are-found-wherever-they-are.put-into-a-detached-part
  children.motion-zones-are-found-wherever-they-are
  (:detach-part :put :part-to-first))

(define-regression children.motion-handlers-are-called-in-the-order-of-before.two
  children.motion-handlers-are-called-in-the-order-of-before
  (:add :add))

(define-regression children.motion-zones-that-are-gone-are-not-listed-for-ever.fifteen
  children.motion-zones-that-are-gone-are-not-listed-for-ever
  15)

(define-regression children.a-handler-can-move-other-motion-zones.closes-the-window
  children.a-handler-can-move-other-motion-zones
  ((2 0 :close)))

(define-regression children.motion-zones-are-found-wherever-they-are.after-a-motion
  children.motion-zones-are-found-wherever-they-are
  (:motion :put))

(define-regression limits.a-motion-only-looks-at-the-motion-zones-of-its-window.many-elsewhere
  limits.a-motion-only-looks-at-the-motion-zones-of-its-window
  2 40)

(define-regression children.count-up-returns-the-previous-value.first
  children.count-up-returns-the-previous-value
  1)

(define-regression children.threads-count-every-attachment.a-thousand
  children.threads-count-every-attachment
  1000)

(define-regression children.threads-count-every-mark.a-thousand
  children.threads-count-every-mark
  1000)

(define-regression typed-input.an-answer-comes-with-its-parts.two-possibilities
  typed-input.an-answer-comes-with-its-parts 7 0 1)

(define-regression typed-input.an-answer-comes-with-its-parts.command
  typed-input.an-answer-comes-with-its-parts 12 1 0)

(define-regression typed-input.each-answer-is-noted-once.interrupted
  typed-input.each-answer-is-noted-once (:person :pay 5 :none :pay 7 :person))

(define-regression edit.commands-match-the-model.yank-pop
  edit.commands-match-the-model "ab c"
  (:backward-kill-word :beginning-of-line :kill-word :yank :yank-pop :yank-pop :yank-pop
   :backward-char :yank-pop))

(define-regression edit.undo-and-redo-match-the-model.yank-pop
  edit.undo-and-redo-match-the-model "ab c"
  (:backward-kill-word :beginning-of-line :kill-word :yank :yank-pop (:undo 1) :yank-pop
   (:undo 1)))

(define-regression input-history.answers-are-remembered.every-way
  input-history.answers-are-remembered
  ((:typed 0 t) (:command 0 t) (:clicked 1 t) (:typed 1 t) (:typed 2 nil) (:clicked 2 other)
   (:command 2 t) (:typed 0 t) (:typed 1 t)))

(define-regression input-history.a-yank-is-for-the-part-at-the-caret.first-argument
  input-history.a-yank-is-for-the-part-at-the-caret 0 1 2 nil)

(define-regression input-history.a-yank-is-for-the-part-at-the-caret.empty
  input-history.a-yank-is-for-the-part-at-the-caret 0 0 1 t)

(define-regression input-history.earlier-lines-are-recalled.and-back
  input-history.earlier-lines-are-recalled
  ("x" :up :up :down :down :up "7" :up :down) ("7" "8"))

(define-regression input-history.a-command-label-can-hide-the-whole-action.label
  input-history.a-command-label-can-hide-the-whole-action t 3)

(define-regression input-history.a-command-label-can-hide-the-whole-action.request
  input-history.a-command-label-can-hide-the-whole-action nil 4)

(define-regression input-history.a-supplied-secret-stays-private.repeated
  input-history.a-supplied-secret-stays-private :repeated 5)

(define-regression input-history.a-supplied-secret-stays-private.skipped
  input-history.a-supplied-secret-stays-private :skipped 6)

(define-regression input-history.a-supplied-secret-stays-private.gap
  input-history.a-supplied-secret-stays-private :missing 7)

(define-regression input-history.a-supplied-secret-stays-private.same-spelling
  input-history.a-supplied-secret-stays-private :ambiguous 8)

(define-regression input-history.a-supplied-secret-stays-private.nested
  input-history.a-supplied-secret-stays-private :named 9)

(define-regression input-history.a-secret-default-stays-private.return
  input-history.a-secret-default-stays-private nil 1)

(define-regression input-history.a-secret-default-stays-private.replaced
  input-history.a-secret-default-stays-private t 2)

(define-regression input-history.a-secret-inside-an-object-stays-private.label
  input-history.a-secret-inside-an-object-stays-private :label 3)

(define-regression input-history.a-secret-inside-an-object-stays-private.sequence
  input-history.a-secret-inside-an-object-stays-private :sequence 4)

(define-regression input-history.a-secret-inside-an-object-stays-private.default
  input-history.a-secret-inside-an-object-stays-private :default 5)

(define-regression input-history.a-secret-inside-an-object-stays-private.annotation
  input-history.a-secret-inside-an-object-stays-private :annotation 6)

(define-regression input-history.a-foreign-default-has-its-own-text.symbol
  input-history.a-foreign-default-has-its-own-text :auto)

(define-regression input-history.secrets-are-not-remembered.argument
  input-history.secrets-are-not-remembered 5 t)

(define-regression input-history.secrets-are-not-remembered.argument-of-a-click
  input-history.secrets-are-not-remembered 5 nil)

(define-regression input-history.secrets-are-not-remembered.inside-an-argument
  input-history.secrets-are-not-remembered 6 t)

(define-regression input-history.secrets-are-not-remembered.another-history
  input-history.secrets-are-not-remembered 1 t)

(define-regression command.named-arguments-can-be-read-back.other-order
  command.named-arguments-can-be-read-back 3 4 t (:d :c))

(define-regression command.defaults-are-those-of-the-call.asked
  command.defaults-are-those-of-the-call 3 nil :ask nil)

(define-regression command.defaults-are-those-of-the-call.nothing-given
  command.defaults-are-those-of-the-call 3 nil nil nil)

(define-regression typed-input.space-completes-a-single-name.completed
  typed-input.space-completes-a-single-name ((#\a #\b) (#\b)) (#\a) :end)

(define-regression typed-input.space-completes-a-single-name.right-as-it-is
  typed-input.space-completes-a-single-name ((#\a #\b) (#\a)) (#\a) :end)

(define-regression typed-input.space-completes-a-single-name.quoted
  typed-input.space-completes-a-single-name ((#\a #\Space #\b)) (#\a) :quoted)

(define-regression typed-input.space-completes-a-single-name.with-a-space
  typed-input.space-completes-a-single-name ((#\a #\Space #\b)) (#\a) :end)

(define-regression typed-input.a-whole-name-is-its-object.another-begins-alike
  typed-input.a-whole-name-is-its-object ((#\a #\Space #\b) (#\a) (#\a #\Space #\b #\a)) 0)

(define-regression command.a-default-that-fails-is-not-replaced.negative
  command.a-default-that-fails-is-not-replaced -9)

(define-regression command.a-default-that-fails-is-not-replaced.positive
  command.a-default-that-fails-is-not-replaced 9)

(define-regression keyboard.a-scroller-takes-the-focus-if-nothing-inside-does.alone
  keyboard.a-scroller-takes-the-focus-if-nothing-inside-does nil nil
  ((:contents 300) (:tab) (:tab) (:key :down) (:key :end)))

(define-regression keyboard.a-scroller-takes-the-focus-if-nothing-inside-does.field-inside
  keyboard.a-scroller-takes-the-focus-if-nothing-inside-does t nil
  ((:contents 300) (:tab) (:tab) (:key :down) (:tab)))

(define-regression keyboard.the-target-matches-a-model.the-next-one-does-not-follow
  keyboard.the-target-matches-a-model
  (:pile ((:brick 20 20 (:gem 3 (:empty))) (:gem 4 (:empty)))) () ((integer nil))
  ((:key :next) (:clear 1) (:key :select)))

(define-regression keyboard.the-target-matches-a-model.another-object
  keyboard.the-target-matches-a-model (:gem 3 (:empty)) () ((integer nil))
  ((:key :next) (:new-object 0) (:key :select)))

(define-regression keyboard.a-hint-is-a-click.half-covered
  keyboard.a-hint-is-a-click
  (:gem 4 (:corner (:brick 45 45 (:gem 3 (:empty))))) () ((integer nil))
  nil nil)

(define-regression keyboard.a-hint-is-a-click.above-what-covers-it
  keyboard.a-hint-is-a-click
  (:gem 0 (:pile ((:gem 5 (:pile ((:corner (:brick 20 20 (:gem 1 (:empty))))
                                  (:pan (:gem 0 (:empty)))))))))
  () (((or :types (salary dog)) nil)) nil nil)

(define-regression keyboard.a-hint-is-a-click.focus-around-something
  keyboard.a-hint-is-a-click
  (:field (:corner (:brick 45 45 (:gem 3 (:empty))))) () ((integer nil))
  nil nil)

(define-regression keyboard.a-hint-is-a-click.the-same-object-inside
  keyboard.a-hint-is-a-click
  (:gem 3 (:corner (:brick 30 30 (:gem 3 (:empty))))) () ((integer nil))
  nil nil)

(define-regression keyboard.hints-are-beside-each-other.small-targets
  keyboard.hints-are-beside-each-other 6 6 8 8 () 0)

(define-regression keyboard.hints-are-beside-each-other.dense-table
  keyboard.hints-are-beside-each-other 20 10 64 22 () 0)

(define-regression keyboard.hints-are-beside-each-other.many-in-a-corner
  keyboard.hints-are-beside-each-other 20 10 4 4 () 0)

(define-regression typed-input.an-outer-text-stays-as-it-is.a-number
  typed-input.an-outer-text-stays-as-it-is "1" 23 45)

(define-regression typed-input.a-restriction-holds-for-the-names.the-only-one-is-excluded
  typed-input.a-restriction-holds-for-the-names ((#\a)) 1 (#\a))

(define-regression typed-input.return-comes-to-an-end.nothing-changes
  typed-input.return-comes-to-an-end (0) (:same) 1 nil)

(define-regression typed-input.return-comes-to-an-end.to-and-fro
  typed-input.return-comes-to-an-end (0) (:other) 2 nil)

(define-regression typein.a-question-survives-its-window.pane
  typein.a-question-survives-its-window t nil 1 ("4" "" "") t)

(define-regression typein.a-question-survives-its-window.two-panes
  typein.a-question-survives-its-window t t 2 ("4" "42" "") t)

(define-regression typein.a-question-survives-its-window.edge
  typein.a-question-survives-its-window nil nil 3 ("4" "" "4x") t)

(define-regression typein.a-question-is-not-put-into-a-modal-zone.edge
  typein.a-question-is-not-put-into-a-modal-zone nil "4")

(define-regression typein.a-question-is-not-put-into-a-modal-zone.pane
  typein.a-question-is-not-put-into-a-modal-zone t "4")

(define-regression typein.a-switch-keeps-the-question-in-sight.prompt
  typein.a-switch-keeps-the-question-in-sight 2 (prompt nothing prompt documentation))

(define-regression typein.a-switch-keeps-the-question-in-sight.field
  typein.a-switch-keeps-the-question-in-sight 0 (interactor nothing interactor prompt))

(define-regression modal.panes-are-forgotten-without-a-display.many
  modal.panes-are-forgotten-without-a-display 40)

(define-regression typein.nothing-is-left-behind.a-window-is-closed-behind-a-modal-zone
  typein.nothing-is-left-behind
  ((:keyboard t) (:ask 0) (:keyboard nil) (:modal) (:close) (:focus nil)))

(define-regression keep-line.the-paragraph-can-become-shorter.cleared
  keep-line.the-paragraph-can-become-shorter :clear 180)

(define-regression keep-line.the-paragraph-can-become-shorter.replaced
  keep-line.the-paragraph-can-become-shorter :update 180)

(define-regression keep-line.the-paragraph-can-become-shorter.following
  keep-line.the-paragraph-can-become-shorter :follow 180)

(define-regression keep-line.the-view-comes-back.a-paragraph
  keep-line.the-view-comes-back ((:paragraph 120) (:paragraph 120)) 107 (90 600 150))

(define-regression keep-line.a-limited-transcript-keeps-its-line.after-another-width
  keep-line.a-limited-transcript-keeps-its-line (7) nil 60 ((0 187 20) (1 60 20)))

(define-regression keep-line.a-limited-transcript-keeps-its-line.selectable
  keep-line.a-limited-transcript-keeps-its-line (7) t 60 ((0 187 20) (1 60 20)))

;;; The line at the top is deleted itself.
(define-regression keep-line.a-limited-transcript-keeps-its-line.the-line-is-gone
  keep-line.a-limited-transcript-keeps-its-line (7) t 20 ((0 187 20) (3 60 20) (0 300 40)))

(define-regression keep-line.a-text-editor-comes-back.narrow
  keep-line.a-text-editor-comes-back 704 ((130 60)))

;;; A part of a unit of the scaled text is hidden.
(define-regression keep-line.a-fractional-trim-keeps-the-same-block.last-pixel
  keep-line.a-fractional-trim-keeps-the-same-block 5/3 12 nil)

(define-regression keep-line.a-fractional-trim-keeps-the-same-block.user-scroll
  keep-line.a-fractional-trim-keeps-the-same-block 5/3 12 t)

(define-regression keep-line.the-view-comes-back.scaled
  keep-line.the-view-comes-back ((:scaled 10 2)) 37 (60))

(define-regression keep-line.other-children-for-each-width.narrow
  keep-line.other-children-for-each-width 100 ((120 60) (400 100)))

(define-regression keep-line.the-top-stays.width-and-height
  keep-line.the-top-stays ((:paragraph 120) (:flow 40) (:paragraph 120)) 107
  ((:both 120 60) (:both 400 90) (:scroll 40) (:both 90 60) (:width 200)))

(define-regression keep-line.the-top-stays.scaled
  keep-line.the-top-stays ((:scaled 80 4/3) (:paragraph 120)) 50 ((:width 120) (:width 200)))

(define-regression keep-line.a-limited-transcript-keeps-its-line.in-one-frame
  keep-line.a-limited-transcript-keeps-its-line
  (30) nil 607
  ((3 150 100) (2 400 80)))

(define-regression typein.a-menu-leaves-the-question-in-sight.prompt-pane
  typein.a-menu-leaves-the-question-in-sight (:prompt) :pointed (:escape :choice))

(define-regression typein.a-menu-leaves-the-question-in-sight.documentation
  typein.a-menu-leaves-the-question-in-sight (:documentation) :pointed (:escape :choice))

(define-regression typein.a-menu-leaves-the-question-in-sight.at-the-edge
  typein.a-menu-leaves-the-question-in-sight () :typed (:escape :choice))

(define-regression typein.no-default-while-something-is-asked-for.a-field
  typein.no-default-while-something-is-asked-for (:documentation :prompt) t "Question")

(define-regression typein.no-default-while-something-is-asked-for.two-panes
  typein.no-default-while-something-is-asked-for (:documentation :prompt) nil "Question")

(define-regression typein.wide-windows-have-a-column.900
  typein.wide-windows-have-a-column 900 t 0)

(define-regression typein.wide-windows-have-a-column.1100
  typein.wide-windows-have-a-column 1100 nil 0)

(define-regression typein.wide-windows-have-a-column.5120
  typein.wide-windows-have-a-column 5120 t 0)

(define-regression typein.wide-windows-have-a-column.wide-output
  typein.wide-windows-have-a-column 5120 t 3000)

(define-regression typein.the-list-follows-the-field.divider
  typein.the-list-follows-the-field :divider (3 6))

(define-regression typein.the-list-follows-the-field.scrolling
  typein.the-list-follows-the-field :scrolling (3 6))

(define-regression typein.the-list-begins-where-the-field-does.900
  typein.the-list-begins-where-the-field-does 900 nil)

(define-regression typein.the-list-begins-where-the-field-does.1100
  typein.the-list-begins-where-the-field-does 1100 200)

(define-regression typein.the-list-begins-where-the-field-does.5120
  typein.the-list-begins-where-the-field-does 5120 nil)

(define-regression typein.the-list-begins-where-the-field-does.in-the-page
  typein.the-list-begins-where-the-field-does 5120 2000)

(define-regression typein.the-prompt-of-a-part-is-in-the-line.both-panes
  typein.the-prompt-of-a-part-is-in-the-line (:documentation :prompt) "typed-pay 5 " nil)

(define-regression dialogs.the-label-is-the-prompt.two-windows
  dialogs.the-label-is-the-prompt :documentation :prompt :modal (0 1))

(define-regression dialogs.the-label-is-the-prompt.edge
  dialogs.the-label-is-the-prompt :prompt :documentation :edge (0 1))

(define-regression dialogs.the-label-is-the-prompt.place
  dialogs.the-label-is-the-prompt :prompt :prompt :place (1 0))

(define-regression dialogs.a-place-goes-away-with-what-is-around-it.gadget
  dialogs.a-place-goes-away-with-what-is-around-it t 1 nil)

(define-regression dialogs.a-place-goes-away-with-what-is-around-it.nested
  dialogs.a-place-goes-away-with-what-is-around-it nil 2 t)

(define-regression typein.the-prompt-is-seen-once.each-place
  typein.the-prompt-is-seen-once
  ((documentation other-prompt prompt) () (documentation) (interactor prompt))
  ((:ask 2) (:point t) (:layout 1) (:layout 2) (:layout 3) (:layout 0) (:answer)
   (:ask 0) (:layout 1) (:layout 3) (:answer)))

(define-regression typein.the-prompt-is-seen-once.zones-taken-away
  typein.the-prompt-is-seen-once ((prompt other-documentation documentation))
  ((:ask 2) (:detach 0) (:detach 1) (:detach 2) (:attach) (:attach) (:attach) (:ask 0)
   (:wait) (:detach 0) (:abort)))

(define-regression typein.a-prompt-goes-to-another-window.edge
  typein.a-prompt-goes-to-another-window nil nil)

(define-regression typein.a-prompt-goes-to-another-window.documentation
  typein.a-prompt-goes-to-another-window :documentation nil)

(define-regression typein.a-prompt-goes-to-another-window.prompt-panes
  typein.a-prompt-goes-to-another-window :prompt :other-prompt)

(define-regression typein.a-covered-field-gets-no-keys.same-window
  typein.a-covered-field-gets-no-keys "1" nil ())

(define-regression typein.a-covered-field-gets-no-keys.closed-window
  typein.a-covered-field-gets-no-keys "1" t ())

(define-regression typein.a-covered-field-gets-no-keys.tab
  typein.a-covered-field-gets-no-keys "1" nil ((#\Tab) (#\Tab)))

(define-regression typein.a-text-after-a-held-key-is-not-lost.release
  typein.a-text-after-a-held-key-is-not-lost :release #\x)

(define-regression typein.a-text-after-a-held-key-is-not-lost.other-text
  typein.a-text-after-a-held-key-is-not-lost :other-text #\x)

(define-regression typein.an-outer-question-is-answered-in-its-pane.hidden
  typein.an-outer-question-is-answered-in-its-pane "1" t nil)

(define-regression typein.an-outer-question-is-answered-in-its-pane.answered
  typein.an-outer-question-is-answered-in-its-pane "1" nil nil)

(define-regression typein.an-outer-question-is-answered-in-its-pane.wrong-text
  typein.an-outer-question-is-answered-in-its-pane "x" nil nil)

(define-regression typein.the-text-of-a-held-key-is-ignored.one
  typein.the-text-of-a-held-key-is-ignored 1 #\x nil)

(define-regression typein.the-innermost-question-is-on-top.prompt-outside
  typein.the-innermost-question-is-on-top ((2 t) (0 t)) t)

(define-regression typein.the-innermost-question-is-on-top.a-prompt-comes-between
  typein.the-innermost-question-is-on-top ((0 nil) (2 t) (2 nil)) t)

(define-regression typein.the-innermost-question-is-on-top.two-prompts
  typein.the-innermost-question-is-on-top ((2 t) (2 t)) t)

(define-regression typein.the-innermost-question-is-on-top.only-the-outer-one-moves
  typein.the-innermost-question-is-on-top ((2 t) (0 nil)) t)

(define-regression typein.the-innermost-question-is-on-top.field-prompt-field
  typein.the-innermost-question-is-on-top ((0 nil) (2 nil) (1 nil)) nil)

(define-regression typein.an-outer-text-can-be-modified-meanwhile.at-once
  typein.an-outer-text-can-be-modified-meanwhile ("2" "345") nil)

(define-regression typein.an-outer-text-can-be-modified-meanwhile.settled
  typein.an-outer-text-can-be-modified-meanwhile (" to 5" "1 to 345") t)

(define-regression application.a-dialog-ends-its-typeout.cancel
  application.a-dialog-ends-its-typeout nil nil)

(define-regression application.a-dialog-ends-its-typeout.nested
  application.a-dialog-ends-its-typeout t t)

(define-regression application.a-modal-dialog-suspends-the-question.cancel
  application.a-modal-dialog-suspends-the-question nil t)

(define-regression application.a-modal-dialog-suspends-the-question.finish
  application.a-modal-dialog-suspends-the-question t nil)

(define-regression typein.output-in-another-window-stays.typed
  typein.output-in-another-window-stays :type nil nil nil)

(define-regression typein.output-in-another-window-stays.clicked-there
  typein.output-in-another-window-stays :click-there nil nil nil)

(define-regression typein.output-added-to-older-output-stays.left
  typein.output-added-to-older-output-stays 1 2 t)

(define-regression typein.a-question-without-a-window.supplied
  typein.a-question-without-a-window t 1 "4" :supply)

(define-regression typein.a-question-without-a-window.given-up
  typein.a-question-without-a-window nil 2 "4" :abort)

(define-regression typed-input.a-dialog-gets-the-line.abbreviated
  typed-input.a-dialog-gets-the-line 1 t)

(define-regression typed-input.a-dialog-gets-the-line.wrong-argument
  typed-input.a-dialog-gets-the-line 2 nil)

(define-regression typed-input.a-dialog-gets-the-line.named-arguments
  typed-input.a-dialog-gets-the-line 6 t)

(define-regression typed-input.a-dialog-gets-the-line.no-command
  typed-input.a-dialog-gets-the-line 12 t)

(define-regression syntax.a-type-has-words-for-a-wrong-name.wrong
  syntax.a-type-has-words-for-a-wrong-name ((#\a #\b)) (#\b) nil nil)

(define-regression syntax.a-type-has-words-for-a-wrong-name.unfinished
  syntax.a-type-has-words-for-a-wrong-name ((#\a #\b)) (#\a) nil nil)

(define-regression syntax.a-type-has-words-for-a-wrong-name.inside
  syntax.a-type-has-words-for-a-wrong-name ((#\a #\b)) (#\b) t t)

(define-regression command.a-direct-call-checks-the-names.wrong-name
  command.a-direct-call-checks-the-names 1 7 (:wrong))

(define-regression command.a-direct-call-checks-the-names.wrong-after-right
  command.a-direct-call-checks-the-names 1 7 (:d :wrong))

(define-regression command.a-direct-call-checks-the-names.optional-without-names
  command.a-direct-call-checks-the-names 1 7 ())

(define-regression mailbox.windows-can-be-numbers.large
  mailbox.windows-can-be-numbers 0 0 t)

(define-regression calls.events-are-decoded-when-they-are-taken-out.gone-first
  calls.events-are-decoded-when-they-are-taken-out ((:key-press 3) (:key-press 1)) 10)

(define-regression reader.events-reach-the-window-that-they-were-for.same-number
  reader.events-reach-the-window-that-they-were-for
  ((:open 0) (:key 0) (:close 0) (:open 0) (:take 1)) nil)

(define-regression reader.events-reach-the-window-that-they-were-for.keymap-after-key
  reader.events-reach-the-window-that-they-were-for
  ((:open 0) (:key 0) (:keymap 1) (:take 1)) t)

(define-regression reader.every-end-is-noticed.end
  reader.every-end-is-noticed :end 2)

(define-regression reader.every-end-is-noticed.kill
  reader.every-end-is-noticed :kill 1)

(define-regression reader.every-end-is-noticed.failure
  reader.every-end-is-noticed :failure 1)

(define-regression reader.every-end-is-noticed.close
  reader.every-end-is-noticed :close 1)

(define-regression reader.every-end-is-noticed.close-by-the-reader
  reader.every-end-is-noticed :close-by-the-reader 1)

(define-regression reader.every-end-is-noticed.close-with-the-lock
  reader.every-end-is-noticed :close-with-the-lock 1)

(define-regression reader.requests-are-complete.kill
  reader.requests-are-complete :kill)

(define-regression reader.requests-are-complete.answer
  reader.requests-are-complete :answer)

(define-regression reader.requests-are-complete.late-answer
  reader.requests-are-complete :late-answer)

(define-regression reader.requests-are-complete.failure
  reader.requests-are-complete :failure)

(define-regression reader.bad-arguments-lose-nothing.flat-icon
  reader.bad-arguments-lose-nothing :flat-icon)

(define-regression reader.bad-arguments-lose-nothing.icon-without-pixels
  reader.bad-arguments-lose-nothing :icon-without-pixels)

(define-regression reader.bad-arguments-lose-nothing.title
  reader.bad-arguments-lose-nothing :title)

(define-regression reader.bad-arguments-lose-nothing.size
  reader.bad-arguments-lose-nothing :size)

(define-regression reader.bad-arguments-lose-nothing.keycode
  reader.bad-arguments-lose-nothing :keycode)

(define-regression reader.bad-arguments-lose-nothing.cursor-without-a-window
  reader.bad-arguments-lose-nothing :cursor-without-a-window)

(define-regression reader.whoever-waits-comes-next.once
  reader.whoever-waits-comes-next 1)

(define-regression session.one-thread-has-the-baton.four-threads
  session.one-thread-has-the-baton 4 30)

(define-regression session.cleanup-forms-run-with-the-baton.given
  session.cleanup-forms-run-with-the-baton :given)

(define-regression session.cleanup-forms-run-with-the-baton.waited
  session.cleanup-forms-run-with-the-baton :waited)

(define-regression session.cleanup-forms-run-with-the-baton.before-giving
  session.cleanup-forms-run-with-the-baton :before-giving)

(define-regression session.cleanup-forms-run-with-the-baton.taken
  session.cleanup-forms-run-with-the-baton :taken)

(define-regression session.a-thread-that-has-ended-does-not-keep-the-baton.killed
  session.a-thread-that-has-ended-does-not-keep-the-baton t)

(define-regression session.a-thread-that-has-ended-does-not-keep-the-baton.returned
  session.a-thread-that-has-ended-does-not-keep-the-baton nil)

(define-regression session.a-loop-gives-the-baton-while-it-waits.three-events
  session.a-loop-gives-the-baton-while-it-waits 3)

(define-regression session.giving-alone-leaves-nothing-behind.many
  session.giving-alone-leaves-nothing-behind 2000)

(define-regression session.a-thread-that-is-ended-while-it-enters-is-no-runner.entered
  session.a-thread-that-is-ended-while-it-enters-is-no-runner :entered)

(define-regression session.a-thread-that-is-ended-while-it-enters-is-no-runner.waiting
  session.a-thread-that-is-ended-while-it-enters-is-no-runner :waiting)

(define-regression session.giving-and-taking-costs-little.once
  session.giving-and-taking-costs-little 200000)

(define-regression session.an-event-is-handled-by-the-owner-of-its-window.thirty
  session.an-event-is-handled-by-the-owner-of-its-window 7 30)

(define-regression session.a-thread-that-does-not-come-holds-up-nobody.long
  session.a-thread-that-does-not-come-holds-up-nobody 8 3)

(define-regression session.a-thread-that-does-not-come-holds-up-nobody.short
  session.a-thread-that-does-not-come-holds-up-nobody 2 3)

(define-regression session.a-thread-that-does-not-come-holds-up-nobody.no-pause
  session.a-thread-that-does-not-come-holds-up-nobody 0 6)

(define-regression session.the-window-of-a-dead-thread-is-disconnected.no-event
  session.the-window-of-a-dead-thread-is-disconnected 0 2)

(define-regression session.the-window-of-a-dead-thread-is-disconnected.alone
  session.the-window-of-a-dead-thread-is-disconnected 1 1)

(define-regression session.the-window-of-a-dead-thread-is-disconnected.two-events
  session.the-window-of-a-dead-thread-is-disconnected 2 2)

(define-regression session.a-window-without-a-runner-can-be-closed.with-calls
  session.a-window-without-a-runner-can-be-closed 3)

(define-regression session.a-window-without-a-runner-can-be-closed.alone
  session.a-window-without-a-runner-can-be-closed 0)

(define-regression session.the-others-go-on-while-a-thread-is-in-the-debugger.command
  session.the-others-go-on-while-a-thread-is-in-the-debugger nil nil)

(define-regression session.the-others-go-on-while-a-thread-is-in-the-debugger.critical
  session.the-others-go-on-while-a-thread-is-in-the-debugger t nil)

(define-regression session.the-others-go-on-while-a-thread-is-in-the-debugger.critical-twice
  session.the-others-go-on-while-a-thread-is-in-the-debugger t t)

(define-regression session.the-others-go-on-while-a-thread-is-in-the-debugger.command-twice
  session.the-others-go-on-while-a-thread-is-in-the-debugger nil t)

(define-regression session.a-thread-that-does-not-run-the-loop-waits-for-its-turn.with-baton
  session.a-thread-that-does-not-run-the-loop-waits-for-its-turn t)

(define-regression session.a-thread-that-does-not-run-the-loop-waits-for-its-turn.connect
  session.a-thread-that-does-not-run-the-loop-waits-for-its-turn nil)

(define-regression session.the-others-run-while-the-baton-is-released.waits
  session.the-others-run-while-the-baton-is-released t)

(define-regression session.the-others-run-while-the-baton-is-released.computes
  session.the-others-run-while-the-baton-is-released nil)
(define-regression keyboard.each-usable-entry-of-a-menu-has-a-hint.part-of-a-submenu
  keyboard.each-usable-entry-of-a-menu-has-a-hint ((nil nil) (t nil) (t 3)) (1 2))

(define-regression keyboard.a-plain-key-shows-hints-only-if-it-is-free.free
  keyboard.a-plain-key-shows-hints-only-if-it-is-free nil nil t)

(define-regression keyboard.a-plain-key-shows-hints-only-if-it-is-free.key-of-a-command
  keyboard.a-plain-key-shows-hints-only-if-it-is-free :key nil t)

(define-regression keyboard.a-plain-key-shows-hints-only-if-it-is-free.first-key-of-a-command
  keyboard.a-plain-key-shows-hints-only-if-it-is-free :prefix nil t)

(define-regression keyboard.a-scroller-takes-the-focus-if-nothing-inside-does.wheel
  keyboard.a-scroller-takes-the-focus-if-nothing-inside-does nil nil
  ((:contents 300) (:wheel 1) (:wheel 2) (:wheel -1)))

(define-regression keyboard.a-scrollbar-has-a-hint-if-it-can-scroll.neither
  keyboard.a-scrollbar-has-a-hint-if-it-can-scroll 20 20)

(define-regression keyboard.a-scrollbar-has-a-hint-if-it-can-scroll.one
  keyboard.a-scrollbar-has-a-hint-if-it-can-scroll 300 20)

(define-regression keyboard.hints-leave-room-to-read.a-table
  keyboard.hints-leave-room-to-read 8 5 34)

(define-regression keyboard.hints-in-a-text-leave-the-other-words-alone.zone
  keyboard.hints-in-a-text-leave-the-other-words-alone
  ((4 nil) (4 t) (4 nil) (9 nil) (3 t) (2 nil)) :zone 200)

(define-regression keyboard.hints-in-a-text-leave-the-other-words-alone.line
  keyboard.hints-in-a-text-leave-the-other-words-alone
  ((4 nil) (4 t) (4 nil) (9 nil) (3 t) (2 nil)) :line 200)

(define-regression keyboard.hints-in-a-text-leave-the-other-words-alone.wrap
  keyboard.hints-in-a-text-leave-the-other-words-alone
  ((4 nil) (4 t) (4 nil) (9 nil) (3 t) (2 nil)) :wrap 200)

(define-regression keyboard.hints-in-a-text-leave-the-other-words-alone.broken
  keyboard.hints-in-a-text-leave-the-other-words-alone
  ((9 nil) (9 t)) :wrap 200)

(define-regression keyboard.a-hint-is-in-the-row-of-its-zone.low-rows
  keyboard.a-hint-is-in-the-row-of-its-zone 10 22)

(define-regression splits.sizes-follow-the-proportions.held-at-the-minimum
  splits.sizes-follow-the-proportions
  :horizontal (60 0) (0 1 0 0 0) 100)

(define-regression splits.a-split-tells-its-client.disabled
  splits.a-split-tells-its-client
  :horizontal (0 0 0) ((:enable nil) (:press 0 0) (:move 100)))

(define-regression splits.a-split-tells-its-client.given-up
  splits.a-split-tells-its-client
  :horizontal (0 0 0) ((:press 0 0) (:move 100) (:escape)))

(define-regression splits.a-split-tells-its-client.a-key-during-a-drag
  splits.a-split-tells-its-client
  :horizontal (0 0 0) ((:press 1 0) (:key :home 0) (:escape)))

(define-regression splits.an-update-keeps-what-the-user-has-set.same
  splits.an-update-keeps-what-the-user-has-set
  :horizontal ((:user 97) (:same)))

(define-regression splits.an-update-keeps-what-the-user-has-set.another-value
  splits.an-update-keeps-what-the-user-has-set
  :horizontal ((:user 97) (:value (3 1))))

(define-regression splits.the-height-follows-the-divider.narrow
  splits.the-height-follows-the-divider
  (30) (20 0))

(define-regression splits.a-split-tells-its-client.a-key-when-disabled
  splits.a-split-tells-its-client
  :horizontal (0 0 0) ((:enable nil) (:key :page-down 0)))

(define-regression splits.a-split-tells-its-client.a-double-click-when-disabled
  splits.a-split-tells-its-client
  :horizontal (0 0 0) ((:set (3 1 1)) (:enable nil) (:double 0)))

(define-regression splits.an-update-keeps-what-the-user-has-set.not-moved
  splits.an-update-keeps-what-the-user-has-set
  :horizontal ((:user 147) (:default (1 4))))

(define-regression splits.an-update-keeps-what-the-user-has-set.given-up
  splits.an-update-keeps-what-the-user-has-set
  :horizontal ((:give-up 97) (:default (1 4))))

(define-regression splits.an-update-keeps-what-the-user-has-set.set-back
  splits.an-update-keeps-what-the-user-has-set
  :horizontal ((:user 97) (:set-back) (:default (1 4))))

(define-regression marks.a-layout-can-give-a-child-two-sizes.undeclared
  marks.a-layout-can-give-a-child-two-sizes nil 1 2 (80 40))

(define-regression marks.a-layout-can-give-a-child-two-sizes.declared
  marks.a-layout-can-give-a-child-two-sizes t 1 2 (80 40))

(define-regression marks.the-check-finds-a-button-that-is-not-asked.forgotten
  marks.the-check-finds-a-button-that-is-not-asked t nil 1)

(define-regression marks.the-check-finds-a-button-that-is-not-asked.asked
  marks.the-check-finds-a-button-that-is-not-asked nil nil 1)

(define-regression session.a-thread-ended-at-a-step-leaves-the-session-working.before-giving
  session.a-thread-ended-at-a-step-leaves-the-session-working :before-giving 1)

(define-regression session.a-thread-ended-at-a-step-leaves-the-session-working.given
  session.a-thread-ended-at-a-step-leaves-the-session-working :given 2)

(define-regression session.a-thread-ended-at-a-step-leaves-the-session-working.waited
  session.a-thread-ended-at-a-step-leaves-the-session-working :waited 3)

(define-regression session.a-thread-ended-at-a-step-leaves-the-session-working.taken
  session.a-thread-ended-at-a-step-leaves-the-session-working :taken 4)

(define-regression session.a-thread-ended-at-any-time-leaves-the-session-working.seed-20261227
  session.a-thread-ended-at-any-time-leaves-the-session-working 20261227)

(define-regression session.a-thread-ended-at-any-time-leaves-the-session-working.seed-7
  session.a-thread-ended-at-any-time-leaves-the-session-working 7)

(define-regression session.taking-the-baton-back-can-not-be-left.killed
  session.taking-the-baton-back-can-not-be-left t)

(define-regression session.taking-the-baton-back-can-not-be-left.interrupted
  session.taking-the-baton-back-can-not-be-left nil)

(define-regression session.a-wrong-use-of-the-baton-is-an-error.loop-inside
  session.a-wrong-use-of-the-baton-is-an-error :loop-inside)

(define-regression session.a-wrong-use-of-the-baton-is-an-error.events-inside
  session.a-wrong-use-of-the-baton-is-an-error :events-inside)

(define-regression session.a-wrong-use-of-the-baton-is-an-error.released-outside
  session.a-wrong-use-of-the-baton-is-an-error :released-outside)

(define-regression session.a-wrong-use-of-the-baton-is-an-error.released-twice
  session.a-wrong-use-of-the-baton-is-an-error :released-twice)

(define-regression session.a-handler-can-run-the-loop.three
  session.a-handler-can-run-the-loop 3)

(define-regression session.the-debugger-gives-the-baton-without-a-loop.command
  session.the-debugger-gives-the-baton-without-a-loop nil)

(define-regression session.the-debugger-gives-the-baton-without-a-loop.critical
  session.the-debugger-gives-the-baton-without-a-loop t)

(define-regression session.the-first-event-of-a-window-is-not-lost.alone
  session.the-first-event-of-a-window-is-not-lost nil)

(define-regression session.the-first-event-of-a-window-is-not-lost.with-a-runner
  session.the-first-event-of-a-window-is-not-lost t)

(define-regression session.who-leaves-first-does-not-decide-about-a-dead-window.no-event
  session.who-leaves-first-does-not-decide-about-a-dead-window 0)

(define-regression session.who-leaves-first-does-not-decide-about-a-dead-window.two-events
  session.who-leaves-first-does-not-decide-about-a-dead-window 2)

(define-regression ports.an-adopted-window-can-be-closed.once
  ports.an-adopted-window-can-be-closed 1)

(define-regression application.a-killed-application-takes-its-windows-with-it.killed
  application.a-killed-application-takes-its-windows-with-it t)

(define-regression application.a-killed-application-takes-its-windows-with-it.exits
  application.a-killed-application-takes-its-windows-with-it nil)

(define-regression session.the-baton-goes-to-the-thread-that-waited-longest.three
  session.the-baton-goes-to-the-thread-that-waited-longest 3)

(define-regression session.a-baton-that-is-not-taken-goes-to-the-next.stopped
  session.a-baton-that-is-not-taken-goes-to-the-next :stopped)

(define-regression session.a-baton-that-is-not-taken-goes-to-the-next.ended
  session.a-baton-that-is-not-taken-goes-to-the-next :ended)

(define-regression session.a-thread-with-endless-work-lets-the-others-run.three
  session.a-thread-with-endless-work-lets-the-others-run 3)

(define-regression session.the-locks-of-the-library-are-leaves.five
  session.the-locks-of-the-library-are-leaves 5)

(define-regression session.a-window-is-disconnected-by-its-owner.stranger
  session.a-window-is-disconnected-by-its-owner nil nil nil)

(define-regression session.a-window-is-disconnected-by-its-owner.runner
  session.a-window-is-disconnected-by-its-owner t nil nil)

(define-regression session.a-window-is-disconnected-by-its-owner.left-to-the-owner
  session.a-window-is-disconnected-by-its-owner nil t nil)

(define-regression session.a-window-is-disconnected-by-its-owner.the-owner-is-done-first
  session.a-window-is-disconnected-by-its-owner nil t :after-the-return)

(define-regression session.a-window-is-disconnected-by-its-owner.the-recording-waits-for-the-note
  session.a-window-is-disconnected-by-its-owner nil t :before-the-note)

(define-regression session.a-window-is-disconnected-by-its-owner.runner-leaves-it
  session.a-window-is-disconnected-by-its-owner t t nil)

(define-regression session.a-window-is-updated-by-its-owner.six
  session.a-window-is-updated-by-its-owner 6)

(define-regression session.the-baton-is-kept-in-a-critical-section.inside
  session.the-baton-is-kept-in-a-critical-section t)

(define-regression session.the-baton-is-kept-in-a-critical-section.outside
  session.the-baton-is-kept-in-a-critical-section nil)

(define-regression session.matches-a-model.every-operation
  session.matches-a-model
  ((:enter 0) (:enter 0) (:enter 0) (:post 0) (:post 1) (:post 2) (:tell 1)
   (:connect 2) (:post 3) (:post 0) (:kill 0) (:post 0) (:post 1) (:tell 0)
   (:leave 0) (:post 0) (:post 1) (:tell 0) (:kill 0) (:post 0) (:post 1)
   (:enter 0) (:post 0) (:post 1) (:enter 0) (:post 2) (:tell 1)))

(define-regression session.matches-a-model.alone-again
  session.matches-a-model
  ((:enter 0) (:post 0) (:kill 0) (:post 0) (:post 0) (:enter 0) (:post 0)
   (:post 1) (:leave 0) (:enter 0) (:post 0)))

(define-regression layers.a-zone-stays-clear-of-its-anchor.above
  layers.a-zone-stays-clear-of-its-anchor 100 70 20 200)

(define-regression layers.a-zone-stays-clear-of-its-anchor.below
  layers.a-zone-stays-clear-of-its-anchor 100 10 20 30)

(define-regression typed-input.the-list-follows-the-text.narrower-and-wider
  typed-input.the-list-follows-the-text
  ((:type "typed-p") (:key (#\Backspace)) (:choose 0) (:type "5 ") (:type "b")))

(define-regression typed-input.the-list-follows-the-text.nothing-possible
  typed-input.the-list-follows-the-text ((:type "zz") (:key (#\Backspace)) (:key (#\Backspace))))

(define-regression typed-input.a-name-that-is-gone-is-refused.gone
  typed-input.a-name-that-is-gone-is-refused 1 1)

(define-regression typed-input.a-name-that-is-gone-is-refused.still-there
  typed-input.a-name-that-is-gone-is-refused 1 2)

(define-regression typed-input.the-help-knows-the-defaults.nothing-given
  typed-input.the-help-knows-the-defaults 3 nil nil)

(define-regression typed-input.the-help-knows-the-defaults.one-given
  typed-input.the-help-knows-the-defaults 3 7 t)

(define-regression input-history.a-line-of-the-list-is-yanked.second-line
  input-history.a-line-of-the-list-is-yanked "" 1 nil)

(define-regression input-history.a-line-of-the-list-is-yanked.part
  input-history.a-line-of-the-list-is-yanked "typed-pay " 1 nil)

(define-regression input-history.a-line-of-the-list-is-yanked.cleared
  input-history.a-line-of-the-list-is-yanked "" 0 t)

(define-regression typed-input.broken-help-costs-nothing.default-form
  typed-input.broken-help-costs-nothing 0 (1 2))

(define-regression typed-input.broken-help-costs-nothing.unparse
  typed-input.broken-help-costs-nothing 1 (1 2))

(define-regression typed-input.broken-help-costs-nothing.description
  typed-input.broken-help-costs-nothing 2 (1 2))

(define-regression fields.annotations-are-only-shown.typing-after-one
  fields.annotations-are-only-shown "ab" ((2 "(who) ")) ((:key (:end)) (:text "b") (:key (:left))))

(define-regression fields.annotations-are-only-shown.a-press-in-one
  fields.annotations-are-only-shown "ab" ((1 "(who) ")) ((:click 20) (:key (:right :shift))))

(define-regression fields.annotations-look-like-text.around-a-range
  fields.annotations-look-like-text "aB. a" ((1 "(who) ") (3 "x")) 1 2)

(define-regression typed-input.prompts-are-in-the-line.default
  typed-input.prompts-are-in-the-line 4 t)

(define-regression typed-input.prompts-are-in-the-line.part-in-a-part
  typed-input.prompts-are-in-the-line 8 nil)

(define-regression typed-input.a-key-paints-only-the-line.longer-argument
  typed-input.a-key-paints-only-the-line 4 ((#\2) (#\1) (:left) (:right)))

(define-regression application.a-moving-question-leaves-its-window.picker-and-help
  application.a-moving-question-leaves-its-window t t nil)

(define-regression application.a-moving-question-leaves-its-window.new-focus
  application.a-moving-question-leaves-its-window nil nil t)

(define-regression pickers.the-picker-is-for-the-caret.key-twice
  pickers.the-picker-is-for-the-caret :accept nil ((:toggle) (:toggle)))

(define-regression pickers.the-picker-is-for-the-caret.follows
  pickers.the-picker-is-for-the-caret :accept t
  ((:toggle) (:click 3) (:type "to ") (:toggle) (:click 7) (:key (:home))))

(define-regression pickers.the-picker-is-for-the-caret.slider
  pickers.the-picker-is-for-the-caret :modal nil ((:toggle) (:grab) (:slide 4)))

(define-regression pickers.the-picker-is-for-the-caret.button
  pickers.the-picker-is-for-the-caret :edge nil ((:press) (:target 3) (:press)))

(define-regression pickers.the-picker-leaves-with-the-focus.back
  pickers.the-picker-leaves-with-the-focus :edge t t)

(define-regression pickers.the-picker-leaves-with-the-focus.asked-for
  pickers.the-picker-leaves-with-the-focus :modal nil t)

(define-regression pickers.always-shown.dialog pickers.always-shown t 5)

(define-regression pickers.always-shown.prompt pickers.always-shown nil 5)

(define-regression pickers.the-picker-is-for-the-caret.begins-at-the-part
  pickers.the-picker-is-for-the-caret :accept t ((:type "3 to ") (:toggle) (:click 5)))

(define-regression scrolling.a-following-view-goes-along-with-the-end.output-at-the-end
  scrolling.a-following-view-goes-along-with-the-end
  (30 30 30) nil ((:write 20) (:look 0) (:write 5)))

(define-regression scrolling.a-following-view-goes-along-with-the-end.output-further-up
  scrolling.a-following-view-goes-along-with-the-end
  (30 30 30) nil ((:scroll -10) (:write 20) (:look 0) (:scroll 1000) (:write 20)))

(define-regression scrolling.a-following-view-goes-along-with-the-end.deleted-lines
  scrolling.a-following-view-goes-along-with-the-end
  (30 30 30 30) 4 ((:scroll -20) (:write 20) (:look 0) (:write 20)))

(define-regression scrolling.a-following-view-goes-along-with-the-end.lower-window
  scrolling.a-following-view-goes-along-with-the-end
  (30 30 30) nil ((:height 20) (:write 10)))

(define-regression typed-input.the-transcript-shows-every-answer.one-object
  typed-input.the-transcript-shows-every-answer ((0 nil)) 1)

(define-regression typed-input.the-transcript-shows-every-answer.typed-parts
  typed-input.the-transcript-shows-every-answer ((8 nil) (0 t) (4 nil)) 100)

(define-regression typed-input.the-transcript-shows-every-answer.typed-secrets
  typed-input.the-transcript-shows-every-answer ((5 nil) (10 nil) (11 nil)) 100)

(define-regression typed-input.the-transcript-shows-every-answer.supplied-secrets
  typed-input.the-transcript-shows-every-answer ((6 nil) (12 nil)) 100)

(define-regression typed-input.the-transcript-shows-every-answer.limit
  typed-input.the-transcript-shows-every-answer ((0 nil) (1 nil) (2 nil) (3 nil)) 3)

(define-regression typed-input.the-transcript-is-copied-as-it-is-shown.secrets
  typed-input.the-transcript-is-copied-as-it-is-shown (5 10 12))

(define-regression typed-input.a-wrong-object-leaves-no-line.one
  typed-input.a-wrong-object-leaves-no-line 1)

(define-regression forms.a-form-is-read-as-the-reader-reads-it.comments
  forms.a-form-is-read-as-the-reader-reads-it
  ((:atom 0) (:atom 2) (:list 2) (:atom 7) (:list 3)) " x")

(define-regression forms.the-beginning-of-a-form-is-incomplete.block-comment
  forms.the-beginning-of-a-form-is-incomplete ((:atom 0) (:atom 2) (:list 2)) 21)

(define-regression forms.symbols-are-made-once-and-at-the-end.two
  forms.symbols-are-made-once-and-at-the-end ("a" "b" "a"))

(define-regression forms.an-object-in-a-form-is-its-value.symbol
  forms.an-object-in-a-form-is-its-value 2 "")

(define-regression forms.an-object-in-a-form-is-its-value.list
  forms.an-object-in-a-form-is-its-value 3 "'x ")

(define-regression forms.a-form-is-evaluated-once-after-return.one
  forms.a-form-is-evaluated-once-after-return 1)

(define-regression forms.nothing-runs-by-reading.typed
  forms.nothing-runs-by-reading "(list " nil)

(define-regression forms.nothing-runs-by-reading.entered
  forms.nothing-runs-by-reading "" t)

(define-regression forms.motion-visits-every-expression.objects
  forms.motion-visits-every-expression (26 27 0) 0 t)

(define-regression forms.motion-visits-every-expression.comments
  forms.motion-visits-every-expression (22 9 23) 2 t)

(define-regression forms.syntax-stops-at-an-object.escape
  forms.syntax-stops-at-an-object "a\\" "X Y")

(define-regression forms.syntax-stops-at-an-object.string
  forms.syntax-stops-at-an-object "\"abc" "\" b")

(define-regression forms.syntax-stops-at-an-object.dispatch
  forms.syntax-stops-at-an-object "#" "\\a b")

(define-regression forms.killing-and-transposing-keep-objects.object
  forms.killing-and-transposing-keep-objects (27 22) 0 nil)

(define-regression dialogs.forms-are-read-at-the-end.wrong
  dialogs.forms-are-read-at-the-end t t)

(define-regression typed-input.the-lines-of-a-pane-begin-at-the-same-place.transcript
  typed-input.the-lines-of-a-pane-begin-at-the-same-place "x" t nil)

(define-regression typed-input.the-lines-of-a-pane-begin-at-the-same-place.typein
  typed-input.the-lines-of-a-pane-begin-at-the-same-place "Al" nil t)

(define-regression edit.case-changes-up-to-the-end-of-a-word.object
  edit.case-changes-up-to-the-end-of-a-word (5 0) 2 :upcase-word)

(define-regression edit.case-changes-up-to-the-end-of-a-word.capitalize
  edit.case-changes-up-to-the-end-of-a-word (4 2) 0 :capitalize-word)

(define-regression edit.words-are-exchanged-as-a-whole.objects
  edit.words-are-exchanged-as-a-whole (5 7 0) 0 3)

(define-regression edit.words-are-exchanged-as-a-whole.plain
  edit.words-are-exchanged-as-a-whole (0 1) 0 1)

(define-regression forms.an-unknown-name-is-wrong-input.command
  forms.an-unknown-name-is-wrong-input "" "form-name")

(define-regression typein.a-drag-marks-the-output.two-lines
  typein.a-drag-marks-the-output 2 7 nil t :key)

(define-regression typein.a-drag-marks-the-output.asking
  typein.a-drag-marks-the-output 7 2 t nil :click)

(define-regression typein.a-drag-marks-the-output.only-a-click
  typein.a-drag-marks-the-output 3 3 t t :key)

(define-regression typein.a-drag-marks-the-output.click-after-a-mark
  typein.a-drag-marks-the-output 0 3 nil nil :object)

(define-regression select-text.the-text-of-a-row-can-be-anywhere-in-it.indented
  select-text.the-text-of-a-row-can-be-anywhere-in-it 20 10 6)

(define-regression typed-input.a-growing-transcript-gets-the-extra-room.interactor
  typed-input.a-growing-transcript-gets-the-extra-room 5 200 nil)

(define-regression typed-input.a-growing-transcript-gets-the-extra-room.command-pane
  typed-input.a-growing-transcript-gets-the-extra-room 3 160 t)

(define-regression typed-input.a-transcript-leaves-the-room-to-others.demo
  typed-input.a-transcript-leaves-the-room-to-others 5 500)

(define-regression typed-input.a-transcript-leaves-the-room-to-others.little-room
  typed-input.a-transcript-leaves-the-room-to-others 8 130)

(define-regression session.every-transition-can-be-left.entered-kill
  session.every-transition-can-be-left :entered :kill t 1 2)

(define-regression session.every-transition-can-be-left.entered-throw
  session.every-transition-can-be-left :entered :throw nil 1 2)

(define-regression session.every-transition-can-be-left.entered-continue
  session.every-transition-can-be-left :entered :continue t 1 2)

(define-regression session.every-transition-can-be-left.registered-kill
  session.every-transition-can-be-left :registered :kill nil 1 2)

(define-regression session.every-transition-can-be-left.registered-throw
  session.every-transition-can-be-left :registered :throw t 1 2)

(define-regression session.every-transition-can-be-left.registered-continue
  session.every-transition-can-be-left :registered :continue nil 1 2)

(define-regression session.every-transition-can-be-left.before-giving-kill
  session.every-transition-can-be-left :before-giving :kill t 1 2)

(define-regression session.every-transition-can-be-left.before-giving-throw
  session.every-transition-can-be-left :before-giving :throw nil 1 2)

(define-regression session.every-transition-can-be-left.before-giving-continue
  session.every-transition-can-be-left :before-giving :continue t 1 2)

(define-regression session.every-transition-can-be-left.given-kill
  session.every-transition-can-be-left :given :kill nil 1 2)

(define-regression session.every-transition-can-be-left.given-throw
  session.every-transition-can-be-left :given :throw t 1 2)

(define-regression session.every-transition-can-be-left.given-continue
  session.every-transition-can-be-left :given :continue nil 1 2)

(define-regression session.every-transition-can-be-left.waited-kill
  session.every-transition-can-be-left :waited :kill t 1 2)

(define-regression session.every-transition-can-be-left.waited-throw
  session.every-transition-can-be-left :waited :throw nil 1 2)

(define-regression session.every-transition-can-be-left.waited-continue
  session.every-transition-can-be-left :waited :continue t 1 2)

(define-regression session.every-transition-can-be-left.taken-kill
  session.every-transition-can-be-left :taken :kill nil 1 2)

(define-regression session.every-transition-can-be-left.taken-throw
  session.every-transition-can-be-left :taken :throw t 1 2)

(define-regression session.every-transition-can-be-left.taken-continue
  session.every-transition-can-be-left :taken :continue nil 1 2)

(define-regression session.every-transition-can-be-left.leaving-kill
  session.every-transition-can-be-left :leaving :kill t 1 2)

(define-regression session.every-transition-can-be-left.leaving-throw
  session.every-transition-can-be-left :leaving :throw nil 1 2)

(define-regression session.every-transition-can-be-left.leaving-continue
  session.every-transition-can-be-left :leaving :continue t 1 2)

(define-regression session.every-transition-can-be-left.second-wait
  session.every-transition-can-be-left :given :throw t 2 3)

(define-regression session.every-transition-can-be-left.second-wait-alone
  session.every-transition-can-be-left :waited :kill nil 3 1)

(define-regression session.every-place-of-a-transition-is-listed.loop
  session.every-place-of-a-transition-is-listed t)

(define-regression session.every-place-of-a-transition-is-listed.alone
  session.every-place-of-a-transition-is-listed nil)

(define-regression session.a-short-offer-does-not-go-round-without-end.twenty
  session.a-short-offer-does-not-go-round-without-end 20)

(define-regression ports.a-window-belongs-to-a-runner.the-owner-ends-first
  ports.a-window-belongs-to-a-runner 2 nil :runner t)

(define-regression ports.a-window-belongs-to-a-runner.adopted-and-the-owner-ends-first
  ports.a-window-belongs-to-a-runner 2 t :stranger t)

(define-regression select-text.a-zone-is-copied-as-it-is-shown.lines
  select-text.a-zone-is-copied-as-it-is-shown (:vbox :hbox) ("red" nil "two words"))

(define-regression select-text.a-zone-is-copied-as-it-is-shown.grid
  select-text.a-zone-is-copied-as-it-is-shown (:grid :paragraph) ("red" nil))

(define-regression select-text.a-zone-is-copied-as-it-is-shown.no-text
  select-text.a-zone-is-copied-as-it-is-shown (:hbox) (nil))

(define-regression select-text.gadgets-and-objects-are-copied-as-they-are-shown.secret
  select-text.gadgets-and-objects-are-copied-as-they-are-shown "secret")

(define-regression select-text.a-mark-is-strong-if-copy-takes-it.without-focus
  select-text.a-mark-is-strong-if-copy-takes-it (:mark-first :field))

(define-regression select-text.a-mark-is-strong-if-copy-takes-it.selection-in-a-field
  select-text.a-mark-is-strong-if-copy-takes-it (:selected :field :selected))

(define-regression select-text.a-mark-is-strong-if-copy-takes-it.other-output-has-the-focus
  select-text.a-mark-is-strong-if-copy-takes-it (:second :mark-first))

(define-regression select-text.a-mark-is-strong-if-copy-takes-it.layer
  select-text.a-mark-is-strong-if-copy-takes-it (:first :layer))

(define-regression forms.the-innermost-known-operator-counts.unknown
  forms.the-innermost-known-operator-counts ("(car " "(no-such-operator "))

(define-regression forms.the-innermost-known-operator-counts.quoted
  forms.the-innermost-known-operator-counts ("(cons 1 " "'(cdr "))

(define-regression forms.the-innermost-known-operator-counts.closed
  forms.the-innermost-known-operator-counts ("(cdr (car y) "))

(define-regression forms.the-parameters-are-shown-while-a-form-is-typed.inside
  forms.the-parameters-are-shown-while-a-form-is-typed t)

(define-regression forms.the-parameters-are-shown-while-a-form-is-typed.closed
  forms.the-parameters-are-shown-while-a-form-is-typed nil)

(define-regression command-dialogs.the-dialog-gives-what-the-line-gives.follows
  command-dialogs.the-dialog-gives-what-the-line-gives 1 4 () nil -1)

(define-regression command-dialogs.the-dialog-gives-what-the-line-gives.entire
  command-dialogs.the-dialog-gives-what-the-line-gives 1 -1 ("8" "9" "no") t 2)

(define-regression command-dialogs.the-dialog-gives-what-the-line-gives.gap
  command-dialogs.the-dialog-gives-what-the-line-gives 2 3 ("8") t -1)

(define-regression command-dialogs.giving-up-leaves-the-line.wrong
  command-dialogs.giving-up-leaves-the-line 2)

(define-regression command-dialogs.giving-up-leaves-the-line.gadget
  command-dialogs.giving-up-leaves-the-line 5)

(define-regression command-dialogs.a-dialog-in-place-of-the-line.object
  command-dialogs.a-dialog-in-place-of-the-line (3) nil)

(define-regression command-dialogs.a-dialog-in-place-of-the-line.canceled
  command-dialogs.a-dialog-in-place-of-the-line (clim3:? 5) t)

(define-regression dialogs.a-composition-is-in-one-field.vanished
  dialogs.a-composition-is-in-one-field ((:focus 1) (:compose) (:count 1) (:compose) (:commit)))

(define-regression dialogs.a-composition-is-in-one-field.goes-on
  dialogs.a-composition-is-in-one-field ((:compose) (:count 3) (:compose) (:commit)))

(define-regression dialogs.each-style-shows-the-value.number
  dialogs.each-style-shows-the-value 3 0 t ((:set 1) (:key (:up))))

(define-regression dialogs.a-neighbor-gets-the-focus.last
  dialogs.a-neighbor-gets-the-focus 2 1 2 1)

(define-regression dialogs.a-neighbor-gets-the-focus.next
  dialogs.a-neighbor-gets-the-focus 3 0 1 0)

(define-regression command-dialogs.no-gaps.pin-1 command-dialogs.no-gaps 5 2)

(define-regression command-dialogs.the-default-that-is-shown.pin-1
  command-dialogs.the-default-that-is-shown 1 2 3)

(define-regression command-dialogs.an-unknown-default-is-asked-for.pin-1
  command-dialogs.an-unknown-default-is-asked-for -1 t)

(define-regression command-dialogs.giving-up-leaves-the-line.wrong-name
  command-dialogs.giving-up-leaves-the-line 3)

(define-regression application.a-start-that-is-left-leaves-one-owner.claimed
  application.a-start-that-is-left-leaves-one-owner t)

(define-regression application.a-start-that-is-left-leaves-one-owner.not-claimed
  application.a-start-that-is-left-leaves-one-owner nil)

(define-regression application.a-call-runs-in-the-thread-of-its-application.three
  application.a-call-runs-in-the-thread-of-its-application 3)

(define-regression session.a-thread-that-waits-is-woken-for-its-turn.three
  session.a-thread-that-waits-is-woken-for-its-turn 3)

(define-regression session.a-connect-that-is-left-leaves-nothing.published-kill-runner
  session.a-connect-that-is-left-leaves-nothing :published :kill t)

(define-regression session.a-connect-that-is-left-leaves-nothing.published-kill-stranger
  session.a-connect-that-is-left-leaves-nothing :published :kill nil)

(define-regression session.a-connect-that-is-left-leaves-nothing.published-throw-runner
  session.a-connect-that-is-left-leaves-nothing :published :throw t)

(define-regression session.a-connect-that-is-left-leaves-nothing.published-throw-stranger
  session.a-connect-that-is-left-leaves-nothing :published :throw nil)

(define-regression session.a-connect-that-is-left-leaves-nothing.published-throw-twice-runner
  session.a-connect-that-is-left-leaves-nothing :published :throw-twice t)

(define-regression session.a-connect-that-is-left-leaves-nothing.published-throw-twice-stranger
  session.a-connect-that-is-left-leaves-nothing :published :throw-twice nil)

(define-regression session.a-connect-that-is-left-leaves-nothing.realized-kill-runner
  session.a-connect-that-is-left-leaves-nothing :realized :kill t)

(define-regression session.a-connect-that-is-left-leaves-nothing.realized-kill-stranger
  session.a-connect-that-is-left-leaves-nothing :realized :kill nil)

(define-regression session.a-connect-that-is-left-leaves-nothing.realized-throw-runner
  session.a-connect-that-is-left-leaves-nothing :realized :throw t)

(define-regression session.a-connect-that-is-left-leaves-nothing.realized-throw-stranger
  session.a-connect-that-is-left-leaves-nothing :realized :throw nil)

(define-regression session.a-connect-that-is-left-leaves-nothing.realized-throw-twice-runner
  session.a-connect-that-is-left-leaves-nothing :realized :throw-twice t)

(define-regression session.a-connect-that-is-left-leaves-nothing.realized-throw-twice-stranger
  session.a-connect-that-is-left-leaves-nothing :realized :throw-twice nil)

(define-regression session.a-disconnect-that-is-left-leaves-nothing.kill
  session.a-disconnect-that-is-left-leaves-nothing :kill)

(define-regression session.a-disconnect-that-is-left-leaves-nothing.throw
  session.a-disconnect-that-is-left-leaves-nothing :throw)

(define-regression session.a-disconnect-that-is-left-leaves-nothing.continue
  session.a-disconnect-that-is-left-leaves-nothing :continue)

(define-regression session.a-window-of-a-thread-that-does-not-run-is-kept.somebody-runs
  session.a-window-of-a-thread-that-does-not-run-is-kept t)

(define-regression session.a-window-of-a-thread-that-does-not-run-is-kept.nobody-runs
  session.a-window-of-a-thread-that-does-not-run-is-kept nil)

(define-regression session.input-for-a-window-that-is-being-connected-waits.three
  session.input-for-a-window-that-is-being-connected-waits 3)

(define-regression damage.scrolled-contents.a-half-is-rounded-as-before
  damage.scrolled-contents
  (((:framed 5) (:figure 0) (:paragraph 4)) ((:text 0) (:text 0) (:text 0)))
  nil (((:scroll t 0 23))) 5/4)

(define-regression moves.equal-a-complete-repaint.a-half-is-rounded-as-before
  moves.equal-a-complete-repaint
  (((:text 0) (:text 0) (:text 0)) ((:text 0) (:text 0) (:text 0)))
  nil (((:around 4 11))) 3/2)

(define-regression moves.of-one-view.a-half-is-rounded-as-before
  moves.of-one-view
  ((:figure 2) (:text 0) (:text 0)) :pattern ((0 2 nil)) 3/2)

(define-regression scaled.a-part-of-a-tile-is-the-same-as-in-the-whole.a-single-row
  scaled.a-part-of-a-tile-is-the-same-as-in-the-whole 1 2 5/4 0 0 12 1)

(define-regression focus.a-text-knows-its-press.held-key
  focus.a-text-knows-its-press t
  ((:press #\a t nil nil) (:text "a") (:press #\a t t nil) (:text "a") (:text "a")))

(define-regression focus.a-text-knows-its-press.unwanted
  focus.a-text-knows-its-press nil
  ((:press #\a t nil nil) (:text "a") (:press #\b t nil nil) (:text "ab")))

(define-regression focus.a-text-knows-its-press.caps-lock-and-shift
  focus.a-text-knows-its-press t ((:press #\A t nil t) (:text "a")))

(define-regression focus.a-text-knows-its-press.input-method
  focus.a-text-knows-its-press t
  ((:press #\a t nil nil) (:composition) (:text "a") (:press #\b t nil nil) (:release)
   (:text "b") (:press #\a t t nil) (:text "x") (:press #\a t t nil) (:text "A")))

(define-regression sdl.a-real-keymap-tells-everything.text
  sdl.a-real-keymap-tells-everything t
  ((0 t nil nil t t) (0 nil t nil nil nil) (0 nil nil :super nil nil)
   (0 nil nil :hyper nil nil) (1 t nil nil nil nil)))

(define-regression sdl.a-real-keymap-tells-everything.keys
  sdl.a-real-keymap-tells-everything nil
  ((0 nil t nil nil nil) (2 nil nil nil nil t) (3 t nil :control t nil)))

(define-regression sdl.a-real-keymap-tells-everything.level-5
  sdl.a-real-keymap-tells-everything t
  ((0 nil nil :level-5-shift nil nil) (3 nil nil :level-5-shift nil nil)))

(define-regression sdl.a-real-keymap-tells-everything.keypad-comma
  sdl.a-real-keymap-tells-everything t ((4 nil nil nil nil t) (4 nil nil nil nil nil)))

(define-regression focus.a-text-knows-its-press.held-end-of-a-sequence
  focus.a-text-knows-its-press t
  ((:press #\a t nil nil) (:text "x") (:press #\a t t nil) (:text "x")
   (:press #\a t t nil) (:text "ab")))

(define-regression sdl.a-real-keymap-tells-everything.caps-lock-alone
  sdl.a-real-keymap-tells-everything t ((0 nil nil nil t nil)))

(define-regression focus.a-text-knows-its-press.same-text-of-an-input-method
  focus.a-text-knows-its-press t
  ((:text "x") (:press #\a t nil nil) (:composition) (:press #\a t t nil) (:text "x")
   (:press #\b t t nil) (:text "x") (:press #\b t t nil) (:text "ab")
   (:press #\b t t nil) (:text "ab")))

(define-regression focus.a-text-knows-its-press.another-text-came-between
  focus.a-text-knows-its-press t
  ((:press #\a t nil nil) (:text "x") (:press #\a t nil nil) (:text "ab")
   (:press #\a t t nil) (:text "x")))

(define-regression mailbox.matches-model.motion-behind-a-key
  mailbox.matches-model ((:push :motion 1 0) (:push :key-press 1 0) (:push :motion 1 1)))

(define-regression session.a-close-refused-by-a-transfer-is-asked-once.again
  session.a-close-refused-by-a-transfer-is-asked-once 2 t)

(define-regression session.a-close-refused-by-a-transfer-is-asked-once.once
  session.a-close-refused-by-a-transfer-is-asked-once 0 nil)

(define-regression session.a-thread-that-ends-while-it-decides-leaves-nothing.end
  session.a-thread-that-ends-while-it-decides-leaves-nothing :end)

(define-regression session.a-thread-that-ends-while-it-decides-leaves-nothing.kill
  session.a-thread-that-ends-while-it-decides-leaves-nothing :kill)

(define-regression session.a-question-in-the-window-to-be-closed-gets-its-input.alone
  session.a-question-in-the-window-to-be-closed-gets-its-input 0)

(define-regression session.a-question-in-the-window-to-be-closed-gets-its-input.two
  session.a-question-in-the-window-to-be-closed-gets-its-input 2)

(define-regression session.a-window-closed-while-its-thread-decides-is-left-alone.gone
  session.a-window-closed-while-its-thread-decides-is-left-alone nil)

(define-regression session.a-window-closed-while-its-thread-decides-is-left-alone.again
  session.a-window-closed-while-its-thread-decides-is-left-alone t)

(define-regression session.a-timer-whose-window-is-closed-waits-no-longer.gone
  session.a-timer-whose-window-is-closed-waits-no-longer nil)

(define-regression session.a-timer-whose-window-is-closed-waits-no-longer.again
  session.a-timer-whose-window-is-closed-waits-no-longer t)

(define-regression runtime.a-stretch-is-left-only-where-it-allows.plain
  runtime.a-stretch-is-left-only-where-it-allows :plain)

(define-regression runtime.a-stretch-is-left-only-where-it-allows.nested
  runtime.a-stretch-is-left-only-where-it-allows :nested)

(define-regression runtime.a-stretch-is-left-only-where-it-allows.kept
  runtime.a-stretch-is-left-only-where-it-allows :kept)

(define-regression runtime.a-stretch-is-left-only-where-it-allows.allowed-in-nested
  runtime.a-stretch-is-left-only-where-it-allows :allowed-in-nested)

(define-regression runtime.a-stretch-is-left-only-where-it-allows.as-outside
  runtime.a-stretch-is-left-only-where-it-allows :as-outside)

(define-regression runtime.a-stretch-is-left-only-where-it-allows.cleanup
  runtime.a-stretch-is-left-only-where-it-allows :cleanup)

(define-regression runtime.only-the-outermost-stretch-allows-leaving.outside
  runtime.only-the-outermost-stretch-allows-leaving t)

(define-regression runtime.only-the-outermost-stretch-allows-leaving.inside
  runtime.only-the-outermost-stretch-allows-leaving nil)

(define-regression runtime.the-lock-is-held-after-a-wait.woken
  runtime.the-lock-is-held-after-a-wait t)

(define-regression runtime.the-lock-is-held-after-a-wait.timeout
  runtime.the-lock-is-held-after-a-wait nil)

(define-regression runtime.a-wait-is-left-only-where-it-may-be.left
  runtime.a-wait-is-left-only-where-it-may-be t)

(define-regression runtime.a-wait-is-left-only-where-it-may-be.kept
  runtime.a-wait-is-left-only-where-it-may-be nil)

(define-regression runtime.one-call-wakes-every-thread.eight
  runtime.one-call-wakes-every-thread 8)

(define-regression runtime.no-call-is-missed-between-the-release-and-the-wait.thousand
  runtime.no-call-is-missed-between-the-release-and-the-wait 1000)

(define-regression runtime.a-thread-ended-at-any-moment-leaves-the-lock-free.moments
  runtime.a-thread-ended-at-any-moment-leaves-the-lock-free (0 1 2 3 5 8 10 13 17 20 25 30 40 0 4 9))

(define-regression runtime.the-hook-is-called-before-the-debugger.error
  runtime.the-hook-is-called-before-the-debugger :error)

(define-regression runtime.the-hook-is-called-before-the-debugger.break
  runtime.the-hook-is-called-before-the-debugger :break)

(define-regression runtime.without-deadline-returns-the-values.two
  runtime.without-deadline-returns-the-values (1 2))

(define-regression runtime.without-deadline-returns-the-values.none
  runtime.without-deadline-returns-the-values ())

(define-regression session.a-timer-waits-its-turn-in-the-list.between
  session.a-timer-waits-its-turn-in-the-list 2 2)

(define-regression session.a-timer-waits-its-turn-in-the-list.first
  session.a-timer-waits-its-turn-in-the-list 0 3)

(define-regression session.a-timer-that-is-due-again-waits-once.returns
  session.a-timer-that-is-due-again-waits-once nil)

(define-regression session.a-timer-that-is-due-again-waits-once.leaves
  session.a-timer-that-is-due-again-waits-once t)

(define-regression session.a-timer-follows-its-zone.other
  session.a-timer-follows-its-zone t)

(define-regression session.a-timer-follows-its-zone.nowhere
  session.a-timer-follows-its-zone nil)

(define-regression session.a-cancelled-timer-leaves-no-event.once
  session.a-cancelled-timer-leaves-no-event nil)

(define-regression session.a-cancelled-timer-leaves-no-event.repeating
  session.a-cancelled-timer-leaves-no-event t)

(define-regression session.a-timer-without-a-window-waits-for-its-thread.handles
  session.a-timer-without-a-window-waits-for-its-thread nil)

(define-regression session.a-timer-without-a-window-waits-for-its-thread.ends
  session.a-timer-without-a-window-waits-for-its-thread t)

(define-regression session.a-timer-that-nobody-handles-is-reported.turns
  session.a-timer-that-nobody-handles-is-reported 5)

(define-regression session.the-timers-of-a-thread-that-ended-are-gone.hour
  session.the-timers-of-a-thread-that-ended-are-gone 1)

(define-regression session.a-thread-that-leaves-takes-the-timers-of-its-run-along.return
  session.a-thread-that-leaves-takes-the-timers-of-its-run-along :return nil)

(define-regression session.a-thread-that-leaves-takes-the-timers-of-its-run-along.throw
  session.a-thread-that-leaves-takes-the-timers-of-its-run-along :throw nil)

(define-regression session.a-thread-that-leaves-takes-the-timers-of-its-run-along.due
  session.a-thread-that-leaves-takes-the-timers-of-its-run-along :return t)

(define-regression session.a-port-is-destroyed-under-the-threads-that-use-it.both
  session.a-port-is-destroyed-under-the-threads-that-use-it 1 1)

(define-regression session.a-port-is-destroyed-under-the-threads-that-use-it.waiters
  session.a-port-is-destroyed-under-the-threads-that-use-it 2 0)

(define-regression session.a-port-is-destroyed-under-the-threads-that-use-it.runners
  session.a-port-is-destroyed-under-the-threads-that-use-it 0 2)

(define-regression session.a-window-is-refused-from-the-mark-on.after
  session.a-window-is-refused-from-the-mark-on t)

(define-regression session.a-window-is-refused-from-the-mark-on.before
  session.a-window-is-refused-from-the-mark-on nil)

(define-regression session.a-port-is-destroyed-with-a-window-half-connected.published
  session.a-port-is-destroyed-with-a-window-half-connected :published)

(define-regression session.a-port-is-destroyed-with-a-window-half-connected.realized
  session.a-port-is-destroyed-with-a-window-half-connected :realized)

(define-regression session.a-destruction-that-is-left-is-finished.ended-after-the-mark
  session.a-destruction-that-is-left-is-finished :destroying :kill)

(define-regression session.a-destruction-that-is-left-is-finished.left-after-the-mark
  session.a-destruction-that-is-left-is-finished :destroying :throw)

(define-regression session.a-destruction-that-is-left-is-finished.ended-after-the-windows
  session.a-destruction-that-is-left-is-finished :drained :kill)

(define-regression session.a-destruction-that-is-left-is-finished.left-after-the-windows
  session.a-destruction-that-is-left-is-finished :drained :throw)

(define-regression session.a-destruction-is-done-by-one-call.before-the-baton
  session.a-destruction-is-done-by-one-call :destroying)

(define-regression session.a-destruction-is-done-by-one-call.with-the-baton
  session.a-destruction-is-done-by-one-call :drained)

(define-regression session.a-loop-finishes-a-destruction-that-was-left.ended-one-loop
  session.a-loop-finishes-a-destruction-that-was-left :kill 1)

(define-regression session.a-loop-finishes-a-destruction-that-was-left.ended-two-loops
  session.a-loop-finishes-a-destruction-that-was-left :kill 2)

(define-regression session.a-loop-finishes-a-destruction-that-was-left.left-one-loop
  session.a-loop-finishes-a-destruction-that-was-left :throw 1)

(define-regression session.a-loop-finishes-a-destruction-that-was-left.left-two-loops
  session.a-loop-finishes-a-destruction-that-was-left :throw 2)

(define-regression session.a-loop-in-a-handler-of-another-port-finishes.ended
  session.a-loop-in-a-handler-of-another-port-finishes :kill)

(define-regression session.a-loop-in-a-handler-of-another-port-finishes.left
  session.a-loop-in-a-handler-of-another-port-finishes :throw)

(define-regression session.a-window-that-is-not-disconnected-goes-with-its-port.first
  session.a-window-that-is-not-disconnected-goes-with-its-port t)

(define-regression session.a-window-that-is-not-disconnected-goes-with-its-port.second
  session.a-window-that-is-not-disconnected-goes-with-its-port nil)

(define-regression session.every-record-has-one-outcome.entered-calls-kill
  session.every-record-has-one-outcome :entered :kill :calls 1)

(define-regression session.every-record-has-one-outcome.entered-calls-throw
  session.every-record-has-one-outcome :entered :throw :calls 1)

(define-regression session.every-record-has-one-outcome.registered-close-kill
  session.every-record-has-one-outcome :registered :kill :close 1)

(define-regression session.every-record-has-one-outcome.registered-close-throw
  session.every-record-has-one-outcome :registered :throw :close 1)

(define-regression session.every-record-has-one-outcome.before-giving-timer-kill
  session.every-record-has-one-outcome :before-giving :kill :timer 1)

(define-regression session.every-record-has-one-outcome.before-giving-timer-throw
  session.every-record-has-one-outcome :before-giving :throw :timer 1)

(define-regression session.every-record-has-one-outcome.given-disconnect-kill
  session.every-record-has-one-outcome :given :kill :disconnect 1)

(define-regression session.every-record-has-one-outcome.given-disconnect-throw
  session.every-record-has-one-outcome :given :throw :disconnect 1)

(define-regression session.every-record-has-one-outcome.waited-calls-kill
  session.every-record-has-one-outcome :waited :kill :calls 1)

(define-regression session.every-record-has-one-outcome.waited-calls-throw
  session.every-record-has-one-outcome :waited :throw :calls 1)

(define-regression session.every-record-has-one-outcome.taken-close-kill
  session.every-record-has-one-outcome :taken :kill :close 1)

(define-regression session.every-record-has-one-outcome.taken-close-throw
  session.every-record-has-one-outcome :taken :throw :close 1)

(define-regression session.every-record-has-one-outcome.started-calls-kill
  session.every-record-has-one-outcome :started :kill :calls 1)

(define-regression session.every-record-has-one-outcome.started-calls-throw
  session.every-record-has-one-outcome :started :throw :calls 1)

(define-regression session.every-record-has-one-outcome.leaving-destroy-kill
  session.every-record-has-one-outcome :leaving :kill :destroy 1)

(define-regression session.every-record-has-one-outcome.leaving-destroy-throw
  session.every-record-has-one-outcome :leaving :throw :destroy 1)

(define-regression session.every-record-has-one-outcome.published-calls-kill
  session.every-record-has-one-outcome :published :kill :calls 2)

(define-regression session.every-record-has-one-outcome.published-calls-throw
  session.every-record-has-one-outcome :published :throw :calls 2)

(define-regression session.every-record-has-one-outcome.realized-close-kill
  session.every-record-has-one-outcome :realized :kill :close 2)

(define-regression session.every-record-has-one-outcome.realized-close-throw
  session.every-record-has-one-outcome :realized :throw :close 2)

(define-regression session.every-record-has-one-outcome.detached-disconnect-kill
  session.every-record-has-one-outcome :detached :kill :disconnect 1)

(define-regression session.every-record-has-one-outcome.detached-disconnect-throw
  session.every-record-has-one-outcome :detached :throw :disconnect 1)

(define-regression session.every-record-has-one-outcome.detached-destroy-kill
  session.every-record-has-one-outcome :detached :kill :destroy 1)

(define-regression session.every-record-has-one-outcome.detached-destroy-throw
  session.every-record-has-one-outcome :detached :throw :destroy 1)

(define-regression session.every-record-has-one-outcome.detached-destroy-kill-second
  session.every-record-has-one-outcome :detached :kill :destroy 2)

(define-regression session.every-record-has-one-outcome.detached-destroy-throw-second
  session.every-record-has-one-outcome :detached :throw :destroy 2)

(define-regression session.every-record-has-one-outcome.destroying-destroy-kill
  session.every-record-has-one-outcome :destroying :kill :destroy 1)

(define-regression session.every-record-has-one-outcome.destroying-destroy-throw
  session.every-record-has-one-outcome :destroying :throw :destroy 1)

(define-regression session.every-record-has-one-outcome.drained-destroy-kill
  session.every-record-has-one-outcome :drained :kill :destroy 1)

(define-regression session.every-record-has-one-outcome.drained-destroy-throw
  session.every-record-has-one-outcome :drained :throw :destroy 1)

(define-regression session.every-record-has-one-outcome.waiting-timer-kill
  session.every-record-has-one-outcome :waiting :kill :timer 1)

(define-regression session.every-record-has-one-outcome.waiting-timer-throw
  session.every-record-has-one-outcome :waiting :throw :timer 1)

(define-regression session.every-record-has-one-outcome.taken-timer-continue
  session.every-record-has-one-outcome :taken :continue :timer 1)

(define-regression session.every-record-has-one-outcome.given-close-continue
  session.every-record-has-one-outcome :given :continue :close 1)

(define-regression session.every-record-has-one-outcome.detached-destroy-continue
  session.every-record-has-one-outcome :detached :continue :destroy 1)

(define-regression session.every-record-has-one-outcome.waited-disconnect-continue
  session.every-record-has-one-outcome :waited :continue :disconnect 1)

(define-regression session.a-deadline-leaves-nothing-behind.leaving
  session.a-deadline-leaves-nothing-behind :leaving)

(define-regression session.a-deadline-leaves-nothing-behind.entered
  session.a-deadline-leaves-nothing-behind :entered)

(define-regression session.a-deadline-leaves-nothing-behind.registered
  session.a-deadline-leaves-nothing-behind :registered)

(define-regression session.a-critical-section-does-not-give-the-baton.release
  session.a-critical-section-does-not-give-the-baton :release)

(define-regression session.a-critical-section-does-not-give-the-baton.wait
  session.a-critical-section-does-not-give-the-baton :wait)

(define-regression session.a-handler-in-the-debugger-has-the-baton.long
  session.a-handler-in-the-debugger-has-the-baton 3/10)

(define-regression session.a-handler-in-the-debugger-has-the-baton.short
  session.a-handler-in-the-debugger-has-the-baton 1/10)

(define-regression session.a-timer-goes-to-the-thread-of-its-zone.alone
  session.a-timer-goes-to-the-thread-of-its-zone 0)

(define-regression session.a-timer-goes-to-the-thread-of-its-zone.before-a-call
  session.a-timer-goes-to-the-thread-of-its-zone 1)

(define-regression session.who-has-the-baton-destroys.runner
  session.who-has-the-baton-destroys t)

(define-regression session.who-has-the-baton-destroys.borrower
  session.who-has-the-baton-destroys nil)

(define-regression session.a-close-refused-by-leaving-is-settled.thrown
  session.a-close-refused-by-leaving-is-settled :throw)

(define-regression session.a-close-refused-by-leaving-is-settled.ended
  session.a-close-refused-by-leaving-is-settled :kill)

(define-regression session.a-record-of-the-window-ends-the-merging-of-moves.call
  session.a-record-of-the-window-ends-the-merging-of-moves :call)

(define-regression session.a-record-of-the-window-ends-the-merging-of-moves.close
  session.a-record-of-the-window-ends-the-merging-of-moves :close)

(define-regression session.a-record-of-the-window-ends-the-merging-of-moves.timer
  session.a-record-of-the-window-ends-the-merging-of-moves :timer)

(define-regression session.a-connect-finds-the-port-gone.published
  session.a-connect-finds-the-port-gone :published)

(define-regression session.a-connect-finds-the-port-gone.realized
  session.a-connect-finds-the-port-gone :realized)

(define-regression runtime.a-deadline-expires-only-where-a-stretch-can-be-left.plain
  runtime.a-deadline-expires-only-where-a-stretch-can-be-left :plain)

(define-regression runtime.a-deadline-expires-only-where-a-stretch-can-be-left.allowed
  runtime.a-deadline-expires-only-where-a-stretch-can-be-left :allowed)

(define-regression runtime.a-deadline-expires-only-where-a-stretch-can-be-left.allowed-in-nested
  runtime.a-deadline-expires-only-where-a-stretch-can-be-left :allowed-in-nested)

(define-regression runtime.a-deadline-expires-only-where-a-stretch-can-be-left.as-outside
  runtime.a-deadline-expires-only-where-a-stretch-can-be-left :as-outside)

(define-regression runtime.a-deadline-expires-only-where-a-stretch-can-be-left.nested-in-allowed
  runtime.a-deadline-expires-only-where-a-stretch-can-be-left :nested-in-allowed)

(define-regression runtime.a-deadline-expires-only-where-a-stretch-can-be-left.cancelled
  runtime.a-deadline-expires-only-where-a-stretch-can-be-left :cancelled)

(define-regression runtime.the-lock-is-held-when-a-deadline-ends-a-wait.woken
  runtime.the-lock-is-held-when-a-deadline-ends-a-wait t)

(define-regression runtime.the-lock-is-held-when-a-deadline-ends-a-wait.timed-out
  runtime.the-lock-is-held-when-a-deadline-ends-a-wait nil)

(define-regression session.a-runner-without-the-baton-destroys-itself.debugger
  session.a-runner-without-the-baton-destroys-itself :debugger)

(define-regression session.a-runner-without-the-baton-destroys-itself.released
  session.a-runner-without-the-baton-destroys-itself :released)

(define-regression session.a-zone-connected-again-meanwhile-keeps-its-window.published
  session.a-zone-connected-again-meanwhile-keeps-its-window :published)

(define-regression session.a-zone-connected-again-meanwhile-keeps-its-window.realized
  session.a-zone-connected-again-meanwhile-keeps-its-window :realized)

(define-regression session.who-leaves-a-destruction-is-not-at-it-when-the-baton-goes.thrown
  session.who-leaves-a-destruction-is-not-at-it-when-the-baton-goes :throw)

(define-regression session.who-leaves-a-destruction-is-not-at-it-when-the-baton-goes.ended
  session.who-leaves-a-destruction-is-not-at-it-when-the-baton-goes :kill)

(define-regression session.a-run-inside-of-one-call-takes-its-timers-along.returned
  session.a-run-inside-of-one-call-takes-its-timers-along :return)

(define-regression session.a-run-inside-of-one-call-takes-its-timers-along.thrown
  session.a-run-inside-of-one-call-takes-its-timers-along :throw)

(define-regression session.a-wait-in-a-critical-section-is-refused-before-anything-happens.short
  session.a-wait-in-a-critical-section-is-refused-before-anything-happens 1/50)

(define-regression session.a-wait-in-a-critical-section-is-refused-before-anything-happens.long
  session.a-wait-in-a-critical-section-is-refused-before-anything-happens 1/2)

(define-regression mailbox.matches-model.a-call-for-the-window-between-two-moves
  mailbox.matches-model ((:push :motion 2 0) (:push :call 2 0) (:push :motion 2 0)))

(define-regression mailbox.matches-model.a-call-for-no-window-between-two-moves
  mailbox.matches-model ((:push :motion 2 0) (:push :call 0 0) (:push :motion 2 0)))

(define-regression runtime.a-stretch-knows-the-deadline-of-the-lisp.fifteen
  runtime.a-stretch-knows-the-deadline-of-the-lisp 15)

(define-regression session.a-close-that-was-taken-is-settled-wherever-control-leaves.claimed
  session.a-close-that-was-taken-is-settled-wherever-control-leaves :claimed)

(define-regression session.a-close-that-was-taken-is-settled-wherever-control-leaves.decoded
  session.a-close-that-was-taken-is-settled-wherever-control-leaves :decoded)

(define-regression session.a-close-that-was-taken-is-settled-wherever-control-leaves.decided
  session.a-close-that-was-taken-is-settled-wherever-control-leaves :decided)

(define-regression session.a-window-that-could-not-be-destroyed-goes-with-the-port.disconnect
  session.a-window-that-could-not-be-destroyed-goes-with-the-port :disconnect 1)

(define-regression session.a-window-that-could-not-be-destroyed-goes-with-the-port.roll-back
  session.a-window-that-could-not-be-destroyed-goes-with-the-port :roll-back 1)

(define-regression session.a-window-that-could-not-be-destroyed-goes-with-the-port.disconnect-twice
  session.a-window-that-could-not-be-destroyed-goes-with-the-port :disconnect 2)

(define-regression session.a-window-that-could-not-be-destroyed-goes-with-the-port.roll-back-twice
  session.a-window-that-could-not-be-destroyed-goes-with-the-port :roll-back 2)

(define-regression session.a-timer-follows-a-zone-that-moved-while-a-window-was-closed.one-call
  session.a-timer-follows-a-zone-that-moved-while-a-window-was-closed 0)

(define-regression session.a-timer-follows-a-zone-that-moved-while-a-window-was-closed.two-calls
  session.a-timer-follows-a-zone-that-moved-while-a-window-was-closed 1)

(define-regression session.every-record-has-one-outcome.waiting-calls-deadline
  session.every-record-has-one-outcome :waiting :deadline :calls 1)

(define-regression session.every-record-has-one-outcome.entered-timer-deadline
  session.every-record-has-one-outcome :entered :deadline :timer 1)

(define-regression session.every-record-has-one-outcome.registered-close-deadline
  session.every-record-has-one-outcome :registered :deadline :close 1)

(define-regression session.every-record-has-one-outcome.given-calls-deadline
  session.every-record-has-one-outcome :given :deadline :calls 1)

(define-regression session.every-record-has-one-outcome.taken-disconnect-deadline
  session.every-record-has-one-outcome :taken :deadline :disconnect 1)

(define-regression session.every-record-has-one-outcome.leaving-destroy-deadline
  session.every-record-has-one-outcome :leaving :deadline :destroy 1)

(define-regression session.every-record-has-one-outcome.waiting-calls-destroy
  session.every-record-has-one-outcome :waiting :destroy :calls 1)

(define-regression session.every-record-has-one-outcome.waiting-again-calls-destroy
  session.every-record-has-one-outcome :waiting :destroy :calls 3)

(define-regression session.every-record-has-one-outcome.entered-calls-destroy
  session.every-record-has-one-outcome :entered :destroy :calls 1)

(define-regression session.every-record-has-one-outcome.registered-close-destroy
  session.every-record-has-one-outcome :registered :destroy :close 1)

(define-regression session.every-record-has-one-outcome.published-calls-destroy
  session.every-record-has-one-outcome :published :destroy :calls 1)

(define-regression session.every-record-has-one-outcome.realized-timer-destroy-2
  session.every-record-has-one-outcome :realized :destroy :timer 2)

(define-regression session.every-record-has-one-outcome.given-calls-destroy
  session.every-record-has-one-outcome :given :destroy :calls 1)

(define-regression session.every-record-has-one-outcome.waited-disconnect-destroy
  session.every-record-has-one-outcome :waited :destroy :disconnect 1)

(define-regression session.every-record-has-one-outcome.started-calls-destroy
  session.every-record-has-one-outcome :started :destroy :calls 1)

(define-regression session.every-record-has-one-outcome.detached-disconnect-destroy
  session.every-record-has-one-outcome :detached :destroy :disconnect 1)

(define-regression session.every-record-has-one-outcome.destroying-destroy-destroy
  session.every-record-has-one-outcome :destroying :destroy :destroy 1)

(define-regression session.every-record-has-one-outcome.drained-destroy-destroy
  session.every-record-has-one-outcome :drained :destroy :destroy 1)

(define-regression session.every-record-has-one-outcome.leaving-destroy-destroy
  session.every-record-has-one-outcome :leaving :destroy :destroy 1)

(define-regression session.every-record-has-one-outcome.waiting-calls-debugger
  session.every-record-has-one-outcome :waiting :debugger :calls 1)

(define-regression session.every-record-has-one-outcome.registered-timer-debugger
  session.every-record-has-one-outcome :registered :debugger :timer 1)

(define-regression session.every-record-has-one-outcome.before-giving-close-debugger
  session.every-record-has-one-outcome :before-giving :debugger :close 1)

(define-regression session.every-record-has-one-outcome.given-calls-debugger
  session.every-record-has-one-outcome :given :debugger :calls 1)

(define-regression session.every-record-has-one-outcome.taken-timer-debugger
  session.every-record-has-one-outcome :taken :debugger :timer 1)

(define-regression session.every-record-has-one-outcome.started-calls-debugger
  session.every-record-has-one-outcome :started :debugger :calls 1)

(define-regression session.every-record-has-one-outcome.detached-disconnect-debugger
  session.every-record-has-one-outcome :detached :debugger :disconnect 1)

(define-regression session.every-record-has-one-outcome.published-calls-debugger-2
  session.every-record-has-one-outcome :published :debugger :calls 2)

(define-regression session.every-record-has-one-outcome.waiting-calls-kill
  session.every-record-has-one-outcome :waiting :kill :calls 1)

(define-regression session.every-record-has-one-outcome.waiting-close-throw
  session.every-record-has-one-outcome :waiting :throw :close 1)

(define-regression session.every-record-has-one-outcome.waiting-calls-continue
  session.every-record-has-one-outcome :waiting :continue :calls 1)

(define-regression session.every-record-has-one-outcome.decided-close-throw
  session.every-record-has-one-outcome :decided :throw :close 1)

(define-regression session.every-record-has-one-outcome.decided-close-kill
  session.every-record-has-one-outcome :decided :kill :close 1)

(define-regression session.every-record-has-one-outcome.claimed-close-throw
  session.every-record-has-one-outcome :claimed :throw :close 1)

(define-regression session.every-record-has-one-outcome.decoded-close-throw
  session.every-record-has-one-outcome :decoded :throw :close 1)

(define-regression session.every-record-has-one-outcome.claimed-calls-throw
  session.every-record-has-one-outcome :claimed :throw :calls 1)

(define-regression session.every-record-has-one-outcome.decoded-timer-kill-2
  session.every-record-has-one-outcome :decoded :kill :timer 2)

(define-regression session.every-record-has-one-outcome.claimed-calls-deadline-2
  session.every-record-has-one-outcome :claimed :deadline :calls 2)

(define-regression session.every-record-has-one-outcome.decided-close-debugger
  session.every-record-has-one-outcome :decided :debugger :close 1)

(define-regression session.every-record-has-one-outcome.registered-disconnect-native
  session.every-record-has-one-outcome :registered :native :disconnect 1)

(define-regression session.every-record-has-one-outcome.registered-close-native
  session.every-record-has-one-outcome :registered :native :close 1)

(define-regression session.every-record-has-one-outcome.registered-destroy-native
  session.every-record-has-one-outcome :registered :native :destroy 1)

(define-regression session.every-record-has-one-outcome.published-disconnect-native
  session.every-record-has-one-outcome :published :native :disconnect 1)

(define-regression session.every-record-has-one-outcome.realized-calls-native-throw
  session.every-record-has-one-outcome :realized :native-throw :calls 1)

(define-regression session.every-record-has-one-outcome.realized-close-native-throw-2
  session.every-record-has-one-outcome :realized :native-throw :close 2)

(define-regression session.every-record-has-one-outcome.detached-disconnect-native-throw
  session.every-record-has-one-outcome :detached :native-throw :disconnect 1)

(define-regression session.every-record-has-one-outcome.claimed-calls-destroy
  session.every-record-has-one-outcome :claimed :destroy :calls 1)

(define-regression session.every-record-has-one-outcome.decoded-close-destroy
  session.every-record-has-one-outcome :decoded :destroy :close 1)

(define-regression session.every-record-has-one-outcome.claimed-one-close-throw
  session.every-record-has-one-outcome :claimed :throw :one-close 1)

(define-regression session.every-record-has-one-outcome.decoded-one-close-throw
  session.every-record-has-one-outcome :decoded :throw :one-close 1)

(define-regression session.every-record-has-one-outcome.decided-one-close-throw
  session.every-record-has-one-outcome :decided :throw :one-close 1)

(define-regression session.every-record-has-one-outcome.decided-one-close-kill
  session.every-record-has-one-outcome :decided :kill :one-close 1)

(define-regression session.every-record-has-one-outcome.claimed-calls-debugger
  session.every-record-has-one-outcome :claimed :debugger :calls 1)

(define-regression session.a-handler-that-takes-a-close-itself-leaves-nothing-reserved.same-port
  session.a-handler-that-takes-a-close-itself-leaves-nothing-reserved nil)

(define-regression session.a-handler-that-takes-a-close-itself-leaves-nothing-reserved.another-port
  session.a-handler-that-takes-a-close-itself-leaves-nothing-reserved t)

(define-regression session.a-close-that-is-dropped-where-it-is-decoded-is-settled.refused
  session.a-close-that-is-dropped-where-it-is-decoded-is-settled :return)

(define-regression session.a-close-that-is-dropped-where-it-is-decoded-is-settled.thrown
  session.a-close-that-is-dropped-where-it-is-decoded-is-settled :throw)

(define-regression session.a-thread-does-not-wait-behind-itself.without-end
  session.a-thread-does-not-wait-behind-itself nil)

(define-regression session.a-thread-does-not-wait-behind-itself.for-a-time
  session.a-thread-does-not-wait-behind-itself t)

(define-regression session.every-record-has-one-outcome.claimed-one-close-kill
  session.every-record-has-one-outcome :claimed :kill :one-close 1)

(define-regression session.every-record-has-one-outcome.decoded-one-close-kill
  session.every-record-has-one-outcome :decoded :kill :one-close 1)

(define-regression session.destroy-port-from-the-row-says-that-the-port-is-marked.empty
  session.destroy-port-from-the-row-says-that-the-port-is-marked 0)

(define-regression session.destroy-port-from-the-row-says-that-the-port-is-marked.two-windows
  session.destroy-port-from-the-row-says-that-the-port-is-marked 2)

;;; What the fifth review found.

(define-regression session.a-frame-is-settled-when-its-thread-is-left-at-the-end.kill
  session.a-frame-is-settled-when-its-thread-is-left-at-the-end :kill)

(define-regression session.a-frame-is-settled-when-its-thread-is-left-at-the-end.throw
  session.a-frame-is-settled-when-its-thread-is-left-at-the-end :throw)

(define-regression session.a-frame-is-settled-when-its-thread-is-left-at-the-end.both
  session.a-frame-is-settled-when-its-thread-is-left-at-the-end :both)

(define-regression session.a-request-that-came-meanwhile-is-merged-when-the-thread-is-left.kill
  session.a-request-that-came-meanwhile-is-merged-when-the-thread-is-left :kill)

(define-regression session.a-request-that-came-meanwhile-is-merged-when-the-thread-is-left.throw
  session.a-request-that-came-meanwhile-is-merged-when-the-thread-is-left :throw)

(define-regression session.a-deadline-that-a-handler-cancels-stays-cancelled.one
  session.a-deadline-that-a-handler-cancels-stays-cancelled 1)

(define-regression session.a-deadline-that-a-handler-cancels-stays-cancelled.two
  session.a-deadline-that-a-handler-cancels-stays-cancelled 2)

(define-regression session.windows-that-could-not-be-destroyed-stay-until-they-are.two-first-retry
  session.windows-that-could-not-be-destroyed-stay-until-they-are 2 0 :retry)

(define-regression session.windows-that-could-not-be-destroyed-stay-until-they-are.two-second-retry
  session.windows-that-could-not-be-destroyed-stay-until-they-are 2 1 :retry)

(define-regression session.windows-that-could-not-be-destroyed-stay-until-they-are.two-first-report
  session.windows-that-could-not-be-destroyed-stay-until-they-are 2 0 :report)

(define-regression session.windows-that-could-not-be-destroyed-stay-until-they-are.two-second-report
  session.windows-that-could-not-be-destroyed-stay-until-they-are 2 1 :report)

(define-regression session.windows-that-could-not-be-destroyed-stay-until-they-are.three-first-retry
  session.windows-that-could-not-be-destroyed-stay-until-they-are 3 0 :retry)

(define-regression session.windows-that-could-not-be-destroyed-stay-until-they-are.three-second-retry
  session.windows-that-could-not-be-destroyed-stay-until-they-are 3 1 :retry)

(define-regression session.windows-that-could-not-be-destroyed-stay-until-they-are.three-third-retry
  session.windows-that-could-not-be-destroyed-stay-until-they-are 3 2 :retry)

(define-regression session.windows-that-could-not-be-destroyed-stay-until-they-are.three-first-report
  session.windows-that-could-not-be-destroyed-stay-until-they-are 3 0 :report)

(define-regression session.windows-that-could-not-be-destroyed-stay-until-they-are.three-second-report
  session.windows-that-could-not-be-destroyed-stay-until-they-are 3 1 :report)

(define-regression session.windows-that-could-not-be-destroyed-stay-until-they-are.three-third-report
  session.windows-that-could-not-be-destroyed-stay-until-they-are 3 2 :report)

(define-regression session.the-error-of-the-row-is-signaled-where-the-wait-can-be-left.without-end
  session.the-error-of-the-row-is-signaled-where-the-wait-can-be-left nil)

(define-regression session.the-error-of-the-row-is-signaled-where-the-wait-can-be-left.for-a-time
  session.the-error-of-the-row-is-signaled-where-the-wait-can-be-left t)

(define-regression session.no-code-of-a-stream-runs-while-the-baton-is-taken-back.throw
  session.no-code-of-a-stream-runs-while-the-baton-is-taken-back :throw)

(define-regression session.no-code-of-a-stream-runs-while-the-baton-is-taken-back.nested
  session.no-code-of-a-stream-runs-while-the-baton-is-taken-back :nested)

(define-regression session.a-long-wait-for-the-baton-is-reported-once.taken-back
  session.a-long-wait-for-the-baton-is-reported-once t)

(define-regression session.a-long-wait-for-the-baton-is-reported-once.ordinary
  session.a-long-wait-for-the-baton-is-reported-once nil)

(define-regression mailbox.what-is-taken-out-refers-to-nothing.never-empty
  mailbox.what-is-taken-out-refers-to-nothing
  ((:push :call 0 0) (:push :call 0 1) (:pop) (:push :call 0 2) (:pop)))

(define-regression mailbox.what-is-taken-out-refers-to-nothing.behind-a-dropped-event
  mailbox.what-is-taken-out-refers-to-nothing
  ((:push :motion 1 0) (:push :call 0 0) (:push :motion 1 1) (:pop) (:pop)))

(define-regression fields.only-a-text-that-was-marked-can-stay.marked-field
  fields.only-a-text-that-was-marked-can-stay nil nil :mark :key)

(define-regression fields.only-a-text-that-was-marked-can-stay.marked-editor
  fields.only-a-text-that-was-marked-can-stay t nil :mark :newline)

(define-regression fields.only-a-text-that-was-marked-can-stay.marked-and-yanked
  fields.only-a-text-that-was-marked-can-stay nil nil :mark :yank)

(define-regression fields.only-a-text-that-was-marked-can-stay.marked-and-composed
  fields.only-a-text-that-was-marked-can-stay nil nil :mark :compose)

(define-regression fields.only-a-text-that-was-marked-can-stay.marked-and-deleted
  fields.only-a-text-that-was-marked-can-stay nil nil :mark :delete)

(define-regression fields.only-a-text-that-was-marked-can-stay.selected-with-shift
  fields.only-a-text-that-was-marked-can-stay nil nil :shift :text)

(define-regression fields.only-a-text-that-was-marked-can-stay.replacing-field
  fields.only-a-text-that-was-marked-can-stay nil t :mark :paste)

(define-regression fields.only-a-text-that-was-marked-can-stay.replacing-editor
  fields.only-a-text-that-was-marked-can-stay t t :mark :key)

(define-regression measuring.remembered-words-are-limited.arrives-in-pieces
  measuring.remembered-words-are-limited ("b") 12 3 80)

(define-regression measuring.remembered-words-are-limited.many-words
  measuring.remembered-words-are-limited ("a" "b" "ab" "ba" "aab" "abb") 0 12 25)

(define-regression measuring.remembered-words-are-limited.the-same-word
  measuring.remembered-words-are-limited ("ab" "ab" "b" "ab") 0 12 60)

(define-regression fallback.questions-end-cleanly.answers
  fallback.questions-end-cleanly :answers nil)

(define-regression fallback.questions-end-cleanly.hangs
  fallback.questions-end-cleanly :hangs nil)

(define-regression fallback.questions-end-cleanly.child-hangs
  fallback.questions-end-cleanly :child-hangs nil)

(define-regression fallback.questions-end-cleanly.endless
  fallback.questions-end-cleanly :endless nil)

(define-regression fallback.questions-end-cleanly.missing
  fallback.questions-end-cleanly :missing nil)

(define-regression fallback.questions-end-cleanly.forgotten-at-once
  fallback.questions-end-cleanly :child-hangs 0)

(define-regression fallback.questions-end-cleanly.endless-forgotten-at-once
  fallback.questions-end-cleanly :endless 0)

(define-regression fallback.questions-end-cleanly.forgotten-while-running
  fallback.questions-end-cleanly :child-hangs 10)

(define-regression limits.presenting-a-sequence-does-not-ask-every-element.ten-thousand
  limits.presenting-a-sequence-does-not-ask-every-element 10000 :integer)

(define-regression limits.presenting-a-sequence-does-not-ask-every-element.vector
  limits.presenting-a-sequence-does-not-ask-every-element 1000 :vector)

(define-regression limits.presenting-a-sequence-does-not-ask-every-element.string
  limits.presenting-a-sequence-does-not-ask-every-element 200 :string)

(define-regression limits.presenting-a-sequence-does-not-ask-every-element.boolean
  limits.presenting-a-sequence-does-not-ask-every-element 200 :boolean)

(define-regression limits.a-sequence-still-finds-a-late-secret.subclass-secret-type
  limits.a-sequence-still-finds-a-late-secret :subclass-secret-type 20)

(define-regression limits.a-sequence-still-finds-a-late-secret.subclass-history-key
  limits.a-sequence-still-finds-a-late-secret :subclass-history-key 20)

(define-regression limits.a-sequence-still-finds-a-late-secret.nested-secret
  limits.a-sequence-still-finds-a-late-secret :nested-secret 20)

(define-regression limits.a-sequence-still-finds-a-late-secret.secret-list
  limits.a-sequence-still-finds-a-late-secret :secret-list 20)

(define-regression limits.a-sequence-still-finds-a-late-secret.or-secret
  limits.a-sequence-still-finds-a-late-secret :or-secret 20)

(define-regression limits.a-sequence-still-finds-a-late-secret.command
  limits.a-sequence-still-finds-a-late-secret :command 20)

(define-regression limits.a-sequence-still-finds-a-late-secret.empty-and-improper
  limits.a-sequence-still-finds-a-late-secret :empty-and-improper 20)

(define-regression input-combinations.a-question-can-move-the-focus.return
  input-combinations.a-question-can-move-the-focus :return 7)
(define-regression input-combinations.a-question-can-move-the-focus.throw
  input-combinations.a-question-can-move-the-focus :throw 7)
(define-regression input-combinations.a-dialog-preserves-the-exit.display
  input-combinations.a-dialog-preserves-the-exit :display :window t)
(define-regression input-combinations.a-dialog-preserves-the-exit.describe
  input-combinations.a-dialog-preserves-the-exit :describe :window t)
(define-regression input-combinations.a-detached-picker-cannot-answer.change
  input-combinations.a-detached-picker-cannot-answer 7 nil)
(define-regression input-combinations.a-choice-is-an-object.string
  input-combinations.a-choice-is-an-object nil)
(define-regression input-combinations.help-survives-a-modal-zone.other
  input-combinations.help-survives-a-modal-zone t :dialog)
(define-regression input-combinations.help-survives-a-modal-zone.answer
  input-combinations.help-survives-a-modal-zone nil :accept)
(define-regression input-combinations.help-survives-a-modal-zone.throw
  input-combinations.help-survives-a-modal-zone t :throw)
(define-regression input-combinations.a-picker-updates-the-object.order
  input-combinations.a-picker-updates-the-object t)

(define-regression dialogs.the-choice-belongs-to-the-last-evaluation.designator
  dialogs.the-choice-belongs-to-the-last-evaluation nil nil :eql)
(define-regression dialogs.the-choice-belongs-to-the-last-evaluation.instance
  dialogs.the-choice-belongs-to-the-last-evaluation nil t :eql)
(define-regression dialogs.the-choice-belongs-to-the-last-evaluation.open-designator
  dialogs.the-choice-belongs-to-the-last-evaluation t nil :eql)
(define-regression dialogs.the-choice-belongs-to-the-last-evaluation.open-instance
  dialogs.the-choice-belongs-to-the-last-evaluation t t :eql)
(define-regression dialogs.the-choice-belongs-to-the-last-evaluation.open-equal
  dialogs.the-choice-belongs-to-the-last-evaluation t t :equal)
(define-regression dialogs.a-selection-belongs-to-the-current-choices.program
  dialogs.a-selection-belongs-to-the-current-choices :radio :eql :program)
(define-regression dialogs.a-selection-belongs-to-the-current-choices.subset
  dialogs.a-selection-belongs-to-the-current-choices :check :eql :default)
(define-regression dialogs.a-selection-belongs-to-the-current-choices.match
  dialogs.a-selection-belongs-to-the-current-choices :option :equal :changed)
(define-regression dialogs.a-selection-belongs-to-the-current-choices.part
  dialogs.a-selection-belongs-to-the-current-choices :check :eql :changed)
(define-regression dialogs.a-selection-belongs-to-the-current-choices.none
  dialogs.a-selection-belongs-to-the-current-choices :list :eql :empty)
(define-regression options.only-the-current-offer-can-be-chosen.swap
  options.only-the-current-offer-can-be-chosen :swap t)
(define-regression options.only-the-current-offer-can-be-chosen.rename
  options.only-the-current-offer-can-be-chosen :rename nil)
(define-regression options.only-the-current-offer-can-be-chosen.removed
  options.only-the-current-offer-can-be-chosen :remove t)
(define-regression options.only-the-current-offer-can-be-chosen.zone
  options.only-the-current-offer-can-be-chosen :zone nil)
(define-regression options.only-the-current-offer-can-be-chosen.new-zone
  options.only-the-current-offer-can-be-chosen :new-zone nil)
(define-regression dialogs.the-program-can-give-an-equivalent-value.default
  dialogs.the-program-can-give-an-equivalent-value t nil)
(define-regression dialogs.the-program-can-give-an-equivalent-value.set
  dialogs.the-program-can-give-an-equivalent-value nil t)
(define-regression dialogs.equal-labels-do-not-merge-rows.second
  dialogs.equal-labels-do-not-merge-rows t)

(define-regression input-combinations.a-dialog-preserves-the-exit.no-move
  input-combinations.a-dialog-preserves-the-exit :parse :edge nil)
(define-regression input-combinations.a-dialog-preserves-the-exit.place
  input-combinations.a-dialog-preserves-the-exit :describe :place nil)
(define-regression input-combinations.a-picker-can-supply-twice.seven
  input-combinations.a-picker-can-supply-twice 7)
(define-regression input-combinations.a-picker-action-keeps-its-destination.click
  input-combinations.a-picker-action-keeps-its-destination nil 7)
(define-regression input-combinations.a-picker-action-keeps-its-destination.drop
  input-combinations.a-picker-action-keeps-its-destination t 7)
(define-regression input-combinations.inner-help-ends-with-its-question.both
  input-combinations.inner-help-ends-with-its-question t nil)
(define-regression input-combinations.inner-help-ends-with-its-question.dialog
  input-combinations.inner-help-ends-with-its-question t t)
(define-regression input-combinations.a-parser-can-bind-a-request.edit
  input-combinations.a-parser-can-bind-a-request 5)
(define-regression input-combinations.a-question-can-move-the-focus.modal
  input-combinations.a-question-can-move-the-focus :modal-throw 7)
(define-regression input-combinations.help-survives-a-modal-zone.command
  input-combinations.help-survives-a-modal-zone t :command)

(define-regression fallback.bad-octets-do-not-hide-the-next-line.starter
  fallback.bad-octets-do-not-hide-the-next-line :starter)
(define-regression fallback.bad-octets-do-not-hide-the-next-line.tail
  fallback.bad-octets-do-not-hide-the-next-line :tail)
(define-regression fallback.bad-octets-do-not-hide-the-next-line.replacement
  fallback.bad-octets-do-not-hide-the-next-line :replacement)
(define-regression fallback.bad-octets-do-not-hide-the-next-line.supplementary
  fallback.bad-octets-do-not-hide-the-next-line :supplementary)

(define-regression dialogs.a-replaced-control-cannot-change-the-selection.radio
  dialogs.a-replaced-control-cannot-change-the-selection :radio)

(define-regression dialogs.wrapped-choices-are-current.sequence
  dialogs.wrapped-choices-are-current :sequence)
(define-regression dialogs.wrapped-choices-are-current.satisfying
  dialogs.wrapped-choices-are-current :satisfying)
(define-regression dialogs.an-unchanged-choice-needs-no-new-reading.other-field
  dialogs.an-unchanged-choice-needs-no-new-reading 2)
(define-regression dialogs.a-subset-follows-the-rows.order
  dialogs.a-subset-follows-the-rows :check :order)
(define-regression dialogs.a-subset-follows-the-rows.test
  dialogs.a-subset-follows-the-rows :list :test)
(define-regression dialogs.a-subset-follows-the-rows.default
  dialogs.a-subset-follows-the-rows :list :default)
(define-regression dialogs.a-subset-follows-the-rows.text
  dialogs.a-subset-follows-the-rows :check :text)
(define-regression dialogs.a-choice-in-text-is-an-item.default
  dialogs.a-choice-in-text-is-an-item :default)
(define-regression dialogs.a-choice-in-text-is-an-item.supply
  dialogs.a-choice-in-text-is-an-item :supply)
(define-regression dialogs.a-choice-in-text-is-an-item.style
  dialogs.a-choice-in-text-is-an-item :style)
(define-regression dialogs.an-unshowable-choice-is-not-silently-dropped.extra
  dialogs.an-unshowable-choice-is-not-silently-dropped :radio)
(define-regression options.capture-ends-before-the-offer-is-made.shrink
  options.capture-ends-before-the-offer-is-made :shrink)
(define-regression options.capture-ends-before-the-offer-is-made.grow
  options.capture-ends-before-the-offer-is-made :grow)
(define-regression options.capture-ends-before-the-offer-is-made.empty
  options.capture-ends-before-the-offer-is-made :empty)
(define-regression options.an-empty-offer-never-stands.no-items
  options.an-empty-offer-never-stands t)
(define-regression options.the-panel-and-the-pane-agree.before
  options.the-panel-and-the-pane-agree :before)
(define-regression options.the-panel-and-the-pane-agree.during
  options.the-panel-and-the-pane-agree :during)
(define-regression options.the-label-stays-with-the-captured-pane.held
  options.the-label-stays-with-the-captured-pane t)
(define-regression command-dialogs.a-choice-offers-the-item-itself.red
  command-dialogs.a-choice-offers-the-item-itself 1)
(define-regression dialogs.reading-a-selection-before-its-field-settles.radio
  dialogs.reading-a-selection-before-its-field-settles :radio nil)
(define-regression dialogs.reading-a-selection-before-its-field-settles.option
  dialogs.reading-a-selection-before-its-field-settles :option nil)
(define-regression dialogs.reading-a-selection-before-its-field-settles.list
  dialogs.reading-a-selection-before-its-field-settles :list nil)
(define-regression dialogs.reading-a-selection-before-its-field-settles.check
  dialogs.reading-a-selection-before-its-field-settles :check t)
(define-regression dialogs.reading-a-selection-before-its-field-settles.several
  dialogs.reading-a-selection-before-its-field-settles :list t)
(define-regression dialogs.reading-a-selection-before-its-field-settles.text
  dialogs.reading-a-selection-before-its-field-settles :text nil)
(define-regression dialogs.a-subset-keeps-the-order-of-the-text.twice
  dialogs.a-subset-keeps-the-order-of-the-text t)
(define-regression dialogs.a-control-must-show-the-former-text-value.radio
  dialogs.a-control-must-show-the-former-text-value :radio)
(define-regression dialogs.the-selection-follows-the-rows.text-to-list
  dialogs.the-selection-follows-the-rows t
  ((:style 2) (:value (2 0 0)) (:order 0 1) (:drop 4) (:where :after) (:style 1) (:nothing)))

(define-regression session.a-zone-that-is-rendered-is-listed-with-the-lock.small
  session.a-zone-that-is-rendered-is-listed-with-the-lock 3)

(define-regression session.a-window-is-let-go-of-when-its-disconnecting-is-left.throw
  session.a-window-is-let-go-of-when-its-disconnecting-is-left :throw)

(define-regression session.a-window-is-let-go-of-when-its-disconnecting-is-left.error
  session.a-window-is-let-go-of-when-its-disconnecting-is-left :error)

(define-regression session.a-request-to-close-is-put-once-to-a-handler-that-handles-events.the-state-alone
  session.a-request-to-close-is-put-once-to-a-handler-that-handles-events :flag nil 1)

(define-regression session.a-request-to-close-is-put-once-to-a-handler-that-handles-events.the-state-alone-four-levels
  session.a-request-to-close-is-put-once-to-a-handler-that-handles-events :flag nil 4)

(define-regression session.a-request-to-close-is-put-once-to-a-handler-that-handles-events.the-state-alone-own-window
  session.a-request-to-close-is-put-once-to-a-handler-that-handles-events :flag t 2)

(define-regression session.a-request-to-close-is-put-once-to-a-handler-that-handles-events.loss-with-its-event
  session.a-request-to-close-is-put-once-to-a-handler-that-handles-events :lost nil 1)

(define-regression session.a-request-to-close-is-put-once-to-a-handler-that-handles-events.loss-with-its-event-three-levels
  session.a-request-to-close-is-put-once-to-a-handler-that-handles-events :lost nil 3)

(define-regression session.a-request-to-close-is-put-once-to-a-handler-that-handles-events.loss-with-its-event-own-window
  session.a-request-to-close-is-put-once-to-a-handler-that-handles-events :lost t 2)

(define-regression session.a-request-to-close-is-put-once-to-a-handler-that-handles-events.request
  session.a-request-to-close-is-put-once-to-a-handler-that-handles-events :close nil 2)

(define-regression session.a-request-to-close-is-put-once-to-a-handler-that-handles-events.request-own-window
  session.a-request-to-close-is-put-once-to-a-handler-that-handles-events :close t 2)

(define-regression session.a-request-to-close-is-put-once-to-a-handler-that-handles-events.window-gone
  session.a-request-to-close-is-put-once-to-a-handler-that-handles-events :closed nil 2)

(define-regression session.a-request-to-close-is-put-once-to-a-handler-that-handles-events.window-gone-own-window
  session.a-request-to-close-is-put-once-to-a-handler-that-handles-events :closed t 2)

(define-regression session.a-window-of-nobody-is-asked-about-by-one-thread-at-a-time.the-state-alone
  session.a-window-of-nobody-is-asked-about-by-one-thread-at-a-time :flag)

(define-regression session.a-window-of-nobody-is-asked-about-by-one-thread-at-a-time.loss-with-its-event
  session.a-window-of-nobody-is-asked-about-by-one-thread-at-a-time :lost)

(define-regression session.a-window-of-nobody-is-asked-about-by-one-thread-at-a-time.request
  session.a-window-of-nobody-is-asked-about-by-one-thread-at-a-time :close)

(define-regression session.a-window-of-nobody-is-asked-about-by-one-thread-at-a-time.window-gone
  session.a-window-of-nobody-is-asked-about-by-one-thread-at-a-time :closed)

(define-regression session.every-lost-window-is-asked-about-in-a-turn.two
  session.every-lost-window-is-asked-about-in-a-turn 2)

(define-regression session.every-lost-window-is-asked-about-in-a-turn.three
  session.every-lost-window-is-asked-about-in-a-turn 3)

(define-regression session.a-zone-that-is-rendered-is-told-where-the-thread-can-be-left.throw
  session.a-zone-that-is-rendered-is-told-where-the-thread-can-be-left :throw)

(define-regression session.a-zone-that-is-rendered-is-told-where-the-thread-can-be-left.elsewhere
  session.a-zone-that-is-rendered-is-told-where-the-thread-can-be-left :elsewhere)

(define-regression session.no-zone-leads-to-what-a-window-showed-when-that-is-given-up.direct
  session.no-zone-leads-to-what-a-window-showed-when-that-is-given-up :direct)

(define-regression session.no-zone-leads-to-what-a-window-showed-when-that-is-given-up.disconnect
  session.no-zone-leads-to-what-a-window-showed-when-that-is-given-up :disconnect)

(define-regression fallback.a-cancelled-program-ends-promptly.before-publication
  fallback.a-cancelled-program-ends-promptly nil)
(define-regression fallback.a-cancelled-program-ends-promptly.after-publication
  fallback.a-cancelled-program-ends-promptly t)
