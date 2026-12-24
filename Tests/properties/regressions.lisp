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
