(cl:in-package #:common-lisp-user)

(defpackage #:clim3-edit
  (:use #:common-lisp)
  (:export
   ;; Buffers.
   #:buffer
   #:make-buffer
   #:make-one-line-buffer
   #:one-line-p
   #:buffer-string
   #:line-count
   #:buffer-line
   #:region-string
   #:insert
   #:delete-region
   #:take-changes
   #:changed-p
   #:position-index
   #:index-position
   #:word-bounds
   ;; Text that stands for objects.
   #:buffer-extents
   #:fragment
   #:make-fragment
   #:text-string
   #:text-extents
   #:region-text
   ;; The history.
   #:call-as-step
   #:with-edit-step
   #:forget-history
   #:end-command-sequence
   #:call-as-command
   #:command-kind #:previous-command-kind
   #:*read-only-p*
   ;; Marks.
   #:mark
   #:make-mark
   #:delete-mark
   #:move-mark
   #:line
   #:column
   #:point
   #:region
   ;; Commands.
   #:define-edit-command
   #:execute-command
   #:edit-event
   #:event-name
   #:event-buffer
   #:signal-edit-event
   #:*kill-ring*
   #:forward-char
   #:backward-char
   #:forward-word
   #:backward-word
   #:beginning-of-line
   #:end-of-line
   #:beginning-of-buffer
   #:end-of-buffer
   #:next-line
   #:previous-line
   #:delete-char
   #:delete-backward-char
   #:kill-word
   #:backward-kill-word
   #:kill-line
   #:kill-region
   #:copy-region
   #:backward-kill-line
   #:yank
   #:yank-pop
   #:transpose-chars
   #:forward-expression
   #:backward-expression
   #:kill-expression
   #:backward-kill-expression
   #:transpose-expressions
   #:upcase-word
   #:downcase-word
   #:capitalize-word
   #:transpose-words
   #:set-mark
   #:put-mark
   #:*keystroke*
   #:exchange-point-and-mark
   #:select-all
   #:self-insert
   #:type-string
   #:newline
   #:undo
   #:redo
   #:activate
   ;; Tables.
   #:edit-table
   #:make-edit-table
   #:bind-keystroke
   #:find-edit-command
   #:execute-keystroke
   #:*standard-edit-table*))
