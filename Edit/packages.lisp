(cl:in-package #:common-lisp-user)

(defpackage #:clim3-edit
  (:use #:common-lisp)
  (:export
   ;; Buffers.
   #:buffer
   #:make-buffer
   #:buffer-string
   #:line-count
   #:buffer-line
   #:region-string
   #:insert
   #:delete-region
   #:take-changes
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
   #:yank
   #:transpose-chars
   #:set-mark
   #:exchange-point-and-mark
   #:select-all
   #:self-insert
   #:newline
   #:activate
   ;; Tables.
   #:edit-table
   #:make-edit-table
   #:bind-keystroke
   #:find-edit-command
   #:execute-keystroke
   #:*standard-edit-table*))
