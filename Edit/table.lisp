(cl:in-package #:clim3-edit)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class EDIT-TABLE.
;;;
;;; An edit table maps keystrokes to names of edit commands.  A
;;; keystroke that is not in the table is looked for in its parent.

(defclass edit-table ()
  ((%parent :initarg :parent :initform nil :reader parent)
   (%commands :initform (make-hash-table :test #'equal) :reader commands)))

(defun make-edit-table (&key parent)
  (make-instance 'edit-table :parent parent))

;;; The order of the modifiers is not significant.
(defun canonical-keystroke (keystroke)
  (cons (first keystroke)
	(sort (remove-duplicates (copy-list (rest keystroke))) #'string<)))

;;; Bind KEYSTROKE to COMMAND in TABLE.  If COMMAND is NIL, then
;;; KEYSTROKE has no command, not even the one in the parent of TABLE.
(defun bind-keystroke (table keystroke command)
  (check-type keystroke cons)
  (unless (or (null command) (gethash command *edit-commands*))
    (error "~s is not the name of an edit command." command))
  (setf (gethash (canonical-keystroke keystroke) (commands table)) command))

(defun self-inserting-p (keystroke)
  (and (null (rest keystroke))
       (characterp (first keystroke))
       (graphic-char-p (first keystroke))))

;;; Return the name of the command for KEYSTROKE, or NIL if there is
;;; none.
(defun find-edit-command (table keystroke)
  (if (null keystroke)
      nil
      (loop with key = (canonical-keystroke keystroke)
	    for current = table then (parent current)
	    until (null current)
	    do (multiple-value-bind (command present-p)
		   (gethash key (commands current))
		 (when present-p
		   (return command)))
	    finally (return (if (self-inserting-p key) 'self-insert nil)))))

;;; Execute the command that KEYSTROKE stands for in BUFFER.  Return
;;; :HANDLED, or :UNBOUND if there is no such command.
(defun execute-keystroke (table buffer keystroke &optional (count 1))
  (let ((command (find-edit-command table keystroke)))
    (if (null command)
	:unbound
	(let ((*keystroke* keystroke))
	  (execute-command command buffer count)
	  :handled))))

(defparameter *standard-edit-table*
  (let ((table (make-edit-table)))
    (loop for (command . keystrokes)
	    in '((forward-char            (#\f :control) (:right))
		 (backward-char           (#\b :control) (:left))
		 (forward-word            (#\f :meta) (:right :control))
		 (backward-word           (#\b :meta) (:left :control))
		 (beginning-of-line       (#\a :control) (:home))
		 (end-of-line             (#\e :control) (:end))
		 (beginning-of-buffer     (#\< :meta) (:home :control))
		 (end-of-buffer           (#\> :meta) (:end :control))
		 (next-line               (#\n :control) (:down))
		 (previous-line           (#\p :control) (:up))
		 (delete-char             (#\d :control) (#\Rubout))
		 (delete-backward-char    (#\Backspace) (#\h :control))
		 (kill-word               (#\d :meta) (#\Rubout :control))
		 (backward-kill-word      (#\Backspace :meta)
					  (#\Backspace :control))
		 (kill-line               (#\k :control))
		 (backward-kill-line      (#\u :control))
		 (kill-region             (#\w :control))
		 (copy-region             (#\w :meta))
		 (yank                    (#\y :control))
		 (yank-pop                (#\y :meta))
		 (transpose-chars         (#\t :control))
		 (forward-expression      (#\f :control :meta))
		 (backward-expression     (#\b :control :meta))
		 (kill-expression         (#\d :control :meta)
					  (#\k :control :meta))
		 (backward-kill-expression (#\Backspace :control :meta))
		 (transpose-expressions   (#\t :control :meta))
		 (upcase-word             (#\u :meta))
		 (downcase-word           (#\l :meta))
		 (capitalize-word         (#\c :meta))
		 (transpose-words         (#\t :meta))
		 (set-mark                (#\Space :control) (#\@ :control))
		 (select-all              (#\a :meta))
		 (undo                    (#\z :control) (#\_ :control))
		 (redo                    (#\z :control :shift)
					  (#\Z :control) (#\_ :meta))
		 (newline                 (#\Return) (#\Newline)))
	  do (loop for keystroke in keystrokes
		   do (bind-keystroke table keystroke command)))
    table))
