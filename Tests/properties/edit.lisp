(cl:in-package #:clim3-properties)

;;; The model of a buffer: a string, and the point and the mark as indices into
;;; it. KIND is the kind of the last command, as in the buffer.

(defstruct (edit-model (:copier nil))
  (text "" :type string)
  (point 0)
  (mark nil)
  (kills '())
  (kind nil)
  (goal 0)
  (yank-start 0)
  (yank-index 0))

(defun edit-model-line-start (model index)
  (let ((newline (position #\Newline (edit-model-text model) :end index :from-end t)))
    (if newline (1+ newline) 0)))

(defun edit-model-line-end (model index)
  (or (position #\Newline (edit-model-text model) :start index)
      (length (edit-model-text model))))

(defun edit-model-replace (model start end string)
  "Replace a part of the text and move the indices. The point ends up after a
string that is inserted where it is, and the mark before it."
  (let ((growth (- (length string) (- end start))))
    (flet ((moved (index after-p)
             (cond ((null index) nil)
                   ((< index start) index)
                   ((> index end) (+ index growth))
                   ((and (< start end) (string= string "")) start)
                   (after-p (+ start (length string)))
                   (t start))))
      (setf (edit-model-point model) (moved (edit-model-point model) t)
            (edit-model-mark model) (moved (edit-model-mark model) nil)
            (edit-model-text model) (concatenate 'string
                                            (subseq (edit-model-text model) 0 start)
                                            string
                                            (subseq (edit-model-text model) end))))))

(defun edit-model-word-end (model index)
  (let* ((text (edit-model-text model))
         (start (position-if #'alphanumericp text :start index)))
    (if start
        (or (position-if-not #'alphanumericp text :start start) (length text))
        (length text))))

(defun edit-model-word-start (model index)
  (let* ((text (edit-model-text model))
         (last (position-if #'alphanumericp text :end index :from-end t)))
    (if last
        (1+ (or (position-if-not #'alphanumericp text :end last :from-end t) -1))
        0)))

(defun edit-model-kill (model start end previous-kind)
  (let ((killed (subseq (edit-model-text model) start end)))
    (setf (edit-model-kind model) :kill)
    (unless (string= killed "")
      (if (and (eq previous-kind :kill) (edit-model-kills model))
          (setf (first (edit-model-kills model))
                (if (< start (edit-model-point model))
                    (concatenate 'string killed (first (edit-model-kills model)))
                    (concatenate 'string (first (edit-model-kills model)) killed)))
          (push killed (edit-model-kills model)))
      (edit-model-replace model start end ""))))

(defun edit-model-vertical (model down-p previous-kind)
  (let* ((point (edit-model-point model))
         (start (edit-model-line-start model point))
         (end (edit-model-line-end model point)))
    (unless (eq previous-kind :vertical)
      (setf (edit-model-goal model) (- point start)))
    (setf (edit-model-kind model) :vertical)
    (let ((new-start (cond (down-p (if (< end (length (edit-model-text model)))
                                       (1+ end)
                                       start))
                           ((zerop start) 0)
                           (t (edit-model-line-start model (1- start))))))
      (setf (edit-model-point model)
            (min (+ new-start (edit-model-goal model))
                 (edit-model-line-end model new-start))))))

(defun edit-model-yank (model index)
  (let ((point (edit-model-point model)))
    (setf (edit-model-kind model) :yank
          (edit-model-yank-start model) point
          (edit-model-yank-index model) index)
    (edit-model-replace model point point (nth index (edit-model-kills model)))))

(defun edit-model-command (model command)
  (let* ((text (edit-model-text model))
         (point (edit-model-point model))
         (mark (edit-model-mark model))
         (size (length text))
         (previous-kind (edit-model-kind model)))
    (setf (edit-model-kind model) nil)
    (flet ((move (index) (setf (edit-model-point model) index)))
      (ecase command
        (:forward-char (move (min size (1+ point))))
        (:backward-char (move (max 0 (1- point))))
        (:forward-word (move (edit-model-word-end model point)))
        (:backward-word (move (edit-model-word-start model point)))
        (:beginning-of-line (move (edit-model-line-start model point)))
        (:end-of-line (move (edit-model-line-end model point)))
        (:beginning-of-buffer (move 0))
        (:end-of-buffer (move size))
        (:next-line (edit-model-vertical model t previous-kind))
        (:previous-line (edit-model-vertical model nil previous-kind))
        (:delete-char (edit-model-replace model point (min size (1+ point)) ""))
        (:delete-backward-char (edit-model-replace model (max 0 (1- point)) point ""))
        (:kill-word (edit-model-kill model point (edit-model-word-end model point) previous-kind))
        (:backward-kill-word
         (edit-model-kill model (edit-model-word-start model point) point previous-kind))
        (:kill-line
         (let ((end (edit-model-line-end model point)))
           (when (= end point) (setf end (min size (1+ end))))
           (unless (= end point)
             (edit-model-kill model point end previous-kind))))
        (:kill-region
         (when mark
           (edit-model-kill model (min point mark) (max point mark) previous-kind)))
        (:copy-region
         (when (and mark (/= mark point))
           (push (subseq text (min point mark) (max point mark)) (edit-model-kills model))))
        (:yank
         (when (edit-model-kills model)
           (edit-model-yank model 0)))
        (:yank-pop
         (when (eq previous-kind :yank)
           (edit-model-replace model (edit-model-yank-start model) point "")
           (edit-model-yank model (mod (1+ (edit-model-yank-index model))
                                       (length (edit-model-kills model))))))
        (:transpose-chars
         (let ((end (if (= point (edit-model-line-end model point)) point (1+ point))))
           (when (and (> point (edit-model-line-start model point))
                      (>= (- end 2) (edit-model-line-start model point)))
             (let ((pair (reverse (subseq text (- end 2) end))))
               (when (char/= (char pair 0) (char pair 1))
                 (edit-model-replace model (- end 2) end "")
                 (edit-model-replace model (- end 2) (- end 2) pair))
               (move end)))))
        (:set-mark (setf (edit-model-mark model) point))
        (:exchange-point-and-mark
         (when mark
           (setf (edit-model-mark model) point)
           (move mark)))
        (:select-all (setf (edit-model-mark model) 0) (move size))
        (:newline (edit-model-replace model point point (string #\Newline)))
        (:activate nil)))))

;;; Generators

(defparameter *edit-commands*
  '(:forward-char :backward-char :forward-word :backward-word :beginning-of-line
    :end-of-line :beginning-of-buffer :end-of-buffer :next-line :previous-line
    :delete-char :delete-backward-char :kill-word :backward-kill-word :kill-line
    :kill-region :copy-region :yank :yank-pop :transpose-chars :set-mark
    :exchange-point-and-mark :select-all :newline :activate))

(defparameter *edit-characters* (format nil "ab .~%c"))

(define-generator gen-edit-text () #'stringp
  (map (lambda (indices)
         (map 'string (lambda (index) (char *edit-characters* index)) indices))
       (list (gen-integer-in 0 (1- (length *edit-characters*))) :max-length 30)))

(defun edit-operation-p (operation)
  (or (and (member operation *edit-commands*) t)
      (and (consp operation) (eq (first operation) :type)
           (integerp (second operation)))))

(define-generator gen-edit-operation () #'edit-operation-p
  (frequency (5 (apply #'gen-member *edit-commands*))
             (2 (tuple :type (gen-integer-in 0 2)))
             (2 (gen-member :kill-line :kill-word :backward-kill-word :yank))
             (2 (gen-member :yank :yank-pop))
             (2 (gen-member :next-line :previous-line))))

(defun buffer-index (buffer position)
  (+ (clim3-edit:column position)
     (loop for line below (clim3-edit:line position)
           sum (1+ (length (clim3-edit:buffer-line buffer line))))))

(defun buffer-lines (buffer)
  (loop for line below (clim3-edit:line-count buffer)
        collect (clim3-edit:buffer-line buffer line)))

(defun index-position (text index)
  (let ((newline (position #\Newline text :end index :from-end t)))
    (cons (count #\Newline text :end index)
          (if newline (- index newline 1) index))))

(defun edit-command-name (command)
  (find-symbol (symbol-name command) '#:clim3-edit))

(defun edit-command-keystroke (command)
  "A keystroke that the standard table binds to COMMAND, or NIL."
  (loop for keystroke being the hash-keys
          of (clim3-edit::commands clim3-edit:*standard-edit-table*)
            using (hash-value name)
        when (eq name (edit-command-name command))
          return keystroke))

(defun run-edit-operation (buffer model operation)
  (if (consp operation)
      (let ((character (char "ab." (second operation))))
        (holds (eq :handled (clim3-edit:execute-keystroke
                             clim3-edit:*standard-edit-table* buffer
                             (list character))))
        (setf (edit-model-kind model) nil)
        (edit-model-replace model (edit-model-point model) (edit-model-point model)
                       (string character)))
      (let ((keystroke (edit-command-keystroke operation)))
        (if keystroke
            (holds (eq :handled (clim3-edit:execute-keystroke
                                 clim3-edit:*standard-edit-table* buffer
                                 (cons (first keystroke) (reverse (rest keystroke))))))
            (clim3-edit:execute-command (edit-command-name operation) buffer))
        (edit-model-command model operation))))

(defproperty edit.commands-match-the-model
    ((text (gen-edit-text)) (operations (list (gen-edit-operation) :max-length 25)))
    (:suite :clim3.properties.edit :cost :stateful)
  (let* ((clim3-edit:*kill-ring* '())
         (buffer (clim3-edit:make-buffer text))
         (model (make-edit-model :text text :point (length text))))
    (dolist (operation operations)
      (run-edit-operation buffer model operation)
      (holds (string= (clim3-edit:buffer-string buffer) (edit-model-text model)))
      (holds (= (buffer-index buffer (clim3-edit:point buffer)) (edit-model-point model)))
      (holds (eql (and (clim3-edit:mark buffer)
                       (buffer-index buffer (clim3-edit:mark buffer)))
                  (edit-model-mark model)))
      (holds (equal clim3-edit:*kill-ring* (edit-model-kills model))))))

;;; A letter with accents is a single character for all commands: the same commands
;;; are executed in two buffers, one of which has such a letter for each B and C.

(defun with-accents (text)
  (with-output-to-string (stream)
    (loop for char across text
          do (case char
               (#\b (format stream "e~C" (code-char #x301)))
               (#\c (format stream "x~C~C" (code-char #x323) (code-char #x302)))
               (#\. (format stream "-~C" (code-char #x338)))
               (t (write-char char stream))))))

(defproperty edit.a-space-keeps-its-accents
    ((before (gen-integer-in 0 4)) (after (gen-integer-in 0 4))
     (accents (gen-integer-in 1 3)))
    (:suite :clim3.properties.edit)
  (let* ((spaces (concatenate 'string (make-string (1+ before) :initial-element #\Space)
                              (make-string accents :initial-element (code-char #x301))
                              (make-string after :initial-element #\Space)))
         (buffer (clim3-edit:make-buffer (concatenate 'string spaces "a"))))
    (dotimes (i (length spaces))
      (multiple-value-bind (start end) (clim3-edit:word-bounds buffer (cons 0 i))
        (holds (equal start '(0 . 0)))
        (holds (equal end (cons 0 (length spaces))))))))

(defproperty edit.accents-belong-to-their-letters
    ((text (gen-edit-text)) (operations (list (gen-edit-operation) :max-length 25))
     (column (gen-integer-in 0 40)))
    (:suite :clim3.properties.edit :cost :stateful)
  (let ((plain (clim3-edit:make-buffer text))
        (accented (clim3-edit:make-buffer (with-accents text)))
        (plain-kills '())
        (accented-kills '())
        (vertical-p nil))
    (flet ((check ()
             (let ((string (clim3-edit:buffer-string plain)))
               (holds (string= (clim3-edit:buffer-string accented)
                               (with-accents string)))
               (holds (= (buffer-index accented (clim3-edit:point accented))
                         (length (with-accents
                                     (subseq string 0
                                             (buffer-index plain
                                                           (clim3-edit:point plain))))))))))
      (dolist (operation operations)
        ;; The column that a vertical motion goes to counts the accents.
        (if (member operation '(:next-line :previous-line))
            (setf vertical-p t)
            (flet ((run (buffer accents-p)
                     (if (consp operation)
                         (let ((string (string (char "ab." (second operation)))))
                           (clim3-edit:type-string buffer (if accents-p
                                                              (with-accents string)
                                                              string)))
                         (clim3-edit:execute-command (edit-command-name operation)
                                                     buffer))))
              (let ((clim3-edit:*kill-ring* plain-kills))
                (run plain nil)
                (setf plain-kills clim3-edit:*kill-ring*))
              (let ((clim3-edit:*kill-ring* accented-kills))
                (run accented t)
                (setf accented-kills clim3-edit:*kill-ring*))
              (check))))
      (when vertical-p
        (dolist (command '(:previous-line :next-line :next-line))
          (clim3-edit:execute-command (edit-command-name command) accented)
          (let* ((point (clim3-edit:point accented))
                 (line (clim3-edit:buffer-line accented (clim3-edit:line point))))
            (holds (clim3-characters:boundary-p line (clim3-edit:column point))))))
      (let ((line (clim3-edit:buffer-line accented 0)))
        (multiple-value-bind (start end)
            (clim3-edit:word-bounds accented (cons 0 (min column (length line))))
          (holds (clim3-characters:boundary-p line (clim3-edit:column start)))
          (holds (clim3-characters:boundary-p line (clim3-edit:column end))))))))

(defproperty edit.changes-cover-what-differs
    ((text (gen-edit-text))
     (batches (list (list (gen-edit-operation) :max-length 5) :max-length 6)))
    (:suite :clim3.properties.edit :cost :stateful)
  (let* ((clim3-edit:*kill-ring* '())
         (buffer (clim3-edit:make-buffer text))
         (model (make-edit-model :text text :point (length text))))
    (holds (null (clim3-edit:take-changes buffer)))
    (dolist (operations batches)
      (let ((old (buffer-lines buffer)))
        (dolist (operation operations)
          (run-edit-operation buffer model operation))
        (let ((new (buffer-lines buffer)))
          (multiple-value-bind (start old-end new-end) (clim3-edit:take-changes buffer)
            (cond ((null start)
                   (holds (equal old new)))
                  (t
                   (holds (<= 0 start (min old-end new-end)))
                   (holds (<= old-end (length old)))
                   (holds (<= new-end (length new)))
                   (holds (every #'eq (subseq old 0 start) (subseq new 0 start)))
                   (holds (= (- (length old) old-end) (- (length new) new-end)))
                   (holds (every #'eq (nthcdr old-end old) (nthcdr new-end new)))))))
        (holds (null (clim3-edit:take-changes buffer)))))))

(defproperty edit.marks-stay-between-the-same-characters
    ((text (gen-edit-text))
     (left (gen-natural)) (right (gen-natural))
     (edits (list (tuple (gen-natural) (gen-natural) (gen-edit-text)) :max-length 5)))
    (:suite :clim3.properties.edit)
  (let ((buffer (clim3-edit:make-buffer text))
        (left (mod left (1+ (length text))))
        (right (mod right (1+ (length text)))))
    (flet ((mark-at (index sticky)
             (destructuring-bind (line . column) (index-position text index)
               (clim3-edit:make-mark buffer line column :sticky sticky))))
      (let ((left-mark (mark-at left :left))
            (right-mark (mark-at right :right)))
        (loop for (start end string) in edits
              for size = (length text)
              for a = (mod start (1+ size))
              for b = (mod end (1+ size))
              for low = (min a b)
              for high = (max a b)
              do (clim3-edit:delete-region buffer (index-position text a)
                                           (index-position text b))
                 (flet ((after-deletion (index)
                          (cond ((<= index low) index)
                                ((<= index high) low)
                                (t (- index (- high low))))))
                   (setf left (after-deletion left)
                         right (after-deletion right)))
                 (setf text (concatenate 'string (subseq text 0 low) (subseq text high)))
                 (clim3-edit:insert buffer (index-position text low) string)
                 (when (> left low) (incf left (length string)))
                 (when (>= right low) (incf right (length string)))
                 (setf text (concatenate 'string (subseq text 0 low) string
                                         (subseq text low)))
                 (holds (string= (clim3-edit:buffer-string buffer) text))
                 (holds (= (buffer-index buffer left-mark) left))
                 (holds (= (buffer-index buffer right-mark) right)))))))

(defproperty edit.inverses
    ((text (gen-edit-text)) (inserted (gen-edit-text)) (point (gen-natural)))
    (:suite :clim3.properties.edit)
  (let* ((clim3-edit:*kill-ring* '())
         (buffer (clim3-edit:make-buffer text))
         (index (mod point (1+ (length text))))
         (position (index-position text index)))
    (clim3-edit:move-mark buffer (clim3-edit:point buffer) position)
    (clim3-edit:set-mark buffer)
    (clim3-edit:insert buffer (clim3-edit:point buffer) inserted)
    (clim3-edit:kill-region buffer)
    (holds (string= (clim3-edit:buffer-string buffer) text))
    (unless (string= inserted "")
      (clim3-edit:yank buffer)
      (holds (string= (clim3-edit:buffer-string buffer)
                      (concatenate 'string (subseq text 0 index) inserted
                                   (subseq text index)))))
    (clim3-edit:delete-backward-char buffer (length inserted))
    (holds (string= (clim3-edit:buffer-string buffer) text))
    (holds (= index (buffer-index buffer (clim3-edit:point buffer))))
    (setf (clim3-edit:buffer-string buffer) inserted)
    (holds (string= (clim3-edit:buffer-string buffer) inserted))))

(defun edit-events (function)
  (let ((events '()))
    (handler-bind ((clim3-edit:edit-event
                     (lambda (event) (push (clim3-edit:event-name event) events))))
      (funcall function))
    (nreverse events)))

(defproperty edit.motion-past-the-end-is-an-event
    ((text (gen-edit-text)) (count (gen-integer-in 0 40)))
    (:suite :clim3.properties.edit)
  (let ((buffer (clim3-edit:make-buffer text)))
    (holds (equal (edit-events (lambda () (clim3-edit:backward-char buffer count)))
                  (if (> count (length text)) '(:beginning-of-buffer) '())))
    (holds (= (buffer-index buffer (clim3-edit:point buffer))
              (max 0 (- (length text) count))))
    (clim3-edit:beginning-of-buffer buffer)
    (holds (equal (edit-events (lambda () (clim3-edit:forward-char buffer count)))
                  (if (> count (length text)) '(:end-of-buffer) '())))
    (holds (equal (edit-events (lambda () (clim3-edit:activate buffer)))
                  '(:activate)))))

(defproperty edit.tables-inherit
    ((key (gen-integer-in 0 2)))
    (:suite :clim3.properties.edit)
  (let ((table (clim3-edit:make-edit-table :parent clim3-edit:*standard-edit-table*))
        (buffer (clim3-edit:make-buffer "a"))
        (keystroke (elt '((#\Return) (#\f :control) (#\x)) key)))
    (flet ((command () (clim3-edit:find-edit-command table keystroke)))
      (holds (eq (command)
                 (elt '(clim3-edit:newline clim3-edit:forward-char
                        clim3-edit:self-insert)
                      key)))
      (clim3-edit:bind-keystroke table keystroke 'clim3-edit:activate)
      (holds (eq (command) 'clim3-edit:activate))
      (clim3-edit:bind-keystroke table keystroke nil)
      (holds (null (command)))
      (holds (eq :unbound (clim3-edit:execute-keystroke table buffer keystroke)))
      (holds (string= "a" (clim3-edit:buffer-string buffer)))
      (holds (eq :unbound (clim3-edit:execute-keystroke table buffer nil))))))

;;; The history against a list of the texts that there were.

(defstruct (edit-snapshot (:copier nil))
  "A step: the text and the point before and after it."
  before after kind)

(defun edit-model-state (model)
  (cons (edit-model-text model) (edit-model-point model)))

(defun edit-operation-kind (operation)
  (cond ((and (consp operation) (eq (first operation) :type)) :insert)
        ((member operation '(:delete-char :delete-backward-char)) :delete)
        (t nil)))

(defun starts-word-p (old new)
  "OLD and NEW are the states before and after a character is typed."
  (let ((point (cdr old)))
    (and (plusp point)
         (member (char (car old) (1- point)) '(#\Space #\Newline))
         (not (member (char (car new) point) '(#\Space #\Newline))))))

(defun history-operation-p (operation)
  (or (edit-operation-p operation)
      (and (consp operation)
           (member (first operation) '(:undo :redo :set :move))
           t)))

(define-generator gen-history-operation () #'history-operation-p
  (frequency (6 (tuple :type (gen-integer-in 0 3)))
             (4 (gen-edit-operation))
             (5 (tuple :undo (gen-integer-in 1 3)))
             (3 (tuple :redo (gen-integer-in 1 3)))
             (1 (tuple :set (gen-edit-text)))
             (1 (tuple :move (gen-natural)))))

(defproperty edit.undo-and-redo-match-the-model
    ((text (gen-edit-text))
     (operations (list (gen-history-operation) :max-length 30)))
    (:suite :clim3.properties.edit :cost :stateful)
  (let* ((clim3-edit:*kill-ring* '())
         (buffer (clim3-edit:make-buffer text))
         (model (make-edit-model :text text :point (length text)))
         (undos '())
         (redos '())
         (previous nil))
    (flet ((restore (state)
             (setf (edit-model-text model) (car state)
                   (edit-model-point model) (cdr state))))
      ;; The model for undoing does not have a mark.
      (dolist (operation (remove-if (lambda (operation)
                                      (member operation
                                              '(:kill-region :copy-region
                                                :exchange-point-and-mark)))
                                    operations))
        (let ((before (edit-model-state model))
              (kind (edit-operation-kind operation)))
          (when (consp operation)
            (setf (edit-model-kind model) nil))
          (destructuring-bind (name &optional argument)
              (if (consp operation) operation (list operation))
            (case name
              (:undo
               (clim3-edit:undo buffer argument)
               (loop repeat argument while undos
                     do (classify :undone)
                        (push (pop undos) redos)
                        (restore (edit-snapshot-before (first redos)))))
              (:redo
               (clim3-edit:redo buffer argument)
               (loop repeat argument while redos
                     do (classify :redone)
                        (push (pop redos) undos)
                        (restore (edit-snapshot-after (first undos)))))
              (:move
               (let ((index (mod argument (1+ (length (car before))))))
                 (clim3-edit:move-mark buffer (clim3-edit:point buffer)
                                       (index-position (car before) index))
                 (clim3-edit:end-command-sequence buffer)
                 (setf (edit-model-point model) index)))
              (:set
               (setf (clim3-edit:buffer-string buffer) argument)
               (clim3-edit:end-command-sequence buffer)
               (restore (cons argument (length argument))))
              (:type
               (let ((string (string (char "ab. " argument))))
                 (clim3-edit:type-string buffer string)
                 (edit-model-replace model (cdr before) (cdr before) string)))
              (t
               (setf (edit-model-mark model) nil)
               (run-edit-operation buffer model operation))))
          (let ((after (edit-model-state model)))
            (unless (or (string= (car before) (car after))
                        (and (consp operation)
                             (member (first operation) '(:undo :redo))))
              (let ((top (first undos)))
                (cond ((and kind top
                            (eq kind previous)
                            (eq kind (edit-snapshot-kind top))
                            (null redos)
                            (not (and (eq kind :insert)
                                      (starts-word-p before after))))
                       (classify :continued)
                       (setf (edit-snapshot-after top) after))
                      (t
                       (push (make-edit-snapshot :before before :after after :kind kind)
                             undos))))
              (setf redos '())))
          (setf previous kind)
          (holds (string= (clim3-edit:buffer-string buffer) (edit-model-text model))
                 "After ~S." operation)
          (holds (= (buffer-index buffer (clim3-edit:point buffer))
                    (edit-model-point model))
                 "After ~S." operation))))))

(defproperty edit.history-keeps-what-was-inserted
    ((text (gen-edit-text)) (fragment-p (gen-boolean)) (grow-p (gen-boolean)))
    (:suite :clim3.properties.edit)
  (let* ((buffer (clim3-edit:make-buffer "SAFE"))
         (original (concatenate 'string "a" text))
         (input (make-array (+ 3 (length original)) :element-type 'character
                            :initial-element #\b :fill-pointer (length original))))
    (replace input original)
    (clim3-edit:beginning-of-buffer buffer)
    (if fragment-p
        (clim3-edit:insert buffer (clim3-edit:point buffer)
                           (clim3-edit:make-fragment input '((0 1 :object))))
        (clim3-edit:type-string buffer input))
    (setf (char input 0) #\z)
    (when grow-p (incf (fill-pointer input) 3))
    (clim3-edit:undo buffer)
    (holds (string= "SAFE" (clim3-edit:buffer-string buffer)))
    (clim3-edit:redo buffer)
    (holds (string= (concatenate 'string original "SAFE") (clim3-edit:buffer-string buffer)))
    (holds (equal (and fragment-p '(((0 . 0) (0 . 1) :object)))
                  (clim3-edit:buffer-extents buffer)))))

;;; A buffer with a single line, and one that commands can not modify.

(defproperty edit.one-line-buffers-have-one-line
    ((strings (list (gen-edit-text) :max-length 5)))
    (:suite :clim3.properties.edit)
  (let ((buffer (clim3-edit:make-one-line-buffer (format nil "~{~a~}" strings))))
    (dolist (string strings)
      (let* ((words (remove "" (uiop:split-string string :separator '(#\Newline))
                            :test #'string=))
             (expected (format nil "~{~a~^ ~}" words))
             (before (clim3-edit:buffer-string buffer))
             (index (clim3-edit:position-index buffer (clim3-edit:point buffer))))
        (clim3-edit:insert buffer (clim3-edit:point buffer) string)
        (holds (= 1 (clim3-edit:line-count buffer)))
        (holds (string= (clim3-edit:buffer-string buffer)
                        (concatenate 'string (subseq before 0 index) expected
                                     (subseq before index))))))
    (setf (clim3-edit:buffer-string buffer) (format nil "~{~a~%~}" strings))
    (holds (= 1 (clim3-edit:line-count buffer)))))

(defproperty edit.a-refused-kill-leaves-the-ring-alone
    ((command (gen-member :kill-word :kill-line :kill-region :kill-expression
                          :backward-kill-word :backward-kill-line :backward-kill-expression))
     (text (gen-edit-text)))
    (:suite :clim3.properties.edit)
  (let* ((clim3-edit:*kill-ring* (list "old"))
         (buffer (clim3-edit:make-buffer (concatenate 'string "a" text "b")))
         (refused-p nil))
    (case command
      (:kill-region (clim3-edit:select-all buffer))
      ((:kill-word :kill-line :kill-expression) (clim3-edit:beginning-of-buffer buffer)))
    (let ((clim3-edit:*read-only-p* t))
      (handler-bind ((clim3-edit:edit-event
                       (lambda (event)
                         (when (eq :read-only (clim3-edit:event-name event))
                           (setf refused-p t)))))
        (clim3-edit:execute-command (edit-command-name command) buffer)))
    (holds refused-p)
    (holds (equal '("old") clim3-edit:*kill-ring*))
    (holds (not (eq :kill (clim3-edit:command-kind buffer))))))

(defproperty edit.commands-do-not-modify-a-read-only-buffer
    ((text (gen-edit-text)) (before (list (gen-edit-operation) :max-length 5))
     (operations (list (gen-history-operation) :max-length 15)))
    (:suite :clim3.properties.edit)
  (let* ((clim3-edit:*kill-ring* '())
         (buffer (clim3-edit:make-buffer text))
         (model (make-edit-model :text text :point (length text))))
    (dolist (operation before)
      (run-edit-operation buffer model operation))
    (let ((string (clim3-edit:buffer-string buffer))
          (steps (clim3-edit::undo-steps buffer)))
      (let ((clim3-edit:*read-only-p* t))
        (dolist (operation operations)
          (destructuring-bind (name &optional argument)
              (if (consp operation) operation (list operation))
            (case name
              (:type (clim3-edit:type-string buffer "a"))
              (:undo (clim3-edit:undo buffer argument))
              (:redo (clim3-edit:redo buffer argument))
              ((:set :move) nil)
              (t (clim3-edit:execute-command (edit-command-name name) buffer))))
          (holds (string= string (clim3-edit:buffer-string buffer))
                 "After ~S." operation)))
      (holds (eq steps (clim3-edit::undo-steps buffer)))
      ;; It can be modified again afterwards.
      (clim3-edit:type-string buffer "a")
      (holds (= (1+ (length string)) (length (clim3-edit:buffer-string buffer)))))))

(defproperty edit.positions-and-indices-agree
    ((text (gen-edit-text)))
    (:suite :clim3.properties.edit)
  (let ((buffer (clim3-edit:make-buffer text)))
    (loop for index from 0 to (length text)
          for position = (index-position text index)
          do (holds (equal position (clim3-edit:index-position buffer index)))
             (holds (= index (clim3-edit:position-index buffer position)))
             (multiple-value-bind (start end) (clim3-edit:word-bounds buffer position)
               (let* ((line (clim3-edit:buffer-line buffer (car position)))
                      (word (subseq line (cdr start) (cdr end)))
                      (at-end-p (= (cdr position) (length line))))
                 (holds (= (car start) (car end) (car position)))
                 (holds (if at-end-p
                            (= (cdr end) (length line))
                            (< (1- (cdr start)) (cdr position) (cdr end))))
                 (unless (string= line "")
                   (holds (or (every #'alphanumericp word)
                              (every (lambda (char) (char= char #\Space)) word)
                              (= 1 (length word)))))
                 ;; The word can not be longer.
                 (when (some #'alphanumericp word)
                   (holds (notany (lambda (index)
                                    (and (< -1 index (length line))
                                         (alphanumericp (char line index))))
                                  (list (1- (cdr start)) (cdr end))))))))))

;;; Extents. The model is a string and a list of extents, each of them a list of two
;;; indices and an object.

(defun model-text-insert (state index text extents)
  (destructuring-bind (old . old-extents) state
    (cons (concatenate 'string (subseq old 0 index) text (subseq old index))
          (append (loop with size = (length text)
                        for (start end object) in old-extents
                        unless (and (plusp size) (< start index end))
                          collect (if (<= index start)
                                      (list (+ start size) (+ end size) object)
                                      (list start end object)))
                  (loop for (start end object) in extents
                        collect (list (+ start index) (+ end index) object))))))

(defun model-text-delete (state low high)
  (destructuring-bind (old . old-extents) state
    (cons (concatenate 'string (subseq old 0 low) (subseq old high))
          (loop for (start end object) in old-extents
                unless (and (< low high) (< start high) (< low end))
                  collect (if (<= high start)
                              (list (- start (- high low)) (- end (- high low)) object)
                              (list start end object))))))

(defun model-text-part (state low high)
  "A string and the extents in it."
  (cons (subseq (car state) low high)
        (loop for (start end object) in (cdr state)
              when (<= low start end high)
                collect (list (- start low) (- end low) object))))

(defun sorted-extents (extents)
  (sort (copy-list extents) #'< :key #'first))

(defun buffer-state (buffer)
  "The text and the extents of BUFFER, with indices."
  (cons (clim3-edit:buffer-string buffer)
        (loop for (start end object) in (clim3-edit:buffer-extents buffer)
              collect (list (clim3-edit:position-index buffer start)
                            (clim3-edit:position-index buffer end)
                            object))))

(defun extent-operation-p (operation)
  (and (consp operation)
       (member (first operation) '(:insert :object :delete :kill :yank :undo :redo))
       t))

(define-generator gen-extent-operation () #'extent-operation-p
  (frequency (3 (tuple :insert (gen-natural) (gen-edit-text)))
             (6 (tuple :object (gen-natural) (gen-edit-text)))
             (3 (tuple :delete (gen-natural) (gen-integer-in 0 6)))
             (4 (tuple :kill (gen-natural) (gen-integer-in 0 25) (gen-integer-in 0 25)))
             (3 (tuple :yank (gen-natural)))
             (5 (tuple :undo (gen-integer-in 1 3)))
             (3 (tuple :redo (gen-integer-in 1 3)))))

(defproperty edit.extents-match-the-model
    ((text (gen-edit-text))
     (operations (list (gen-extent-operation) :max-length 30)))
    (:suite :clim3.properties.edit :cost :stateful)
  (let* ((clim3-edit:*kill-ring* '())
         (buffer (clim3-edit:make-buffer text))
         (state (list text))
         (undos '()) (redos '()) (kills '()) (count 0))
    (dolist (operation operations)
      (destructuring-bind (kind a &optional b c) operation
        (let* ((size (length (car state)))
               (index (mod a (1+ size))))
          (labels ((position-of (index) (index-position (car state) index))
                   (step-to (new)
                     ;; A step that does nothing is not a step.
                     (unless (equal (car new) (car state))
                       (push state undos)
                       (setf redos '()))
                     (setf state new))
                   (insert (text extents)
                     (clim3-edit:insert buffer (position-of index)
                                        (clim3-edit:make-fragment text extents))
                     (step-to (model-text-insert state index text extents))))
            (ecase kind
              (:insert (insert b '()))
              (:object
               ;; There is something else on both sides of the object.
               (unless (string= b "")
                 (insert (format nil "<~A>" b)
                         (list (list 1 (1+ (length b)) (incf count))))))
              (:delete
               (let ((end (min size (+ index b))))
                 (clim3-edit:delete-region buffer (position-of index) (position-of end))
                 (step-to (model-text-delete state index end))))
              (:kill
               ;; Two kills in a row become one element of the kill ring.
               (clim3-edit:end-command-sequence buffer)
               (clim3-edit:move-mark buffer (clim3-edit:point buffer) (position-of index))
               (let ((killed nil))
                 (dolist (size (list b c))
                   (let ((end (min (length (car state)) (+ index size))))
                     (when (< index end)
                       (clim3-edit:call-as-command
                        (lambda () (clim3-edit::kill-to buffer (position-of end)))
                        buffer)
                       (let ((part (model-text-part state index end)))
                         (setf killed (if killed
                                          (model-text-insert killed (length (car killed))
                                                             (car part) (cdr part))
                                          part))))
                     (step-to (model-text-delete state index end))))
                 (when killed (push killed kills))))
              (:yank
               (when kills
                 (clim3-edit:end-command-sequence buffer)
                 (clim3-edit:move-mark buffer (clim3-edit:point buffer) (position-of index))
                 (clim3-edit:yank buffer)
                 (step-to (model-text-insert state index (car (first kills))
                                             (cdr (first kills))))))
              (:undo
               (clim3-edit:undo buffer a)
               (loop repeat a while undos
                     do (push state redos)
                        (setf state (pop undos))))
              (:redo
               (clim3-edit:redo buffer a)
               (loop repeat a while redos
                     do (push state undos)
                        (setf state (pop redos))))))))
      (when (cdr state) (classify (first operation)))
      (holds (equal (buffer-state buffer) (cons (car state) (sorted-extents (cdr state))))
             "After ~S." operation)
      ;; There is a mark for the point, and two for each extent.
      (holds (<= (length (clim3-edit::marks buffer)) (+ 2 (* 2 (length (cdr state)))))))))

(defproperty edit.objects-keep-the-text-that-fits-on-one-line
    ((pieces (list (tuple (gen-edit-text) (gen-boolean)) :max-length 5)))
    (:suite :clim3.properties.edit)
  (let ((text (format nil "~:{~A~*~}" pieces))
        (extents (loop with start = 0
                       for (piece object-p) in pieces
                       for end = (+ start (length piece))
                       when (and object-p (< start end))
                         collect (list start end piece)
                       do (setf start end)))
        (buffer (clim3-edit:make-one-line-buffer)))
    (clim3-edit:insert buffer '(0 . 0) (clim3-edit:make-fragment text extents))
    (destructuring-bind (string . found) (buffer-state buffer)
      (holds (string= string (one-line-text text)))
      (let ((kept (loop for (nil nil piece) in extents
                        unless (string= (one-line-text piece) "") collect piece)))
        (when kept (classify :kept))
        (holds (equal (mapcar #'third found) kept))
        (loop for (start end piece) in found
              do (holds (string= (subseq string start end) (one-line-text piece))))))))

;;; Commands that change words. The text consists of words with signs between them, and some
;;; of the words are objects, whose text can be two words.

(defparameter *edit-words*
  '("ab" "Cd" "eF1" "x" "IJ" (:object "Bo li") (:object "gH") (:object "+k")))

(defun gen-edit-words ()
  (generator (list (gen-integer-in 0 (1- (length *edit-words*))) :min-length 1 :max-length 5)))

(defun edit-word-text (index)
  (let ((word (elt *edit-words* index)))
    (if (consp word) (second word) word)))

(defun words-buffer (indices)
  "Return a buffer, and a list of the start and the end of each word."
  (let ((buffer (clim3-edit:make-buffer ". ")) (bounds '()))
    (flet ((add (text)
             (prog1 (buffer-index buffer (clim3-edit::end-position buffer))
               (clim3-edit:insert buffer (clim3-edit::end-position buffer) text))))
      (dolist (index indices)
        (let* ((text (edit-word-text index))
               (start (add (if (consp (elt *edit-words* index))
                               (clim3-edit:make-fragment
                                text (list (list 0 (length text) index)))
                               text))))
          (push (list start (+ start (length text))) bounds))
        (add (format nil "-~%"))))
    (values buffer (nreverse bounds))))

(defun buffer-objects (buffer)
  (mapcar #'third (clim3-edit:buffer-extents buffer)))

(defproperty edit.case-changes-up-to-the-end-of-a-word
    ((indices (gen-edit-words)) (place (gen-integer-in 0 60))
     (command (gen-member :upcase-word :downcase-word :capitalize-word)))
    (:suite :clim3.properties.edit)
  (let* ((buffer (words-buffer indices))
         (text (clim3-edit:buffer-string buffer))
         (start (mod place (1+ (length text))))
         (end (edit-model-word-end (make-edit-model :text text) start))
         (changed (funcall (ecase command
                             (:upcase-word #'string-upcase)
                             (:downcase-word #'string-downcase)
                             (:capitalize-word #'string-capitalize))
                           text :start start :end end))
         (objects (buffer-objects buffer)))
    (loop for (from to) in (clim3-edit:buffer-extents buffer)
          do (let ((from (buffer-index buffer from)) (to (buffer-index buffer to)))
               (setf changed (replace (copy-seq changed) text
                                      :start1 from :end1 to :start2 from))))
    (clim3-edit:move-mark buffer (clim3-edit:point buffer) (index-position text start))
    (clim3-edit:execute-command (edit-command-name command) buffer)
    (holds (string= changed (clim3-edit:buffer-string buffer)))
    (holds (= end (buffer-index buffer (clim3-edit:point buffer))))
    (holds (equal objects (buffer-objects buffer)))
    (unless (string= changed text)
      (clim3-edit:undo buffer)
      (holds (string= text (clim3-edit:buffer-string buffer)))
      (holds (equal objects (buffer-objects buffer))))))

(defproperty edit.words-are-exchanged-as-a-whole
    ((indices (gen-edit-words)) (which (gen-integer-in 0 4)) (after (gen-integer-in 1 9)))
    (:suite :clim3.properties.edit)
  "The point is inside a word or behind it."
  (multiple-value-bind (buffer bounds) (words-buffer indices)
    (let* ((text (clim3-edit:buffer-string buffer))
           (which (mod which (length indices)))
           (next (second (elt bounds which)))
           (start (first (elt bounds which)))
           (place (+ start (min after (- (1+ next) start))))
           (exchanged (copy-list indices)))
      ;; A sign at the start of an object does not belong to its word.
      (when (and (string= "+k" (edit-word-text (elt indices which))) (= place (1+ start)))
        (incf place))
      (clim3-edit:move-mark buffer (clim3-edit:point buffer) (index-position text place))
      (clim3-edit:transpose-words buffer)
      (when (< (1+ which) (length indices))
        (rotatef (elt exchanged which) (elt exchanged (1+ which)))
        (holds (= (second (elt bounds (1+ which)))
                  (buffer-index buffer (clim3-edit:point buffer)))))
      (let ((expected (words-buffer exchanged)))
        (holds (string= (clim3-edit:buffer-string expected) (clim3-edit:buffer-string buffer)))
        (holds (equal (buffer-objects expected) (buffer-objects buffer)))))))
