(cl:in-package #:clim3-properties)

;;; The model of a buffer: a string, and the point and the mark as indices into
;;; it. KIND is the kind of the last command, as in the buffer.

(defstruct (edit-model (:copier nil))
  (text "" :type string)
  (point 0)
  (mark nil)
  (kills '())
  (kind nil)
  (goal 0))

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
           (edit-model-replace model point point (first (edit-model-kills model)))))
        (:transpose-chars
         (let ((end (if (= point (edit-model-line-end model point)) point (1+ point))))
           (when (and (> point (edit-model-line-start model point))
                      (>= (- end 2) (edit-model-line-start model point)))
             (let ((pair (reverse (subseq text (- end 2) end))))
               (edit-model-replace model (- end 2) end "")
               (edit-model-replace model (- end 2) (- end 2) pair)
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
    :kill-region :copy-region :yank :transpose-chars :set-mark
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
  (let* ((buffer (clim3-edit:make-buffer text))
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
  (let* ((table (clim3-edit:make-edit-table :parent clim3-edit:*standard-edit-table*))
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
