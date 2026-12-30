(cl:in-package #:clim3-properties)

;;; Text fields, operated by means of the keyboard, the pointer, the clipboard,
;;; text events and the client, against a model that is a string and two indices.

(defstruct (field-model (:include edit-model) (:copier nil))
  ;; NIL, :MARK or :EXTENDED. See the class TEXT-CONTROL.
  (selecting nil)
  (clipboard nil))

(defun field-model-selection (model)
  "The start and the end of the selection as a list, or NIL."
  (let ((point (edit-model-point model))
        (mark (edit-model-mark model)))
    (if (and (field-model-selecting model) mark (/= mark point))
        (list (min mark point) (max mark point))
        nil)))

(defun field-model-selected-text (model)
  (let ((selection (field-model-selection model)))
    (and selection (apply #'subseq (edit-model-text model) selection))))

(defun field-model-insert (model string)
  "Put STRING in the place of the selection."
  (let ((selection (field-model-selection model))
        (point (edit-model-point model)))
    (destructuring-bind (start end) (or selection (list point point))
      (edit-model-replace model start end "")
      (edit-model-replace model start start string)
      (setf (edit-model-point model) (+ start (length string))
            (edit-model-kind model) nil
            (field-model-selecting model) nil))))

(defun field-model-insert-at-caret (model string)
  "Insert STRING. A text that was selected by setting the mark stays."
  (when (eq (field-model-selecting model) :mark)
    (setf (field-model-selecting model) nil))
  (field-model-insert model string))

(defparameter *field-motions*
  '(:forward-char :backward-char :forward-word :backward-word :beginning-of-line
    :end-of-line :beginning-of-buffer :end-of-buffer))

(defparameter *field-commands*
  (append *field-motions*
          '(:delete-char :delete-backward-char :kill-word :backward-kill-word
            :kill-line :backward-kill-line :kill-region :copy-region :yank :yank-pop
            :transpose-chars :set-mark :select-all)))

(defun field-model-command (model command shift-p)
  (let ((before (edit-model-text model))
        (selection (field-model-selection model))
        (selecting (field-model-selecting model)))
    (cond ((and selection (not shift-p) (eq selecting :extended)
                (member command '(:forward-char :backward-char)))
           (setf (edit-model-kind model) nil
                 (edit-model-point model)
                 (if (eq command :forward-char) (second selection) (first selection))))
          ((and selection (member command '(:delete-char :delete-backward-char)))
           (field-model-insert model ""))
          ((and (null selection) (member command '(:kill-region :copy-region)))
           nil)
          ((eq command :backward-kill-line)
           (let* ((kind (shiftf (edit-model-kind model) nil))
                  (point (edit-model-point model))
                  (start (edit-model-line-start model point)))
             (when (< start point)
               (edit-model-kill model start point kind))))
          (t
           (when (and selection (eq command :yank) (not (eq selecting :mark)))
             (field-model-insert model ""))
           (when (and shift-p (null selecting))
             (setf (edit-model-mark model) (edit-model-point model)
                   (field-model-selecting model) :extended))
           (edit-model-command model command)))
    (setf (field-model-selecting model)
          (cond ((string/= before (edit-model-text model)) nil)
                ((eq command :set-mark) :mark)
                ((eq command :select-all) :extended)
                ((eq command :copy-region) nil)
                ((or shift-p (eq selecting :mark)) (field-model-selecting model))
                (t nil)))))

;;; Keys.

(defun keystroke-code (keystroke)
  "The key code and the modifiers of the SDL backend for KEYSTROKE."
  (destructuring-bind (key . names) keystroke
    (values (if (characterp key)
                (char-code key)
                (cdr (assoc key *gadget-key-codes*)))
            (loop for name in names
                  sum (ecase name (:shift 1) (:control 64) (:meta 256))))))

(defun type-keystroke (entry keystroke &rest options)
  (multiple-value-bind (code modifiers) (keystroke-code keystroke)
    (apply #'clim3-framebuffer:handle-key-press entry code modifiers options)))

(defun command-keystrokes (command)
  "The keystrokes that the standard table binds to COMMAND, in a fixed order."
  (sort (loop for keystroke being the hash-keys
                of (clim3-edit::commands clim3-edit:*standard-edit-table*)
                  using (hash-value name)
              when (eq name (edit-command-name command))
                collect keystroke)
        #'string< :key #'prin1-to-string))

;;; The pictures. This paints what the field must look like, from the model.

(defclass field-reference (clim3:standard-zone clim3-ext:atomic-mixin)
  ((painter :initarg :painter :reader field-reference-painter))
  (:default-initargs :hsprawl (clim3-sprawl:sprawl 0 0 nil)
                     :vsprawl (clim3-sprawl:sprawl 0 0 nil)))

(defmethod clim3-ext:paint ((zone field-reference))
  (funcall (field-reference-painter zone)))

(defun zone-image (entry zone)
  "The pixels of the part of the window of ENTRY where ZONE is."
  (destructuring-bind (left top width height) (rectangle-in-root zone)
    (let ((pixels (clim3-framebuffer:pixel-array entry))
          (image (make-array (list height width) :element-type '(unsigned-byte 32))))
      (dotimes (row height image)
        (dotimes (column width)
          (setf (aref image row column) (aref pixels (+ top row) (+ left column))))))))

(defun painted-image (width height painter)
  (with-window (entry (make-instance 'field-reference :painter painter) width height)
    (copy-pixels entry)))

(defparameter *text-style* (clim3:make-text-style nil nil nil))

(defun text-line-painter (string selection caret offset width height
                          &key underlined wrong end-selected-p limit
                            (color (clim3:make-color 0 0 0)))
  (lambda ()
    (let ((positions (clim3:text-positions clim3:*port* *text-style* string))
          (theme clim3-gadgets:*theme*))
      (flet ((x (column)
               (let ((x (- (+ 2 (aref positions column)) offset)))
                 (if limit (min x limit) x)))
             (area (left top width height ink)
               (clim3:with-area (left top width height) (clim3:paint-rectangle ink))))
        (area 0 0 width height (clim3-gadgets:field-color theme))
        (when selection
          (let ((left (x (first selection)))
                (right (x (second selection))))
            (area left 0
                  (- (if end-selected-p (max width right) right) left) height
                  (clim3:make-pixel (clim3-gadgets:selection-color theme) 0.6))))
        (clim3:with-position ((- 2 offset) 1)
          (clim3:paint-text string *text-style* color))
        (when underlined
          (area (x (first underlined)) (- height 2)
                (- (x (second underlined)) (x (first underlined))) 1 color))
        (when wrong
          (area (x (first wrong)) (- height 2)
                (max 6 (- (x (second wrong)) (x (first wrong)))) 2
                (clim3-gadgets:error-color theme)))
        (when caret
          (area (x caret) 0 2 height color))))))

(defun check-caret-visible (line string column)
  "Check the scroll position of LINE, which displays STRING with the caret at
COLUMN, and return it."
  (let* ((positions (clim3:text-positions (clim3-ext:client line) *text-style* string))
         (width (clim3:width line))
         (offset (clim3-gadgets::offset line))
         (left (- (+ 2 (aref positions column)) offset))
         (extent (+ 6 (aref positions (length string)))))
    (when (>= width 6)
      (holds (<= 2 left (- width 4)) "The caret is at ~D of ~D." left width))
    ;; There is no more space than necessary.
    (holds (or (zerop offset) (<= width (- extent offset)))
           "The offset is ~D, with ~D of ~D." offset extent width)
    offset))

;;; Using a field.

(defparameter *field-characters* "aB. ")

(define-generator gen-field-text () #'stringp
  (map (lambda (indices)
         (map 'string (lambda (index) (char *field-characters* index)) indices))
       (list (gen-integer-in 0 (1- (length *field-characters*))) :max-length 30)))

(defun field-operation-p (operation)
  (and (consp operation)
       (member (first operation)
               '(:type :command :copy :cut :paste :click :drag :set :compose
                 :resize :return :activate-nothing :blur))
       t))

(define-generator gen-field-operation () #'field-operation-p
  (frequency (8 (tuple :type (gen-integer-in 0 3) (gen-member :key :text :both)))
             (6 (tuple :command (apply #'gen-member *field-commands*)
                       (gen-boolean) (gen-natural)))
             (6 (tuple :command (apply #'gen-member *field-motions*)
                       (gen-boolean) (gen-natural)))
             (1 (tuple :copy))
             (1 (tuple :cut))
             (2 (tuple :paste (gen-edit-text)))
             (2 (tuple :click (gen-integer-in 0 200) (gen-integer-in 1 3) (gen-boolean)))
             (2 (tuple :drag (gen-integer-in 0 200) (gen-integer-in -50 250)
                       (gen-integer-in 1 3)))
             (1 (tuple :set (gen-field-text)))
             (2 (tuple :compose (gen-field-text) (gen-integer-in 0 5) (gen-boolean)))
             (1 (tuple :resize (gen-integer-in 20 260)))
             (1 (tuple :return))
             (1 (tuple :blur))))

(defun nearest-column (positions x)
  "The index of the element of POSITIONS closest to X, the first one of several."
  (loop with best = 0
        for index from 0 below (length positions)
        do (when (< (abs (- (aref positions index) x))
                    (abs (- (aref positions best) x)))
             (setf best index))
        finally (return best)))

(defun word-around (text index)
  "The start and the end of the word at INDEX, as a list."
  (if (string= text "")
      (list 0 0)
      (let* ((index (min index (1- (length text))))
             (kind (character-kind (char text index))))
        (if (eq kind :other)
            (list index (1+ index))
            (flet ((differs-p (char) (not (eq kind (character-kind char)))))
              (list (let ((before (position-if #'differs-p text :end index :from-end t)))
                      (if before (1+ before) 0))
                    (or (position-if #'differs-p text :start index) (length text))))))))

(defun character-kind (char)
  (cond ((alphanumericp char) :word)
        ((char= char #\Space) :space)
        (t :other)))

(defun field-unit (text positions x clicks)
  "What CLICKS clicks at X select, as a list of two indices."
  (case clicks
    (1 (let ((index (nearest-column positions x))) (list index index)))
    (2 (word-around text (max 0 (1- (or (position-if (lambda (position) (> position x))
                                                     positions)
                                        (length positions))))))
    (t (list 0 (length text)))))

(defun field-model-select (model anchor unit)
  (setf (edit-model-kind model) nil
        (field-model-selecting model) :extended)
  (if (< (first unit) (first anchor))
      (setf (edit-model-mark model) (second anchor)
            (edit-model-point model) (first unit))
      (setf (edit-model-mark model) (first anchor)
            (edit-model-point model) (max (second anchor) (second unit)))))

(defun shown-focus (entry)
  (clim3:focused-zone (clim3-framebuffer::zone entry)))

(defproperty fields.match-the-model
    ((text (gen-field-text))
     (operations (list (gen-field-operation) :max-length 25)))
    (:suite :clim3.properties.fields :cost :stateful)
  (let* ((clim3-edit:*kill-ring* '())
         (changes '())
         (activations '())
         (field (clim3-gadgets:text-field
                 :value text
                 :on-change (lambda (field value)
                              (holds (string= value (clim3-gadgets:value field)))
                              (push value changes))
                 :on-activate (lambda (field value)
                                (declare (ignore field))
                                (push value activations))))
         (line (clim3-gadgets::field-line field))
         (model (make-field-model :text text :point (length text)))
         (composition nil))
    (holds (string= text (clim3-gadgets:value field)))
    (with-window (entry field 120 28)
      (clim3:focus field)
      (clim3-framebuffer:update-entry entry)
      (dolist (operation operations)
        (setf changes '()
              activations '())
        (let* ((before (edit-model-text model))
               (client-p nil)
               (offset (clim3-gadgets::offset line))
               (positions (clim3:text-positions (clim3-ext:client line)
                                                *text-style* before)))
          (classify (first operation))
          (flet ((x (hpos)
                   ;; From the window to the text.
                   (- (+ hpos offset) (zone-origin line) 2))
                 (point-at (hpos)
                   (clim3-framebuffer:handle-pointer-position entry hpos 10))
                 (end-composition ()
                   (when composition
                     (clim3-framebuffer:handle-composition entry "" nil)
                     (setf composition nil)
                     (clim3-framebuffer:update-entry entry)
                     (setf offset (clim3-gadgets::offset line)))))
            ;; An input method ends the composition before anything else happens.
            (unless (eq (first operation) :compose)
              (end-composition))
            (destructuring-bind (kind &optional a b c) operation
              (ecase kind
                (:type
                 (let* ((char (char *field-characters* a))
                        (code (char-code char))
                        (kind (edit-model-kind model)))
                   (ecase b
                     (:key (clim3-framebuffer:handle-key-press entry code 0))
                     (:text (clim3-framebuffer:handle-text-input entry (string char)))
                     (:both (clim3-framebuffer:handle-key-press
                             entry code 0 :text-follows-p t)
                      (clim3-framebuffer:handle-text-input entry (string char))))
                   (field-model-insert-at-caret model (string char))
                   (setf (edit-model-kind model) (if (eq kind :kill) nil kind))))
                (:command
                 (let* ((keystrokes (command-keystrokes a))
                        (keystroke (nth (mod c (length keystrokes)) keystrokes))
                        ;; A character has already been chosen by the shift key.
                        (shift-p (and b (keywordp (first keystroke)))))
                   (type-keystroke entry (if shift-p
                                             (append keystroke '(:shift))
                                             keystroke))
                   (field-model-command model a shift-p)))
                (:copy
                 (type-keystroke entry '(#\c :control))
                 (when (field-model-selection model)
                   (holds (string= (clim3:clipboard-text (clim3-ext:client field))
                                   (field-model-selected-text model)))))
                (:cut
                 (let ((selected (field-model-selected-text model)))
                   (type-keystroke entry '(#\x :control))
                   (when selected
                     (holds (string= (clim3:clipboard-text (clim3-ext:client field))
                                     selected))
                     (field-model-insert model ""))))
                (:paste
                 (setf (clim3:clipboard (clim3-ext:client field)) a)
                 (type-keystroke entry '(#\v :control))
                 (unless (string= (one-line-text a) "")
                   (field-model-insert-at-caret model (one-line-text a))))
                (:click
                 (setf a (mod a (clim3:width field)))
                 (point-at a)
                 (clim3-framebuffer:handle-button-press entry 1 (if c 1 0)
                                                        :click-count b)
                 (let ((selection (field-model-selection model))
                       (point (edit-model-point model))
                       (mark (edit-model-mark model)))
                   (if c
                       (let ((start (if selection mark point)))
                         (field-model-select model (list start start)
                                             (field-unit before positions (x a) 1)))
                       (let ((unit (field-unit before positions (x a) b)))
                         (field-model-select model unit unit))))
                 (clim3-framebuffer:handle-button-release entry 1 0))
                (:drag
                 (setf a (mod a (clim3:width field)))
                 (point-at a)
                 (clim3-framebuffer:handle-button-press entry 1 0 :click-count c)
                 (point-at b)
                 (let ((anchor (field-unit before positions (x a) c)))
                   (field-model-select model anchor anchor)
                   (when (/= a b)
                     (field-model-select model anchor
                                         (field-unit before positions (x b) c))))
                 (clim3-framebuffer:handle-button-release entry 1 0))
                (:set
                 (setf client-p t)
                 (setf (clim3-gadgets:value field) a)
                 (unless (string= a before)
                   (setf (edit-model-text model) a
                         (edit-model-kind model) nil
                         (field-model-selecting model) nil
                         (edit-model-mark model) nil
                         (edit-model-point model)
                         (if (= (edit-model-point model) (length before))
                             (length a)
                             (min (edit-model-point model) (length a))))))
                (:compose
                 (clim3-framebuffer:handle-composition entry a (if c b nil))
                 (when (and (field-model-selection model) (string/= a ""))
                   (field-model-insert-at-caret model ""))
                 (setf composition (if (string= a "")
                                       nil
                                       (cons a (if c (min b (length a)) nil)))))
                (:resize (set-test-entry-size entry a 28))
                (:return
                 (type-keystroke entry '(#\Return))
                 (holds (equal activations (list before)))
                 (setf activations '()
                       (edit-model-kind model) nil))
                (:blur
                 (setf (clim3:focused-zone (clim3-framebuffer::zone entry)) nil)
                 (clim3-framebuffer:update-entry entry)
                 (holds (zerop (clim3-gadgets::offset line)))
                 (clim3:focus field)
                 (setf (edit-model-kind model) nil)))))
          (clim3-framebuffer:update-entry entry)
          (let ((after (edit-model-text model)))
            (holds (string= after (clim3-gadgets:value field)) "After ~S." operation)
            (holds (= (edit-model-point model)
                      (cdr (clim3-gadgets::caret-position field)))
                   "After ~S." operation)
            (holds (equal (field-model-selected-text model)
                          (clim3-gadgets:selected-text field))
                   "After ~S." operation)
            (holds (equal clim3-edit:*kill-ring* (edit-model-kills model))
                   "After ~S." operation)
            (holds (null activations))
            (if (or client-p (string= before after))
                (holds (null changes) "After ~S." operation)
                (holds (equal changes (list after)) "After ~S." operation))
            (let* ((point (edit-model-point model))
                   (string (concatenate 'string (subseq after 0 point) (car composition)
                                        (subseq after point)))
                   (length (length (car composition)))
                   (caret (+ point (or (cdr composition) length)))
                   (offset (check-caret-visible line string caret)))
              (let ((difference
                      (first-difference
                       (zone-image entry line)
                       (painted-image
                        (clim3:width line) (clim3:height line)
                        (text-line-painter
                         string (field-model-selection model)
                         (if (and composition (null (cdr composition))) nil caret)
                         offset (clim3:width line) (clim3:height line)
                         :underlined (and composition (list point (+ point length))))))))
                (holds (null difference) "After ~S." operation)))))))))

;;; What never changes, and what must not be told.

(defun string-count (string list)
  (count string list :test #'equal))

(defproperty fields.do-not-change-when-they-must-not
    ((text (gen-field-text))
     (reason (gen-member :read-only :disabled))
     (operations (list (gen-field-operation) :max-length 20)))
    (:suite :clim3.properties.fields :cost :stateful)
  (let* ((clim3-edit:*kill-ring* '("killed"))
         (field (clim3-gadgets:text-field
                 :value text
                 :editable-p (not (eq reason :read-only))
                 :enabled-p (not (eq reason :disabled))
                 :on-change (lambda (field value)
                              (declare (ignore field))
                              (error "The value ~S was told." value)))))
    (with-window (entry field 120 28)
      (holds (eq (clim3:focus field) (eq reason :read-only)))
      (dolist (operation operations)
        (destructuring-bind (kind &optional a b c) operation
          (case kind
            (:type (clim3-framebuffer:handle-key-press entry (+ 97 a) 0)
             (clim3-framebuffer:handle-text-input entry "x"))
            (:command (type-keystroke
                       entry (elt (command-keystrokes a)
                                  (mod c (length (command-keystrokes a))))))
            (:cut (type-keystroke entry '(#\x :control)))
            (:paste (setf (clim3:clipboard (clim3-ext:client field)) a)
             (type-keystroke entry '(#\v :control)))
            (:compose (clim3-framebuffer:handle-composition entry a b))
            (:drag (clim3-framebuffer:handle-pointer-position entry a 10)
             (clim3-framebuffer:handle-button-press entry 1 0 :click-count c)
             (clim3-framebuffer:handle-pointer-position entry b 10)
             (clim3-framebuffer:handle-button-release entry 1 0))
            (:set (type-keystroke entry '(#\z :control)))))
        (clim3-framebuffer:update-entry entry)
        (holds (string= text (clim3-gadgets:value field)) "After ~S." operation)
        (holds (null (clim3-gadgets::composition field)))
        (when (eq reason :disabled)
          (holds (null (clim3-gadgets:selected-text field)))
          (holds (null (shown-focus entry))))))))

(defproperty fields.keep-a-hidden-text-secret
    ((text (gen-field-text))
     (operations (list (gen-field-operation) :max-length 20)))
    (:suite :clim3.properties.fields :cost :stateful)
  (let* ((clim3-edit:*kill-ring* '("killed"))
         (field (clim3-gadgets:text-field :value text :hidden-p t))
         (other (clim3-gadgets:text-field :value "" :hidden-p t))
         (clipboard "copied"))
    (with-window (entry (clim3:vbox* field other) 120 56)
      (setf (clim3:clipboard (clim3-ext:client field)) clipboard)
      (clim3:focus field)
      (dolist (operation operations)
        (destructuring-bind (kind &optional a b c) operation
          (case kind
            (:type (clim3-framebuffer:handle-text-input
                    entry (string (char *field-characters* a))))
            (:command (type-keystroke
                       entry (append (elt (command-keystrokes a)
                                          (mod c (length (command-keystrokes a))))
                                     (if b '(:shift) '()))))
            (:cut (let ((before (clim3-gadgets:value field)))
                    (type-keystroke entry '(#\x :control))
                    (holds (string= before (clim3-gadgets:value field)))))
            (:copy (type-keystroke entry '(#\c :control)))
            (:click (clim3-framebuffer:handle-pointer-position entry a 10)
             (clim3-framebuffer:handle-button-press entry 1 0 :click-count b)
             (clim3-framebuffer:handle-button-release entry 1 0)
             ;; A double click does not tell where the words are.
             (when (and (> b 1) (< a 120))
               (holds (equal (clim3-gadgets:selected-text field)
                             (let ((value (clim3-gadgets:value field)))
                               (if (string= value "") nil value))))))))
        (clim3-framebuffer:update-entry entry)
        (holds (equal clim3-edit:*kill-ring* '("killed")) "After ~S." operation)
        (holds (equal (clim3:clipboard-text (clim3-ext:client field)) clipboard)
               "After ~S." operation))
      ;; Another text of the same length looks the same.
      (clim3:focus field)
      (type-gadget-key entry :escape)
      (type-keystroke entry '(:end))
      (clim3-framebuffer:update-entry entry)
      (let ((image (zone-image entry field)))
        (setf (clim3-gadgets:value other)
              (make-string (length (clim3-gadgets:value field)) :initial-element #\W))
        (clim3:focus other)
        (type-keystroke entry '(:end))
        (clim3-framebuffer:update-entry entry)
        (holds (null (first-difference image (zone-image entry other))))))))

;;; Undoing everything brings back the first value, and what the client corrects
;;; is undone together with what the user did.

(defproperty fields.undo-everything
    ((text (gen-field-text))
     (corrects-p (gen-boolean))
     (operations (list (gen-field-operation) :max-length 15)))
    (:suite :clim3.properties.fields :cost :stateful)
  (let* ((clim3-edit:*kill-ring* '())
         (text (if corrects-p (string-upcase text) text))
         (field (clim3-gadgets:text-field
                 :value text
                 :on-change (if corrects-p
                                (lambda (field value)
                                  (setf (clim3-gadgets:value field)
                                        (string-upcase value)))
                                nil)))
         (values (list text)))
    (with-window (entry field 120 28)
      (clim3:focus field)
      (dolist (operation operations)
        (destructuring-bind (kind &optional a b c) operation
          (declare (ignore b))
          (case kind
            (:type (clim3-framebuffer:handle-text-input
                    entry (string (char *field-characters* a))))
            (:command (type-keystroke entry (elt (command-keystrokes a)
                                                 (mod c (length (command-keystrokes a))))))
            (:paste (setf (clim3:clipboard (clim3-ext:client field)) a)
             (type-keystroke entry '(#\v :control)))
            (:set (setf (clim3-gadgets:value field)
                        (if corrects-p (string-upcase a) a)))))
        (push (clim3-gadgets:value field) values))
      (let ((last (clim3-gadgets:value field))
            (steps 0))
        ;; A step can replace a character by the same one.
        (loop for undo-steps = (clim3-edit::undo-steps (clim3-gadgets::buffer field))
              while undo-steps
              do (type-keystroke entry '(#\z :control))
                 (incf steps)
                 (holds (eq (rest undo-steps)
                            (clim3-edit::undo-steps (clim3-gadgets::buffer field))))
                 (holds (member (clim3-gadgets:value field) values :test #'string=)))
        (classify (if (plusp steps) :undone :nothing-to-undo))
        (holds (string= text (clim3-gadgets:value field)))
        (loop repeat steps do (type-keystroke entry '(#\z :control :shift)))
        (holds (string= last (clim3-gadgets:value field)))))))

;;; What is wrong stays marked while the text around it is modified.

(defproperty fields.show-what-is-wrong
    ((text (gen-field-text)) (start (gen-natural)) (size (gen-natural))
     (index (gen-natural)) (inserted (gen-field-text)))
    (:suite :clim3.properties.fields)
  (let* ((length (length text))
         (start (mod start (1+ length)))
         (end (+ start (mod size (1+ (- length start)))))
         (index (mod index (1+ length)))
         (field (clim3-gadgets:text-field :value text
                                          :wrong-range (cons start end)))
         (line (clim3-gadgets::field-line field)))
    (with-window (entry field 400 28)
      (flet ((check (text start end)
               (holds (equal (clim3-gadgets:wrong-range field)
                             (and start (cons start end))))
               (clim3-framebuffer:update-entry entry)
               (holds (null (first-difference
                             (zone-image entry line)
                             (painted-image
                              (clim3:width line) (clim3:height line)
                              (text-line-painter text nil nil 0 (clim3:width line)
                                                 (clim3:height line)
                                                 :wrong (and start (list start end)))))))))
        (check text start end)
        (clim3-edit:insert (clim3-gadgets::buffer field) (cons 0 index) inserted)
        (clim3-gadgets::sync-lines field)
        (let ((growth (length inserted)))
          (flet ((moved (position sticky-p)
                   (if (or (> position index) (and sticky-p (= position index)))
                       (+ position growth)
                       position)))
            (let ((start (moved start t))
                  (end (moved end nil)))
              (check (clim3-gadgets:value field) (min start end) end))))
        (setf (clim3-gadgets:wrong-range field) nil)
        (check (clim3-gadgets:value field) nil nil)))))

;;; Time. The test sets the clock.

(defun call-with-clock (port function)
  "Call FUNCTION with a function that lets a number of seconds pass."
  (let ((queue (clim3-ext:event-queue port))
        (now 0))
    (setf (clim3-port:mailbox-clock queue) (lambda () now))
    (funcall function
             (lambda (seconds)
               (incf now seconds)
               (clim3:process-events port)))))

(defun timer-count (port)
  (length (clim3-port:mailbox-timers (clim3-ext:event-queue port))))

(defproperty fields.scroll-while-the-pointer-is-outside
    ((size (gen-integer-in 0 40))
     (press (gen-integer-in 4 55))
     (distance (gen-integer-in 0 60))
     (left-p (gen-boolean))
     (steps (gen-integer-in 0 60)))
    (:suite :clim3.properties.fields)
  (let* ((text (map-into (make-string size) (lambda () (char "ab c" (random 4)))))
         (field (clim3-gadgets:text-field :value text)))
    (with-window (entry field 60 28)
      (let ((port (clim3-ext:client field)))
        (clim3:focus field)
        (type-keystroke entry '(:end))
        (clim3-framebuffer:update-entry entry)
        (call-with-clock
         port
         (lambda (pass)
           (flet ((caret () (cdr (clim3-gadgets::caret-position field))))
             (clim3-framebuffer:handle-pointer-position entry press 10)
             (clim3-framebuffer:handle-button-press entry 1 0)
             (let ((start (caret)))
               (clim3-framebuffer:handle-pointer-position
                entry (if left-p (- -1 distance) (+ 60 distance)) 10)
               (clim3-framebuffer:update-entry entry)
               (holds (= 1 (timer-count port)))
               (loop repeat steps
                     for before = (caret)
                     do (funcall pass 1/20)
                        (holds (if left-p
                                   (or (< (caret) before) (= 0 (caret) before))
                                   (or (> (caret) before) (= size (caret) before))))
                        (check-caret-visible (clim3-gadgets::field-line field)
                                             text (caret)))
               (when (>= steps size)
                 (classify :reached-the-end)
                 (holds (= (caret) (if left-p 0 size))))
               (holds (equal (or (clim3-gadgets:selected-text field) "")
                             (subseq text (min start (caret)) (max start (caret)))))
               (clim3-framebuffer:handle-button-release entry 1 0)
               (holds (zerop (timer-count port)))
               (let ((caret (caret)))
                 (funcall pass 1)
                 (holds (= caret (caret))))))))))))

(defun blink-operation-p (operation)
  (and (consp operation)
       (member (first operation) '(:focus :keyboard :enable :type :click :pass))
       t))

(define-generator gen-blink-operation () #'blink-operation-p
  (frequency (2 (tuple :focus (gen-boolean)))
             (2 (tuple :keyboard (gen-boolean)))
             (1 (tuple :enable (gen-boolean)))
             (2 (tuple :type))
             (1 (tuple :click))
             (6 (tuple :pass (gen-integer-in 1 70)))))

(defproperty fields.the-caret-blinks-when-typing-is-possible
    ((operations (list (gen-blink-operation) :max-length 25)))
    (:suite :clim3.properties.fields :cost :stateful)
  (let* ((field (clim3-gadgets:text-field))
         (line (clim3-gadgets::field-line field))
         (focus-p nil) (keyboard-p nil) (enabled-p t)
         (visible-p t) (deadline nil) (now 0))
    (with-window (entry field 60 28)
      (let ((port (clim3-ext:client field)))
        (call-with-clock
         port
         (lambda (pass)
           (dolist (operation operations)
             (flet ((restart ()
                      (setf visible-p t
                            deadline (if (and focus-p keyboard-p enabled-p)
                                         (+ now 53/100)
                                         nil))))
               (destructuring-bind (kind &optional a) operation
                 (ecase kind
                   (:focus
                    (setf (clim3:focused-zone (clim3-framebuffer::zone entry))
                          (if a field nil))
                    (unless (or (eq a focus-p) (and a (not enabled-p)))
                      (setf focus-p a)
                      (restart)))
                   (:keyboard
                    (if a
                        (clim3-framebuffer:handle-focus-in entry)
                        (clim3-framebuffer:handle-focus-out entry))
                    (setf keyboard-p a)
                    (when focus-p (restart)))
                   (:enable (setf (clim3-gadgets:enabled-p field) a
                                  enabled-p a)
                    (restart))
                   (:type (clim3-framebuffer:handle-text-input entry "a")
                    (when (and focus-p enabled-p) (restart)))
                   (:click
                    (clim3-framebuffer:handle-pointer-position entry 10 10)
                    (clim3-framebuffer:handle-button-press entry 1 0)
                    (clim3-framebuffer:handle-button-release entry 1 0)
                    (when enabled-p
                      (setf focus-p t)
                      (restart)))
                   (:pass
                    (incf now (/ a 100))
                    (funcall pass (/ a 100))
                    (when (and deadline (>= now deadline))
                      (classify :blinked)
                      (setf visible-p (not visible-p)
                            deadline (+ now 53/100)))))))
             (clim3-framebuffer:update-entry entry)
             ;; A window without a caret that blinks is never woken up.
             (holds (= (timer-count port) (if deadline 1 0)) "After ~S." operation)
             (holds (eq (and focus-p enabled-p visible-p)
                        (not (null (clim3-gadgets::look-caret
                                    (clim3-gadgets::line-look field line)))))
                    "After ~S." operation))))
        (setf (clim3:focused-zone (clim3-framebuffer::zone entry)) nil)
        (holds (zerop (timer-count port)))))))

;;; What the port is told, and what happens to text that nobody wants.

(defvar *noted-keys*)

(defclass noting-key-handler (clim3:key-handler) ())

(defmethod clim3:handle-key-press ((handler noting-key-handler) code modifiers)
  (declare (ignore modifiers))
  (push code *noted-keys*))

(defmethod clim3:handle-key-release ((handler noting-key-handler) code modifiers)
  (declare (ignore code modifiers))
  nil)

(defproperty focus.the-port-knows-who-wants-text
    ((kinds (list (gen-member :field :hidden :read-only :disabled :toggle)
                  :min-length 1 :max-length 4))
     (operations (list (tuple (gen-natural) (gen-field-text)))))
    (:suite :clim3.properties.focus)
  (let ((*noted-keys* '()))
    (flet ((make (kind)
             (ecase kind
               (:field (clim3-gadgets:text-field))
               (:hidden (clim3-gadgets:text-field :hidden-p t))
               (:read-only (clim3-gadgets:text-field :editable-p nil))
               (:disabled (clim3-gadgets:text-field :enabled-p nil))
               (:toggle (clim3-gadgets:toggle "a")))))
      (when kinds
        (let ((gadgets (mapcar #'make kinds)))
          (with-window (entry (clim3:vbox (mapcar #'clim3:vsnug gadgets)) 100 200)
            (let ((clim3:*key-handler* (make-instance 'noting-key-handler)))
              (loop for (index text) in operations
                    for position = (mod index (length gadgets))
                    for gadget = (nth position gadgets)
                    for kind = (nth position kinds)
                    for wanted = (case kind (:field t) (:hidden :hidden) (t nil))
                    do (clim3:focus gadget)
                       (clim3-framebuffer:update-entry entry)
                       (unless (eq kind :disabled)
                         (destructuring-bind (&optional shown-kind area)
                             (first (test-port-text-inputs (clim3-ext:client gadget)))
                           (holds (eq shown-kind wanted))
                           (when wanted
                             (destructuring-bind (left top width height)
                                 (rectangle-in-root gadget)
                               (destructuring-bind (hpos vpos caret-width caret-height)
                                   area
                                 (holds (<= left hpos (+ hpos caret-width)
                                            (+ left width)))
                                 (holds (<= top vpos (+ vpos caret-height)
                                            (+ top height)))))))
                         (setf *noted-keys* '())
                         (let ((before (clim3-gadgets:value gadget)))
                           (clim3-framebuffer:handle-text-input entry text)
                           (case kind
                             ((:field :hidden)
                              (holds (null *noted-keys*))
                              (holds (string= (clim3-gadgets:value gadget)
                                              (concatenate 'string before text))))
                             (t
                              ;; The space bar operates the toggle.
                              (let ((text (if (eq kind :toggle)
                                              (remove #\Space text)
                                              text)))
                                (holds (equal (reverse *noted-keys*)
                                              (map 'list #'char-code text))))))))))))))))

;;; Updates. The client gives a value with each one. What the user has done stays as
;;; long as that is a value that the client has given or been told.

(defun text-control-state (control)
  (list (clim3-gadgets:value control)
        (clim3-gadgets::caret-position control)
        (clim3-gadgets:selected-text control)
        (clim3-gadgets::composition control)
        (length (clim3-edit::undo-steps (clim3-gadgets::buffer control)))
        (if (typep control 'clim3-gadgets:text-editor)
            (list (clim3-ext:scroll-position (clim3-gadgets::view-zone control) :vertical)
                  (clim3-ext:scroll-position (clim3-gadgets::view-zone control)
                                             :horizontal))
            (clim3-gadgets::offset (clim3-gadgets::field-line control)))))

(defun update-field-operation-p (operation)
  (and (consp operation)
       (member (first operation)
               '(:type :command :compose :newline :wheel :update :undo))
       t))

(define-generator gen-update-field-operation () #'update-field-operation-p
  (frequency (6 (tuple :type (gen-integer-in 0 3)))
             (6 (tuple :command (apply #'gen-member *field-commands*) (gen-boolean)))
             (3 (tuple :newline))
             (2 (tuple :undo))
             (2 (tuple :compose (gen-field-text)))
             (2 (tuple :wheel (gen-integer-in -3 3)))
             (3 (tuple :update (gen-field-text)))))

(defproperty fields.keep-their-state-during-updates
    ((editor-p (gen-boolean))
     (client (gen-member :listens :corrects :deaf))
     (factor (gen-member 1 3/2 2 1/2))
     (operations (list (gen-update-field-operation) :max-length 25)))
    (:suite :clim3.properties.fields :cost :stateful)
  (let* ((clim3-edit:*kill-ring* '())
         (data "ab")
         (holder (clim3:wrap)))
    (flet ((make ()
             (let ((on-change (ecase client
                                (:listens (lambda (control value)
                                            (declare (ignore control))
                                            (setf data value)))
                                (:corrects (lambda (control value)
                                             (declare (ignore control))
                                             (setf data (string-upcase value))))
                                (:deaf nil))))
               (clim3:scaled factor
                             (clim3:keyed :text
                                          (if editor-p
                                              (clim3-gadgets:text-editor
                                               :value data :on-change on-change)
                                              (clim3-gadgets:text-field
                                               :value data :on-change on-change)))))))
      (with-window (entry holder 150 120)
        (clim3:update holder (make))
        (clim3-framebuffer:update-entry entry)
        (let ((control (first (zones-in 'clim3-gadgets:text-control holder))))
          (clim3:focus control)
          (clim3-framebuffer:update-entry entry)
          (dolist (operation operations)
            (let ((given-p nil))
              (destructuring-bind (kind &optional a b) operation
                (classify kind)
                (ecase kind
                  (:type (clim3-framebuffer:handle-text-input
                          entry (string (char *field-characters* a))))
                  (:command
                   (let ((keystroke (first (command-keystrokes a))))
                     (type-keystroke entry (if b (append keystroke '(:shift)) keystroke))))
                  (:newline (type-keystroke entry '(#\Return)))
                  (:undo (type-keystroke entry '(#\z :control)))
                  (:compose (clim3-framebuffer:handle-composition entry a 0))
                  (:wheel (clim3-framebuffer:handle-pointer-position entry 10 10)
                   (clim3-framebuffer:handle-scroll entry 0 a 0))
                  (:update
                   (setf given-p (string/= a data)
                         data a))))
              (clim3-framebuffer:update-entry entry)
              (let ((before (text-control-state control))
                    (steps (clim3-edit::undo-steps (clim3-gadgets::buffer control))))
                (clim3:update holder (make))
                (clim3-framebuffer:update-entry entry)
                (holds (eq control (first (zones-in 'clim3-gadgets:text-control holder))))
                (holds (eq control (shown-focus entry)))
                (cond (given-p
                       (holds (string= data (clim3-gadgets:value control))))
                      ((and (eq client :corrects)
                            (string/= data (first before)))
                       (classify :corrected)
                       (holds (string= data (clim3-gadgets:value control)))
                       ;; It belongs to what the user did last.
                       (unless (eq (first operation) :undo)
                         (holds (eq (first steps)
                                    (first (clim3-edit::undo-steps
                                            (clim3-gadgets::buffer control)))))))
                      (t
                       (holds (equal before (text-control-state control))
                              "After ~S." operation)))))))))))

(defproperty fields.work-inside-a-scaled-zone
    ((text (gen-field-text))
     (factor (gen-member 1 3/2 2 5/4 1/2))
     (editor-p (gen-boolean))
     (index (gen-natural)))
    (:suite :clim3.properties.fields)
  (let ((control (if editor-p
                     (clim3-gadgets:text-editor :value text :rows 2)
                     (clim3-gadgets:text-field :value text)))
        (index (mod index (1+ (length text)))))
    (with-window (entry (clim3:scaled factor control) 700 200)
      (let* ((zone (clim3-gadgets::find-line control 0))
             (positions (clim3-ext:with-scale-of (zone)
                          (line-positions (clim3-ext:client zone) text)))
             (origin (scaled-origin zone)))
        (flet ((pixel (start position)
                 (floor (+ start (* factor position)))))
          (clim3-framebuffer:handle-pointer-position
           entry (pixel (first origin) (+ 5/2 (aref positions index)))
           (pixel (second origin) 5))
          (clim3-framebuffer:handle-button-press entry 1 0)
          (clim3-framebuffer:handle-button-release entry 1 0)
          (clim3-framebuffer:update-entry entry)
          (let ((column (cdr (clim3-gadgets::caret-position control))))
            ;; At a small scale, a pixel is larger than some characters.
            (holds (<= (abs (- (aref positions column) (aref positions index)))
                       (ceiling 1 factor)))
            (destructuring-bind (left top width height)
                (second (first (test-port-text-inputs (clim3-ext:client control))))
              (let ((start (+ (first origin) (* factor (+ 2 (aref positions column))))))
                (holds (<= left start (+ start (* 2 factor)) (+ left width))))
              (holds (<= top (second origin)
                         (+ (second origin)
                            (* factor (clim3-ext:with-scale-of (zone)
                                        (clim3-gadgets::control-line-height control))))
                         (+ top height))))))))))

;;; At the scale of a display: the field equals a reference painting with the same
;;; scale, a click on a pixel goes to the nearest character, and the port is told the
;;; area in units of the root zone, which are the points of the window system.

(defun image-at-scale (scale width height make-zone function)
  "Call FUNCTION with the port, the entry and the zone of a window at SCALE."
  (let ((port (make-instance 'test-port :scale scale))
        (zone (funcall make-zone)))
    (clim3:connect zone port)
    (unwind-protect
         (let ((entry (clim3-framebuffer:find-zone-entry port zone)))
           (set-test-entry-size entry (size-in-pixels width scale)
                                (size-in-pixels height scale))
           (clim3-framebuffer:update-entry entry)
           (funcall function port entry zone)
           (copy-pixels entry))
      (clim3:disconnect zone port))))

(defproperty fields.are-right-on-a-display-with-a-scale
    ((text (gen-field-text)) (index (gen-natural)) (scale (gen-display-scale))
     (width (gen-integer-in 60 200)))
    (:suite :clim3.properties.fields)
  (let* ((index (mod index (1+ (length text))))
         (offset 0) (column 0) (height 0)
         (image
           (image-at-scale
            scale width 40
            (lambda () (clim3-gadgets:text-field :value text))
            (lambda (port entry field)
              (let* ((line (clim3-gadgets::field-line field))
                     (positions (clim3-ext:with-scale-of (line)
                                  (line-positions port text))))
                (setf height (clim3-ext:with-scale-of (field)
                               (clim3-gadgets::control-line-height field)))
                (clim3-framebuffer:handle-pointer-position
                 entry
                 (floor (* scale (min (- width 4) (+ 3 5/2 (aref positions index)))))
                 (floor (* scale 8)))
                (clim3-framebuffer:handle-button-press entry 1 0)
                (clim3-framebuffer:handle-button-release entry 1 0)
                (clim3-framebuffer:update-entry entry)
                (setf column (cdr (clim3-gadgets::caret-position field))
                      offset (clim3-gadgets::offset line))
                (when (<= (+ 3 5/2 (aref positions index)) (- width 4))
                  (holds (<= (abs (- (aref positions column) (aref positions index))) 1)))
                (holds (equal (second (first (test-port-text-inputs port)))
                              (list (- (+ 3 2 (aref positions column)) offset) 3
                                    2 height)))))))
         (reference
           (image-at-scale
            scale width 40
            (lambda ()
              (clim3:border
               3 (make-instance 'field-reference
                                :painter (lambda ()
                                           (funcall (text-line-painter
                                                     text nil column offset
                                                     (- width 6) 34))))))
            (lambda (port entry zone) (declare (ignore port entry zone))))))
    ;; The frame around the line is not compared.
    (let ((start (ceiling (* 3 scale)))
          (row-end (floor (* 37 scale)))
          (column-end (floor (* (- width 3) scale))))
      (loop for row from start below row-end
            do (loop for column from start below column-end
                     do (holds (= (aref image row column) (aref reference row column))
                               "At ~D, ~D." column row))))))

;;; Only the layer that was opened last gets text, and the port does not ask for
;;; text for anything that is behind a layer, also in another window.

(defun make-text-zone (kind)
  (ecase kind
    (:field (clim3-gadgets:text-field))
    (:editor (clim3-gadgets:text-editor))))

(defproperty fields.nothing-is-typed-behind-a-layer
    ((kinds (tuple (gen-member :field :editor) (gen-member :field :editor)))
     (layers (list (tuple (gen-boolean) (gen-boolean)) :max-length 3))
     (text (gen-field-text)))
    (:suite :clim3.properties.fields)
  (let* ((port (make-instance 'test-port))
         (zones (mapcar #'make-text-zone kinds))
         (roots (mapcar #'clim3:window zones))
         (clim3:*key-handler* (make-instance 'clim3:null-key-handler))
         (opened '()))
    (dolist (root roots)
      (clim3:connect root port)
      (set-test-entry-size (clim3-framebuffer:find-zone-entry port root) 200 200))
    (flet ((entry (root) (clim3-framebuffer:find-zone-entry port root))
           (contents (zone)
             (clim3-edit:buffer-string (clim3-gadgets::buffer zone))))
      (flet ((check ()
               (clim3-framebuffer:update-entries port)
               (let ((top (first opened)))
                 (loop for root in roots
                       for behind in zones
                       for target = (cond ((null top) behind)
                                          ((eq root (first top)) (third top))
                                          (t nil))
                       for all = (append zones (remove nil (mapcar #'third opened)))
                       for before = (mapcar #'contents all)
                       do (classify (list (if top :layer :none) (if target :typed :blocked)))
                          (holds (eq (not (null target))
                                     (not (null (first (clim3-framebuffer::text-input
                                                        (entry root)))))))
                          (clim3-framebuffer:handle-composition (entry root) "x" 1)
                          (dolist (zone all)
                            (unless (eq zone target)
                              (holds (null (clim3-gadgets::composition zone)))))
                          (clim3-framebuffer:handle-composition (entry root) "" 0)
                          (clim3-framebuffer:handle-text-input (entry root) text)
                          (loop for zone in all
                                for old in before
                                unless (eq zone target)
                                  do (holds (string= old (contents zone))))
                          (when (and target (plusp (length text)))
                            (holds (string/= (contents target)
                                             (nth (position target all) before))))))))
        (mapc #'clim3:focus zones)
        (check)
        (loop for (second-p field-p) in layers
              for root = (if second-p (second roots) (first roots))
              for zone = (if field-p (make-text-zone :field) nil)
              for layer = (make-instance 'clim3-ext:layer)
              do (clim3-ext:add-layer root layer)
                 (clim3-ext:float-zone layer (or zone (clim3:brick 9 9)) :anchor '(0 0 9 9))
                 (push (list root layer zone) opened)
                 (when zone
                   (clim3-framebuffer:update-entries port)
                   (clim3:focus zone))
                 (check))
        (loop until (null opened)
              do (destructuring-bind (root layer zone) (pop opened)
                   (declare (ignore zone))
                   (clim3-ext:remove-layer root layer))
                 (check))))
    (dolist (root roots)
      (clim3:disconnect root port))))

;;; A field without a key that changes places leaves what the user has done in the
;;; wrong place, or loses it, which is worth a warning. A field that nobody has used
;;; has nothing to lose.

(defproperty fields.only-a-used-field-needs-a-key
    ((editor-p (gen-boolean)) (wrong-p (gen-boolean))
     (used-p (gen-boolean)) (key-p (gen-boolean))
     (change (gen-member :insert :remove :brick :toggle)))
    (:suite :clim3.properties.fields)
  (let ((holder (clim3:wrap))
        (warnings '()))
    (with-window (entry holder 150 120)
      (labels ((make (value)
                 (let ((control (funcall (if editor-p
                                             #'clim3-gadgets:text-editor
                                             #'clim3-gadgets:text-field)
                                         :value value
                                         :wrong-range (if wrong-p (cons 0 1) nil))))
                   (if key-p (clim3:keyed value control) control)))
               (show (moved-p)
                 (handler-bind ((clim3:missing-key
                                  (lambda (warning)
                                    (push (princ-to-string warning) warnings)
                                    (muffle-warning warning))))
                   (clim3:update
                    holder
                    (clim3:vbox
                     (ecase change
                       (:insert (if moved-p
                                    (list (make "cd") (make "ab"))
                                    (list (make "ab"))))
                       (:remove (if moved-p
                                    (list (make "ab"))
                                    (list (make "cd") (make "ab"))))
                       ((:brick :toggle)
                        (let ((sibling (if (eq change :brick)
                                           (clim3:brick 9 9)
                                           (clim3-gadgets:toggle "a"))))
                          (if moved-p
                              (list sibling (make "ab"))
                              (list (make "ab") sibling))))))))
                 (clim3-framebuffer:update-entry entry))
               (controls ()
                 (zones-in 'clim3-gadgets:text-control holder)))
        (show nil)
        (let ((control (find "ab" (controls)
                             :key #'clim3-gadgets:value :test #'string=)))
          (when used-p
            (clim3:focus control)
            (clim3-framebuffer:handle-text-input entry "x")
            (setf (clim3:focused-zone holder) nil))
          (show t)
          (classify (list change (if warnings :warning :silence)))
          (holds (= (length warnings) (if (and used-p (not key-p)) 1 0)))
          (when warnings
            (holds (eq (not (null (member control (controls))))
                       (not (null (search "stays where it was" (first warnings))))))
            (holds (eq (null (member control (controls)))
                       (not (null (search "is lost" (first warnings))))))))))))

;;; Annotations are only shown. Whatever the user does, a field with annotations has the same
;;; text, caret and selection as one without, and it looks like a field that contains them.

(defun annotations-at (places text)
  "Annotations for TEXT. PLACES is a list of lists of a number and a string."
  (let ((known '()))
    (loop for (number string) in places
          for index = (mod number (1+ (length text)))
          do (unless (assoc index known)
               (push (list index string) known)))
    (sort known #'< :key #'first)))

(defun with-annotations-in-it (text annotations)
  "The text with the annotations in it, and a vector of the index in TEXT for each character
and for the end, and a vector of the column of the caret for each index of TEXT."
  (let ((chars '()) (indices '()) (columns '()))
    (loop for index from 0 to (length text)
          do (loop for char across (or (second (assoc index annotations)) "")
                   do (push char chars)
                      (push (list :annotation index) indices))
             (push (length chars) columns)
             (when (< index (length text))
               (push (char text index) chars)
               (push (list :text index) indices)))
    (values (coerce (reverse chars) 'string) (coerce (reverse indices) 'vector)
            (coerce (reverse columns) 'vector))))

(defun annotated-field-step-p (step)
  (and (consp step) (member (first step) '(:key :text :click))))

(define-generator gen-annotated-field-step () #'annotated-field-step-p
  (generator
   (frequency
    (4 (gen-member '(:key (:left)) '(:key (:right)) '(:key (:home)) '(:key (:end))
                   '(:key (:left :shift)) '(:key (:right :shift)) '(:key (#\Backspace))
                   '(:key (#\z :control)) '(:key (#\a :control))))
    (2 (gen-member '(:text "b") '(:text " ")))
    (2 (chain ((x (gen-integer-in 0 200))) (generator (gen-member (list :click x))))))))

(defproperty fields.annotations-are-only-shown
    ((text (gen-field-text))
     (places (list (tuple (gen-integer-in 0 20) (gen-member "(who) " "x" "" "(a b)"))
                   :max-length 3))
     (steps (list (gen-annotated-field-step) :max-length 8)))
    (:suite :clim3.properties.fields)
  (labels ((state (field)
             (list (clim3-gadgets:value field) (clim3-gadgets:caret-index field)
                   (clim3-gadgets:selection-range field)))
           (run (annotated-p clicks)
             "The states after each step, and the indices that the clicks have put the caret at."
             (let* ((field (clim3-gadgets:text-field :value text :columns 12))
                    (line (clim3-gadgets::field-line field))
                    (clim3-edit:*kill-ring* '())
                    (states '()) (indices '()))
               (with-window (entry (clim3:window field) 200 28)
                 (flet ((annotate ()
                          (when annotated-p
                            (setf (clim3-gadgets:annotations field)
                                  (annotations-at places (clim3-gadgets:value field))))
                          (clim3-framebuffer:update-entry entry)))
                   (annotate)
                   (clim3:focus field)
                   (annotate)
                   (dolist (step steps)
                     (destructuring-bind (kind argument) step
                       (ecase kind
                         (:key (type-keystroke entry argument))
                         (:text (clim3-framebuffer:handle-text-input entry argument))
                         (:click
                          (if annotated-p
                              (push (click-at field line argument) indices)
                              (move-to field (pop clicks))))))
                     (annotate)
                     (push (state field) states)
                     (when annotated-p
                       (multiple-value-bind (string indices columns)
                           (with-annotations-in-it (clim3-gadgets:value field)
                             (clim3-gadgets:annotations field))
                         (declare (ignore indices))
                         (unless (string= "" (clim3-gadgets:value field))
                           (check-caret-visible
                            line string
                            (aref columns (clim3-gadgets:caret-index field)))))))))
               (values (reverse states) (reverse indices))))
           (move-to (field index)
             (clim3-gadgets::operate
              field (lambda ()
                      (clim3-gadgets::put-caret field (cons 0 index))
                      (setf (clim3-gadgets::selection-kind field) nil))))
           (click-at (field line x)
             "Put the caret where a press at X would, and check that place."
             (multiple-value-bind (string indices)
                 (with-annotations-in-it (clim3-gadgets:value field)
                   (clim3-gadgets:annotations field))
               (let* ((index (cdr (clim3-gadgets::position-at field x 5)))
                      (positions (clim3:text-positions (clim3-ext:client line)
                                                       *text-style* string))
                      (column (position-if (lambda (position)
                                             (> position (- (+ x (clim3-gadgets::offset line))
                                                            2)))
                                           positions :start 1)))
                 (unless (or (null column)
                             (string= "" (clim3-gadgets:value field)))
                   (destructuring-bind (kind place) (aref indices (1- column))
                     (classify kind)
                     (holds (if (eq kind :annotation)
                                (= index place)
                                (<= place index (1+ place))))))
                 (move-to field index)
                 index))))
    (multiple-value-bind (states clicks) (run t '())
      (holds (equal states (run nil clicks))))))

(defproperty fields.annotations-look-like-text
    ((text (gen-field-text))
     (places (list (tuple (gen-integer-in 0 20) (gen-member "(who) " "x" "" "(a b)"))
                   :max-length 3))
     (start (gen-natural)) (size (gen-natural)))
    (:suite :clim3.properties.fields)
  (unless (string= text "")
    (let* ((theme clim3-gadgets:*theme*)
           (color (clim3-gadgets:prompt-color theme))
           (start (mod start (1+ (length text))))
           (end (+ start (mod size (1+ (- (length text) start)))))
           (annotations (annotations-at places text))
           (field (clim3-gadgets:text-field :value text :wrong-range (cons start end)))
           (line (clim3-gadgets::field-line field)))
      (setf (clim3-gadgets:annotations field) annotations)
      (unwind-protect
           (progn
             (setf (clim3-gadgets:prompt-color theme) (clim3:make-color 0 0 0))
             (with-window (entry field 400 28)
               (multiple-value-bind (string indices columns)
                   (with-annotations-in-it text annotations)
                 (declare (ignore indices))
                 (holds (null (first-difference
                               (zone-image entry line)
                               (painted-image
                                (clim3:width line) (clim3:height line)
                                (text-line-painter
                                 string nil nil 0 (clim3:width line) (clim3:height line)
                                 :wrong
                                 (list (aref columns start)
                                       (if (= start end)
                                           (aref columns end)
                                           (- (aref columns end)
                                              (length (second (assoc end annotations))))))))))))))
        (setf (clim3-gadgets:prompt-color theme) color)))))

(5am:test (fields.wrong-annotations-are-errors :suite :clim3.properties.fields)
  (let ((field (clim3-gadgets:text-field :value "abc")))
    (dolist (annotations '(((4 "x")) ((-1 "x")) ((2 "x") (1 "y")) ((1 "x") (1 "y")) ((1 :x))))
      (5am:signals error (setf (clim3-gadgets:annotations field) annotations))
      (5am:is (null (clim3-gadgets:annotations field))))))

;;; The caret of an empty field stands before the prompt.
(defproperty fields.the-caret-is-not-on-the-prompt
    ((editor-p (gen-boolean))
     (prompt (gen-member "Mine" "Bread" "Name" "Lines")))
    (:suite :clim3.properties.fields)
  (let ((field (if editor-p
                   (clim3-gadgets:text-editor :prompt prompt)
                   (clim3-gadgets:text-field :prompt prompt))))
    (with-window (entry (clim3:vbox* field (clim3:brick 5 5)) 120 60)
      (multiple-value-bind (hpos vpos width height) (clim3:text-cursor-area field)
        (let ((pixels (clim3-framebuffer:pixel-array entry)))
          (flet ((ink-p (columns)
                   (loop for x in columns
                           thereis (loop for y from (+ vpos 2) below (+ vpos height -2)
                                           thereis (/= (aref pixels y x)
                                                       (aref pixels y 100))))))
            (holds (not (ink-p (loop for i below width collect (+ hpos i)))))
            (holds (ink-p (loop for i below 8 collect (+ hpos width i))))))))))

;;; What has the focus can be out of view, for example because the user has scrolled away.
;;; A key that it accepts shows it, and any other key leaves the view alone.

(defun shown-area-p (zone hpos vpos width height root)
  "Whether an area of ZONE is in the window with the root zone ROOT."
  (multiple-value-bind (window zone-hpos zone-vpos scale) (clim3-ext:root-zone zone)
    (declare (ignore window))
    (and (<= 0 (+ zone-hpos (* scale hpos)))
         (<= (+ zone-hpos (* scale (+ hpos width))) (clim3:width root))
         (<= 0 (+ zone-vpos (* scale vpos)))
         (<= (+ zone-vpos (* scale (+ vpos height))) (clim3:height root)))))

(defun caret-shown-p (zone root)
  (clim3-ext:with-scale-of (zone)
    (multiple-value-bind (hpos vpos width height) (clim3:text-cursor-area zone)
      (shown-area-p zone hpos vpos width height root))))

(defproperty fields.a-key-shows-what-it-is-for
    ((kind (gen-member :field :editor :slider :radio-box))
     (factor (gen-member 1 2))
     (above (gen-integer-in 0 300))
     (below (gen-integer-in 0 300))
     (steps (list (tuple (gen-integer-in 0 900) (gen-member :text #\a :end :f1 :release))
                  :min-length 1 :max-length 5)))
    (:suite :clim3.properties.fields)
  (let* ((zone (ecase kind
                 (:field (clim3-gadgets:text-field :value "abc"))
                 (:editor (clim3-gadgets:text-editor
                           :value (format nil "~{~A~^~%~}" (loop for i below 30 collect i))))
                 (:slider (clim3-gadgets:slider :max 10 :step 1))
                 (:radio-box (clim3-gadgets:radio-box (loop for i below 20 collect i)
                                                      :value 7))))
         (scroll (clim3:vscroll
                  (clim3:scaled factor
                                (clim3:vbox* (clim3:vbrick above) (clim3:vsnug zone)
                                             (clim3:vbrick below))))))
    (with-window (entry scroll 400 90)
      (clim3-ext:focus-in-place zone)
      (loop for (position key) in steps
            do (clim3:scroll-to scroll nil position)
               (clim3-framebuffer:update-entry entry)
               (let ((before (clim3-ext:scroll-position scroll :vertical))
                     (accepted-p
                       (and (not (member key '(:f1 :release)))
                            (or (member kind '(:field :editor))
                                (and (eq kind :slider) (eq key :end)))))
                     (shown-before-p (caret-shown-p zone scroll)))
                 (ecase key
                   (:text (clim3-framebuffer:handle-text-input entry "x"))
                   (#\a (clim3-framebuffer:handle-key-press entry 97 0))
                   (:end (type-gadget-key entry :end))
                   (:f1 (clim3-framebuffer:handle-key-press
                         entry (logior (ash 1 30) #x3a) 0))
                   (:release (clim3-framebuffer:handle-key-release entry 97 0)))
                 (clim3-framebuffer:update-entry entry)
                 (classify (cond ((not accepted-p) :not-accepted)
                                 (shown-before-p :in-view)
                                 (t :out-of-view)))
                 (cond (accepted-p
                        (holds (caret-shown-p zone scroll))
                        (when (and shown-before-p (member kind '(:field :slider)))
                          (holds (= before
                                    (clim3-ext:scroll-position scroll :vertical)))))
                       ((not (eq kind :radio-box))
                        (holds (= before
                                  (clim3-ext:scroll-position scroll :vertical))))))))))

;;; The keys of a choice move its mark, which can be anywhere in a long one.
(5am:test (choices.a-key-shows-the-item-with-the-mark :suite :clim3.properties.choices)
  (let* ((choice (clim3-gadgets:radio-box (loop for i below 40 collect i) :value 30))
         (scroll (clim3:vscroll choice)))
    (with-window (entry scroll 100 80)
      (clim3-ext:focus-in-place choice)
      (5am:is (= 0 (clim3-ext:scroll-position scroll :vertical)))
      (type-gadget-key entry :down)
      (clim3-framebuffer:update-entry entry)
      (5am:is-true (rectangle-visible-p
                    (aref (clim3-gadgets::item-zones choice)
                          (clim3-gadgets::cursor choice))
                    scroll)))))

(defproperty fields.only-a-text-that-was-marked-can-stay
    ((editor-p (gen-boolean))
     (replaces-p (gen-boolean))
     (selected-by (gen-member :mark :shift))
     (how (gen-member :key :text :yank :paste :compose :newline :delete :cut)))
    (:suite :clim3.properties.fields :cost :stateful)
  (when (and (eq how :newline) (not editor-p))
    (discard))
  (let* ((clim3-edit:*kill-ring* (list "k"))
         (control (if editor-p
                      (clim3-gadgets:text-editor
                       :value "abc" :replaces-marked-text-p replaces-p)
                      (clim3-gadgets:text-field
                       :value "abc" :replaces-marked-text-p replaces-p)))
         (inserted (ecase how
                     ((:key :text :compose) "x")
                     (:yank "k")
                     (:paste "p")
                     (:newline (string #\Newline))
                     ((:delete :cut) "")))
         (stays-p (and (eq selected-by :mark) (not replaces-p)
                       (not (member how '(:delete :cut))))))
    (with-window (entry control 200 100)
      (clim3:focus control)
      (clim3-framebuffer:update-entry entry)
      (flet ((command (command &rest modifiers)
               (type-keystroke entry (append (first (command-keystrokes command))
                                             modifiers))))
        ;; What is selected is the last two characters, with the caret in front.
        (type-keystroke entry '(:end))
        (ecase selected-by
          (:mark
           (command :set-mark)
           (type-keystroke entry '(:left))
           (type-keystroke entry '(:left)))
          (:shift
           (type-keystroke entry '(:left :shift))
           (type-keystroke entry '(:left :shift))))
        (holds (equal (clim3-gadgets:selected-text control) "bc"))
        (ecase how
          (:key (clim3-framebuffer:handle-key-press entry (char-code #\x) 0))
          (:text (clim3-framebuffer:handle-text-input entry "x"))
          (:yank (command :yank))
          (:paste
           (setf (clim3:clipboard (clim3-ext:client control)) "p")
           (type-keystroke entry '(#\v :control)))
          (:compose
           (clim3-framebuffer:handle-composition entry "x" 1)
           (clim3-framebuffer:handle-composition entry "" nil)
           (clim3-framebuffer:handle-text-input entry "x"))
          (:newline (command :newline))
          (:delete (command :delete-backward-char))
          (:cut (type-keystroke entry '(#\x :control)))))
      (classify (if stays-p :stays :replaced))
      (holds (equal (clim3-gadgets:value control)
                    (concatenate 'string "a" inserted (if stays-p "bc" ""))))
      (holds (null (clim3-gadgets:selected-text control)))
      (holds (= (clim3-gadgets:caret-index control) (1+ (length inserted)))))))
