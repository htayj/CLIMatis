(cl:in-package #:clim3-properties)

;;; Objects in the text of a field or of an editor, and what the client is told about
;;; the caret and the selection.

(defun control-index-position (control index)
  (index-position (clim3-gadgets:value control) index))

(defun select-range (control start end)
  "Select what is between two indices like the pointer does, with the caret at END."
  (let ((anchor (control-index-position control start))
        (position (control-index-position control end)))
    (clim3-gadgets::place-anchor control anchor anchor :character)
    (clim3-gadgets::select-to control position position)
    (clim3-gadgets::forget-anchor control)))

(defun control-objects (control)
  "The start and the end of each object, and the object."
  (loop for (start end element) in (rest (buffer-state (clim3-gadgets::buffer control)))
        collect (list start end (clim3-presentation::buffered-object element))))

(defun expected-elements (state)
  "What TEXT-ELEMENTS returns, with the objects instead of the elements."
  (destructuring-bind (text . extents) state
    (loop with index = 0
          with elements = '() with indices = '()
          while (< index (length text))
          do (let ((extent (assoc index extents)))
               (push index indices)
               (push (if extent (third extent) (char text index)) elements)
               (setf index (if extent (second extent) (1+ index))))
          finally (return (list (nreverse elements)
                                (nreverse (cons (length text) indices)))))))

(defun shown-elements (control)
  (multiple-value-bind (elements indices) (clim3-gadgets:text-elements control)
    (list (map 'list (lambda (element)
                       (if (characterp element)
                           element
                           (clim3-presentation::buffered-object element)))
               elements)
          (coerce indices 'list))))

(defun object-operation-p (operation)
  (and (consp operation)
       (member (first operation) '(:object :type :backspace :copy :cut :kill :undo :redo :set))
       t))

(define-generator gen-object-operation () #'object-operation-p
  (frequency (6 (tuple :object (gen-natural) (gen-integer-in 0 4) (gen-integer-in 10 9999)))
             (3 (tuple :type (gen-natural)))
             (3 (tuple :backspace (gen-natural)))
             (3 (tuple :copy (gen-natural) (gen-natural) (gen-natural)))
             (2 (tuple :cut (gen-natural) (gen-natural) (gen-natural)))
             (2 (tuple :kill (gen-natural) (gen-natural) (gen-natural)))
             (5 (tuple :undo))
             (3 (tuple :redo))
             (1 (tuple :set (gen-field-text)))))

;;; After each operation there is an update, with the value that the client knows.
(defproperty text-objects.match-the-model
    ((editor-p (gen-boolean))
     (text (gen-field-text))
     (operations (list (gen-object-operation) :max-length 25)))
    (:suite :clim3.properties.text-objects :cost :stateful)
  (let* ((clim3-edit:*kill-ring* '())
         (data text)
         (state (list text)) (undos '()) (redos '())
         (holder (clim3:wrap)))
    (flet ((make ()
             (funcall (if editor-p #'clim3-gadgets:text-editor #'clim3-gadgets:text-field)
                      :value data
                      :on-change (lambda (control value)
                                   (declare (ignore control))
                                   (setf data value)))))
      (with-window (entry holder 200 120)
        (clim3:update holder (make))
        (clim3-framebuffer:update-entry entry)
        (let ((control (first (zones-in 'clim3-gadgets:text-control holder))))
          (clim3:focus control)
          (dolist (operation operations)
            (destructuring-bind (kind &optional a b c) operation
              (let* ((size (length (car state)))
                     (index (if (integerp a) (mod a (1+ size)) 0)))
                (labels ((step-to (new)
                           (unless (equal (car new) (car state))
                             (push state undos)
                             (setf redos '()))
                           (setf state new))
                         (move-part (move)
                           "Call MOVE with a part of the text, and then with its new place."
                           (let* ((other (mod b (1+ size)))
                                  (low (min index other)) (high (max index other)))
                             (when (< low high)
                               (select-range control low high)
                               (let ((part (model-text-part state low high)))
                                 (funcall move)
                                 (unless (eq kind :copy)
                                   (step-to (model-text-delete state low high)))
                                 (let ((place (mod c (1+ (length (car state))))))
                                   (select-range control place place)
                                   (type-keystroke entry (if (eq kind :kill)
                                                             '(#\y :control)
                                                             '(#\v :control)))
                                   (step-to (model-text-insert state place (car part)
                                                               (cdr part)))))))))
                  (ecase kind
                    (:object
                     (let ((end (min size (+ index b)))
                           (string (format nil "~D" c)))
                       (clim3-gadgets:insert-object control c :range (cons index end))
                       ;; The client knows what it does.
                       (setf data (clim3-gadgets:value control))
                       (let ((new (model-text-insert
                                   (model-text-delete state index end) index string
                                   (list (list 0 (length string) c)))))
                         ;; The new text can be equal to the old one.
                         (push state undos)
                         (setf redos '() state new))))
                    (:type
                     (select-range control index index)
                     (clim3-framebuffer:handle-text-input entry "x")
                     (step-to (model-text-insert state index "x" '())))
                    (:backspace
                     (select-range control index index)
                     (type-keystroke entry '(#\Backspace))
                     (step-to (model-text-delete state (max 0 (1- index)) index)))
                    (:copy (move-part (lambda () (type-keystroke entry '(#\c :control)))))
                    (:cut (move-part (lambda () (type-keystroke entry '(#\x :control)))))
                    (:kill (move-part (lambda () (type-keystroke entry '(#\w :control)))))
                    (:undo
                     (type-keystroke entry '(#\z :control))
                     (when undos
                       (push state redos)
                       (setf state (pop undos))))
                    (:redo
                     (type-keystroke entry '(#\z :control :shift))
                     (when redos
                       (push state undos)
                       (setf state (pop redos))))
                    (:set
                     (setf data a)
                     (unless (string= a (car state))
                       (step-to (list a))))))))
            (clim3-framebuffer:update-entry entry)
            (clim3:update holder (make))
            (clim3-framebuffer:update-entry entry)
            (when (cdr state) (classify (first operation)))
            (holds (string= (car state) (clim3-gadgets:value control)) "After ~S." operation)
            (holds (equal (control-objects control) (sorted-extents (cdr state)))
                   "After ~S." operation)
            (holds (equal (shown-elements control) (expected-elements state))
                   "After ~S." operation)))))))

;;; The parser gets the object, and its label.
(5am:test (text-objects.can-be-parsed :suite :clim3.properties.text-objects)
  (let ((field (clim3-gadgets:text-field :value "(1, )")))
    (clim3-gadgets:insert-object field 250 :type 'salary :range '(4 . 4))
    (5am:is (string= "(1, 250)" (clim3-gadgets:value field)))
    (5am:is (equal '(1 250)
                   (clim3:parse (clim3:ptype '(sequence :element real))
                                (clim3:make-input-buffer (clim3-gadgets:text-elements field))
                                nil)))
    (5am:signals clim3:parse-error*
      (clim3:parse (clim3:ptype '(sequence :element integer))
                   (clim3:make-input-buffer
                    (substitute (clim3:buffer-object (make-instance 'dog)) #\1
                                (clim3-gadgets:text-elements field)))
                   nil))))

;;; How objects look: a background behind each of them.

(defproperty text-objects.have-a-background
    ((pieces (list (tuple (gen-field-text) (gen-integer-in 10 9999)) :max-length 4))
     (selected-p (gen-boolean)))
    (:suite :clim3.properties.text-objects)
  (let* ((field (clim3-gadgets:text-field))
         (line (clim3-gadgets::field-line field))
         (theme clim3-gadgets:*theme*)
         (objects '()) (text ""))
    (loop for (string number) in pieces
          for start = (+ (length text) (length string))
          do (setf text (format nil "~A~A~D" text string number))
             (clim3-gadgets::operate
              field (lambda ()
                      (clim3-edit:insert (clim3-gadgets::buffer field)
                                         (cons 0 (length (clim3-gadgets:value field)))
                                         string)))
             (clim3-gadgets:insert-object field number :range (cons start start))
             (push (list start (length text)) objects))
    (with-window (entry field 700 28)
      (clim3:focus field)
      (when selected-p (type-keystroke entry '(#\a :meta)))
      (clim3-framebuffer:update-entry entry)
      (holds (string= text (clim3-gadgets:value field)))
      (let ((positions (clim3:text-positions (clim3-ext:client line) *text-style* text))
            (width (clim3:width line)) (height (clim3:height line))
            (size (length text)))
        (flet ((area (left top width height ink)
                 (clim3:with-area (left top width height) (clim3:paint-rectangle ink)))
               (x (column) (+ 2 (aref positions column))))
          (holds (null (first-difference
                        (zone-image entry line)
                        (painted-image
                         width height
                         (lambda ()
                           (area 0 0 width height (clim3-gadgets:field-color theme))
                           (loop for (start end) in objects
                                 do (area (x start) 1 (- (x end) (x start) 1) (- height 2)
                                          (clim3-gadgets:object-color theme)))
                           (when (and selected-p (plusp size))
                             (area (x 0) 0 (- (x size) (x 0)) height
                                   (clim3:make-pixel
                                    (clim3-gadgets:selection-color theme) 0.6)))
                           (clim3:with-position (2 1)
                             (clim3:paint-text text *text-style* (clim3:make-color 0 0 0)))
                           (area (x size) 0 2 height (clim3:make-color 0 0 0))))))))))))

;;; There are none in a hidden text.

(defproperty text-objects.are-not-in-a-hidden-text
    ((number (gen-integer-in 10 9999)) (way (gen-member :paste :yank :hide)))
    (:suite :clim3.properties.text-objects)
  (let* ((clim3-edit:*kill-ring* '())
         (source (clim3-gadgets:text-field))
         (field (clim3-gadgets:text-field :hidden-p (not (eq way :hide))))
         (string (format nil "~D" number)))
    (with-window (entry (clim3:vbox* source field) 200 60)
      (when (clim3-gadgets::hidden-p field)
        (holds (eq :refused (handler-case (clim3-gadgets:insert-object field number)
                              (error () :refused)))))
      (holds (string= "" (clim3-gadgets:value field)))
      (clim3-gadgets:insert-object source number)
      (clim3:focus source)
      (type-keystroke entry '(#\a :meta))
      (type-keystroke entry '(#\c :control))
      (when (eq way :yank) (type-keystroke entry '(#\w :meta)))
      (clim3:focus field)
      (type-keystroke entry (if (eq way :yank) '(#\y :control) '(#\v :control)))
      (when (eq way :hide)
        (holds (= 1 (count-if-not #'characterp (clim3-gadgets:text-elements field))))
        (setf (clim3-gadgets::hidden-p field) t))
      (clim3-framebuffer:update-entry entry)
      (holds (string= string (clim3-gadgets:value field)))
      (holds (every #'characterp (clim3-gadgets:text-elements field)))
      (holds (null (clim3-gadgets::look-objects
                    (clim3-gadgets::line-look field (clim3-gadgets::field-line field)))))
      ;; Another program only gets the text.
      (holds (string= string (clim3:clipboard-text (clim3-ext:client field)))))))

;;; The client knows where the caret is and what is selected, without asking. It is told
;;; after it has been told the value, once for each thing that the user does.

(defproperty text-objects.the-client-knows-the-selection
    ((editor-p (gen-boolean))
     (text (gen-field-text))
     (corrects-p (gen-boolean))
     (operations (list (gen-field-operation) :max-length 25)))
    (:suite :clim3.properties.text-objects :cost :stateful)
  (let* ((clim3-edit:*kill-ring* '())
         (told-value (if corrects-p (string-upcase text) text))
         (told '()) (known nil)
         (control
           (funcall (if editor-p #'clim3-gadgets:text-editor #'clim3-gadgets:text-field)
                    :value told-value
                    :on-change (lambda (control value)
                                 (setf told-value (if corrects-p (string-upcase value) value))
                                 (setf (clim3-gadgets:value control) told-value))
                    :on-selection-change
                    (lambda (control index)
                      (holds (string= told-value (clim3-gadgets:value control)))
                      (holds (= index (clim3-gadgets:caret-index control)))
                      (push (list index (clim3-gadgets:selection-range control)) told)))))
    (flet ((state ()
             (list (clim3-gadgets:caret-index control)
                   (clim3-gadgets:selection-range control))))
      (setf known (state))
      (with-window (entry control 120 60)
        (clim3:focus control)
        (clim3-framebuffer:update-entry entry)
        (dolist (operation operations)
          (setf told '())
          (destructuring-bind (kind &optional a b c) operation
            (ecase kind
              (:type (clim3-framebuffer:handle-text-input
                      entry (string (char *field-characters* a))))
              (:command
               (let ((keystroke (elt (command-keystrokes a)
                                     (mod c (length (command-keystrokes a))))))
                 (type-keystroke entry (if (and b (keywordp (first keystroke)))
                                           (append keystroke '(:shift))
                                           keystroke))))
              (:copy (type-keystroke entry '(#\c :control)))
              (:cut (type-keystroke entry '(#\x :control)))
              (:paste (setf (clim3:clipboard (clim3-ext:client control)) a)
               (type-keystroke entry '(#\v :control)))
              ((:click :drag)
               (clim3-framebuffer:handle-pointer-position entry (mod a 120) 10)
               (clim3-framebuffer:handle-button-press
                entry 1 0 :click-count (if (eq kind :click) b c))
               (when (eq kind :drag)
                 (clim3-framebuffer:handle-pointer-position entry b 10))
               (clim3-framebuffer:handle-button-release entry 1 0))
              ;; The client does this itself, so it is not told.
              (:set
               (setf told-value (if corrects-p (string-upcase a) a)
                     (clim3-gadgets:value control) told-value
                     known (state))
               (holds (null told)))
              (:compose (clim3-framebuffer:handle-composition entry a b))
              (:resize (set-test-entry-size entry a 60))
              (:return (type-keystroke entry '(#\Return)))
              (:blur (type-gadget-key entry :escape))))
          (clim3-framebuffer:update-entry entry)
          (when told (classify (first operation)))
          (loop for (new old) on told
                do (holds (not (equal new (or old known))) "After ~S." operation))
          (unless (eq (first operation) :drag)
            (holds (<= (length told) 1) "After ~S." operation))
          (when told (setf known (first told)))
          (holds (equal known (state)) "After ~S." operation))))))

;;; While the button is held, anything can happen to the text. The selection still
;;; starts where the press was, which is a place between two characters.

(defun held-operation-p (operation)
  (and (consp operation)
       (member (first operation)
               '(:move :type :command :undo :redo :compose :paste :set :update :drag-timer))
       t))

(define-generator gen-held-operation () #'held-operation-p
  (frequency (8 (tuple :move (gen-integer-in -30 180) (gen-integer-in -10 70)))
             (2 (tuple :type (gen-integer-in 0 3)))
             (5 (tuple :command (apply #'gen-member *field-commands*) (gen-boolean)))
             (2 (tuple :undo))
             (1 (tuple :redo))
             (2 (tuple :compose (gen-field-text)))
             (1 (tuple :paste (gen-edit-text)))
             (2 (tuple :set (gen-edit-text)))
             (1 (tuple :update (gen-edit-text)))
             (1 (tuple :drag-timer))))

(defproperty text-objects.a-drag-starts-where-the-press-was
    ((editor-p (gen-boolean))
     (text (gen-edit-text))
     (hpos (gen-integer-in 4 140)) (vpos (gen-integer-in 4 50))
     (clicks (gen-integer-in 1 3))
     (operations (list (gen-held-operation) :max-length 20)))
    (:suite :clim3.properties.text-objects :cost :stateful)
  (let* ((clim3-edit:*kill-ring* '())
         (data (if editor-p text (one-line-text text)))
         (holder (clim3:wrap)))
    (flet ((make ()
             (funcall (if editor-p #'clim3-gadgets:text-editor #'clim3-gadgets:text-field)
                      :value data
                      :on-change (lambda (control value)
                                   (declare (ignore control))
                                   (setf data value)))))
      (with-window (entry holder 150 60)
        (clim3:update holder (make))
        (clim3-framebuffer:update-entry entry)
        (let* ((control (first (zones-in 'clim3-gadgets:text-control holder)))
               (buffer (clim3-gadgets::buffer control))
               (pointer (list hpos vpos))
               (marks '()))
          (flet ((selected ()
                   (or (clim3-gadgets:selection-range control)
                       (let ((caret (clim3-gadgets:caret-index control)))
                         (cons caret caret))))
                 (mark-at (index)
                   (destructuring-bind (line . column)
                       (clim3-edit:index-position buffer index)
                     (clim3-edit:make-mark buffer line column :sticky :left))))
            (clim3-framebuffer:handle-pointer-position entry hpos vpos)
            (clim3-framebuffer:handle-button-press entry 1 0 :click-count clicks)
            (destructuring-bind (start . end) (selected)
              (setf marks (list (mark-at start) (mark-at end))))
            (dolist (operation (if (null (clim3-gadgets::anchor control))
                                   ;; The press was on a scrollbar.
                                   '()
                                   operations))
              (let ((moved-p nil))
                (destructuring-bind (kind &optional a b) operation
                  (ecase kind
                    (:move
                     (setf moved-p (not (equal pointer (list a b)))
                           pointer (list a b))
                     (clim3-framebuffer:handle-pointer-position entry a b))
                    (:type (clim3-framebuffer:handle-text-input
                            entry (string (char *field-characters* a))))
                    (:command
                     (let ((keystroke (first (command-keystrokes a))))
                       (type-keystroke entry (if b (append keystroke '(:shift)) keystroke))))
                    (:undo (type-keystroke entry '(#\z :control)))
                    (:redo (type-keystroke entry '(#\z :control :shift)))
                    (:compose (clim3-framebuffer:handle-composition entry a (length a)))
                    (:paste (setf (clim3:clipboard (clim3-ext:client control)) a)
                     (type-keystroke entry '(#\v :control)))
                    (:set (setf data (if editor-p a (one-line-text a))
                                (clim3-gadgets:value control) data))
                    (:update (setf data (if editor-p a (one-line-text a)))
                     (clim3:update holder (make)))
                    ;; The timer selects more while the pointer is outside.
                    (:drag-timer (clim3-gadgets::scroll-drag control))))
                (clim3-framebuffer:update-entry entry)
                (when moved-p
                  (destructuring-bind (low . high) (selected)
                    (destructuring-bind (start end)
                        (loop for mark in marks
                              collect (clim3-edit:position-index buffer mark))
                      (classify (if (< low high) :selected :nothing))
                      (holds (<= low start end high) "After ~S." operation)
                      ;; The caret is at one end, and the press at the other.
                      (holds (or (= low start) (= high end)) "After ~S." operation))))))
            (clim3-framebuffer:handle-button-release entry 1 0)
            ;; Nothing of the drag is left in the buffer. The start of the last yank is.
            (holds (<= (length (remove (clim3-edit::yank-start buffer)
                                       (clim3-edit::marks buffer)))
                       4))))))))
