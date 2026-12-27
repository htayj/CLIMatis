(cl:in-package #:clim3-properties)

;;; Panes that are moved from one place of a window to another, and applications
;;; with several layouts.

(defun slot-window (slots)
  "A window with SLOTS below each other."
  (clim3:window (clim3:vbox (loop for slot in slots collect (clim3:vbrick 28 slot)))))

(defun move-to-slot (zone slot)
  "Put ZONE into SLOT, or nowhere if SLOT is NIL."
  (let ((parent (clim3-ext:parent zone)))
    (when parent
      (setf (clim3:child parent) nil)))
  (when slot
    (setf (clim3:child slot) zone)))

(defun moving-operation-p (operation)
  (and (consp operation)
       (member (first operation) '(:move :detach :focus :refresh :open :close))
       t))

(define-generator gen-moving-operation () #'moving-operation-p
  (frequency (6 (tuple :move (gen-integer-in 0 1) (gen-integer-in 0 2)))
             (3 (tuple :detach (gen-integer-in 0 1)))
             (4 (tuple :focus (gen-integer-in 0 1)))
             (5 (tuple :refresh))
             (1 (tuple :open))
             (1 (tuple :close))))

;;; The last slot is inside a zone that can have the focus itself, and inherits it.
(defproperty frames.the-focus-goes-with-a-moved-zone
    ((operations (list (gen-moving-operation))))
    (:suite :clim3.properties.frames :cost :stateful)
  (let* ((*zone-log* '())
         (panes (loop repeat 2 collect (make-instance 'field-zone :accepts-p nil)))
         (slots (loop repeat 3 collect (clim3:wrap)))
         (heir (make-instance 'field-zone :accepts-p nil :children (third slots)))
         (window (slot-window (list (first slots) (second slots) heir)))
         (layer nil)
         ;; What has the focus, or gets it back, and what inherits it.
         (focused nil)
         (next nil))
    (with-window (entry window 60 90)
      (flet ((refresh ()
               (when (and focused (null (clim3-ext:parent focused)))
                 (classify (if next :inherited :lost))
                 (setf focused next))
               (setf next (if (and focused
                                   (eq (clim3-ext:parent focused) (third slots)))
                              heir
                              nil))))
        (loop for (kind a b) in operations
              do (ecase kind
                   (:move
                    (let ((pane (nth a panes)) (slot (nth b slots)))
                      (when (member (clim3:child slot) (list nil pane))
                        (move-to-slot pane slot))))
                   (:detach (move-to-slot (nth a panes) nil))
                   (:focus
                    (let ((pane (nth a panes)))
                      (clim3:focus pane)
                      (when (clim3-ext:parent pane)
                        (setf focused pane)
                        (refresh))))
                   (:refresh)
                   (:open
                    (unless layer
                      (setf layer (clim3-ext:add-layer
                                   window (make-instance 'clim3-ext:layer)))))
                   (:close
                    (when layer
                      (clim3-ext:remove-layer window layer)
                      (setf layer nil))))
                 (when (member kind '(:refresh :open :close))
                   (clim3-framebuffer:update-entry entry)
                   (refresh)
                   (classify (if layer :layer :no-layer))
                   (holds (eq (clim3:focused-zone window) (if layer nil focused))
                          "After ~S." kind)
                   (holds (eq (has-focus-according-to-log)
                              (clim3:focused-zone window)))))))))

;;; A text field that is moved, and one that stays where it is while the same is
;;; done to it.

(defstruct (field-twin (:copier nil)) port entry field pass)

(defun call-with-field-twin (slots field function)
  (let ((window (slot-window slots)))
    (with-window (entry window 80 60)
      (let ((port (clim3-ext:parent window)))
        (call-with-clock port
                         (lambda (pass)
                           (funcall function
                                    (make-field-twin :port port :entry entry
                                                     :field field :pass pass))))))))

(defun field-twin-state (twin)
  (let* ((field (field-twin-field twin))
         (line (clim3-gadgets::field-line field)))
    (list (clim3-gadgets:value field)
          (clim3-gadgets:selected-text field)
          (clim3-gadgets::caret-position field)
          (clim3-gadgets::composition field)
          (clim3-gadgets::caret-on-p field)
          (clim3-gadgets::offset line)
          (timer-count (field-twin-port twin))
          (eq field (shown-focus (field-twin-entry twin)))
          (first (first (test-port-text-inputs (field-twin-port twin)))))))

(defun moved-field-operation-p (operation)
  (and (consp operation)
       (member (first operation)
               '(:move :away :type :command :compose :focus :keyboard :pass))
       t))

(define-generator gen-moved-field-operation () #'moved-field-operation-p
  (frequency (5 (tuple :move (gen-boolean)))
             (2 (tuple :away (gen-boolean) (gen-integer-in 0 120)))
             (4 (tuple :type (gen-field-text)))
             (4 (tuple :command (apply #'gen-member *field-motions*) (gen-boolean)))
             (3 (tuple :compose (gen-field-text) (gen-integer-in 0 5)))
             (2 (tuple :focus (gen-boolean)))
             (1 (tuple :keyboard (gen-boolean)))
             (5 (tuple :pass (gen-integer-in 1 70)))))

(defun operate-field-twin (twin operation)
  "Do OPERATION, unless it moves the field."
  (let ((entry (field-twin-entry twin))
        (clim3:*port* (field-twin-port twin)))
    (destructuring-bind (kind &optional a b) operation
      (ecase kind
        (:move)
        (:type (clim3-framebuffer:handle-text-input entry a))
        (:command
         (let ((keystroke (find-if #'keywordp (command-keystrokes a) :key #'first)))
           (when keystroke
             (type-keystroke entry (append keystroke (if b '(:shift) '()))))))
        (:compose (clim3-framebuffer:handle-composition entry a (min b (length a))))
        (:focus (setf (clim3:focused-zone (clim3-framebuffer:zone entry))
                      (if a (field-twin-field twin) nil)))
        (:keyboard (if a
                       (clim3-framebuffer:handle-focus-in entry)
                       (clim3-framebuffer:handle-focus-out entry)))
        (:pass (funcall (field-twin-pass twin) (/ a 100)))))))

(defproperty frames.a-moved-text-field-keeps-its-state
    ((operations (list (gen-moved-field-operation) :max-length 25)))
    (:suite :clim3.properties.frames :cost :stateful)
  (let ((slots (list (clim3:wrap) (clim3:wrap)))
        (moved-field (clim3-gadgets:text-field))
        (still-field (clim3-gadgets:text-field)))
    (setf (clim3:child (first slots)) moved-field)
    (call-with-field-twin
     slots moved-field
     (lambda (moved)
       (call-with-field-twin
        (list still-field (clim3:wrap)) still-field
        (lambda (still)
          (dolist (operation (list* '(:focus t) '(:keyboard t) operations))
            (destructuring-bind (kind &optional second-p seconds) operation
              (let ((slot (if second-p (second slots) (first slots)))
                    (focused-p (eq (shown-focus (field-twin-entry still)) still-field)))
                (classify (list kind (if focused-p :focus :no-focus)))
                (case kind
                  (:move (move-to-slot moved-field slot))
                  (:away
                   (move-to-slot moved-field nil)
                   (operate-field-twin still '(:focus nil))
                   (dolist (twin (list moved still))
                     (operate-field-twin twin (list :pass seconds)))
                   (move-to-slot moved-field slot)
                   ;; Without the focus, the text is shown from its start.
                   (dolist (twin (list moved still))
                     (clim3-framebuffer:update-entry (field-twin-entry twin)))
                   (when focused-p
                     (dolist (twin (list moved still))
                       (operate-field-twin twin '(:focus t)))))
                  (t
                   (dolist (twin (list moved still))
                     (operate-field-twin twin operation))))))
            (dolist (twin (list moved still))
              (clim3-framebuffer:update-entry (field-twin-entry twin)))
            (holds (equal (field-twin-state moved) (field-twin-state still))
                   "After ~S." operation)
            (holds (null (first-difference
                          (zone-image (field-twin-entry moved) moved-field)
                          (zone-image (field-twin-entry still) still-field)))
                   "After ~S." operation))))))))

;;; Applications with layouts. The names of panes and of layouts are numbers.
;;; The description of a pane is one of the symbols below, and that of a layout is
;;; a list of names of panes.

(defclass described-application (clim3:paned-application)
  ((panes :initarg :panes :reader described-panes)
   (layouts :initarg :layouts :reader described-layouts))
  (:default-initargs :size '(100 200)))

(defmethod clim3-ext:pane-names append ((application described-application))
  (loop for i below (length (described-panes application)) collect i))

(defmethod clim3-ext:layout-names append ((application described-application))
  (loop for i below (length (described-layouts application)) collect i))

(defvar *trouble* nil
  "NIL, or a list of :PANE or :LAYOUT, a name, and :ERROR, :THROW or :SWITCH. This
happens when that is made.")

(defun make-trouble (what name)
  (when (equal (list what name) (butlast *trouble*))
    (ecase (third *trouble*)
      (:error (error "Making the ~(~A~) ~D fails." what name))
      (:throw (throw 'trouble nil))
      (:switch (setf (clim3:current-layout clim3:*application*)
                     (loop for layout in (clim3:application-layouts clim3:*application*)
                           unless (eql layout (clim3:current-layout clim3:*application*))
                             return layout
                           finally (return -1)))))))

(defun described-pane (kind)
  "A zone of the size 80, 30."
  (clim3:brick 80 30 (ecase kind
                       (:scroll (clim3:vscroll (clim3:brick 80 300)))
                       (:field (clim3-gadgets:text-field)))))

(defmethod clim3-ext:make-pane ((application described-application) (pane-name integer))
  (holds (eq application clim3:*application*))
  (prog1 (described-pane (nth pane-name (described-panes application)))
    (make-trouble :pane pane-name)))

;;; Each pane can be scrolled a little in each layout.
(defmethod clim3-ext:make-layout
    ((application described-application) (layout-name integer))
  (holds (eq application clim3:*application*))
  (prog1 (clim3:vbox
          (append (loop for pane-name in (nth layout-name (described-layouts application))
                        collect (clim3:vbrick 20 (clim3:vscroll
                                                  (clim3-ext:pane-slot pane-name))))
                  (list (clim3:sponge))))
    ;; This one is in no zone, so it does not count.
    (clim3-ext:pane-slot 0)
    (make-trouble :layout layout-name)))

(define-generator gen-described-layouts () #'consp
  (list (list (gen-integer-in 0 3) :max-length 4) :min-length 1 :max-length 4))

(defun sound-layouts (layouts pane-count)
  "LAYOUTS without what is repeated, and without the panes that do not exist."
  (loop for layout in (or layouts '(()))
        collect (remove-if-not (lambda (name) (< name pane-count))
                               (remove-duplicates layout))))

(define-generator gen-frames-operation () #'consp
  (frequency (8 (tuple :switch (gen-natural)))
             (3 (tuple :trouble (gen-member :pane :layout) (gen-integer-in 0 3)
                       (gen-member :error :throw :switch) (gen-natural)))
             (4 (tuple :scroll (gen-natural) (gen-integer-in 0 200)))
             (4 (tuple :scroll-slot (gen-natural) (gen-integer-in 0 10)))
             (4 (tuple :type (gen-natural)))
             (2 (tuple :blur))
             (2 (tuple :run-again (gen-natural)))))

(defun pane-state (kind pane)
  (ecase kind
    (:scroll (view-position (clim3:child pane)))
    (:field (clim3-gadgets:value (clim3:child pane)))))

(defun frames-structure (application)
  "What must stay the same when a switch fails."
  (list (clim3:current-layout application)
        (clim3:child (clim3-application::holder application))
        (loop for (name . pane) in (reverse (clim3-application::panes application))
              for parent = (clim3-ext:parent pane)
              when parent collect (list name parent))))

(defstruct (frames-model (:copier nil))
  layouts
  (current 0)
  ;; Association lists: the zone and the state of each pane, and the scroll
  ;; positions of the slots of each layout.
  (panes '()) (states '()) (positions '())
  ;; The name of the pane with the focus, or NIL.
  (focused nil))

(defun shown-panes (model)
  (nth (frames-model-current model) (frames-model-layouts model)))

(defun slot-scrolls (application)
  "The zones that scroll the slots of the current layout."
  (mapcar #'clim3:child
          (butlast (clim3:children
                    (clim3:child (clim3-application::holder application))))))

(defun check-frames (application model)
  (let ((window (clim3-application::main-window application))
        (current (frames-model-current model)))
    (clim3-framebuffer:update-entries clim3:*port*)
    (holds (eql (clim3:current-layout application) current))
    (loop for (name . pane) in (clim3-application::panes application)
          for kind = (nth name (described-panes application))
          do (unless (assoc name (frames-model-panes model))
               (push (cons name pane) (frames-model-panes model))
               (push (cons name (pane-state kind pane)) (frames-model-states model)))
             (holds (eq pane (cdr (assoc name (frames-model-panes model)))))
             (holds (eq pane (clim3:find-pane name application)))
             (holds (equal (pane-state kind pane)
                           (cdr (assoc name (frames-model-states model)))))
             (if (member name (shown-panes model))
                 (holds (eq (clim3-ext:root-zone pane) window))
                 (holds (null (clim3-ext:parent pane)))))
    (loop for name in (shown-panes model)
          for scroll in (slot-scrolls application)
          do (holds (eq (clim3:child (clim3:child scroll))
                        (clim3:find-pane name application)))
             (holds (eql (second (view-position scroll))
                         (or (cdr (assoc (list current name)
                                         (frames-model-positions model) :test #'equal))
                             0))))
    (holds (eq (clim3:focused-zone window)
               (if (frames-model-focused model)
                   (clim3:child (clim3:find-pane (frames-model-focused model)
                                                 application))
                   nil)))
    (holds (null (test-port-problems clim3:*port*)))))

(defun change-model-layout (model layout)
  (setf (frames-model-current model) layout)
  (unless (member (frames-model-focused model) (shown-panes model))
    (setf (frames-model-focused model) nil)))

(defun switch-with-trouble (application layout trouble)
  "Return true if the switch was completed."
  (let ((before (frames-structure application)) (*trouble* trouble))
    (cond ((catch 'trouble
             (handler-case (setf (clim3:current-layout application) layout)
               (property-violation (condition) (error condition))
               (simple-error () nil)
               (clim3:no-such-layout () (violate 'switch nil "This is not the reason."))))
           t)
          (t
           (classify trouble)
           (holds (equal before (frames-structure application)))
           nil))))

(defun perform-frames-operation (application model operation)
  (let ((layout-count (length (frames-model-layouts model)))
        (entry (clim3-framebuffer:find-zone-entry
                clim3:*port* (clim3-application::main-window application))))
    (destructuring-bind (kind &optional a b c d) operation
      (flet ((shown (kind)
               (let ((names (remove-if-not
                             (lambda (name) (member (nth name (described-panes application))
                                                    kind))
                             (shown-panes model))))
                 (if names (nth (mod a (length names)) names) nil))))
        (ecase kind
          (:switch
           (setf (clim3:current-layout application) (mod a layout-count))
           (change-model-layout model (mod a layout-count)))
          (:trouble
           (let ((layout (mod d layout-count)))
             ;; 0 is what LAYOUTS says when the trouble has not happened.
             (when (switch-with-trouble application layout (list a b c))
               (change-model-layout model layout))))
          (:scroll
           (let ((name (shown '(:scroll))))
             (when name
               (let ((scroll (clim3:child (clim3:find-pane name application))))
                 (clim3:scroll-to scroll nil b)
                 (setf (cdr (assoc name (frames-model-states model))) (list 0 b))))))
          (:scroll-slot
           (let ((name (shown '(:scroll :field))))
             (when name
               (clim3:scroll-to (nth (position name (shown-panes model))
                                     (slot-scrolls application))
                                nil b)
               (push (cons (list (frames-model-current model) name) b)
                     (frames-model-positions model)))))
          (:type
           (let ((name (shown '(:field))))
             (when name
               (clim3:focus (clim3:child (clim3:find-pane name application)))
               (clim3-framebuffer:handle-text-input entry "x")
               (setf (frames-model-focused model) name)
               (let ((state (assoc name (frames-model-states model))))
                 (setf (cdr state) (concatenate 'string (cdr state) "x"))))))
          (:blur
           (setf (clim3:focused-zone (clim3-framebuffer:zone entry)) nil
                 (frames-model-focused model) nil)))))))

(defun run-frames-script (application model operations)
  "Perform OPERATIONS while APPLICATION runs, again and again if necessary."
  (loop
    for port = (make-instance 'scripted-port)
    do (setf (scripted-port-script port)
             (list (lambda ()
                     (setf (frames-model-focused model) nil)
                     (check-frames application model)
                     (loop until (null operations)
                           do (let ((operation (pop operations)))
                                (when (eq (first operation) :run-again)
                                  (push operation operations)
                                  (return))
                                (perform-frames-operation application model operation)
                                (check-frames application model)))
                     (clim3:exit-application application))))
       (clim3:run-application application :port port)
    until (null operations)
    do (let ((layout (mod (second (pop operations))
                          (length (frames-model-layouts model)))))
         (setf (clim3:current-layout application) layout
               (frames-model-current model) layout)
         (holds (eql (clim3:current-layout application) layout)))))

(defproperty frames.layouts-match-a-model
    ((panes (list (gen-member :scroll :field) :min-length 1 :max-length 4))
     (layouts (gen-described-layouts))
     (operations (list (gen-frames-operation) :max-length 25)))
    (:suite :clim3.properties.frames :cost :stateful)
  (let* ((panes (or panes '(:field)))
         (layouts (sound-layouts layouts (length panes)))
         (application (make-instance 'described-application
                                     :panes panes :layouts layouts)))
    (run-frames-script application (make-frames-model :layouts layouts) operations)
    (holds (null (clim3:port application)))))

;;; What a switch costs.

(defclass crowded-application (described-application)
  ((zone-count :initarg :zone-count :reader zone-count))
  (:default-initargs :panes '(:crowd :crowd) :layouts '((0 1) (1 0)) :size '(200 300)))

(defmethod clim3-ext:make-pane ((application crowded-application) (pane-name integer))
  (clim3:brick 80 20 (clim3:flow (crowd (zone-count application)))))

(defun work-of-switches (zone-count)
  "What the updates after the second switch and after nothing do. A window in which
most zones are replaced again and again is laid out completely, see the function
EVERYTHING-CHANGES-P, but that begins with the third switch."
  (let ((application (make-instance 'crowded-application :zone-count zone-count))
        (port (make-instance 'scripted-port))
        (work '()))
    (flet ((work-of-update ()
             (work-of-an-update (first (clim3-framebuffer:zone-entries port)))))
      (setf (scripted-port-script port)
            (list (lambda ()
                    (loop for layout in '(1 0)
                          do (setf (clim3:current-layout application) layout)
                             (setf work (list (work-of-update) (work-of-update))))
                    (clim3:exit-application application))))
      (clim3:run-application application :port port)
      work)))

(defproperty frames.a-switch-does-not-lay-out-the-panes
    ((zone-count (gen-integer-in 0 60)))
    (:suite :clim3.properties.frames)
  (destructuring-bind (switch nothing) (work-of-switches zone-count)
    (holds (= (getf switch :layouts) (getf (first (work-of-switches 0)) :layouts)))
    (holds (every #'zerop (loop for nil in nothing by #'cddr
                                for (nil value) on nothing by #'cddr
                                collect value))
           "~S" nothing)))

;;; Other errors, the title, and a drag.

(defclass dragged-pane (clim3:wrap)
  ((lost-in :initform '() :accessor lost-in)))

(defmethod clim3:handle-event ((zone dragged-pane) (event clim3:button-press-event))
  t)

(defmethod clim3:handle-event ((zone dragged-pane) (event clim3:capture-lost-event))
  (push (clim3-ext:root-zone zone) (lost-in zone)))

(defclass dragging-application (described-application) ()
  (:default-initargs :panes '(:dragged) :layouts '((0) ())))

(defmethod clim3-ext:make-pane ((application dragging-application) (pane-name integer))
  (make-instance 'dragged-pane :child (clim3:brick 80 30)))

(defun call-in-running-application (application function)
  (let ((port (make-instance 'scripted-port)))
    (setf (scripted-port-script port)
          (list (lambda ()
                  (funcall function (first (clim3-framebuffer:zone-entries port)))
                  (clim3:exit-application application))))
    (clim3:run-application application :port port)))

(defproperty frames.a-switch-ends-a-drag
    ((hpos (gen-integer-in 0 79)))
    (:suite :clim3.properties.frames)
  (let ((application (make-instance 'dragging-application)))
    (call-in-running-application
     application
     (lambda (entry)
       (let ((pane (clim3:find-pane 0)))
         (clim3-framebuffer:handle-pointer-position entry hpos 10)
         (clim3-framebuffer:handle-button-press entry 1 0)
         (holds (eq (clim3:captured-zone clim3:*port*) pane))
         (setf (clim3:current-layout application) 1)
         (holds (null (clim3:captured-zone clim3:*port*)))
         (holds (equal (lost-in pane) (list (clim3-framebuffer:zone entry))))
         (clim3-framebuffer:update-entry entry)
         (holds (= (length (lost-in pane)) 1)))))))

(defproperty frames.what-is-wrong-changes-nothing
    ((title (gen-window-title)))
    (:suite :clim3.properties.frames)
  (let ((application (make-instance 'described-application
                                    :panes '(:field :scroll) :layouts '((0) (1) (7))
                                    :title "Before")))
    (flet ((condition-of (function)
             (nth-value 1 (ignore-errors (funcall function)))))
      (holds (typep (condition-of (lambda () (setf (clim3:current-layout application) 3)))
                    'clim3:no-such-layout))
      (call-in-running-application
       application
       (lambda (entry)
         (let ((before (frames-structure application))
               (place (clim3:wrap)))
           (flet ((fails (type function)
                    (holds (typep (condition-of function) type))
                    (holds (equal before (frames-structure application)))))
             (fails 'clim3:no-such-layout
                    (lambda () (setf (clim3:current-layout application) :none)))
             (fails 'clim3:no-such-pane (lambda () (clim3:find-pane :none)))
             ;; The last layout has a pane that does not exist.
             (fails 'error (lambda () (setf (clim3:current-layout application) 2)))
             (setf (clim3:child place) (clim3:find-pane 1))
             (setf before (frames-structure application))
             (fails 'simple-error
                    (lambda () (setf (clim3:current-layout application) 1)))
             (setf (clim3:child place) nil)
             (setf (clim3:current-layout application) 1))
           (setf (clim3:application-title application) title)
           (clim3-framebuffer:update-entry entry)
           (holds (equal (test-entry-title entry) title)))))
      (holds (equal (clim3:application-title application) title))
      (holds (typep (condition-of (lambda ()
                                    (clim3:run-application
                                     (make-instance 'described-application
                                                    :panes '() :layouts '(()) :layout 5)
                                     :port (make-instance 'scripted-port))))
                    'clim3:no-such-layout)))))
