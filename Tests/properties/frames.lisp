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

(defun caret-area-in-scroll (field scroll)
  "Where the area of the caret in FIELD begins in the view of SCROLL, and its height."
  (multiple-value-bind (hpos vpos width height) (clim3:text-cursor-area field)
    (declare (ignore hpos width))
    (values (loop for zone = field then (clim3-ext:parent zone)
                  until (eq zone scroll)
                  sum (clim3:vpos zone) into top
                  finally (return (+ top vpos)))
            height)))

(defun type-in-model-field (application model name entry)
  "Whoever types sees the caret, and the view only moves if it has to. A slot is smaller
than a field."
  (let ((field (clim3:child (clim3:find-pane name application)))
        (scroll (nth (position name (shown-panes model)) (slot-scrolls application))))
    (flet ((caret-shown-p ()
             (multiple-value-bind (top height) (caret-area-in-scroll field scroll)
               (if (> height (clim3:height scroll))
                   (= top 0)
                   (<= 0 top (- (clim3:height scroll) height))))))
      (unless (eql name (frames-model-focused model))
        (clim3:focus field))
      (let ((shown-p (caret-shown-p))
            (before (second (view-position scroll))))
        (clim3-framebuffer:handle-text-input entry "x")
        (clim3-framebuffer:update-entries clim3:*port*)
        (classify (if shown-p :caret-in-view :caret-out-of-view))
        (holds (caret-shown-p))
        (when shown-p
          (holds (eql (second (view-position scroll)) before)))
        (push (cons (list (frames-model-current model) name)
                    (second (view-position scroll)))
              (frames-model-positions model))))))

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
               (type-in-model-field application model name entry)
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

(defproperty frames.a-switch-leaves-other-drags-alone
    ((own-p (gen-member t nil)) (hpos (gen-integer-in 0 79))
     (layouts (list (gen-integer-in 0 1) :min-length 1 :max-length 4)))
    (:suite :clim3.properties.frames)
  "The drag is in another window, which can be one that the application does not know."
  (let ((application (make-instance 'dragging-application)))
    (call-in-running-application
     application
     (lambda (main-entry)
       (let* ((zone (make-instance 'dragged-pane :child (clim3:brick 80 30)))
              (window (clim3:window zone)))
         (if own-p
             (clim3:open-window application window)
             (clim3:connect window clim3:*port*))
         (let ((entry (clim3-framebuffer:find-zone-entry clim3:*port* window)))
           (clim3-framebuffer:update-entry entry)
           (clim3-framebuffer:handle-pointer-position entry hpos 10)
           (clim3-framebuffer:handle-button-press entry 1 0)
           (dolist (layout (cons 1 layouts))
             (setf (clim3:current-layout application) layout)
             (clim3-framebuffer:update-entry main-entry)
             (holds (eq (clim3:captured-zone clim3:*port*) zone))
             (holds (null (lost-in zone))))
           (clim3-framebuffer:handle-button-release entry 1 0)
           (holds (null (clim3:captured-zone clim3:*port*))))
         (unless own-p
           (clim3:disconnect window clim3:*port*)))))))

;;; A split in a layout. Each layout has one of its own, for some of the same panes.

(defclass splitting-application (described-application) ()
  (:default-initargs :panes '(:plain :plain :plain) :layouts '((0 1) (1 0 2) (2 0))
                     :size '(200 200)))

(defmethod clim3-ext:make-pane ((application splitting-application) (pane-name integer))
  (clim3:hframe 10 30 nil (clim3:vframe 10 30 nil (clim3:brick 5 5))))

(defun split-orientation-of-layout (layout-name)
  (if (evenp layout-name) :horizontal :vertical))

(defmethod clim3-ext:make-layout
    ((application splitting-application) (layout-name integer))
  (funcall (ecase (split-orientation-of-layout layout-name)
             (:horizontal #'clim3-gadgets:hsplit)
             (:vertical #'clim3-gadgets:vsplit))
           (mapcar #'clim3-ext:pane-slot
                   (nth layout-name (described-layouts application)))))

(define-generator gen-split-frames-operation () #'consp
  (frequency (5 (tuple :switch (gen-integer-in 0 2)))
             (4 (tuple :drag (gen-integer-in 0 1) (gen-integer-in 0 200)))
             (2 (tuple :switch-in-drag (gen-integer-in 0 1) (gen-integer-in 0 200)
                       (gen-integer-in 0 2)))
             (2 (tuple :key (gen-integer-in 0 1) (gen-member :left :right :up :down)))
             (1 (tuple :resize (gen-integer-in 60 400)))))

(defproperty frames.each-layout-keeps-its-proportions
    ((operations (list (gen-split-frames-operation) :max-length 15)))
    (:suite :clim3.properties.frames)
  (let ((application (make-instance 'splitting-application))
        (known (list '(1 1) '(1 1 1) '(1 1)))
        (size 200))
    (call-in-running-application
     application
     (lambda (entry)
       (labels ((split ()
                  (clim3:child (clim3-application::holder application)))
                (orientation ()
                  (split-orientation-of-layout (clim3:current-layout application)))
                (divider (index)
                  (let ((dividers (split-dividers (split))))
                    (elt dividers (mod index (length dividers)))))
                (move (along)
                  (if (eq (orientation) :horizontal)
                      (clim3-framebuffer:handle-pointer-position entry along 5)
                      (clim3-framebuffer:handle-pointer-position entry 5 along)))
                (press-and-move (index along)
                  (let ((divider (divider index)))
                    (move (+ 3 (if (eq (orientation) :horizontal)
                                   (clim3:hpos divider)
                                   (clim3:vpos divider)))))
                  (clim3-framebuffer:handle-button-press entry 1 0)
                  (move along))
                (remember ()
                  (let ((value (clim3-gadgets:value (split))))
                    (unless (every #'= value (nth (clim3:current-layout application) known))
                      (classify :changed))
                    (setf (nth (clim3:current-layout application) known) value))))
         (clim3-framebuffer:update-entry entry)
         (loop for (kind argument second third) in operations
               do (ecase kind
                    (:switch
                     (setf (clim3:current-layout application) argument))
                    (:drag
                     (press-and-move argument second)
                     (clim3-framebuffer:handle-button-release entry 1 0)
                     (remember))
                    ;; The drag is given up, unless the layout stays the same.
                    (:switch-in-drag
                     (let ((same-p (eql third (clim3:current-layout application))))
                       (press-and-move argument second)
                       (setf (clim3:current-layout application) third)
                       (clim3-framebuffer:handle-button-release entry 1 0)
                       (when same-p
                         (remember))))
                    (:key
                     (clim3:focus (divider argument))
                     (type-gadget-key entry second)
                     (remember))
                    (:resize
                     (setf size argument)
                     (set-test-entry-size entry size size)))
                  (clim3-framebuffer:update-entry entry)
                  (let ((value (nth (clim3:current-layout application) known)))
                    (holds (equal (clim3-gadgets:value (split)) value))
                    (holds (sizes-fit-p (shown-pane-sizes (split) (orientation))
                                        value
                                        (mapcar (constantly 10) value)
                                        (- size (* 7 (1- (length value)))))))))))))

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

;;; DEFINE-APPLICATION.

(defvar *displayed* '()
  "The names of the panes that were displayed, newest first.")

(defvar *displaying-fails* '()
  "The names of the panes that can not be displayed, and :ERROR or :THROW.")

(defparameter *layouts-of-displays*
  '((all number half asked) (number-only number) (others asked half)))

(defun displays-of-layout (layout)
  (rest (assoc layout *layouts-of-displays*)))

(defun displayer (name)
  (lambda (application)
    (holds (eq application clim3:*application*))
    ;; A pane is displayed before it gets into the window.
    (when (clim3-framebuffer:zone-entries clim3:*port*)
      (holds (eq (null (clim3-ext:parent (clim3:find-pane name)))
                 (not (member name (displays-of-layout
                                    (clim3:current-layout application)))))))
    (push name *displayed*)
    (ecase (second (assoc name *displaying-fails*))
      ((nil) (clim3-gadgets:text (format nil "~(~A~) ~D" name (shown-count application))))
      (:error (error "The pane ~A can not be displayed." name))
      (:throw (throw 'trouble nil)))))

(clim3:define-command count-up () (incf (shown-count clim3:*application*)))

(clim3:define-application displaying-application ()
  ((count :initform 0 :accessor shown-count))
  (:title "Displaying")
  (:command-table (clim3:make-command-table :commands '(count-up clim3:quit)))
  (:panes (number :display (displayer 'number))
          (half :display (displayer 'half) :redisplay :command)
          (asked :display (displayer 'asked) :redisplay :explicit)
          (still (clim3:brick 9 9)))
  (:layouts (all (clim3:vbox* number half asked still))
            (number-only (clim3:vbox* number still))
            (others (clim3:vbox* asked half)))
  (:size 120 90))

(defparameter *display-panes* '(number half asked))

(define-generator gen-display-operation () #'consp
  (frequency (5 (tuple :switch (gen-member 'all 'number-only 'others)))
             (5 (tuple :command))
             (3 (tuple :redisplay (gen-member 'number 'half 'asked)))
             (2 (tuple :fail (gen-member 'number 'half 'asked) (gen-member :error :throw)))
             (3 (tuple :repair))
             (1 (tuple :run-again))))

(defun displayed-text (pane)
  "What PANE shows, or NIL."
  (let ((zone (clim3:child pane)))
    (if zone (clim3-text::chars zone) nil)))

(defun perform-display-operation (application operation)
  "Return true if OPERATION was completed."
  (destructuring-bind (kind &optional a b) operation
    (catch 'trouble
      (handler-case
          (progn
            (ecase kind
              (:switch (setf (clim3:current-layout application) a))
              (:command (count-up) (clim3:redisplay-application application))
              (:redisplay (clim3:redisplay-pane a application))
              (:fail (push (list a b) *displaying-fails*))
              (:repair (setf *displaying-fails* '())))
            t)
        (simple-error () nil)))))

(defproperty frames.panes-are-displayed-when-they-are-seen
    ((operations (list (gen-display-operation) :max-length 25)))
    (:suite :clim3.properties.frames :cost :stateful)
  (let ((application (make-instance 'displaying-application))
        (*displaying-fails* '())
        (*displayed* '())
        (layout 'all)
        (stale (copy-list *display-panes*))
        ;; The count that each pane shows.
        (shown '()))
    (labels ((note-stale (names) (setf stale (union names stale)))
             (check-displayed (candidates completed-p)
               "The panes in CANDIDATES that were stale have been displayed, up to
the first one that failed."
               (let ((names (intersection candidates stale)))
                 (holds (= (length *displayed*)
                           (length (remove-duplicates *displayed*))))
                 (holds (subsetp *displayed* names))
                 (let ((failed (if completed-p '() (list (first *displayed*)))))
                   (holds (every (lambda (name) (assoc name *displaying-fails*)) failed))
                   (when completed-p
                     (holds (subsetp names *displayed*)))
                   (dolist (name (set-difference *displayed* failed))
                     (setf stale (remove name stale))
                     (push (cons name (shown-count application)) shown)))))
             (check-panes ()
               (clim3-framebuffer:update-entries clim3:*port*)
               (holds (eq (clim3:current-layout application) layout))
               (dolist (name *display-panes*)
                 (let ((pane (clim3:find-pane name application))
                       (count (cdr (assoc name shown))))
                   (holds (eq (not (null (clim3-ext:parent pane)))
                              (not (null (member name (displays-of-layout layout))))))
                   (holds (equal (displayed-text pane)
                                 (if count (format nil "~(~A~) ~D" name count) nil))))))
             (perform (operation)
               (destructuring-bind (kind &optional a b) operation
                 (declare (ignore b))
                 (setf *displayed* '())
                 (classify kind)
                 (when (eq kind :command)
                   (note-stale '(number half)))
                 (when (eq kind :redisplay)
                   (note-stale (list a)))
                 (let ((completed-p (perform-display-operation application operation)))
                   (unless completed-p (classify :failed))
                   (check-displayed (case kind
                                      (:switch (if (eq a layout) '() (displays-of-layout a)))
                                      (:command (displays-of-layout layout))
                                      (:redisplay (intersection (list a) (displays-of-layout layout)))
                                      (t '()))
                                    completed-p)
                   (when (and completed-p (eq kind :switch))
                     (setf layout a)))
                 (check-panes)))
             (run ()
               (setf *displayed* '())
               (note-stale '(number half))
               (call-in-running-application
                application
                (lambda (entry)
                  (declare (ignore entry))
                  (check-displayed (displays-of-layout layout) t)
                  (check-panes)
                  (loop until (or (null operations)
                                  (eq (first (first operations)) :run-again))
                        do (perform (pop operations)))))
               (setf *displaying-fails* '())))
      (run)
      (loop while operations
            do (pop operations)
               (run)))))

;;; Classes that inherit from each other.

(clim3:define-application first-framed ()
  ((name :initform "First" :reader framed-name))
  (:panes (one (clim3:brick 10 10)) (two (clim3:brick 10 20)))
  (:layouts (main (clim3:vbox* one two)) (small one)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defclass framed-by-hand (first-framed) ()))

(clim3:define-application second-framed (framed-by-hand)
  ()
  (:title "Another title")
  (:panes (three (clim3:brick 10 40)) (two (clim3:brick 10 80)))
  (:layouts (large (clim3:hbox* one two three)) (small three))
  (:background (clim3:make-color 1.0 0.0 0.0))
  (:documentation "Two panes of its own."))

(clim3:define-application plainly-framed ()
  ()
  (:panes (one (clim3:brick 10 10)) (two (clim3:brick 10 20))))

(defun natural-height (application layout)
  (setf (clim3:current-layout application) layout)
  (let ((height nil))
    (call-in-running-application
     application
     (lambda (entry) (setf height (clim3-framebuffer:height entry))))
    height))

(5am:def-test frames.definitions-are-inherited (:suite :clim3.properties.frames)
  (let ((first (make-instance 'first-framed))
        (second (make-instance 'second-framed))
        (plain (make-instance 'plainly-framed :title "Given")))
    (5am:is (equal '(one two) (clim3:application-panes first)))
    (5am:is (equal '(main small) (clim3:application-layouts first)))
    (5am:is (equal '(three two one) (clim3:application-panes second)))
    (5am:is (equal '(large small main) (clim3:application-layouts second)))
    (5am:is (equal '(:default) (clim3:application-layouts plain)))
    (5am:is (equal '("First Framed" "Another title" "Given")
                   (mapcar #'clim3:application-title (list first second plain))))
    (5am:is (equal "Two panes of its own." (documentation 'second-framed 'type)))
    (5am:is (eq 'large (clim3:current-layout second)))
    (5am:is (equal '(30 10) (list (natural-height first 'main)
                                  (natural-height first 'small))))
    (5am:is (equal '(80 40 90) (list (natural-height second 'large)
                                     (natural-height second 'small)
                                     (natural-height second 'main))))
    (5am:is (= 30 (natural-height plain :default)))))

(5am:def-test frames.wrong-definitions-are-refused (:suite :clim3.properties.frames)
  (loop for options in '(((:pane (one (clim3:sponge))))
                         ((:panes (one (clim3:sponge))) (:panes))
                         ((:panes (one (clim3:sponge)) (one (clim3:sponge))))
                         ((:panes (nil (clim3:sponge))))
                         ((:panes (:one (clim3:sponge))))
                         ((:panes (pi (clim3:sponge))))
                         ((:panes (one)))
                         ((:panes (one :display)))
                         ((:panes (one :display 'list :redisplay :always)))
                         ((:panes (one (clim3:sponge) 'list)))
                         ((:layouts (a (clim3:sponge)) (a (clim3:sponge))))
                         ((:layouts (a (clim3:sponge) (clim3:sponge))))
                         (:panes))
        do (5am:signals error
             (macroexpand-1 `(clim3:define-application refused () () ,@options)))))

;;; The panes that follow their application.

(defun following-table (label)
  (clim3:make-command-table :commands '(probe-none)
                            :menu (list (list label (list "None" 'probe-none)))))

(defclass following-view (clim3:view)
  ((command-table :initarg :command-table :reader clim3:command-table)))

(clim3:define-application following-application ()
  ((views :reader following-views
          :initform (let ((table (following-table "Second")))
                      (list (make-instance 'following-view
                                           :command-table (following-table "First"))
                            (make-instance 'following-view :command-table table)
                            (make-instance 'following-view :command-table table)))))
  (:title "Following")
  (:panes (bar (clim3:menu-bar-pane))
          (title (clim3:title-pane :style (clim3:text-style :free :sans :bold 14)))
          (status (clim3:status-pane :default "Nothing.")))
  (:layouts (all (clim3:vbox* bar title status))
            (status-only (clim3:vbox* status)))
  (:size 200 100))

(define-generator gen-following-operation () #'consp
  (frequency (3 (tuple :status (gen-member nil "" "a" "b" "Nothing.")))
             (3 (tuple :title (gen-member nil "" "a" "b")))
             (3 (tuple :view (gen-integer-in 0 2)))
             (2 (tuple :switch (gen-member 'all 'status-only)))
             (1 (tuple :run-again))))

(defun texts-in (zone)
  (mapcar #'clim3-text::chars (zones-in '(satisfies text-with-chars-p) zone)))

(defun text-with-chars-p (zone)
  (and (compute-applicable-methods #'clim3-text::chars (list zone)) t))

(defproperty frames.following-panes-follow
    ((operations (list (gen-following-operation) :max-length 25)))
    (:suite :clim3.properties.frames :cost :stateful)
  (let ((application (make-instance 'following-application))
        (status nil) (title "Following") (view 0))
    (setf (clim3:current-view application) (first (following-views application)))
    (labels ((pane (name) (clim3:find-pane name application))
             (contents ()
               (loop for name in '(bar title status) collect (clim3:child (pane name))))
             (check ()
               (holds (equal (clim3:application-status application) status))
               (holds (equal (clim3:application-title application) title))
               (holds (equal (texts-in (pane 'status)) (list (or status "Nothing."))))
               (holds (equal (texts-in (pane 'title)) (list (or title ""))))
               (holds (equal (texts-in (pane 'bar))
                             (list (if (zerop view) "First" "Second")))))
             (perform (operation entry)
               (destructuring-bind (kind &optional a) operation
                 (let ((before (contents))
                       (string (if (stringp a) (copy-seq a) a))
                       (expected (list t t t)))
                   (ecase kind
                     (:status
                      (setf (third expected) (equal (or a "Nothing.") (or status "Nothing."))
                            (clim3:application-status application) string
                            status a))
                     (:title
                      (setf (second expected) (equal (or a "") (or title ""))
                            (clim3:application-title application) string
                            title a))
                     (:view
                      (setf (first expected) (eq (zerop a) (zerop view))
                            (clim3:current-view application)
                            (nth a (following-views application))
                            view a))
                     (:switch (setf (clim3:current-layout application) a)))
                   ;; What is the same as before is not even touched.
                   (holds (equal (mapcar #'eq before (contents)) expected))
                   (let ((work (work-of-an-update entry)))
                     (when (and (every #'identity expected) (not (eq kind :switch)))
                       (classify :nothing-changed)
                       (holds (zerop (getf work :layouts)))
                       (holds (zerop (getf work :zones-painted)))))
                   (holds (equal (test-entry-title entry) title)))))
             (run ()
               (call-in-running-application
                application
                (lambda (entry)
                  (clim3-framebuffer:update-entry entry)
                  (mapc #'pane '(bar title status))
                  (check)
                  (loop until (or (null operations)
                                  (eq (first (first operations)) :run-again))
                        do (perform (pop operations) entry)
                           (check))))))
      (run)
      (loop while operations
            do (pop operations)
               (run)))))

(5am:def-test frames.following-panes-need-an-application
    (:suite :clim3.properties.frames)
  (let ((clim3:*application* (make-instance 'listed-application)))
    (5am:signals error (clim3:status-pane))
    (5am:signals error (clim3:title-pane))
    (5am:signals error (clim3:menu-bar-pane))
    (5am:signals error (clim3:command-pane))
    (5am:signals error (clim3:output-pane)))
  (let ((clim3:*application* (make-instance 'following-application)))
    (5am:signals error (clim3:status-pane :default nil))
    (5am:signals error (clim3:command-pane :prompt nil))
    (5am:signals error (clim3:command-pane :transcript-lines 0))
    (5am:signals error (clim3:output-pane :lines 0))
    (5am:signals error (clim3:output-pane :limit 0))
    (5am:signals error (setf (clim3:application-status clim3:*application*) :no-string))
    (5am:signals error (setf (clim3:application-title clim3:*application*) :no-string))))

;;; A whole application, with typed commands and a place for the output.

(clim3:define-command square ((number integer))
  (format t "~D~%" (* number number)))

(clim3:define-application squares () ()
  (:command-table (clim3:make-command-table :commands '(square clim3:quit)))
  (:panes (results (clim3:output-pane))
          (input (clim3:command-pane :prompt "Do" :transcript-lines 3))))

(clim3:define-application plain-squares (squares) ()
  (:panes (input (clim3:interactor-pane :command-prompt "Do" :focused-p t
                                        :transcript-lines 3))))

(defun pane-lines (application name)
  (let ((pane (clim3:find-pane name application)))
    (mapcar #'first (shown-answers (first (zones-in 'clim3:transcript pane))))))

(defun type-in-application (string &key (enter-p t))
  "Type into the main window, without putting the focus anywhere."
  (let* ((window (clim3-application::main-window clim3:*application*))
         (entry (clim3-framebuffer:find-zone-entry clim3:*port* window)))
    (holds (typep (clim3:focused-zone window) 'clim3:typed-field))
    (clim3-framebuffer:handle-text-input entry string)
    (when enter-p
      (type-keystroke entry '(#\Return)))))

(defproperty frames.typed-commands-stay-with-their-application
    ((number (gen-integer-in 0 99)) (other (gen-integer-in 0 99))
     (posted (gen-integer-in 0 99)) (plain-p (gen-boolean)))
    (:suite :clim3.properties.frames :cost :stateful)
  "While one command is half typed, another application runs on the same port.
It posts a question to the first one. Both fields and both outputs stay separate."
  (let ((port (make-instance 'scripted-port))
        (outer (make-instance 'squares))
        (inner (make-instance (if plain-p 'plain-squares 'squares)))
        (*standard-output* (make-string-output-stream)))
    (flet ((ask ()
             (holds (eq clim3:*application* outer))
             (holds (null clim3-ext:*input-context*))
             (format t "Got ~D~%" (clim3:accept 'integer :prompt "Which"))))
      (setf (scripted-port-script port)
            (list (lambda ()
                    (type-in-application "squ" :enter-p nil)
                    (clim3:run-application inner :port port))
                  (lambda ()
                    (holds (eq clim3:*application* inner))
                    (let ((window (clim3-application::main-window inner)))
                      (clim3-framebuffer:handle-pointer-position
                       (clim3-framebuffer:find-zone-entry port window) 5 5)
                      (holds (eq (clim3-ext:pointer-window port) window)))
                    (let ((target (clim3:find-application 'squares :port port)))
                      (holds (eq target outer))
                      (holds (clim3:call-in-application target #'ask)))
                    (handle-posted-events port)
                    (holds (eq clim3:*application* inner))
                    (type-in-application (format nil "square ~D" other)))
                  (lambda () (type-in-application (format nil "~D" posted)))
                  (lambda () (type-in-application "quit"))
                  (lambda () (type-in-application (format nil "are ~D" number)))
                  (lambda () (type-in-application "quit"))))
      (clim3:run-application outer :port port))
    (holds (equal (pane-lines outer 'input)
                  (list (format nil "Which: ~D" posted)
                        (format nil "Do: square ~D" number) "Do: quit")))
    (holds (equal (pane-lines inner 'input)
                  (list (format nil "Do: square ~D" other) "Do: quit")))
    (holds (equal (pane-lines outer 'results)
                  (list (format nil "Got ~D" posted) (format nil "~D" (* number number)))))
    (holds (equal (pane-lines inner 'results) (list (format nil "~D" (* other other)))))
    (holds (equal (get-output-stream-string *standard-output*) ""))))

(clim3:define-application compact-squares (squares) ()
  (:panes (results (clim3:output-pane :lines 2 :limit 3)))
  (:layouts (both (clim3:vbox* results input)) (compact input)))

(defproperty frames.only-a-shown-output-pane-gets-the-output
    ((operations (list (tuple (gen-boolean) (gen-integer-in 0 99))
                       :min-length 1 :max-length 8)))
    (:suite :clim3.properties.frames :cost :stateful)
  (let ((application (make-instance 'compact-squares))
        (port (make-instance 'scripted-port))
        (input '()) (results '()))
    (labels ((check ()
               (holds (equal (pane-lines application 'input) input))
               (holds (equal (pane-lines application 'results) (last results 3))))
             (perform (both-p number)
               (check)
               (classify (if both-p :both :compact))
               (setf (clim3:current-layout application) (if both-p 'both 'compact))
               (let ((line (format nil "square ~D" number))
                     (answer (format nil "~D" (* number number))))
                 (setf input (append input (list (format nil "Do: ~A" line))))
                 (if both-p
                     (setf results (append results (list answer)))
                     (setf input (append input (list answer))))
                 (type-in-application line))))
      (setf (scripted-port-script port)
            (append (loop for operation in operations
                          collect (let ((operation operation))
                                    (lambda () (apply #'perform operation))))
                    (list #'check (lambda () (type-in-application "quit")))))
      (clim3:run-application application :port port))))

(clim3:define-application varying-results ()
  ((limit :initarg :limit :accessor output-limit))
  (:panes (results :display
                   (lambda (app) (clim3:output-pane :limit (output-limit app))))))

(defproperty frames.an-update-changes-the-limit-of-the-output
    ((old (gen-member nil 2 5)) (new (gen-member nil 1 3)))
    (:suite :clim3.properties.frames)
  (let ((application (make-instance 'varying-results :limit old)))
    (call-in-running-application
     application
     (lambda (entry)
       (let ((stream (clim3:interactor-stream application)) (lines '()))
         (labels ((check ()
                    (clim3-framebuffer:update-entry entry)
                    (holds (eq stream (clim3:interactor-stream application)))
                    (holds (equal lines (pane-lines application 'results))))
                  (trim-to (limit)
                    (when limit (setf lines (last lines limit))))
                  (output (line)
                    (write-line line stream)
                    (setf lines (append lines (list line)))
                    (trim-to (output-limit application))))
           (mapc #'output '("one" "two" "three" "four"))
           (check)
           (setf (output-limit application) new)
           (clim3:redisplay-pane 'results)
           (trim-to new)
           (check)
           (mapc #'output '("five" "six"))
           (check)))))))

;;; The browser of a package.

(defun browser-entry (application name)
  (find name (clim3-browser::entries application)
        :key #'clim3-browser::object :test #'string=))

(5am:def-test frames.the-browser-shows-what-is-chosen (:suite :clim3.properties.frames)
  (let ((application (make-instance 'clim3-browser:browser
                                    :entries (clim3-browser::package-entries '#:clim3)))
        (port (make-instance 'scripted-port))
        (seen '()))
    (flet ((note ()
             (clim3-framebuffer:update-entries port)
             (let ((window (clim3-application::main-window application)))
               (push (list (clim3:current-layout application)
                           (clim3:application-status application)
                           (length (zones-in 'clim3:standard-presentation window))
                           (second (view-position
                                    (clim3-ext:parent
                                     (clim3-ext:parent
                                      (clim3:find-pane 'clim3-browser::entries application))))))
                     seen))))
      (setf (scripted-port-script port)
            (list #'note
                  (lambda ()
                    (clim3:scroll-to
                     (clim3-ext:parent
                      (clim3-ext:parent
                       (clim3:find-pane 'clim3-browser::entries application)))
                     nil 100))
                  (supply-action (list 'clim3-browser::choose-entry
                                       (browser-entry application "ZONE")))
                  #'note
                  (supply-action 'clim3-browser::show-list)
                  #'note
                  (supply-action 'clim3-browser::show-all)
                  #'note
                  (lambda () (clim3:exit-application application))))
      (clim3:run-application application :port port))
    (let ((count (length (clim3-browser::entries application))))
      (5am:is (equal `((clim3-browser::both nil ,count 0)
                       (clim3-browser::both "zone is chosen." ,count 100)
                       (clim3-browser::list-only "zone is chosen." ,count 0)
                       (clim3-browser::both "zone is chosen." ,count 100))
                     (reverse seen))))))

;;; What the panes for prompts show, while requests come and go in every way, in
;;; applications that run inside each other. A scope is a list of its kind, its
;;; application, and its prompt; the innermost one is first. The third element of the
;;; scope of a command loop is true while that waits for an argument.

(defvar *scopes*)

(defclass prompting-application (clim3:paned-application) ()
  (:default-initargs
   :command-table (clim3:make-command-table :commands '(prompt-ask))))

(clim3:define-command prompt-ask ((number integer))
  (declare (ignore number)))

(defclass part-request (clim3:input-context) ())

(defmethod clim3-ext:part-request-p ((context part-request))
  t)

(defmethod clim3-ext:pane-names append ((application prompting-application))
  '(object documentation plain all))

(defmethod clim3-ext:make-pane ((application prompting-application) pane-name)
  (ecase pane-name
    (object (clim3:vbrick 20 (clim3:present 5)))
    (documentation (clim3:pointer-documentation-pane))
    (plain (clim3:prompt-pane :default "Nothing."))
    (all (clim3:prompt-pane :command-loop-p t))))

(defun activation (application)
  "The scopes of what APPLICATION does last, innermost first, and as the last one the
scope that it began with."
  (loop for scope in (member application *scopes* :key #'second)
        collect scope
        until (member (first scope) '(:loop :posted))))

(defun expected-prompt (application command-loop-p)
  "The second value is true if there is a request, with a prompt or without one."
  (let ((requests
          (loop for (kind nil prompt) in (activation application)
                append (ecase kind
                         ((:question :command) (list (list kind prompt)))
                         ((:part :posted) '())
                         (:loop (if prompt
                                    (list (list :question
                                                (clim3-command::argument-prompt
                                                 'prompt-ask
                                                 (first (clim3-ext:command-parameters
                                                         'prompt-ask))))
                                          (list :command nil))
                                    (list (list :command nil))))))))
    (if (and (= (length requests) 1) (eq (caar requests) :command) (not command-loop-p))
        nil
        (second (first requests)))))

(defun asked-in-a-field-p (application)
  "The argument of a command has a field, which shows the prompt."
  (let ((scope (find :part (activation application) :key #'first :test-not #'eq)))
    (and (eq (first scope) :loop) (third scope))))

(defun check-prompts ()
  "The first pane that can shows the prompt. The default is there if nothing is asked for."
  (dolist (application (remove-duplicates (mapcar #'second *scopes*)))
    (let ((shown-p (asked-in-a-field-p application)))
      (loop for (name command-loop-p default) in '((plain nil "Nothing.") (all t ""))
            for prompt = (if shown-p nil (expected-prompt application command-loop-p))
            for asked-p = (expected-prompt application nil)
            do (holds (equal (shown-text (clim3:find-pane name application))
                             (or prompt (if asked-p "" default))))
               (when prompt (setf shown-p t))))))

(define-generator gen-prompt-operation () #'consp
  (frequency (4 (tuple :ask))
             (3 (tuple :answer))
             (2 (tuple :reply))
             (2 (tuple :abort))
             (3 (tuple :question (gen-integer-in 0 9)))
             (2 (tuple :command (gen-member nil "What next?")))
             (2 (tuple :part))
             (2 (tuple :leave))
             (2 (tuple :post (gen-natural)))
             (2 (tuple :run))
             (1 (tuple :exit))
             (2 (tuple :point (gen-boolean)))))

(defun wait-in-scope (kind prompt)
  "Ask for something of that KIND until it is there or something else happens."
  (let ((*scopes* (acons kind (list clim3:*application* prompt) *scopes*)))
    (catch 'leave-scope
      (ecase kind
        (:question (clim3:with-input-context ('string :prompt prompt)
                     (clim3:event-loop clim3:*port*)))
        (:command (clim3:with-input-context ('clim3:command :prompt prompt)
                    (clim3:event-loop clim3:*port*)))
        (:part (let ((clim3-ext:*input-context*
                       (cons (make-instance 'part-request
                                            :type (clim3:ptype 'symbol) :tag 'part
                                            :prompt "This is only a part.")
                             clim3-ext:*input-context*)))
                 (clim3:event-loop clim3:*port*)))))))

(defun run-prompting-application (port)
  (let* ((application (make-instance 'prompting-application))
         (*scopes* (cons (list :loop application nil) *scopes*)))
    (clim3:run-application application :port port)))

(defun note-waiting (scope waiting-p)
  (when (eq (first scope) :loop)
    (setf (third scope) waiting-p)))

(defun perform-prompt-operation (port kind &optional argument)
  (let ((applications (remove-duplicates (mapcar #'second *scopes*)))
        (activation (activation clim3:*application*))
        (loop-scope (find :loop *scopes* :key #'first)))
    (classify (list kind (first (first *scopes*)) (min 3 (length applications))))
    (ecase kind
      (:ask (note-waiting (find-if (lambda (scope) (member (first scope) '(:command :loop)))
                                   activation)
                          t)
       (clim3:supply 'prompt-ask 'clim3:command))
      (:answer (note-waiting (alexandria:lastcar activation) nil)
       (clim3:supply 1))
      (:reply (clim3:supply "text"))
      ;; In a posted function this does not abandon the command that is waiting.
      (:abort (note-waiting (find-if (lambda (scope) (member (first scope) '(:loop :posted)))
                                     *scopes*)
                            nil)
       (clim3:abort))
      (:question (wait-in-scope :question (format nil "Question ~D" argument)))
      (:command (wait-in-scope :command argument))
      (:part (wait-in-scope :part nil))
      (:leave (when (member (first (first *scopes*)) '(:question :command :part))
                (throw 'leave-scope nil)))
      (:post
       (let ((application (nth (mod argument (length applications)) applications)))
         (clim3:call-in-application
          application
          (lambda ()
            (let ((*scopes* (cons (list :posted application) *scopes*)))
              (wait-in-scope :question "Posted"))))
         (handle-posted-events port)))
      (:run (when (< (length applications) 3)
              (run-prompting-application port)))
      (:exit (clim3:exit-application (second loop-scope)))
      (:point (clim3-framebuffer:handle-pointer-position
               (first (clim3-framebuffer:zone-entries port))
               5 (if argument 5 45))))))

(defproperty frames.prompts-follow-the-requests
    ((operations (list (gen-prompt-operation) :max-length 14)))
    (:suite :clim3.properties.frames :cost :stateful)
  (let ((port (make-instance 'scripted-port)) (*scopes* '()))
    (setf (scripted-port-script port)
          (append (loop for operation in operations
                        collect (let ((operation operation))
                                  (lambda ()
                                    (check-prompts)
                                    (apply #'perform-prompt-operation port operation))))
                  (list #'check-prompts)))
    (call-with-application-list
     (lambda ()
       (catch 'end-of-script
         (run-prompting-application port))))))

(5am:def-test frames.prompt-panes-need-an-application (:suite :clim3.properties.frames)
  (5am:signals error (clim3:prompt-pane))
  (let ((clim3:*application* (make-instance 'clim3:paned-application)))
    (5am:signals error (clim3:prompt-pane :default nil))
    (5am:is (equal (shown-text (clim3:prompt-pane :default "Nothing.")) "Nothing."))))
