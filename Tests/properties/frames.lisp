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
