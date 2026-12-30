(cl:in-package #:clim3-properties)

;;; Dialogs. The model is a table from the ids of the fields to their contents: only what
;;; the user does to the field with the focus changes it, and the rest follows from it.

(defvar *body-count* 0)

(defun current-dialog ()
  clim3-application::*dialog*)

(defun dialog-entries (&optional (dialog (current-dialog)))
  (clim3-application::shown-entries dialog))

(defun entry-field (entry)
  (clim3-application::control entry))

(defun dialog-root ()
  "The window or other root that the fields of the current dialog are in."
  (clim3-ext:root-zone (entry-field (first (dialog-entries)))))

(defun focused-dialog-entry ()
  (find (clim3:focused-zone (dialog-root)) (dialog-entries) :key #'entry-field))

(defun entry-reading (entry)
  (clim3-presentation::read-contents (clim3-application::entry-type entry)
                                     (clim3-application::entry-elements entry)))

(defun entry-blank-p (entry)
  (clim3-presentation::blank-p (clim3-application::entry-elements entry)))

(defun expected-entry-objects (entry)
  "A list of the object of ENTRY, or NIL if it has none."
  (let ((reading (entry-reading entry)))
    (cond ((and (entry-blank-p entry) (not (clim3-application::required-p entry))) '())
          ((clim3-presentation::failure reading) '())
          (t (list (clim3-presentation::object reading))))))

(defun expected-values (dialog)
  (loop for entry in (dialog-entries dialog)
        for objects = (expected-entry-objects entry)
        append (if objects (list (clim3-application::id entry) (first objects)) '())))

(defun entry-unfinished-p (entry)
  (and (null (expected-entry-objects entry))
       (or (clim3-application::required-p entry) (not (entry-blank-p entry)))))

;;; The number of fields, and the type of one of them, depend on the first field.
(defun dialog-body (dependent-p)
  (incf *body-count*)
  (let ((count (if dependent-p (clim3:field-value 'count 0) 0)))
    (list (clim3:field 'count '(integer :low 0 :high 9) :prompt "Count" :default 1)
          (loop for index below (min count 3)
                collect (clim3:field (list 'person index) 'typed-name :style :text
                                     :prompt (format nil "Person ~D" index)))
          (clim3:field 'limit (if (> count 1) 'typed-name 'integer) :style :text
                              :prompt "Limit")
          (clim3:field 'note 'typed-name :style :text :required nil))))

(defun expected-ids (dependent-p)
  (append '(count)
          (loop for index below (if dependent-p (min (clim3:field-value 'count 0) 3) 0)
                collect (list 'person index))
          '(limit note)))

(defun refuse-two ()
  (if (eql 2 (clim3:field-value 'count))
      '(("There can not be two." count))
      '()))

(defun dialog-step-p (step)
  (and (consp step)
       (member (first step) '(:type :key :supply :finish :set :focus))
       t))

(define-generator gen-dialog-step () #'dialog-step-p
  (frequency (10 (tuple :type (gen-integer-in 0 (1- (length *typed-pieces*)))))
             (8 (tuple :key (gen-member '(#\Tab) '(#\Tab :shift) '(#\Return) '(#\Backspace)
                                        '(:left) '(#\z :control))))
             (4 (tuple :supply (gen-integer-in 0 (1- (length *supplied-objects*)))))
             (4 (tuple :set (gen-integer-in 0 9)))
             (3 (tuple :focus (gen-natural)))
             (1 (tuple :finish))))

(defun perform-dialog-step (step)
  (destructuring-bind (kind &optional argument) step
    (ecase kind
      (:type (clim3-framebuffer:handle-text-input
              (edge-entry) (elt *typed-pieces* argument)))
      (:key (apply #'press-key argument))
      (:supply (supply-for-typing (elt *supplied-objects* argument)))
      (:set (setf (clim3:field-value 'count) argument))
      (:focus (let ((entries (dialog-entries)))
                (clim3:focus (entry-field (elt entries (mod argument (length entries)))))))
      (:finish (holds (null (clim3:finish-dialog)))))))

(defun dialog-texts (dialog)
  "A list with the id, the contents, and the zone of each field that there has ever been."
  (loop for entry being the hash-values of (clim3-application::entries dialog)
        collect (list (clim3-application::id entry)
                      (clim3-application::entry-elements entry)
                      (entry-field entry))))

(defun check-dialog-state ()
  (let ((focused (focused-dialog-entry))
        (request (clim3-ext:current-request)))
    (holds (typep request 'clim3-application::dialog-request))
    (holds (eq (clim3-application::field request) (and focused (entry-field focused))))
    (dolist (entry (dialog-entries))
      (let* ((field (entry-field entry))
             (elements (clim3-gadgets:text-elements field))
             (failure (clim3-presentation::failure (entry-reading entry))))
        (holds (equalp (coerce elements 'list)
                       (coerce (clim3-application::entry-elements entry) 'list)))
        (holds (equal (expected-entry-objects entry)
                      (clim3-application::entry-objects entry)))
        ;; What is wrong is marked everywhere, except what is only missing.
        (unless (eq entry focused)
          (holds (eq (not (null (clim3-gadgets:wrong-range field)))
                     (and failure
                          (or (not (entry-blank-p entry))
                              (and (clim3-application::required-p entry)
                                   (clim3-application::finish-requested-p
                                    (current-dialog))))))
                 "~S is marked wrongly." (clim3-application::id entry)))))))

(defun cancels-p (step)
  "True if STEP presses the button that cancels the dialog, because that has the focus."
  (and (equal step '(:key (#\Return)))
       (eq (clim3:focused-zone (edge-window))
           (second (clim3-application::buttons
                    (first (zones-in 'clim3-application::return-mark (edge-window))))))))

(defproperty dialogs.only-the-contents-matter
    ((dependent-p (gen-boolean)) (check-p (gen-boolean))
     (steps (list (gen-dialog-step) :max-length 16)))
    (:suite :clim3.properties.dialogs :cost :stateful)
  (with-edges ()
    (clim3:focus (content-field))
    (let* ((*body-count* 0)
           (dialog nil)
           (cancelled-p nil)
           (result
             (run-script
              (append
               (loop for step in steps
                     collect
                     (let ((step step))
                       (lambda ()
                         (setf dialog (current-dialog))
                         (let ((before (dialog-texts dialog))
                               (count (clim3:field-value 'count))
                               (focused-before (focused-dialog-entry))
                               (evaluations *body-count*))
                           (classify (list (first step) dependent-p))
                           (setf cancelled-p (cancels-p step))
                           (perform-dialog-step step)
                           (settle)
                           (check-dialog-state)
                           (holds (equal (expected-ids dependent-p)
                                         (mapcar #'clim3-application::id
                                                 (dialog-entries))))
                           (cond ((not dependent-p)
                                  ;; Except for the one that (SETF FIELD-VALUE) causes.
                                  (unless (eq (first step) :set)
                                    (holds (= evaluations *body-count*))))
                                 ((eql count (clim3:field-value 'count))
                                  (unless (eq (first step) :set)
                                    (holds (= evaluations *body-count*) "After ~S." step)))
                                 (t
                                  (holds (= (1+ evaluations) *body-count*) "After ~S." step)))
                           (loop for (id elements field) in before
                                 for entry = (clim3-application::find-dialog-entry dialog id)
                                 do (when (and field (entry-field entry))
                                      (holds (eq field (entry-field entry))))
                                    (unless (or (eq entry focused-before)
                                                (and (eq (first step) :set) (eq id 'count)))
                                      (holds (equalp elements
                                                     (clim3-application::entry-elements
                                                      entry))
                                             "~S has changed after ~S." id step)))))))
               (list (lambda ()
                       (setf dialog (current-dialog))
                       (clim3:finish-dialog)
                       (holds (or (some #'entry-unfinished-p (dialog-entries))
                                  (and check-p (refuse-two)))))))
              (lambda ()
                (clim3:accept-values (lambda () (dialog-body dependent-p))
                                     :check (if check-p #'refuse-two nil))))))
      (classify (cond (cancelled-p :cancelled) ((consp result) :finished) (t :not-finished)))
      (when cancelled-p
        (holds (equal result '(nil nil))))
      (when (and (consp result) (not cancelled-p))
        (holds (eq t (second result)))
        (holds (equal (first result) (expected-values dialog)))
        (holds (notany #'entry-unfinished-p (dialog-entries dialog)))
        (when check-p
          (holds (not (eql 2 (getf (first result) 'count))))))
      (settle)
      (holds (null clim3-ext:*input-context*))
      (holds (null (clim3-ext:layers (edge-window))))
      (holds (null (current-dialog)))
      (holds (eq (content-field) (clim3:focused-zone (edge-window)))))))

;;; Return, in a field with a value, goes to the next one without a value, around the end.
(defproperty dialogs.return-goes-to-what-is-missing
    ((missing (list (gen-boolean) :min-length 1 :max-length 6)) (start (gen-natural)))
    (:suite :clim3.properties.dialogs)
  (with-edges ()
    (let* ((count (length missing))
           (start (mod start count))
           (expected (if (elt missing start)
                         start
                         (loop for distance from 1 below count
                               for index = (mod (+ start distance) count)
                                 thereis (and (elt missing index) index))))
           (result (run-script
                    (list (lambda ()
                            (press-key #\Return)
                            (settle)
                            (holds expected)
                            (holds (eql expected (clim3-application::id
                                                  (focused-dialog-entry))))))
                    (lambda ()
                      (clim3:accepting-values (:initial-focus start)
                        (loop for missing-p in missing
                              for index from 0
                              collect (if missing-p
                                          (clim3:field index 'integer)
                                          (clim3:field index 'integer :default index))))))))
      (classify (cond ((null expected) :finished) ((= expected start) :stays) (t :moves)))
      (holds (eq (null expected) (consp result))))))

;;; However it is left, nothing remains, and only Done gives values.
(defproperty dialogs.nothing-is-left-behind
    ((ending (gen-member :escape :cancel :finish :throw :close :error)) (nested-p (gen-boolean)))
    (:suite :clim3.properties.dialogs)
  (with-edges (:window-count 2)
    (let ((window (edge-window))
          (field (content-field)))
      (clim3:focus field)
      (flet ((ask ()
               (clim3:accepting-values (:window window)
                 (clim3:field 'number 'integer :default 5)))
             (leave ()
               (ecase ending
                 (:escape (press-key #\Esc))
                 (:cancel (clim3:cancel-dialog))
                 (:finish (press-key #\Return))
                 (:throw (throw 'end-of-script :left))
                 (:close (clim3-application::forget-window clim3:*application* window)
                  (clim3:disconnect window clim3:*port*)
                  ;; The dialog hears of it by an event.
                  (settle))
                 (:error (error "This is a test.")))))
        (let* ((outer-goes-on-p nil)
               (result
                 (run-script
                  (append (if nested-p (list #'ask) '())
                          (list #'leave)
                          ;; The outer dialog goes on after the inner one.
                          (if (and nested-p (member ending '(:escape :cancel :finish)))
                              (list (lambda ()
                                      (setf outer-goes-on-p t)
                                      (check-dialog-state)
                                      (press-key #\Return)))
                              '()))
                  (lambda ()
                    (handler-case (ask)
                      (simple-error () :failed))))))
          (cond ((member ending '(:throw))
                 (holds (eq result :left)))
                ((eq ending :error)
                 (holds (equal result '(:failed))))
                (nested-p
                 (holds (eq outer-goes-on-p (not (eq ending :close))))
                 (when outer-goes-on-p
                   (holds (equal result '((number 5) t)))))
                (t
                 (holds (equal result (if (eq ending :finish) '((number 5) t) '(nil nil))))))))
      (settle)
      (holds (null (current-dialog)))
      (holds (null clim3-ext:*input-context*))
      (holds (null (clim3-ext:layers window)))
      (unless (eq ending :close)
        (holds (eq field (clim3:focused-zone window)))))))

;;; The same in the places that leave the rest of the application alone.

(defun press-key-in-dialog (&rest keystroke)
  (type-keystroke (edge-entry (dialog-root)) keystroke))

(defun call-with-dialog-place (function)
  "Call FUNCTION with a place in the main window, and with a function that takes the place out
of the window."
  (let* ((window (edge-window))
         (place (clim3:dialog-place))
         (content (shiftf (clim3:child window) nil))
         (box (clim3:vbox (list content place))))
    (setf (clim3-application::port clim3:*application*) clim3:*port*)
    (setf (clim3:child window) box)
    (settle)
    (funcall function place
             (lambda () (setf (clim3:children box) (remove place (clim3:children box)))))))

(defproperty dialogs.every-place-is-left-clean
    ((kind (gen-member :edge :window :place))
     (ending (gen-member :escape :cancel :finish :throw :lost :supply))
     (nested-p (gen-boolean)))
    (:suite :clim3.properties.dialogs)
  (with-edges ()
    (call-with-dialog-place
     (lambda (zone remove-place)
       (let ((window (edge-window))
             (field (content-field))
             (place (if (eq kind :place) zone kind))
             (outer-goes-on-p nil))
         (clim3:focus field)
         (labels ((ask ()
                    (clim3:accepting-values (:place place :title "Test")
                      (clim3:field 'number 'integer :default 5)))
                  (ask-with-request ()
                    (clim3:with-input-context ('typed-name)
                      (ask)))
                  (leave ()
                    (holds (null (clim3-application::input-layer)))
                    (holds (eq (eq window (dialog-root)) (not (eq kind :window))))
                    (check-dialog-state)
                    (ecase ending
                      (:escape (press-key-in-dialog #\Esc))
                      (:cancel (clim3:cancel-dialog))
                      (:finish (press-key-in-dialog #\Return))
                      (:throw (throw 'end-of-script :left))
                      (:lost
                       (ecase kind
                         (:edge (clim3-application::forget-window clim3:*application* window)
                          (clim3:disconnect window clim3:*port*))
                         (:window (clim3:window-close-requested clim3:*application*
                                                                (dialog-root)))
                         (:place (funcall remove-place)))
                       (settle))
                      (:supply
                       (supply-for-typing
                        (find-if (lambda (object)
                                   (clim3:ptypep object (clim3:ptype 'typed-name)))
                                 *supplied-objects*))))))
           (let ((result
                   (run-script
                    (append (if nested-p (list #'ask) '())
                            (list #'leave)
                            (if (and nested-p
                                     (or (member ending '(:escape :cancel :finish))
                                         (and (eq ending :lost) (eq kind :window))))
                                (list (lambda ()
                                        (setf outer-goes-on-p t)
                                        (settle)
                                        (check-dialog-state)
                                        (press-key-in-dialog #\Return)))
                                '()))
                    #'ask-with-request)))
             (classify (list kind ending nested-p))
             (cond ((eq ending :throw) (holds (eq result :left)))
                   ((eq ending :supply)
                    (holds (clim3:ptypep (first result) (clim3:ptype 'typed-name))))
                   ((or outer-goes-on-p (eq ending :finish))
                    (holds (equal result '((number 5) t))))
                   (t (holds (equal result '(nil nil))))))
           (settle)
           (holds (null (current-dialog)))
           (holds (null clim3-ext:*input-context*))
           (holds (null clim3-application::*questions*))
           (holds (null (clim3-ext:layers window)))
           (holds (null (clim3:child zone)))
           (unless (and (eq ending :lost) (eq kind :edge))
             (holds (equal (list window)
                           (clim3-application::windows clim3:*application*)))
             (holds (eq field (clim3:focused-zone window))))))))))

;;; The application can update its layout while a dialog is in it.
(defproperty dialogs.an-update-leaves-the-place-alone
    ((numbers (list (gen-integer-in 0 5) :min-length 1 :max-length 4)))
    (:suite :clim3.properties.dialogs)
  (with-edges ()
    (let ((window (edge-window))
          (wrap (clim3:wrap))
          (place nil)
          (checked-p nil))
      (flet ((show (label)
               (clim3:update wrap
                 (clim3:vbox (list (clim3-gadgets:text (princ-to-string label))
                                   (clim3:dialog-place))))
               (settle)))
        (setf (clim3:child window) nil)
        (setf (clim3:child window) wrap)
        (show 0)
        (setf place (first (zones-in 'clim3:dialog-place window)))
        (let ((result
                (run-script
                 (list (lambda ()
                         (clim3-framebuffer:handle-text-input (edge-entry) "7")
                         (dolist (number numbers)
                           (show number)
                           (holds (eq place (first (zones-in 'clim3:dialog-place window))))
                           (holds (eq window (dialog-root)))
                           (check-dialog-state)
                           (holds (focused-dialog-entry)))
                         (setf checked-p t)
                         (press-key #\Return)))
                 (lambda ()
                   (clim3:accepting-values (:place place)
                     (clim3:field 'number 'integer))))))
          (holds checked-p)
          (holds (equal result '((number 7) t))))))))

;;; What belongs together must not be at the two ends of a wide window.
(defproperty dialogs.the-parts-stay-together
    ((kind (gen-member :edge :window :place)) (width (gen-integer-in 500 5120))
     (height (gen-integer-in 400 1440)))
    (:suite :clim3.properties.dialogs)
  (with-edges (:width width :height height)
    (call-with-dialog-place
     (lambda (zone remove-place)
       (declare (ignore remove-place))
       (let ((checked-p nil))
         (run-script
          (list (lambda ()
                  (when (eq kind :window)
                    (set-test-entry-size (edge-entry (dialog-root)) width height))
                  (settle)
                  (let ((field (entry-field (first (dialog-entries))))
                        (mark (first (zones-in 'clim3-application::return-mark
                                               (dialog-root)))))
                    (loop for start in (multiple-value-list (zone-origin field))
                          for end in (multiple-value-list (zone-origin mark))
                          do (holds (< (abs (- end start)) 400))))
                  (setf checked-p t)
                  (clim3:cancel-dialog)))
          (lambda ()
            (clim3:accepting-values (:place (if (eq kind :place) zone kind) :title "Test")
              (clim3:field 'number 'integer))))
         (holds checked-p))))))

;;; The window can get any size at any time.
(defproperty dialogs.what-has-the-focus-can-be-seen
    ((kind (gen-member :edge :window :place)) (count (gen-integer-in 1 12))
     (steps (list (frequency (1 (gen-integer-in 100 700)) (3 (gen-member :next :previous)))
                  :min-length 1 :max-length 20)))
    (:suite :clim3.properties.dialogs)
  (with-edges (:width 500 :height 700)
    (call-with-dialog-place
     (lambda (zone remove-place)
       (declare (ignore remove-place))
       ;; The place gets all of the window.
       (setf (clim3:children (clim3-ext:parent zone)) (list zone))
       (let ((checked-p nil))
         (run-script
          (append
           (loop for step in steps
                 collect
                 (let ((step step))
                   (lambda ()
                     (case step
                       (:next (press-key-in-dialog #\Tab))
                       (:previous (press-key-in-dialog #\Tab :shift))
                       (t (set-test-entry-size (edge-entry (dialog-root)) 500 step)))
                     (settle)
                     (let* ((focused (clim3:focused-zone (dialog-root)))
                            (viewport (loop for zone = focused then (clim3-ext:parent zone)
                                            until (typep zone
                                                         'clim3-gadgets::overflow-viewport)
                                            finally (return zone)))
                            (top (nth-value 1 (zone-origin focused)))
                            (viewport-top (nth-value 1 (zone-origin viewport))))
                       (holds (<= viewport-top top))
                       (holds (<= (+ top (clim3:height focused))
                                  (+ viewport-top (clim3:height viewport))))
                       (holds (<= (+ viewport-top (clim3:height viewport))
                                  (clim3:height (dialog-root)))))
                     (setf checked-p t))))
           (list #'clim3:cancel-dialog))
          (lambda ()
            (clim3:accepting-values (:place (if (eq kind :place) zone kind) :title "Test")
              (loop for index below count
                    collect (clim3:field index 'integer)))))
         (holds checked-p))))))

;;; The user can have scrolled away from it.
(5am:test (dialogs.a-smaller-view-does-not-go-back :suite :clim3.properties.dialogs)
  (with-edges (:width 500 :height 300)
    (run-script
     (list (lambda ()
             (settle)
             (let ((viewport (first (zones-in 'clim3-gadgets::overflow-viewport
                                              (dialog-root)))))
               (clim3:scroll-to viewport nil 200)
               (settle)
               (set-test-entry-size (edge-entry) 500 220)
               (settle)
               (5am:is (= 200 (clim3-ext:scroll-position viewport :vertical)))
               (clim3:cancel-dialog))))
     (lambda ()
       (clim3:accepting-values (:place :edge)
         (loop for index below 12
               collect (clim3:field index 'integer)))))))

;;; A dialog at the edge goes to another window with everything in it.
(defproperty dialogs.an-edge-moves-with-its-texts
    ((pieces (list (gen-integer-in 0 (1- (length *typed-pieces*))) :max-length 6)))
    (:suite :clim3.properties.dialogs)
  (with-edges (:window-count 2)
    (let ((windows (copy-list *edge-windows*))
          (moved-p nil))
      (run-script
       (list (lambda ()
               (let* ((dialog (current-dialog))
                      (before (dialog-root))
                      (focused (find before windows)))
                 (holds focused)
                 (dolist (piece pieces)
                   (clim3-framebuffer:handle-text-input
                    (edge-entry before) (elt *typed-pieces* piece)))
                 (settle)
                 (let ((texts (dialog-texts dialog))
                       (entry (find-if (lambda (entry)
                                         (eq (entry-field entry) (clim3:focused-zone before)))
                                       (dialog-entries))))
                   (clim3-application::forget-window clim3:*application* before)
                   (clim3:disconnect before clim3:*port*)
                   (settle)
                   (holds (eq dialog (current-dialog)))
                   (holds (eq (dialog-root) (first (remove before windows))))
                   (holds (equalp texts (dialog-texts dialog)))
                   (holds (eq (entry-field entry) (clim3:focused-zone (dialog-root))))
                   (setf moved-p t)))))
       (lambda ()
         (clim3:accepting-values (:place :edge)
           (clim3:field 'first 'typed-name :style :text)
           (clim3:field 'second 'integer))))
      (holds moved-p))))

;;; The gadget of an application can consist of several ones, and then one of those has the
;;; focus.

(clim3:define-presentation-type toggle-pair () ())

(defmethod clim3:ptypep (object (type toggle-pair))
  (consp object))

(defclass pair-gadget (clim3-gadgets:value-gadget clim3:wrap) ())

(defmethod clim3-ext:own-children-p ((zone pair-gadget))
  t)

(defmethod clim3:field-style ((type toggle-pair))
  :pair)

(defmethod clim3-ext:make-field-control
    ((style (eql :pair)) (type toggle-pair) &key value value-p on-change (enabled-p t))
  (declare (ignore value-p))
  (let ((pair (make-instance 'pair-gadget :value value :on-change on-change
                                          :enabled-p enabled-p))
        (toggles '()))
    (flet ((note-toggle (toggle new-value)
             (declare (ignore toggle new-value))
             (let ((value (mapcar #'clim3-gadgets:value toggles)))
               (setf (clim3-gadgets:value pair) value)
               (clim3-gadgets:value-changed pair value))))
      (setf toggles (loop for index below 2
                          collect (clim3-gadgets:toggle "" :value (elt (or value '(nil nil)) index)
                                                           :on-change #'note-toggle)))
      (setf (clim3:child pair) (clim3:hbox toggles))
      pair)))

(defproperty dialogs.a-gadget-with-several-parts
    ((second-p (gen-boolean)) (updated-p (gen-boolean)))
    (:suite :clim3.properties.dialogs)
  (with-edges ()
    (flet ((toggles ()
             (zones-in 'clim3-gadgets:toggle
                       (clim3-application::control
                        (find 'pair (dialog-entries) :key #'clim3-application::id)))))
      (let ((result
              (run-script
               (list (lambda ()
                       ;; The pair has no value yet, so the return key goes there.
                       (press-key #\Return)
                       (settle)
                       (holds (member (clim3:focused-zone (edge-window)) (toggles)))
                       (clim3:focus (elt (toggles) (if second-p 1 0)))
                       (when updated-p
                         (setf (clim3:field-value 'number) 6)
                         (settle))
                       (holds (eq (elt (toggles) (if second-p 1 0))
                                  (clim3:focused-zone (edge-window))))
                       (press-key #\Space)
                       (settle)
                       (holds (eq (elt (toggles) (if second-p 1 0))
                                  (clim3:focused-zone (edge-window))))
                       (press-key #\Return)))
               (lambda ()
                 (clim3:accepting-values ()
                   (clim3:field-value 'pair)
                   (list (clim3:field 'number 'integer :default 5)
                         (clim3:field 'pair 'toggle-pair)))))))
        (holds (equal result (list (list 'number (if updated-p 6 5)
                                         'pair (if second-p '(nil t) '(t nil)))
                                   t)))))))

;;; When the field with the focus is no longer there, the one after it has the focus, or the
;;; last one that is left. The return key still finishes the dialog.
(defproperty dialogs.a-neighbor-gets-the-focus
    ((count (gen-integer-in 1 5)) (first (gen-integer-in 0 4)) (end (gen-integer-in 1 5))
     (focused (gen-integer-in 0 4)))
    (:suite :clim3.properties.dialogs)
  (let ((first (min first count)) (end (min end count)) (focused (min focused (1- count)))
        (hidden-p nil) (checked-p nil))
    (with-edges ()
      (flet ((shown-p (index)
               (not (and hidden-p (<= first index) (< index end)))))
        (let ((result
                (run-script
                 (list (lambda ()
                         (clim3:focus (entry-field (elt (dialog-entries) (1+ focused))))
                         (settle)
                         (setf hidden-p t)
                         (setf (clim3:field-value 'number) 6)
                         (settle)
                         (holds (eql (clim3-application::id (focused-dialog-entry))
                                     (or (loop for index from focused below count
                                               when (shown-p index) return index)
                                         (loop for index from (1- focused) downto 0
                                               when (shown-p index) return index)
                                         'number)))
                         (setf checked-p t)
                         (press-key #\Return)))
                 (lambda ()
                   (clim3:accepting-values ()
                     (clim3:field-value 'number)
                     (cons (clim3:field 'number 'integer :default 5)
                           (loop for index below count
                                 when (shown-p index)
                                   collect (clim3:field index 'integer :default index))))))))
          (classify (shown-p focused))
          (holds checked-p)
          (holds (second result)))))))

;;; The body can be evaluated while an input method is composing text. The field that has the
;;; focus then goes on with it, or the input method is told to forget it. No other field gets
;;; that text.

(defvar *composed-text* nil
  "What the input method is composing, or NIL.")

(defmethod clim3-ext:cancel-composition ((port scripted-port) window)
  (declare (ignore window))
  (setf *composed-text* nil))

(defun composing-body ()
  (let ((count (clim3:field-value 'count 2)))
    (list (clim3:field 'count '(integer :low 0 :high 3) :default 2 :style :text)
          (loop for index below count
                collect (clim3:field index 'string :style :text :required nil))
          (clim3:field 'last (if (oddp count)
                                 'string
                                 `(clim3:satisfying :type string :predicate ,#'stringp))
                       :style :text :required nil))))

(defproperty dialogs.a-composition-is-in-one-field
    ((steps (list (frequency (5 (tuple :compose))
                             (3 (tuple :commit))
                             (4 (tuple :count (gen-integer-in 0 3)))
                             (1 (tuple :value))
                             (2 (tuple :focus (gen-integer-in 0 3))))
                  :max-length 14)))
    (:suite :clim3.properties.dialogs :cost :stateful)
  (let ((*composed-text* nil)
        (texts (make-hash-table))
        (checked-p nil))
    (labels ((focused-id ()
               (clim3-application::id (focused-dialog-entry)))
             (perform (step)
               (ecase (first step)
                 (:compose
                  (setf *composed-text* (format nil "~@[~A~]é" *composed-text*))
                  (clim3-framebuffer:handle-composition
                   (edge-entry) *composed-text* (length *composed-text*)))
                 (:commit
                  (unless (null *composed-text*)
                    (let ((text (shiftf *composed-text* nil))
                          (id (focused-id)))
                      (clim3-framebuffer:handle-composition (edge-entry) "" nil)
                      (clim3-framebuffer:handle-text-input (edge-entry) text)
                      (setf (gethash id texts)
                            (concatenate 'string (gethash id texts "") text)))))
                 (:count
                  (setf (clim3:field-value 'count) (second step)))
                 (:value
                  (let ((id (focused-id)))
                    (setf (clim3:field-value id) "new"
                          (gethash id texts) "new")))
                 (:focus
                  (let ((entries (rest (dialog-entries))))
                    (clim3:focus (entry-field
                                  (elt entries (mod (second step) (length entries)))))))))
             (check ()
               (let ((focused (focused-dialog-entry)))
                 (holds focused)
                 (dolist (entry (rest (dialog-entries)))
                   (let ((field (entry-field entry)))
                     (holds (string= (gethash (clim3-application::id entry) texts "")
                                     (clim3-gadgets:value field)))
                     (holds (equal (car (clim3-gadgets::composition field))
                                   (if (eq entry focused) *composed-text* nil))))))))
      (with-edges (:height 400)
        (run-script
         (append (list (lambda ()
                         (clim3:focus (entry-field (second (dialog-entries))))
                         (settle)))
                 (loop for step in steps
                       collect (let ((step step))
                                 (lambda ()
                                   (let ((composing-p (not (null *composed-text*))))
                                     (perform step)
                                     (settle)
                                     (classify (list (first step) composing-p
                                                     (not (null *composed-text*)))))
                                   (check))))
                 (list (lambda ()
                         (setf checked-p t)
                         (clim3:cancel-dialog))))
         (lambda ()
           (clim3:accepting-values () (composing-body)))))
      (holds checked-p))))

;;; The last line says what is wanted, with the prompt if the field has one.
(defproperty dialogs.the-hint-has-the-prompt
    ((prompt (gen-member nil "" "Age" "Age:" "Age: ")) (gadget-p (gen-boolean)))
    (:suite :clim3.properties.dialogs)
  (with-edges ()
    (let* ((type-name (if gadget-p 'toggle-pair 'integer))
           (description (clim3-presentation:type-description (clim3:ptype type-name))))
      (run-script
       (list (lambda ()
               ;; The first field has a value, so this goes to the other one.
               (press-key #\Return)
               (settle)
               (unless gadget-p
                 (clim3-framebuffer:handle-text-input (edge-entry) "1")
                 (press-key #\Backspace)
                 (settle))
               (holds (equal (clim3-application::status (current-dialog))
                             (list :hint
                                   (if (member prompt '(nil "") :test #'equal)
                                       (string-upcase description :end 1)
                                       (concatenate 'string "Age: " description)))))))
       (lambda ()
         (clim3:accepting-values ()
           (list (clim3:field 'number 'integer :default 1)
                 (clim3:field 'wanted type-name :prompt prompt))))))))

;;; An error in the code of the application ends the dialog, and all those around it.

;;; The prompt of a field is its label. Panes in the same window do not repeat it, but
;;; panes in another window show it.
(defproperty dialogs.the-label-is-the-prompt
    ((here (gen-prompt-place)) (elsewhere (gen-prompt-place))
     (kind (gen-member :modal :edge :place))
     (focuses (list (gen-integer-in 0 1) :max-length 4)))
    (:suite :clim3.properties.dialogs)
  (with-edges (:window-count 2 :height 400)
    (loop for window in *edge-windows*
          for place in (list here elsewhere)
          do (setf (clim3:child window)
                   (clim3:vbox (list* (edge-content 1) (clim3:dialog-place)
                                      (prompt-place-panes place)))))
    (settle)
    (flet ((check (index)
             (clim3:focus (entry-field (elt (dialog-entries) index)))
             (settle)
             (loop for window in *edge-windows*
                   for expected in (list 0 (if (shows-prompt-p elsewhere) 1 0))
                   do (holds (= (loop for pane in (zones-in 'clim3-application::listed-pane
                                                            (clim3:child window))
                                      sum (occurrences (format nil "Label ~D." index)
                                                       (shown-text pane)))
                                expected)))))
      (use-edge-window (edge-window))
      (run-script (append (loop for index in focuses
                                collect (let ((index index)) (lambda () (check index))))
                          (list #'clim3:abort))
                  (lambda ()
                    (clim3:accepting-values
                        (:window (edge-window)
                         :place (if (eq kind :place)
                                    (first (zones-in 'clim3:dialog-place (edge-window)))
                                    kind))
                      (list (clim3:field 'first 'typed-name :style :text :prompt "Label 0.")
                            (clim3:field 'second 'typed-name :style :text
                                                             :prompt "Label 1."))))))))

;;; The place can be deep inside of what the application takes away, and the focus need not
;;; be in a field for text.
(defproperty dialogs.a-place-goes-away-with-what-is-around-it
    ((gadget-p (gen-boolean)) (depth (gen-integer-in 0 3)) (nested-p (gen-boolean)))
    (:suite :clim3.properties.dialogs)
  (with-edges ()
    (let* ((place (clim3:dialog-place))
           (inner place)
           (holder (clim3:wrap)))
      (loop repeat depth do (setf inner (clim3:vbox (list inner))))
      (setf (clim3:child holder) inner)
      (setf (clim3:child (edge-window)) (clim3:vbox (list (edge-content 1) holder)))
      (settle)
      (flet ((ask ()
               (clim3:accepting-values (:place place)
                 (clim3:field 'answer (if gadget-p 'boolean 'integer)))))
        (let ((result (run-script
                       (append (if nested-p (list #'ask) '())
                               (list (lambda ()
                                       (setf (clim3:child holder) nil)
                                       (loop repeat 4 do (settle)))
                                     (lambda () (throw 'end-of-script :stays))))
                       #'ask)))
          (settle)
          (holds (equal result '(nil nil)))
          (holds (null (current-dialog)))
          (holds (null clim3-application::*questions*)))))))

(defun fail-on-five (object)
  (if (eql object 5)
      (error "This is a test.")
      t))

(defproperty dialogs.an-error-ends-the-dialog
    ((place (gen-member :body :check :type)) (nested-p (gen-boolean)) (first-p (gen-boolean)))
    (:suite :clim3.properties.dialogs)
  (with-edges ()
    (let ((field (content-field))
          (key-pressed-p nil))
      (clim3:focus field)
      (labels ((read-number ()
                 (fail-on-five (clim3:field-value 'number)))
               (ask ()
                 (clim3:accepting-values (:check (if (eq place :check) #'read-number nil))
                   (prog1 (clim3:field 'number
                                       (if (eq place :type)
                                           '(clim3:satisfying :type integer
                                                              :predicate fail-on-five)
                                           'integer)
                                       :default (if first-p 5 1))
                     (when (eq place :body)
                       (read-number)))))
               (fail ()
                 (setf key-pressed-p t)
                 (clim3-framebuffer:handle-text-input (edge-entry) "5")
                 (settle)
                 (when (eq place :check)
                   (holds (current-dialog))
                   (press-key #\Return))))
        (let ((result
                (run-script
                 (if nested-p
                     (list #'ask #'fail)
                     (list #'fail))
                 (lambda ()
                   (handler-case
                       (if nested-p
                           (clim3:accepting-values () (clim3:field 'outer 'integer :default 1))
                           (ask))
                     (simple-error () :failed))))))
          (holds (equal result '(:failed)))
          ;; Nothing calls the function that checks the values before the user is done.
          (holds (eq key-pressed-p (or (eq place :check) (not first-p))))))
      (settle)
      (holds (null (current-dialog)))
      (holds (null clim3-application::*evaluation*))
      (holds (null clim3-ext:*input-context*))
      (holds (null (clim3-ext:layers (edge-window))))
      (holds (eq field (clim3:focused-zone (edge-window)))))))

;;; A function that is posted for an application runs while the dialog is open, but it has
;;; nothing to do with it.
(defproperty dialogs.a-posted-function-is-outside
    ((asks-p (gen-boolean)) (finishes-p (gen-boolean)))
    (:suite :clim3.properties.dialogs)
  (with-edges ()
    (let ((application clim3:*application*)
          (dialog nil)
          (answer :none))
      (setf (clim3-application::port application) clim3:*port*)
      (flet ((posted ()
               (holds (null (current-dialog)))
               (holds (eq :signaled (handler-case (clim3:field-value 'number)
                                      (clim3:no-dialog () :signaled))))
               (when asks-p
                 (setf answer (multiple-value-list
                               (clim3:accepting-values ()
                                 (clim3:field 'number 'integer :default 9)))))))
        (let ((result
                (run-script
                 (append
                  (list (lambda ()
                          (setf dialog (current-dialog))
                          (clim3:call-in-event-loop
                           clim3:*port*
                           (lambda ()
                             (clim3-application::call-as-application application #'posted)))
                          (settle)))
                  (if asks-p
                      (list (lambda ()
                              (holds (not (eq dialog (current-dialog))))
                              (holds (eql 9 (clim3:field-value 'number)))
                              (press-key (if finishes-p #\Return #\Esc))))
                      '())
                  (list (lambda ()
                          (settle)
                          (holds (eq dialog (current-dialog)))
                          (check-dialog-state)
                          (holds (eql 5 (clim3:field-value 'number)))
                          (clim3-framebuffer:handle-text-input (edge-entry) "3")
                          (press-key #\Return))))
                 (lambda ()
                   (clim3:accepting-values ()
                     (clim3:field 'number 'integer :default 5))))))
          (holds (equal answer (cond ((not asks-p) :none)
                                     (finishes-p '((number 9) t))
                                     (t '(nil nil)))))
          (holds (equal result '((number 3) t))))))))

;;; The object can be a new one each time the text is read, as for a date.

(clim3:define-presentation-type boxed-number () ((tag :initarg :tag)))

(defmethod clim3:ptypep (object (type boxed-number))
  (typep object '(vector t 1)))

(defmethod clim3:parse ((type boxed-number) buffer view)
  (vector (clim3:parse (clim3:ptype 'integer) buffer view)))

(defmethod clim3:unparse ((type boxed-number) object stream view)
  (declare (ignore view))
  (clim3:write-token (princ-to-string (aref object 0)) stream))

(defproperty dialogs.new-objects-for-the-same-text
    ((digits (list (gen-integer-in 1 9) :min-length 1 :max-length 5)) (new-type-p (gen-boolean)))
    (:suite :clim3.properties.dialogs)
  (with-edges ()
    (let* ((*body-count* 0)
           (result
             (run-script
              (append
               (loop for digit in digits
                     collect (let ((text (princ-to-string digit)))
                               (lambda ()
                                 (let ((before *body-count*))
                                   (clim3-framebuffer:handle-text-input (edge-entry) text)
                                   (settle)
                                   (holds (= (1+ before) *body-count*))))))
               (list #'clim3:finish-dialog))
              (lambda ()
                (clim3:accepting-values ()
                  (incf *body-count*)
                  ;; Reading a value before its field only works if the type stays the same.
                  (unless new-type-p
                    (clim3:field-value 'box))
                  (prog1 (clim3:field 'box (list 'boxed-number :tag (if new-type-p (vector) 1))
                                      :default (vector 7))
                    (clim3:field-value 'box)))))))
      (holds (equalp result (list (list 'box (vector (parse-integer
                                                      (format nil "~{~D~}" digits))))
                                  t))))))

;;; A form is read when the dialog ends. The dialog stays if that is not possible.

(defproperty dialogs.forms-are-read-at-the-end
    ((wrong-first-p (gen-boolean)) (read-p (gen-boolean)))
    (:suite :clim3.properties.dialogs)
  (with-edges ()
    (let* ((*package* (find-package '#:clim3-properties))
           (field nil)
           (result
             (run-script
              (append
               (when wrong-first-p
                 (list (lambda ()
                         (clim3-framebuffer:handle-text-input (edge-entry) "(a no-package:b)")
                         (settle)
                         (setf field (entry-field (first (dialog-entries))))
                         (holds (null (clim3-gadgets:wrong-range field)))
                         (holds (null (clim3:finish-dialog)))
                         (holds (equal '(3 . 15) (clim3-gadgets:wrong-range field)))
                         (holds (string= "(a no-package:b)" (clim3-gadgets:value field)))
                         (type-keystroke (edge-entry) '(#\a :meta)))))
               (list (lambda ()
                       (clim3-framebuffer:handle-text-input (edge-entry) "(red 1)")
                       (settle)
                       (clim3:finish-dialog))))
              (lambda ()
                (clim3:accepting-values ()
                  (prog1 (clim3:field 'box 'clim3:form)
                    (when read-p
                      (clim3:field-value 'box))))))))
      (holds (equal result '((box (red 1)) t))))))

;;; What a field looks like does not matter for its value.

(defparameter *styled-types*
  '((boolean (:toggle :text) (t nil))
    ((member :choices (:red :green :blue)) (:radio :option :list :text) (:red :green :blue))
    ((clim3:subset :choices (:red :green :blue)) (:check :list :text)
     ((:red) () (:red :blue) (:red :green :blue)))
    ((integer :low 0 :high 9) (:slider :text) (0 4 9))))

(defun styled-entry ()
  (find 'it (dialog-entries) :key #'clim3-application::id))

(defun check-styled-entry (type)
  "Check that the field shows its value, and return a list of that, or NIL."
  (let* ((entry (styled-entry))
         (gadget (entry-field entry)))
    (multiple-value-bind (object found-p) (clim3:field-value 'it)
      (cond ((eq (clim3-application::style entry) :text)
             (holds (equal (expected-entry-objects entry) (if found-p (list object) '())))
             (holds (equalp (coerce (clim3-gadgets:text-elements gadget) 'list)
                            (coerce (clim3-application::entry-elements entry) 'list))))
            (found-p
             (holds (clim3:ptypep object type))
             (holds (equal object (clim3-gadgets:value gadget)))
             (when (eq (clim3-application::style entry) :slider)
               (holds (string= (princ-to-string object)
                               (shown-text (clim3-gadgets::value-wrap gadget))))))
            (t
             (holds (not (clim3:ptypep (clim3-gadgets:value gadget) type)))))
      (if found-p (list object) '()))))

(defproperty dialogs.each-style-shows-the-value
    ((kind (gen-integer-in 0 3)) (first-style (gen-natural)) (required-p (gen-boolean))
     (steps (list (frequency (5 (tuple :key (gen-member '(:down) '(:up) '(#\Space))))
                             (2 (tuple :set (gen-natural)))
                             (3 (tuple :style (gen-natural))))
                  :max-length 10)))
    (:suite :clim3.properties.dialogs :cost :stateful)
  (destructuring-bind (type-name styles objects) (elt *styled-types* kind)
    (let ((type (clim3:ptype type-name))
          (style (elt styles (mod first-style (length styles))))
          (known '()))
      (flet ((perform (step)
               (destructuring-bind (name argument) step
                 (ecase name
                   (:key
                    ;; The space key opens the menu of an option pane.
                    (unless (or (eq style :text)
                                (and (eq style :option) (equal argument '(#\Space))))
                      (clim3:focus (entry-field (styled-entry)))
                      (apply #'press-key argument)
                      (setf known (check-styled-entry type))))
                   (:set
                    (let ((object (elt objects (mod argument (length objects)))))
                      (setf (clim3:field-value 'it) object
                            known (list object))))
                   (:style
                    (setf style (elt styles (mod argument (length styles))))
                    (setf (clim3:field-value 'again) argument)
                    (when (null known)
                      (setf known (check-styled-entry type))))))
               (settle)
               (classify (list style (first step)))
               (holds (equal known (check-styled-entry type)))))
        (with-edges (:height 400)
          (let ((result
                  (run-script
                   (append
                    (list (lambda ()
                            (settle)
                            (setf known (check-styled-entry type))))
                    (loop for step in steps
                          collect (let ((step step)) (lambda () (perform step))))
                    (list (lambda ()
                            (clim3:finish-dialog)
                            (holds (and required-p (null known))))))
                   (lambda ()
                     (clim3:accepting-values ()
                       (clim3:fields
                        (clim3:field 'it type-name :style style :required required-p)
                        (clim3:field 'again 'integer :default 0)))))))
            (when (consp result)
              (holds (eq t (second result)))
              (holds (equal (append (if known (list 'it (first known)) '())
                                    (list 'again (getf (first result) 'again)))
                            (first result))))))))))

(5am:test (dialogs.styles-of-types :suite :clim3.properties.dialogs)
  (loop for (type style) in '((boolean :toggle) (integer :text) (typed-name :option)
                              ((member :choices (1 2 3 4)) :radio)
                              ((member :choices (1 2 3 4 5)) :option)
                              ((clim3:subset :choices (1 2 3 4 5 6)) :check)
                              ((clim3:subset :choices (1 2 3 4 5 6 7)) :list))
        do (5am:is (eq style (clim3:field-style (clim3:ptype type)))))
  ;; Nobody looks for a name in a menu that is higher than the screen.
  (loop for (count style) in '((30 :option) (31 :text))
        do (5am:is (eq style (clim3:field-style
                              (clim3:ptype 'member :choices (loop for index below count
                                                                  collect index))))))
  (with-edges ()
    (loop for (type style) in '((integer :slider) (integer :radio) (boolean :nothing))
          do (5am:signals clim3:unsuitable-style
               (clim3:accepting-values ()
                 (clim3:field 'it type :style style))))
    (5am:is (null (clim3-ext:layers (edge-window))))))

;;; The body reads a value before the form of its field, in the first evaluation.
(5am:test (dialogs.a-value-is-read-before-its-field :suite :clim3.properties.dialogs)
  (with-edges ()
    (let ((*body-count* 0))
      (run-script
       (list (lambda ()
               (5am:is (= 2 *body-count*))
               (5am:is (equal '((extra 0) (extra 1) (extra 2) count)
                              (mapcar #'clim3-application::id (dialog-entries))))))
       (lambda ()
         (clim3:accepting-values ()
           (incf *body-count*)
           (append (loop for index below (clim3:field-value 'count 0)
                         collect (clim3:field (list 'extra index) 'integer))
                   (list (clim3:field 'count 'integer :default 3)))))))))

(5am:test (dialogs.misuse-is-an-error :suite :clim3.properties.dialogs)
  (5am:signals clim3:no-dialog (clim3:field 'a 'integer))
  (5am:signals clim3:no-dialog (clim3:field-value 'a))
  (5am:signals clim3:no-dialog (clim3:finish-dialog))
  (with-edges ()
    (5am:signals clim3:duplicate-field
      (clim3:accepting-values ()
        (list (clim3:field 'a 'integer) (clim3:field 'a 'integer))))
    (5am:signals clim3:dialog-effect-in-body
      (clim3:accepting-values ()
        (setf (clim3:field-value 'a) 5)))
    (5am:signals clim3:dialog-effect-in-body
      (clim3:accepting-values ()
        (clim3:accept 'integer)))
    (let ((count 0))
      (5am:signals clim3:dialog-does-not-settle
        (clim3:accepting-values ()
          (clim3:field-value (list 'a (1+ count)))
          (clim3:field (list 'a (incf count)) 'integer :default 1))))
    (5am:is (null (clim3-ext:layers (edge-window))))))

;;; A second evaluation offers the same label but a different object.
(defproperty dialogs.the-choice-belongs-to-the-last-evaluation
    ((open-p (gen-boolean)) (instance-p (gen-boolean)) (test (gen-member :eql :equal)))
    (:suite :clim3.properties.dialogs :cost :stateful)
  (with-edges (:width 600 :height 450)
    (let ((newest nil) (pane nil) (old nil) (stayed-p nil))
      (labels ((body ()
                 (setf newest (copy-seq "one"))
                 (let ((type (list 'member :choices (list newest)
                                   :test (if (eq test :eql) #'eql #'equal))))
                   (clim3:field :pick (if instance-p (clim3:ptype type) type) :style :option)))
               (refresh ()
                 (clim3-application::refresh (current-dialog))
                 (settle)
                 (holds (not (eq old newest)))
                 (holds (eq pane (entry-field (first (dialog-entries))))))
               (choose ()
                 (setf pane (entry-field (first (dialog-entries))) old newest)
                 (if open-p
                     (press-key #\Space)
                     (progn (refresh) (clim3-gadgets::click-item pane 0 :select)))
                 (holds (eq pane (clim3:focused-zone (edge-window))))
                 (when open-p (holds stayed-p))
                 (holds (eq newest (clim3:field-value :pick)))
                 (clim3:finish-dialog))
               (during-menu ()
                 (holds (open-panels (edge-entry)))
                 (refresh)
                 (setf stayed-p (not (null (open-panels (edge-entry)))))
                 (press-key :down)
                 (press-key #\Return)))
        (let ((answer (run-script (if open-p (list #'choose #'during-menu) (list #'choose))
                                  (lambda () (clim3:accept-values #'body :place :edge)))))
          (holds (eq newest (getf (first answer) :pick))))))))

(defproperty dialogs.a-selection-belongs-to-the-current-choices
    ((style (gen-member :option :radio :list :check)) (test (gen-member :eql :equal))
     (way (gen-member :default :program :empty :changed)))
    (:suite :clim3.properties.dialogs :cost :stateful)
  (with-edges (:width 600 :height 450)
    (let ((newest nil) (many-p (eq style :check)) (changed-p nil))
      (labels ((selection () (if many-p (list newest :keep) newest))
               (body ()
                 (setf newest (copy-seq "one"))
                 (let ((type (clim3:ptype (if many-p 'clim3:subset 'member)
                                          :choices (list newest :keep (if changed-p :new :old))
                                          :test (if (eq test :eql) #'eql #'equal))))
                   (if (member way '(:default :changed))
                       (clim3:field :pick type :style style :default (selection))
                       (clim3:field :pick type :style style))))
               (check ()
                 (let ((old newest) (pane (entry-field (first (dialog-entries)))))
                   (setf changed-p (eq way :changed))
                   (if (eq way :program)
                       (setf (clim3:field-value :pick) (selection))
                       (clim3-application::refresh (current-dialog)))
                   (settle)
                   (holds (not (eq old newest)))
                   (holds (eq pane (entry-field (first (dialog-entries)))))
                   (unless (eq way :program)
                     (holds (not (clim3-application::touched-p (first (dialog-entries))))))
                   (let* ((value (clim3:field-value :pick))
                          (expected (cond ((eq way :empty) nil)
                                          ((and changed-p (eq test :eql)) (when many-p '(:keep)))
                                          (t (selection)))))
                     (if many-p
                         (progn (holds (= (length value) (length expected)))
                                (holds (every #'eql value expected)))
                         (holds (eql value expected))))
                   (clim3:cancel-dialog))))
        (run-script (list #'check) (lambda () (clim3:accept-values #'body :place :edge)))))))

(defproperty dialogs.the-program-can-give-an-equivalent-value
    ((default-p (gen-boolean)) (many-p (gen-boolean)))
    (:suite :clim3.properties.dialogs :cost :stateful)
  (with-edges (:width 600 :height 450)
    (let* ((item (copy-seq "one")) (given (copy-seq item))
           (value (if many-p (list given) given))
           (type (clim3:ptype (if many-p 'clim3:subset 'member) :choices (list item) :test #'equal)))
      (flet ((body ()
               (if default-p
                   (clim3:field :pick type :default value)
                   (clim3:field :pick type)))
             (choose ()
               (unless default-p (setf (clim3:field-value :pick) value))
               (clim3:finish-dialog)))
        (let* ((answer (run-script (list #'choose) (lambda () (clim3:accept-values #'body :place :edge))))
               (selected (getf (first answer) :pick)))
          (holds (eq item (if many-p (first selected) selected))))))))

(defproperty dialogs.equal-labels-do-not-merge-rows
    ((second-p (gen-boolean)))
    (:suite :clim3.properties.dialogs :cost :stateful)
  (with-edges (:width 600 :height 450)
    (let ((items nil))
      (labels ((selected () (if second-p (second items) (first items)))
               (body ()
                 (setf items (list (copy-seq "one") (copy-seq "one")))
                 (clim3:field :pick (list 'member :choices items) :default (selected)))
               (check ()
                 (clim3-application::refresh (current-dialog))
                 (holds (eq (selected) (clim3:field-value :pick)))
                 (holds (eq (selected) (clim3-gadgets:value (entry-field (first (dialog-entries))))))
                 (clim3:finish-dialog)))
        (let ((answer (run-script (list #'check) (lambda () (clim3:accept-values #'body :place :edge)))))
          (holds (eq (selected) (getf (first answer) :pick))))))))

;;; A client can deliver a pending change after a different control has
;;; replaced the original one, even when there was no option menu.
(defproperty dialogs.a-replaced-control-cannot-change-the-selection
    ((style (gen-member :radio :list)))
    (:suite :clim3.properties.dialogs :cost :stateful)
  (with-edges (:width 600 :height 450)
    (let ((current :option))
      (flet ((body ()
               (clim3:field :pick '(member :choices (:red :blue)) :style current :default :red))
             (replace-control ()
               (let ((old (entry-field (first (dialog-entries)))))
                 (setf current style)
                 (clim3-application::refresh (current-dialog))
                 (holds (not (eq old (entry-field (first (dialog-entries))))))
                 (clim3-gadgets:value-changed old :blue)
                 (holds (eq :red (clim3:field-value :pick)))
                 (clim3:cancel-dialog))))
        (run-script (list #'replace-control) (lambda () (clim3:accept-values #'body :place :edge)))))))

(defproperty dialogs.wrapped-choices-are-current
    ((wrapper (gen-member :satisfying :and :or :sequence)))
    (:suite :clim3.properties.dialogs :cost :stateful)
  (with-edges (:width 600 :height 450)
    (let ((item nil))
      (flet ((body ()
               (setf item (copy-seq "one"))
               (let* ((inner (list 'member :choices (list item)))
                      (type (ecase wrapper
                              (:satisfying (list 'clim3:satisfying :type inner :predicate #'stringp))
                              (:and (list 'and :types (list inner 'string)))
                              (:or (list 'or :types (list inner 'integer)))
                              (:sequence (list 'sequence :element inner)))))
                 (clim3:field :pick type :default (if (eq wrapper :sequence) (list item) item))))
             (again ()
               (clim3-application::refresh (current-dialog))
               (clim3:finish-dialog)))
        (let* ((answer (run-script (list #'again) (lambda () (clim3:accept-values #'body :place :edge))))
               (value (getf (first answer) :pick)))
          (holds (eq item (if (eq wrapper :sequence) (first value) value))))))))

(clim3:define-presentation-type counted-member (clim3:member-type) ())
(defvar *member-parses* 0)
(defmethod clim3:parse :before ((type counted-member) buffer view)
  (declare (ignore buffer view))
  (incf *member-parses*))

(defproperty dialogs.an-unchanged-choice-needs-no-new-reading
    ((n (gen-integer-in 2 9)))
    (:suite :clim3.properties.dialogs :cost :stateful)
  (with-edges (:width 600 :height 450)
    (flet ((again ()
             ;; Give the unfocused field its first reading before testing reuse.
             (clim3-application::refresh (current-dialog))
             (settle)
             (let ((*member-parses* 0))
               (setf (clim3:field-value :n) n)
               (settle)
               (holds (zerop *member-parses*)))
             (clim3:cancel-dialog)))
      (run-script (list #'again)
                  (lambda ()
                    ;; The focused field is always read to show its status.
                    (clim3:accepting-values (:place :edge :initial-focus :n)
                      (list (clim3:field :pick (list 'counted-member :choices (list :a :b))
                                          :default :a :style :text)
                            (clim3:field :n 'integer :default 1))))))))

(defproperty dialogs.a-subset-follows-the-rows
    ((style (gen-member :list :check)) (way (gen-member :order :test :default :text)))
    (:suite :clim3.properties.dialogs :cost :stateful)
  (with-edges (:width 600 :height 450)
    (let* ((before (if (eq way :test) (list (copy-seq "one") (copy-seq "one")) '(:a :b)))
           (after (case way (:test (list (copy-seq "one") "two")) (:order (reverse before))
                            (otherwise before)))
           (expected (if (eq way :test) (list (first after)) after))
           (type (clim3:ptype 'clim3:subset :choices before))
           (current (if (eq way :text) :text style)))
      (flet ((body ()
               (if (eq way :text)
                   (clim3:field :pick type :style current)
                   (clim3:field :pick type :style current
                                :default (if (eq way :default) '(:b :a :a) before))))
             (again ()
               (when (eq way :text)
                 (clim3-framebuffer:handle-text-input (edge-entry) "b, a, a")
                 (settle)
                 (setf current style))
               (when (member way '(:test :order))
                 (setf type (clim3:ptype 'clim3:subset :choices after :test #'equal)))
               (clim3-application::refresh (current-dialog))
               (let ((value (clim3:field-value :pick)))
                 (holds (equal value (clim3-gadgets:value (entry-field (first (dialog-entries))))))
                 (holds (= (length expected) (length value)))
                 (holds (every #'eql expected value)))
               (clim3:finish-dialog)))
        (let ((answer (run-script (list #'again) (lambda () (clim3:accept-values #'body :place :edge)))))
          (holds (equal expected (getf (first answer) :pick))))))))

(defproperty dialogs.a-choice-in-text-is-an-item
    ((way (gen-member :default :supply :style)))
    (:suite :clim3.properties.dialogs :cost :stateful)
  (with-edges (:width 600 :height 450)
    (let ((items nil) (style (if (eq way :style) :radio :text)))
      (flet ((body ()
               (setf items (list (vector 1) (vector 2)))
               (let ((type (list 'member :choices items :test #'equalp :name-key (constantly "v"))))
                 (if (eq way :supply)
                     (clim3:field :pick type :style style)
                     (clim3:field :pick type :style style :default (vector 2)))))
             (choose ()
               (case way
                 (:supply (holds (clim3:supply (vector 2))))
                 (:style (setf style :text) (clim3-application::refresh (current-dialog))))
               (holds (eq (second items) (clim3:field-value :pick)))
               (clim3:finish-dialog)))
        (let ((answer (run-script (list #'choose) (lambda () (clim3:accept-values #'body :place :edge)))))
          (holds (eq (second items) (getf (first answer) :pick))))))))

(clim3:define-presentation-type loose-member (clim3:member-type) ())
(defmethod clim3:ptypep (object (type loose-member))
  (or (eq object :extra) (call-next-method)))

(defproperty dialogs.an-unshowable-choice-is-not-silently-dropped
    ((style (gen-member :radio :option)))
    (:suite :clim3.properties.dialogs :cost :stateful)
  (with-edges (:width 600 :height 450)
    (holds (handler-case
               (progn (run-script (list #'clim3:cancel-dialog)
                                  (lambda ()
                                    (clim3:accepting-values (:place :edge)
                                      (clim3:field :pick '(loose-member :choices (:a :b))
                                                   :style style :default :extra))))
                      nil)
             (simple-error () t)))))

(defproperty dialogs.a-control-must-show-the-former-text-value
    ((style (gen-member :radio :option :list)))
    (:suite :clim3.properties.dialogs :cost :stateful)
  (with-edges (:width 600 :height 450)
    (let ((type (clim3:ptype 'loose-member :choices '(:a :b))) (current :text))
      (flet ((change ()
               (holds (eq :extra (clim3:field-value :pick)))
               (setf current style)
               (holds (handler-case (progn (clim3-application::refresh (current-dialog)) nil)
                        (simple-error () t)))
               (clim3:cancel-dialog)))
        (run-script (list #'change)
                    (lambda ()
                      (clim3:accepting-values (:place :edge)
                        (clim3:field :pick type :style current :default :extra))))))))

(defstruct dialog-row key)

(defun same-dialog-row-p (left right)
  (and (dialog-row-p left) (dialog-row-p right) (eql (dialog-row-key left) (dialog-row-key right))))

(defproperty dialogs.reading-a-selection-before-its-field-settles
    ((style (gen-member :radio :option :list :check :text)) (many-p (gen-boolean)))
    (:suite :clim3.properties.dialogs :cost :stateful)
  (with-edges (:width 600 :height 450)
    (let ((rows nil)
          (multiple-p (case style (:check t) ((:list :text) many-p))))
      (labels ((selection (row) (if multiple-p (list row) row))
               (body ()
                 (setf rows (loop for key in '(1 2 3) collect (make-dialog-row :key key)))
                 (let* ((value (clim3:field-value :pick))
                        (type (list (if multiple-p 'clim3:subset 'member)
                                    :choices rows :test #'same-dialog-row-p
                                    :name-key (lambda (row) (princ-to-string (dialog-row-key row))))))
                   (list (clim3:field :pick type :style style :default (selection (second rows)))
                         (when value (clim3:field :detail 'string :default "Details")))))
               (choose ()
                 (holds (clim3:field-value :detail))
                 (setf (clim3:field-value :pick) (selection (third rows)))
                 (clim3:finish-dialog)))
        (let* ((answer (run-script (list #'choose) (lambda () (clim3:accept-values #'body :place :edge))))
               (value (getf (first answer) :pick)))
          (holds (eq (third rows) (if multiple-p (first value) value))))))))

(defun dialog-row-name (row)
  (format nil "r~D" (dialog-row-key row)))

;;; The model keeps keys, not the objects made by this evaluation.  A
;;; change of style can change the order, but never the selected keys.
(defproperty dialogs.the-selection-follows-the-rows
    ((many-p (gen-boolean))
     (steps (list (frequency (2 (tuple :order (gen-natural) (gen-natural)))
                             (2 (tuple :style (gen-natural)))
                             (2 (tuple :value (list (gen-natural) :min-length 1 :max-length 4)))
                             (1 (tuple :where (gen-member :before :after :nowhere)))
                             (1 (tuple :nothing))
                             (1 (tuple :drop (gen-integer-in 1 5))))
                  :max-length 40)))
    (:suite :clim3.properties.dialogs :cost :stateful)
  (with-edges (:width 600 :height 600)
    (let* ((styles (if many-p '(:check :list :text) '(:radio :option :list :text)))
           (style (first styles)) (where :before) (keys (list 1 2 3 4)) (rows nil)
           (expected (if many-p '(2 3) '(2))))
      (labels ((body ()
                 (setf rows (loop for key in keys collect (make-dialog-row :key key)))
                 (when (eq where :before) (clim3:field-value :pick))
                 (let ((field (clim3:field :pick
                                           (list (if many-p 'clim3:subset 'member)
                                                 :choices rows :test #'same-dialog-row-p
                                                 :name-key #'dialog-row-name)
                                           :style style
                                           :default (if many-p (list (second rows) (third rows))
                                                        (second rows)))))
                   (when (eq where :after) (clim3:field-value :pick))
                   field))
               (check ()
                 (when (and many-p (not (eq style :text)))
                   (setf expected (remove-if-not (lambda (key) (member key expected)) keys)))
                 (let* ((value (clim3:field-value :pick)) (objects (if many-p value (list value))))
                   (holds (equal expected (mapcar #'dialog-row-key objects)))
                   (holds (every (lambda (object) (member object rows :test #'eq)) objects))
                   (unless (eq style :text)
                     (holds (equal value (clim3-gadgets:value (entry-field (first (dialog-entries)))))))))
               (walk ()
                 (check)
                 (loop for (operation a b) in steps
                       do (ecase operation
                            (:order (setf keys (copy-list keys))
                                    (rotatef (nth (mod a (length keys)) keys)
                                             (nth (mod b (length keys)) keys)))
                            (:style (setf style (nth (mod a (length styles)) styles)))
                            (:where (setf where a))
                            (:nothing nil)
                            (:drop (unless (member a expected)
                                     (setf keys (if (member a keys) (remove a keys) (cons a keys)))))
                            (:value
                             (setf expected (loop for i in (if many-p a (list (first a)))
                                                  collect (nth (mod i (length keys)) keys)))
                             (let ((given (loop for key in expected collect (make-dialog-row :key key))))
                               (setf (clim3:field-value :pick) (if many-p given (first given))))))
                          (unless (eq operation :value) (clim3-application::refresh (current-dialog)))
                          (settle)
                          (check))
                 (clim3:cancel-dialog)))
        (run-script (list #'walk) (lambda () (clim3:accept-values #'body :place :edge)))))))

(defproperty dialogs.a-subset-keeps-the-order-of-the-text
    ((repeat-p (gen-boolean)))
    (:suite :clim3.properties.dialogs :cost :stateful)
  (with-edges (:width 600 :height 450)
    (let ((items nil))
      (flet ((body ()
               (setf items (list (copy-seq "a") (copy-seq "b")))
               (clim3:field :pick (list 'clim3:subset :choices items) :style :text))
             (choose ()
               (clim3-framebuffer:handle-text-input (edge-entry) (if repeat-p "b, a, a" "b, a"))
               (settle)
               (clim3-application::refresh (current-dialog))
               (clim3:finish-dialog)))
        (let* ((answer (run-script (list #'choose) (lambda () (clim3:accept-values #'body :place :edge))))
               (value (getf (first answer) :pick))
               (expected (list* (second items) (first items) (when repeat-p (list (first items))))))
          (holds (= (length expected) (length value)))
          (holds (every #'eq expected value)))))))
