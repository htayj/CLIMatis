(cl:in-package #:clim3-properties)

;;; Pickers beside a field, of a prompt or of a dialog. The picker is always the one for the
;;; text at the caret, and what the user points at in it is in the text after that.

(clim3:define-presentation-type picked-number (clim3:integer-type) ()
  (:default-initargs :low 1 :high 9))

(clim3:define-presentation-type picked-span () ())

(defmethod clim3:ptypep (object (type picked-span))
  (typep object '(cons integer integer)))

(defmethod clim3:parse ((type picked-span) buffer view)
  (let ((start (clim3:parse (clim3:ptype 'picked-number) buffer view)))
    (clim3:parse (clim3:ptype 'member :choices '("to") :test #'equal) buffer view)
    (values (cons start (clim3:parse (clim3:ptype 'picked-number) buffer view)))))

(defmethod clim3:unparse ((type picked-span) object stream view)
  (declare (ignore view))
  (format stream "~D to ~D" (car object) (cdr object)))

(defvar *picker-calls* '()
  "The objects that MAKE-PICKER has been called with, the most recent one first.")

(defmethod clim3:make-picker ((type picked-number) object view)
  (declare (ignore view))
  (push object *picker-calls*)
  (clim3:vbox*
   (clim3:keyed :slider
                (clim3-gadgets:slider
                 :min 1 :max 9 :step 1 :value (or object 1)
                 :on-change (lambda (slider value)
                              (declare (ignore slider))
                              (clim3:supply value 'picked-number))))
   (clim3:hbox (loop for number from 1 to 9
                     collect (clim3:keyed number
                                          (clim3:present number :type 'picked-number))))))

(defun picker-zone ()
  (first (zones-in 'clim3-application::picker-zone (edge-window))))

(defun picking-field ()
  (clim3:focused-zone (edge-window)))

(defun number-at-caret (field)
  "The number that the caret is in, and true if there is a place for a number at the caret."
  (loop for (type nil objects) in (clim3-application::picker-places
                                   (clim3-application::reading field)
                                   (clim3-application::known-caret field))
        when (typep type 'picked-number)
          return (values (first objects) t)))

(defun click-on-number (number)
  (let ((zone (find number (zones-in 'clim3:standard-presentation (picker-zone))
                    :key #'clim3:gem)))
    (multiple-value-bind (hpos vpos) (zone-origin zone)
      (click-at (+ hpos (floor (clim3:width zone) 2))
                (+ vpos (floor (clim3:height zone) 2))))))

(defun press-picker-button ()
  "Click on the button after the field, if there is one."
  (let ((button (first (zones-in 'clim3-application::picker-button (edge-window)))))
    (when button
      (multiple-value-bind (hpos vpos) (zone-origin button)
        (click-at (+ hpos (floor (clim3:width button) 2))
                  (+ vpos (floor (clim3:height button) 2)))))))

(defun click-on-slider ()
  (let ((slider (first (zones-in 'clim3-gadgets:slider (picker-zone)))))
    (multiple-value-bind (hpos vpos) (zone-origin slider)
      (click-at (+ hpos (floor (clim3:width slider) 2))
                (+ vpos (floor (clim3:height slider) 2))))))

(defun slide-to (number)
  "What the slider does when the user lets go."
  (let ((slider (first (zones-in 'clim3-gadgets:slider (picker-zone)))))
    (setf (clim3-gadgets:value slider) number)
    (clim3-gadgets:value-changed slider number)))

(defun picking-step-p (step)
  (and (consp step) (member (first step) '(:type :key :toggle :press :click :grab :slide :target)) t))

(define-generator gen-picking-step () #'picking-step-p
  (frequency (5 (tuple :type (gen-member "1" "7" " " "to" "x" "3 to ")))
             (4 (tuple :key (gen-member '(:left) '(:right) '(:home) '(:end) '(#\Backspace))))
             (3 (tuple :toggle))
             (2 (tuple :press))
             (2 (tuple :grab))
             (5 (tuple :click (gen-integer-in 1 9)))
             (2 (tuple :slide (gen-integer-in 1 9)))
             (2 (tuple :target (gen-integer-in 1 9)))))

(defun place-of-number (field)
  "The index in the text at which the part starts that the picker is for."
  (loop for (type start) in (clim3-application::picker-places
                             (clim3-application::reading field)
                             (clim3-application::known-caret field))
        when (typep type 'picked-number)
          return (aref (clim3-application::indices field) start)))

(defun check-picker-place (field)
  "The picker begins at its part, unless it has no room to the right of that."
  (let ((left (zone-origin (picker-zone)))
        (field-left (zone-origin field))
        (line-left (zone-origin (clim3-gadgets::field-line field)))
        (start (place-of-number field)))
    (classify (list :start (plusp start)))
    (cond ((>= (+ left (clim3:width (picker-zone))) (+ field-left (clim3:width field) -2)))
          ((zerop start)
           (holds (<= left (+ line-left 2))))
          (t
           ;; The place in the window is an integer.
           (holds (= start (rest (clim3-gadgets::position-at
                                  field (- (1+ left) line-left) 0))))))))

(defun check-picker (wanted-p)
  (let ((field (picking-field)))
    (holds (typep field 'clim3:typed-field))
    ;; The button after the field takes nothing away from it.
    (holds (>= (clim3:width field) (min 200 (clim3-sprawl:size (clim3:hsprawl field)))))
    (multiple-value-bind (number number-p) (number-at-caret field)
      (holds (eq (not (null (picker-zone))) (and wanted-p number-p))
             "Wanted: ~S, a number: ~S, zones: ~S, picker: ~S, shown: ~S, caret: ~S, places: ~S."
             wanted-p number-p (length (zones-in 'clim3-application::picker-zone (edge-window)))
             (clim3-application::picker field) (clim3-application::picker-shown-p field)
             (clim3-application::known-caret field)
             (clim3-application::picker-places (clim3-application::reading field)
                                               (clim3-application::known-caret field)))
      (when (picker-zone)
        (holds (eql number (first *picker-calls*)))
        (check-picker-place field)))))

(defun choose-with-keys (count)
  "Move the target of the keys COUNT times, and select it if it is in the picker. Return its
object."
  (loop repeat count do (press-key :down :meta))
  (let ((target (clim3-framebuffer::target clim3:*port*)))
    (when (and target
               (clim3-application::inside-picker-p (clim3-framebuffer::target-zone target)))
      (let ((number (clim3:gem (clim3-framebuffer::target-zone target))))
        (press-key #\Return)
        number))))

(defun perform-picking-step (step)
  "Return the number that is in the text now if the user has chosen one."
  (destructuring-bind (kind &optional argument) step
    (ecase kind
      (:type (clim3-framebuffer:handle-text-input (edge-entry) argument) nil)
      (:key (apply #'press-key argument) nil)
      (:toggle (press-key :f4) nil)
      (:press (press-picker-button) nil)
      (:grab (when (picker-zone) (click-on-slider)) nil)
      (:click (when (picker-zone) (click-on-number argument) argument))
      (:slide (when (picker-zone) (slide-to argument) argument))
      (:target (when (picker-zone) (choose-with-keys argument))))))

;;; An object for all of the text of a prompt answers it, so there it is a span.
(defproperty pickers.the-picker-is-for-the-caret
    ((kind (gen-member :accept :modal :edge :place)) (span-p (gen-boolean))
     (steps (list (gen-picking-step) :max-length 16)))
    (:suite :clim3.properties.pickers :cost :stateful)
  (with-edges (:width 500 :height 500)
    (setf (clim3:children (clim3:child (edge-window)))
          (cons (clim3:dialog-place) (clim3:children (clim3:child (edge-window)))))
    (settle)
    (let* ((*picker-calls* '())
           (type (if (or span-p (eq kind :accept)) 'picked-span 'picked-number))
           (place (first (zones-in 'clim3:dialog-place (edge-window))))
           (open-p nil))
      (run-script
       (append
        (loop for step in steps
              collect
              (let ((step step))
                (lambda ()
                  (let* ((field (picking-field))
                         (shown-p (not (null (picker-zone))))
                         (places (clim3-application::picker-places
                                  (clim3-application::reading field)
                                  (clim3-application::known-caret field)))
                         (calls (length *picker-calls*))
                         (chosen (perform-picking-step step)))
                    (classify (list (first step) shown-p (not (null chosen))))
                    (settle)
                    (holds (eq field (picking-field)))
                    (when (or (eq (first step) :toggle)
                              (and (eq (first step) :press) (not (eq kind :accept))))
                      (setf open-p (not shown-p)))
                    ;; Once there is nothing to pick, the user has to ask again.
                    (unless (nth-value 1 (number-at-caret field))
                      (setf open-p nil))
                    (check-picker open-p)
                    (when (and shown-p (not (member (first step) '(:toggle :press)))
                               (clim3-application::same-places-p
                                places (clim3-application::picker-places
                                        (clim3-application::reading field)
                                        (clim3-application::known-caret field))))
                      (holds (= calls (length *picker-calls*))))
                    (when chosen
                      (holds (member chosen
                                     (loop for (nil nil nil object)
                                             in (clim3-presentation::parsed
                                                 (clim3-application::reading field))
                                           collect object))))))))
        (list (lambda () (throw 'end-of-script :done))))
       (lambda ()
         (if (eq kind :accept)
             (clim3:accept type)
             (clim3:accepting-values (:place (if (eq kind :place) place kind))
               (clim3:field 'answer type)))))
      (settle)
      (holds (null (picker-zone)))
      (holds (null (clim3-ext:layers (edge-window)))))))

(defproperty application.a-moving-question-leaves-its-window
    ((picker-p (gen-boolean)) (help-p (gen-boolean)) (change-p (gen-boolean)))
    (:suite :clim3.properties.application :cost :stateful)
  (with-edges (:window-count 2 :width 650 :height 510)
    (mapc #'add-edge-pane *edge-windows*)
    (destructuring-bind (first second) *edge-windows*
      (use-edge-window first)
      (let* ((prior (content-field first))
             (next (if change-p (clim3-gadgets:text-field) prior))
             (*picker-calls* '()))
        (clim3:focus prior)
        (run-script
         (list (lambda ()
                 (when picker-p (press-key :f4))
                 (when help-p (press-key #\/ :control))
                 (settle)
                 (when help-p (holds (shown-typeout first)))
                 (when picker-p (holds (picker-zone)))
                 (let ((box (clim3:child first)))
                   (setf (clim3:children box) (butlast (clim3:children box)))
                   (when change-p
                     (push next (clim3:children box))
                     (holds (clim3:focus next))))
                 (settle)
                 (settle)
                 (holds (typep (clim3:focused-zone second) 'clim3-application::interactor-field))
                 (holds (null (shown-typeout first)))
                 (holds (null (picker-zone)))
                 (holds (eq next (clim3:focused-zone first)))
                 (clim3:supply '(2 . 7))))
         (lambda () (clim3:accept 'picked-span)))
        (settle)
        (holds (eq next (clim3:focused-zone first)))
        (holds (null (clim3:focused-zone second)))))))

;;; A picker belongs to the field that the user is in.
(defproperty pickers.the-picker-leaves-with-the-focus
    ((place (gen-member :modal :edge)) (always-p (gen-boolean)) (back-p (gen-boolean)))
    (:suite :clim3.properties.pickers)
  (with-edges (:width 500 :height 500)
    (let ((*picker-calls* '())
          (clim3:*show-pickers* (if always-p :always :on-demand))
          (checked-p nil))
      (run-script
       (list (lambda ()
               (settle)
               (unless always-p
                 (press-key :f4)
                 (settle))
               (holds (picker-zone))
               (let ((field (picking-field)))
                 (press-key #\Tab)
                 (settle)
                 (holds (not (eq field (picking-field))))
                 (holds (null (picker-zone)))
                 (when back-p
                   (press-key #\Tab :shift)
                   (settle)
                   (holds (eq field (picking-field)))
                   (holds (eq always-p (not (null (picker-zone)))))))
               (setf checked-p t)
               (throw 'end-of-script :done)))
       (lambda ()
         (clim3:accepting-values (:place place)
           (list (clim3:field 'number 'picked-number)
                 (clim3:field 'text 'string)))))
      (holds checked-p)
      (settle)
      (holds (null (clim3-ext:layers (edge-window)))))))

;;; Pickers that are there without being asked for. The abort gesture hides one until there
;;; is something else to pick.
(defproperty pickers.always-shown
    ((dialog-p (gen-boolean)) (number (gen-integer-in 1 9)))
    (:suite :clim3.properties.pickers)
  (with-edges (:width 500 :height 500)
    (let ((*picker-calls* '())
          (clim3:*show-pickers* :always)
          (checked-p nil))
      (run-script
       (list (lambda ()
               (settle)
               (holds (picker-zone))
               (press-key #\Esc)
               (settle)
               (holds (null (picker-zone)))
               (holds (typep (picking-field) 'clim3:typed-field))
               (clim3-framebuffer:handle-text-input (edge-entry) (princ-to-string number))
               (settle)
               (holds (picker-zone))
               (check-picker t)
               (press-key #\Esc)
               ;; The caret is still in the same number.
               (press-key :home)
               (settle)
               (holds (null (picker-zone)))
               (setf checked-p t)
               (throw 'end-of-script :done)))
       (lambda ()
         (if dialog-p
             (clim3:accepting-values () (clim3:field 'answer 'picked-span))
             (clim3:accept 'picked-span))))
      (holds checked-p))))
