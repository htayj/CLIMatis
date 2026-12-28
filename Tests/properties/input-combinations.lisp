(cl:in-package #:clim3-properties)

;;; A command dialog can start with text and objects in the same argument.
(clim3:define-command asked-list ((a integer) (b (sequence :element integer)))
  (list a b))

(defproperty input-combinations.a-mixed-argument-keeps-its-characters
    ((first (gen-integer-in 0 99)) (last (gen-integer-in 0 99)))
    (:suite :clim3.properties.input-combinations :cost :stateful)
  (with-edges (:width 600 :height 450)
    (let* ((elements (concatenate 'vector "(" (vector (clim3:buffer-object first 'integer))
                                  (format nil ", ~D)" last)))
           (given (list (cons 'a "2") (cons 'b elements)))
           (result (run-script
                    (list (lambda ()
                            (holds (equal (list first last) (clim3:field-value 'b)))
                            (clim3:finish-dialog)))
                    (lambda () (clim3-ext:accept-command 'asked-list :given given)))))
      (holds (equal result (list (list 'asked-list 2 (list first last))))))))

(define-regression input-combinations.a-mixed-argument-keeps-its-characters.last
  input-combinations.a-mixed-argument-keeps-its-characters 7 8)

(define-planted-defect input-combinations.only-the-objects-count
    (:suite :clim3.properties.input-combinations :function clim3-application::put-text-into-entry)
  (lambda (entry text)
    (call-original entry text)
    (unless (stringp text)
      (setf (clim3-application::entry-elements entry)
            (map 'simple-vector #'third (clim3-edit:text-extents text))))))

;;; The outer dialog can still be seen in another window.
(defproperty input-combinations.return-belongs-to-the-inner-dialog
    ((digit (gen-integer-in 2 9)) (return-p (gen-boolean)))
    (:suite :clim3.properties.input-combinations :cost :stateful)
  (with-edges (:width 650 :height 500)
    (setf (clim3-application::port clim3:*application*) clim3:*port*)
    (let* ((text nil)
           (result
             (run-script
              (list (lambda ()
                      (clim3:accepting-values (:place :window)
                        (clim3:field :inner 'string :default "inner")))
                    (lambda ()
                      (clim3-framebuffer:handle-text-input (edge-entry) (princ-to-string digit))
                      (when return-p (press-key #\Return))
                      (holds (equal "inner" (clim3:field-value :inner)))
                      (clim3:cancel-dialog))
                    (lambda ()
                      (settle)
                      (setf text (clim3-gadgets:value (picking-field)))
                      (holds (eql (parse-integer text) (clim3:field-value :outer)))
                      (clim3:finish-dialog)))
              (lambda () (clim3:accepting-values (:place :edge)
                           (clim3:field :outer 'integer :default 1))))))
      (holds (equal (princ-to-string digit) text))
      (holds (equal result (list (list :outer digit) t))))))

(define-regression input-combinations.return-belongs-to-the-inner-dialog.enter
  input-combinations.return-belongs-to-the-inner-dialog 9 t)
(define-regression input-combinations.return-belongs-to-the-inner-dialog.edit
  input-combinations.return-belongs-to-the-inner-dialog 9 nil)

;;; A callback can leave the inner dialog without returning from it.
(defproperty input-combinations.each-control-belongs-to-its-dialog
    ((kind (gen-member :text :toggle :done :cancel)) (digit (gen-integer-in 2 9)))
    (:suite :clim3.properties.input-combinations :cost :stateful)
  (with-edges (:width 650 :height 500)
    (setf (clim3-application::port clim3:*application*) clim3:*port*)
    (let ((left-p nil))
      (run-script
       (list (lambda ()
               (settle)
               (holds (eq :left
                          (catch 'leave-inner
                            (clim3:accepting-values (:place :window)
                              (clim3:field :inner 'string :default "inner")))))
               (holds (eql (if (eq kind :text) digit 1) (clim3:field-value :outer)))
               (holds (eq (eq kind :toggle) (clim3:field-value :flag)))
               (setf left-p t)
               (clim3:finish-dialog))
             (lambda ()
               (ecase kind
                 (:text (clim3-framebuffer:handle-text-input (edge-entry) (princ-to-string digit)))
                 (:toggle
                  (let ((toggle (first (zones-in 'clim3-gadgets:toggle (edge-window)))))
                    (setf (clim3-gadgets:value toggle) t)
                    (clim3-gadgets:value-changed toggle t)))
                 ((:done :cancel)
                  (let* ((frame (first (zones-in 'clim3-application::dialog-frame (edge-window))))
                         (buttons (zones-in 'clim3-gadgets:button frame)))
                    (holds (= 2 (length buttons)))
                    (clim3-gadgets::clicked (nth (if (eq kind :done) 0 1) buttons) nil))))
               (holds (not (nth-value 1 (clim3:field-value :outer))))
               (holds (equal "inner" (clim3:field-value :inner)))
               (throw 'leave-inner :left)))
       (lambda ()
         (clim3:accepting-values (:place :edge)
           (list (clim3:field :outer 'integer :default 1)
                 (clim3:field :flag 'boolean :default nil :style :toggle)
                 (when (clim3:field-value :flag) (clim3:field :more 'integer :default 2))))))
      (holds left-p))))

(define-regression input-combinations.each-control-belongs-to-its-dialog.throw
  input-combinations.each-control-belongs-to-its-dialog :text 8)
(define-regression input-combinations.each-control-belongs-to-its-dialog.toggle
  input-combinations.each-control-belongs-to-its-dialog :toggle 8)
(define-regression input-combinations.each-control-belongs-to-its-dialog.done
  input-combinations.each-control-belongs-to-its-dialog :done 8)
(define-regression input-combinations.each-control-belongs-to-its-dialog.cancel
  input-combinations.each-control-belongs-to-its-dialog :cancel 8)

;;; Moving the focus need not change the contents of either field.
(defproperty input-combinations.the-restored-request-follows-the-focus
    ((digit (gen-integer-in 3 9)) (throw-p (gen-boolean)))
    (:suite :clim3.properties.input-combinations :cost :stateful)
  (with-edges (:width 650 :height 500)
    (setf (clim3-application::port clim3:*application*) clim3:*port*)
    (let* ((other nil)
           (result
             (run-script
              (list (lambda ()
                      (setf other (entry-field (second (dialog-entries))))
                      (clim3:focus other)
                      (clim3:focus (entry-field (first (dialog-entries))))
                      (catch 'leave-inner
                        (clim3:accepting-values (:place :window) (clim3:field :inner 'string)))
                      (clim3:supply digit)
                      (clim3:finish-dialog))
                    (lambda ()
                      (clim3:focus other)
                      (if throw-p (throw 'leave-inner nil) (clim3:cancel-dialog))))
              (lambda ()
                (clim3:accepting-values (:place :edge)
                  (list (clim3:field :a 'integer :default 1)
                        (clim3:field :b 'integer :default 2)))))))
      (holds (equal result (list (list :a 1 :b digit) t))))))

(define-regression input-combinations.the-restored-request-follows-the-focus.second
  input-combinations.the-restored-request-follows-the-focus 7 nil)
(define-regression input-combinations.the-restored-request-follows-the-focus.throw
  input-combinations.the-restored-request-follows-the-focus 7 t)

(defun drag-to-number (field number click-p)
  (flet ((point (value)
           (let ((zone (find value (zones-in 'clim3:standard-presentation (picker-zone))
                             :key #'clim3:gem)))
             (multiple-value-bind (x y) (zone-origin zone)
               (clim3-framebuffer:handle-pointer-position
                (edge-entry) (+ x (floor (clim3:width zone) 2)) (+ y (floor (clim3:height zone) 2)))))))
    (point (if click-p number 1))
    (let ((before (clim3-gadgets:value field))
          (picker (picker-zone)))
      (clim3-framebuffer:handle-button-press (edge-entry) 1 0)
      (unwind-protect
           (progn
             ;; Without the drag translator a click inserts on the press.
             (holds (equal before (clim3-gadgets:value field)))
             (unless click-p
               (point number)
               (holds (eq field (clim3:focused-zone (edge-window))))
               (holds (eq picker (picker-zone)))))
        (clim3-framebuffer:handle-button-release (edge-entry) 1 0)))))

;;; A picker never answers a request, not even the one for its own field.
(defproperty input-combinations.a-picker-inserts-in-its-own-field
    ((kind (gen-member :alone :other :own)) (way (gen-member :slide :click :target :drag :drop))
     (number (gen-integer-in 3 9)))
    (:suite :clim3.properties.input-combinations :cost :stateful)
  (with-edges (:width 600 :height 450)
    (let ((field (clim3:typed-field 'picked-number :value 2))
          (*picker-calls* '())
          (inserted-p nil))
      (setf (clim3:child (edge-window)) (clim3:top (clim3:vsnug field)))
      (settle)
      (flet ((pick ()
               (if (eq kind :own)
                   (setf field (typein-field))
                   (clim3:focus field))
               (press-key :f4)
               (set-test-entry-size (edge-entry) 480 350)
               (settle)
               (holds (picker-zone))
               (let ((chosen (ecase way
                               (:slide (slide-to number) number)
                               (:click (click-on-number number) number)
                               ((:drag :drop)
                                (with-translators ('())
                                  (clim3-ext:add-translator
                                   (make-instance 'clim3:drag-translator
                                     :name 'pick-by-dragging :from-type 'picked-number
                                     :destination-type 'picked-number :to-type 'picked-number
                                     :function (lambda (from to) (declare (ignore from)) to)))
                                  (drag-to-number field number (eq way :drag))
                                  number))
                               (:target (choose-with-keys 1)))))
                 (settle)
                 (holds chosen)
                 (holds (eql chosen (clim3:typed-field-object field)))
                 (holds (picker-zone))
                 (setf inserted-p t))))
        (if (eq kind :alone)
            (pick)
            (let ((result (run-script (list #'pick (supply 1))
                                      (lambda () (clim3:accept
                                                  (if (eq kind :own) 'picked-number 'integer))))))
              (holds (eql (first result) 1))))
        (holds inserted-p)))))

(define-regression input-combinations.a-picker-inserts-in-its-own-field.elsewhere
  input-combinations.a-picker-inserts-in-its-own-field :other :slide 7)
(define-regression input-combinations.a-picker-inserts-in-its-own-field.whole
  input-combinations.a-picker-inserts-in-its-own-field :own :click 7)
(define-regression input-combinations.a-picker-inserts-in-its-own-field.alone
  input-combinations.a-picker-inserts-in-its-own-field :alone :target 7)

(define-regression input-combinations.a-picker-inserts-in-its-own-field.short-drag
  input-combinations.a-picker-inserts-in-its-own-field :other :drag 7)
(define-regression input-combinations.a-picker-inserts-in-its-own-field.drop
  input-combinations.a-picker-inserts-in-its-own-field :other :drop 7)

;;; A new interaction in a picker callback has its own destinations.
(defproperty input-combinations.a-picker-callback-can-ask-a-question
    ((dialog-p (gen-boolean)) (number (gen-integer-in 3 9)))
    (:suite :clim3.properties.input-combinations :cost :stateful)
  (with-edges (:width 600 :height 450)
    (let ((field (clim3:typed-field 'picked-number :value 2))
          (*picker-calls* '()))
      (setf (clim3-application::port clim3:*application*) clim3:*port*)
      (setf (clim3:child (edge-window)) (clim3:top (clim3:vsnug field)))
      (settle)
      (clim3:focus field)
      (press-key :f4)
      (settle)
      (let ((clim3-presentation::*supply-source*
              (first (zones-in 'clim3-gadgets:slider (picker-zone)))))
        (holds clim3-presentation::*supply-source*)
        (if dialog-p
            (let ((result
                    (run-script (list (supply number) #'clim3:finish-dialog)
                                (lambda () (clim3:accepting-values (:place :window)
                                             (clim3:field :n 'integer))))))
              (holds (equal result (list (list :n number) t))))
            (clim3-application::call-as-application
             clim3:*application* (lambda () (holds (not (clim3:supply number)))))))
      (holds (eql 2 (clim3:typed-field-object field))))))

(define-regression input-combinations.a-picker-callback-can-ask-a-question.application
  input-combinations.a-picker-callback-can-ask-a-question nil 7)
(define-regression input-combinations.a-picker-callback-can-ask-a-question.dialog
  input-combinations.a-picker-callback-can-ask-a-question t 7)

;;; A non-modal dialog leaves whole requests, not invisible parts.
(defproperty input-combinations.a-dialog-covers-the-part
    ((number (gen-integer-in 2 9)) (whole-p (gen-boolean)))
    (:suite :clim3.properties.input-combinations :cost :stateful)
  (with-edges (:width 650 :height 500)
    (let* ((span (cons 1 number))
           (result
             (run-script
              (list (lambda ()
                      (clim3-framebuffer:handle-text-input (edge-entry) "1 to ")
                      (clim3:accepting-values (:place :edge) (clim3:field :name 'string)))
                    (lambda ()
                      (holds (null (clim3:supply number)))
                      (if whole-p (clim3:supply span) (clim3:cancel-dialog)))
                    (lambda ()
                      (holds (not whole-p))
                      (holds (equal "1 to " (clim3-gadgets:value (typein-field))))
                      (clim3:supply span)))
              (lambda () (clim3:accept 'typed-span)))))
      (holds (equal span (first result))))))

(define-regression input-combinations.a-dialog-covers-the-part.cancel
  input-combinations.a-dialog-covers-the-part 8 nil)

;;; Return in a field is not necessarily the end of the dialog.
(defproperty input-combinations.only-a-finished-dialog-reads-a-form
    ((finish-p (gen-boolean)) (digit (gen-integer-in 1 9)))
    (:suite :clim3.properties.input-combinations :cost :stateful)
  (with-edges (:width 600 :height 450)
    (let ((*package* (find-package '#:clim3-properties))
          (name (symbol-name (gensym "DIALOG-FORM-"))))
      (unwind-protect
           (let ((result
                   (run-script
                    (list (lambda ()
                            (clim3-framebuffer:handle-text-input (edge-entry) name)
                            (press-key #\Return))
                          (lambda ()
                            (holds (not (symbol-known-p name)))
                            (if finish-p
                                (progn (clim3:supply digit) (clim3:finish-dialog))
                                (clim3:cancel-dialog))))
                    (lambda ()
                      (clim3:accepting-values (:place :edge)
                        (list (clim3:field :form 'clim3:form) (clim3:field :n 'integer)))))))
             (holds (eq finish-p (second result)))
             (holds (eq finish-p (symbol-known-p name))))
        (when (symbol-known-p name) (unintern (find-symbol name)))))))

(define-regression input-combinations.only-a-finished-dialog-reads-a-form.cancel
  input-combinations.only-a-finished-dialog-reads-a-form nil 2)

(clim3:define-presentation-type counted-input (clim3:integer-type) ())

(defvar *finished-inputs* '())

(defmethod clim3:finish-object ((type counted-input) value)
  (push value *finished-inputs*)
  value)

(defproperty input-combinations.one-return-finishes-once
    ((digit (gen-integer-in 1 9)))
    (:suite :clim3.properties.input-combinations :cost :stateful)
  (with-edges (:width 600 :height 450)
    (let ((*finished-inputs* '()))
      (run-script (list (lambda ()
                          (clim3-framebuffer:handle-text-input (edge-entry) (princ-to-string digit))
                          (press-key #\Return)))
                  (lambda () (clim3:accepting-values (:place :edge)
                               (clim3:field :n 'counted-input))))
      (holds (equal (list digit) *finished-inputs*)))))

(define-regression input-combinations.one-return-finishes-once.number
  input-combinations.one-return-finishes-once 7)

;;; The arguments of a command are ordered, not mutually dependent.
(clim3:define-command asked-chain ((a boolean) (b boolean :default a) (c boolean :default b))
  (list a b c))

(defproperty input-combinations.defaults-follow-one-another
    ((yes-p (gen-boolean)))
    (:suite :clim3.properties.input-combinations :cost :stateful)
  (let ((*asked-table* (clim3:make-command-table :commands '(asked-chain))))
    (holds (equal (ask-for-line (if yes-p "asked-chain yes" "asked-chain no")
                                (list #'clim3:finish-dialog))
                  (list (list 'asked-chain yes-p yes-p yes-p))))))

(define-regression input-combinations.defaults-follow-one-another.yes
  input-combinations.defaults-follow-one-another t)

;;; Two types of the same class can have different pickers.
(clim3:define-presentation-type picked-bound (clim3:integer-type) ())

(defmethod clim3:make-picker ((type picked-bound) object view)
  (declare (ignore object view))
  (clim3:present (clim3:low type) :type type))

(clim3:define-command pick-low ((a (picked-bound :low 1 :high 5))) a)
(clim3:define-command pick-top ((a (picked-bound :low 6 :high 9))) a)

(defproperty input-combinations.a-picker-knows-the-bounds
    ((low-p (gen-boolean)) (width (gen-integer-in 400 600)))
    (:suite :clim3.properties.input-combinations :cost :stateful)
  (let ((checked-p nil))
    (call-with-typing
     (lambda () (clim3:acquire-action clim3:*application*))
     (list (lambda ()
             (set-test-entry-size (typing-entry) 600 420)
             (clim3:focus (typing-field))
             (clim3-framebuffer:handle-text-input (typing-entry) (if low-p "pick-low " "pick-top "))
             (type-keystroke (typing-entry) '(:f4))
             (settle)
             (clim3-application::select-everything (typing-field))
             (clim3-framebuffer:handle-text-input (typing-entry) (if low-p "pick-top " "pick-low "))
             (set-test-entry-size (typing-entry) width 310)
             (settle)
             (let ((picker (first (zones-in 'clim3-application::picker-zone
                                            (clim3-ext:root-zone *typing-pane*)))))
               (holds picker)
               (holds (equal (list (if low-p 6 1))
                             (mapcar #'clim3:gem (zones-in 'clim3:standard-presentation picker)))))
             (setf checked-p t)))
     :command-table (clim3:make-command-table :commands '(pick-low pick-top)))
    (holds checked-p)))

(define-regression input-combinations.a-picker-knows-the-bounds.next
  input-combinations.a-picker-knows-the-bounds t 435)

;;; A parser can construct a new type on each reading of the same text.
(clim3:define-presentation-type fresh-number (clim3:integer-type) ())
(clim3:define-presentation-type fresh-part () ())

(defvar *fresh-low* 1)
(defvar *fresh-zones* '())

(defmethod clim3:parse ((type fresh-part) buffer view)
  (clim3:parse (clim3:ptype 'fresh-number :low *fresh-low* :high 9) buffer view))

(defmethod clim3:make-picker ((type fresh-number) object view)
  (declare (ignore object view))
  (let ((zone (clim3:keyed (clim3:low type) (clim3:present (clim3:low type) :type type))))
    (push zone *fresh-zones*)
    zone))

(defproperty input-combinations.a-fresh-type-can-keep-its-picker
    ((low (gen-integer-in 2 9)))
    (:suite :clim3.properties.input-combinations :cost :stateful)
  (with-edges (:width 600 :height 450)
    (let ((*fresh-low* 1) (*fresh-zones* '())
          (field (clim3:typed-field 'fresh-part)))
      (setf (clim3:child (edge-window)) (clim3:top (clim3:vsnug field)))
      (settle)
      (clim3:focus field)
      (press-key :f4)
      (settle)
      (let ((first (first *fresh-zones*)))
        (holds first)
        (clim3-application::show-contents field)
        (settle)
        (holds (eq first (first *fresh-zones*)))
        (holds (clim3-application::inside-picker-p first))
        (setf *fresh-low* low)
        (clim3-application::show-contents field)
        (settle)
        (holds (not (eq first (first *fresh-zones*))))
        (holds (clim3-application::inside-picker-p (first *fresh-zones*)))
        (holds (eql low (clim3:gem (first (zones-in 'clim3:standard-presentation (picker-zone))))))))))

(define-regression input-combinations.a-fresh-type-can-keep-its-picker.bounds
  input-combinations.a-fresh-type-can-keep-its-picker 6)

;;; Once complained about, changes are checked even after an incomplete one.
(defproperty input-combinations.a-complaint-follows-the-edit
    ((digit (gen-integer-in 3 9)))
    (:suite :clim3.properties.input-combinations :cost :stateful)
  (with-edges (:width 600 :height 450)
    (let ((last nil))
      (run-script
       (list (lambda ()
               (clim3-framebuffer:handle-text-input (edge-entry) "2")
               (clim3:finish-dialog)
               (press-key #\Backspace)
               (clim3-framebuffer:handle-text-input (edge-entry) (princ-to-string digit))
               (clim3:cancel-dialog)))
       (lambda ()
         (clim3:accepting-values (:place :edge :check (lambda ()
                                                        (setf last (clim3:field-value :n))
                                                        "Still invalid"))
           (clim3:field :n 'integer))))
      (holds (eql last digit)))))

(define-regression input-combinations.a-complaint-follows-the-edit.blank
  input-combinations.a-complaint-follows-the-edit 3)

;;; An argument must not bypass the history setting of the field.
(defproperty input-combinations.no-history-for-the-parts
    ((number (gen-integer-in 1 5)))
    (:suite :clim3.properties.input-combinations :cost :stateful)
  (let ((text (format nil "~D to " number)) (after nil))
    (accept-typed 'typed-span
                  (list (lambda ()
                          (clim3-framebuffer:handle-text-input (typing-entry) text)
                          (type-keystroke (typing-entry) '(#\Escape :meta))
                          (holds (null (clim3-application::entries (typing-possibilities))))
                          (type-keystroke (typing-entry) '(#\y :control :meta))
                          (setf after (field-value)))) :history nil)
    (holds (equal text after))))

(define-regression input-combinations.no-history-for-the-parts.span
  input-combinations.no-history-for-the-parts 1)

;;; Without a parameter there is nowhere to correct extra text in a dialog.
(defproperty input-combinations.an-extra-argument-stays-on-the-line
    ((extra (gen-member " EXTRA" " 1" " :a 3")))
    (:suite :clim3.properties.input-combinations :cost :stateful)
  (let ((line (concatenate 'string "typed-none" extra)) (after nil))
    (ask-for-line line (list (lambda () (setf after (field-value)))))
    (holds (equal line after))))

(define-regression input-combinations.an-extra-argument-stays-on-the-line.extra
  input-combinations.an-extra-argument-stays-on-the-line " EXTRA")

;;; An update of a pane changes the limit of the transcript it keeps.
(defproperty input-combinations.the-new-limit-counts
    ((limit (gen-integer-in 1 2)))
    (:suite :clim3.properties.input-combinations :cost :stateful)
  (let ((*typing-pane-options* '(:transcript-lines 3 :transcript-limit 5)))
    (call-with-typing
     (lambda ()
       (clim3:accept 'integer :prompt "N")
       (let ((*typing-pane-options* (list :transcript-lines 3 :transcript-limit limit)))
         (clim3:update (clim3:child (clim3-framebuffer:zone (typing-entry))) (make-typing-zone)))
       (clim3:accept 'integer :prompt "N")
       (clim3:accept 'integer :prompt "N")
       (holds (equal (last '("N: 1" "N: 2" "N: 3") limit)
                     (mapcar #'first (shown-answers (clim3-application::transcript *typing-pane*))))))
     (list (supply 1) (supply 2) (supply 3)))))

(define-regression input-combinations.the-new-limit-counts.smaller
  input-combinations.the-new-limit-counts 1)
