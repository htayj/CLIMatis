(cl:in-package #:clim3-properties)

;;; The dialog for the arguments of a command. It has what was typed in the command line, its
;;; defaults follow the other arguments, and it gives what the line would have given.

(clim3:define-command asked-many
    ((a integer) (b integer :default (* 2 a))
     &optional (c integer :default (+ a b)) (d boolean :default (oddp a))
     &key (e typed-name) (f integer :default (- b)))
  (record-call 'asked-many a b c d e f))

(clim3:define-command asked-rest ((a integer) &rest others)
  (record-call 'asked-rest a others))

(defparameter *asked-table*
  (clim3:make-command-table :commands '(asked-many asked-rest typed-many typed-none typed-pay)))

(defun asked-line (a others named)
  "The text of a call of ASKED-MANY. OTHERS are the texts of B, C and D, or some of them."
  (format nil "asked-many ~D~{ ~A~}~{ ~A~}" a others named))

(defun expected-call (a others e f)
  "What ASKED-MANY records if it is called with the values of these texts."
  (destructuring-bind (&optional b c d) others
    (let* ((b (if b (parse-integer b) (* 2 a)))
           (c (if c (parse-integer c) (+ a b)))
           (d (if d (string= d "yes") (oddp a))))
      (list 'asked-many a b c d e (or f (- b))))))

(defun call-of-action (action)
  (let ((*calls* '()))
    (if (symbolp action)
        (funcall action)
        (apply (first action) (rest action)))
    (first *calls*)))

(defun asking-p ()
  (not (null clim3-application::*dialog*)))

(defun offered-value (name)
  "The text that the blank field for NAME shows, or the object in its gadget."
  (let ((entry (clim3-application::find-dialog-entry clim3-application::*dialog* name)))
    (cond ((not (clim3-application::text-entry-p entry))
           (first (clim3-application::entry-objects entry)))
          ((clim3-application::blank-entry-p entry)
           (clim3-gadgets::prompt (clim3-application::control entry)))
          (t
           nil))))

(defun check-offers (expected others f)
  "Each argument that is not given has the default that it would have in a call."
  (destructuring-bind (b c d final-f) (list (nth 2 expected) (nth 3 expected)
                                            (nth 4 expected) (nth 6 expected))
    (loop for value in (list b c)
          for name in '(b c)
          for index from 0
          do (unless (nth index others)
               (holds (equal (princ-to-string value) (offered-value name)))))
    (holds (eq d (offered-value 'd)))
    (unless f
      (holds (equal (princ-to-string final-f) (offered-value 'f))))))

(defun ask-for-line (line steps)
  "Type LINE and Meta-Return, and then do STEPS. Return what ACQUIRE-ACTION returned."
  (let ((*dialog-calls* '())
        (*dialog-action* :ask))
    (call-with-typing
     (lambda () (clim3:acquire-action clim3:*application*))
     (append (list (lambda ()
                     (clim3:focus (typing-field))
                     (clim3-framebuffer:handle-text-input (typing-entry) line)
                     (type-keystroke (typing-entry) '(#\Return :meta))))
             steps)
     :command-table *asked-table*)))

(defun enter-line (line)
  (call-with-typing
   (lambda () (clim3:acquire-action clim3:*application*))
   (list (lambda ()
           (clim3:focus (typing-field))
           (clim3-framebuffer:handle-text-input (typing-entry) line)
           (type-keystroke (typing-entry) '(#\Return))))
   :command-table *asked-table*))

(defproperty command-dialogs.the-dialog-gives-what-the-line-gives
    ((a (gen-integer-in 0 5)) (new-a (gen-integer-in -1 5))
     (others (gen-member '() '("8") '("8" "9") '("8" "9" "yes") '("8" "9" "no")))
     (e-p (gen-boolean)) (f (gen-integer-in -1 3)))
    (:suite :clim3.properties.command-dialogs)
  (let* ((e (if e-p (find "Zed" *typed-persons* :key #'typed-person-name :test #'string=) nil))
         (f (if (minusp f) nil f))
         ;; A name can only follow the arguments that are required.
         (others (if (or e f) (or others '("8")) others))
         (line (asked-line a others (append (if e '(":e Zed") '())
                                            (if f (list (format nil ":f ~D" f)) '()))))
         (final-a (if (minusp new-a) a new-a))
         (result (ask-for-line
                  line
                  (list (lambda ()
                          (holds (asking-p))
                          (unless (minusp new-a)
                            (setf (clim3:field-value 'a) new-a)))
                        (lambda ()
                          (check-offers (expected-call final-a others e f) others f)
                          (clim3:finish-dialog))))))
    (classify (list (length others) (minusp new-a)))
    (holds (consp result))
    (holds (equal (expected-call final-a others e f) (call-of-action (first result))))
    ;; A line without the second argument is not complete.
    (when (and others (minusp new-a))
      (holds (equal (call-of-action (first (enter-line line)))
                    (call-of-action (first result)))))))

(defun check-shown-text (name text)
  "The field for NAME contains TEXT, or its gadget has the object that TEXT stands for."
  (let* ((entry (clim3-application::find-dialog-entry clim3-application::*dialog* name))
         (shown (clim3-application::entry-text entry))
         (objects (clim3-application::entry-objects entry)))
    (cond ((clim3-application::text-entry-p entry)
           (holds (string= text (if (stringp shown) shown (clim3-edit:text-string shown)))))
          (t
           (holds (consp objects))
           (holds (equal objects
                         (clim3-application::objects-of
                          (clim3-presentation::read-contents
                           (clim3-application::entry-type entry)
                           (coerce text 'simple-vector)))))))))

(defun touched-names ()
  (loop for entry in (clim3-application::shown-entries clim3-application::*dialog*)
        when (and (clim3-application::text-entry-p entry)
                  (not (clim3-application::blank-entry-p entry)))
          collect (clim3-application::id entry)))

;;; Whatever is in the line, all of it is in the fields, and the line is still there when the
;;; user gives up.
(defproperty command-dialogs.giving-up-leaves-the-line
    ((line (gen-integer-in 0 (1- (length *dialog-lines*)))))
    (:suite :clim3.properties.command-dialogs)
  (destructuring-bind (text . expected) (elt *dialog-lines* line)
    (let* ((shown nil)
           (asked-p nil)
           (result (ask-for-line
                    text
                    (list (lambda ()
                            (when (asking-p)
                              (setf asked-p t)
                              (loop for (name text) in (rest expected)
                                    do (check-shown-text name text))
                              (holds (subsetp (touched-names) (mapcar #'first (rest expected))))
                              (type-keystroke (typing-entry) '(#\Escape))))
                          (lambda ()
                            (holds (not (asking-p)))
                            (holds (null (clim3-ext:layers (clim3-framebuffer:zone
                                                            (typing-entry)))))
                            (setf shown (field-value)))))))
      (cond ((equal expected '(typed-none))
             (holds (equal result '(typed-none))))
            (t
             (holds (eq asked-p (not (null expected))))
             (holds (eq result :end-of-script))
             (holds (string= text shown)))))))

;;; An argument that was left out before another one gets its default. If nobody knows that,
;;; the user has to give it.
(defproperty command-dialogs.no-gaps
    ((b (gen-integer-in 0 5)) (d (gen-integer-in 0 5)))
    (:suite :clim3.properties.command-dialogs)
  (let ((result (ask-for-line
                 (format nil "typed-many 1 :d ~D" d)
                 (list (lambda ()
                         (holds (null (clim3:finish-dialog)))
                         (holds (consp (clim3-application::complaints
                                        clim3-application::*dialog*))))
                       (lambda ()
                         (setf (clim3:field-value 'b) b)
                         (clim3:finish-dialog))))))
    (holds (consp result))
    (holds (equal (list 'typed-many 1 b nil d) (call-of-action (first result))))))

;;; There is no field for the rest of the arguments, so the line stays, and the user is told.
(5am:test (command-dialogs.any-number-of-arguments :suite :clim3.properties.command-dialogs)
  (5am:is (eq :end-of-script
              (ask-for-line "asked-rest 1 2 3"
                            (list (lambda ()
                                    (5am:is (not (asking-p)))
                                    (5am:is (string= "asked-rest 1 2 3" (field-value)))
                                    (5am:is (equal '(:error "This command has no dialog.")
                                                   (clim3-application::status *typing-pane*)))
                                    (clim3-framebuffer:handle-text-input (typing-entry) "4"))
                                  (lambda ()
                                    (5am:is (string= "asked-rest 1 2 34" (field-value)))
                                    (5am:is (not (equal "This command has no dialog."
                                                        (second (clim3-application::status
                                                                 *typing-pane*)))))))))))

;;; An application can have the arguments of an action from anywhere asked for in a dialog.

(defvar *asked-style* :line)

(defmethod clim3-ext:argument-style ((application typing-application) command-name)
  (declare (ignore command-name))
  *asked-style*)

(defproperty command-dialogs.a-dialog-in-place-of-the-line
    ((given (gen-member '() '(3) '(3 5) '(clim3:? 5) '(3 clim3:?))) (cancel-p (gen-boolean)))
    (:suite :clim3.properties.command-dialogs)
  (let* ((*asked-style* :dialog)
         (*dialog-calls* '())
         (*dialog-action* :ask)
         (asked-p nil)
         (missing-p (or (< (length given) 2) (and (member 'clim3:? given) t)))
         (result (call-with-typing
                  (lambda ()
                    (clim3-command::acquire-arguments-or-action
                     clim3:*application* 'asked-many (cons 'asked-many given)))
                  (list (lambda ()
                          (setf asked-p (asking-p))
                          (cond (cancel-p
                                 (clim3:cancel-dialog))
                                (t
                                 (setf (clim3:field-value 'a) 3)
                                 (setf (clim3:field-value 'b) 5)
                                 (clim3:finish-dialog)))))
                  :command-table *asked-table*)))
    (holds (eq asked-p missing-p))
    (cond ((and missing-p cancel-p)
           (holds (eq result :aborted)))
          (t
           (holds (second result))
           (holds (equal (expected-call 3 '("5") nil nil)
                         (call-of-action (cons 'asked-many (first result)))))))))
;;; A default that is another one each time it is computed. The user gets the one that the
;;; dialog shows, and a new one when an argument before it changes.

(defvar *drawn-numbers* 0)

(defun draw-number (a)
  (if (minusp a)
      (error "There is no number for ~D." a)
      (+ (* 1000 a) (incf *drawn-numbers*))))

(clim3:define-command asked-drawn
    ((a integer) (b integer :default (draw-number a))
     &optional (c integer :default (draw-number a)) (d integer))
  (record-call 'asked-drawn a b c d))

(defproperty command-dialogs.the-default-that-is-shown
    ((a (gen-integer-in 0 5)) (new-a (gen-integer-in 0 5)) (d (gen-integer-in 0 5)))
    (:suite :clim3.properties.command-dialogs)
  (let* ((*drawn-numbers* 0)
         (*asked-table* (clim3:make-command-table :commands '(asked-drawn)))
         (shown '())
         (drawn 0)
         (result (ask-for-line
                  (format nil "asked-drawn ~D" a)
                  (list (lambda ()
                          (holds (asking-p))
                          (setf (clim3:field-value 'd) d)
                          (setf (clim3:field-value 'a) new-a))
                        (lambda ()
                          (setf shown (mapcar #'offered-value '(b c)))
                          (setf drawn *drawn-numbers*)
                          (clim3:finish-dialog))))))
    (classify (= a new-a))
    (holds (every #'stringp shown))
    (holds (= drawn *drawn-numbers*))
    (holds (consp result))
    (holds (equal `(asked-drawn ,new-a ,@(mapcar #'parse-integer shown) ,d)
                  (call-of-action (first result))))))

;;; An object can be another one when the dialog is finished, and then a default can be
;;; unknown. The user is asked for it, whether the argument has to be given or not.
(defproperty command-dialogs.an-unknown-default-is-asked-for
    ((a (gen-integer-in -2 2)) (d-p (gen-boolean)))
    (:suite :clim3.properties.command-dialogs)
  (let* ((*drawn-numbers* 0)
         (arguments (loop for parameter in (clim3-ext:command-parameters 'asked-drawn)
                          collect (clim3-application::make-argument parameter '())))
         (action (clim3-application::make-action
                  'asked-drawn arguments (list* 'a a (if d-p '(d 4) '())))))
    (holds (equal action
                  (cond ((and (minusp a) d-p) `(asked-drawn ,a clim3:? clim3:? 4))
                        ((minusp a) `(asked-drawn ,a clim3:?))
                        (d-p `(asked-drawn ,a ,(+ (* 1000 a) 1) ,(+ (* 1000 a) 2) 4))
                        (t `(asked-drawn ,a ,(+ (* 1000 a) 1))))))))

;;; There is one question, for the argument that is not known. Giving that up gives up the
;;; command.
(5am:test (command-dialogs.a-dialog-can-leave-a-question :suite :clim3.properties.command-dialogs)
  (loop for (text key expected) in '(("7" #\Return ((-1 7 5) t)) ("" #\Escape :aborted))
        do (let ((*asked-style* :dialog)
                 (*dialog-calls* '())
                 (*dialog-action* '(asked-drawn -1 clim3:? 5))
                 (*calls* '()))
             (5am:is (equal expected
                            (call-with-typing
                             (lambda ()
                               (clim3-command::acquire-arguments-or-action
                                clim3:*application* 'asked-drawn '(asked-drawn)))
                             (list (lambda ()
                                     (clim3:focus (typing-field))
                                     (clim3-framebuffer:handle-text-input (typing-entry) text)
                                     (type-keystroke (typing-entry) (list key))))
                             :command-table (clim3:make-command-table
                                             :commands '(asked-drawn)))))
             (5am:is (null *calls*)))))

;;; A form is only read when the dialog is finished, wherever it was typed, and it is
;;; evaluated once by the command. After giving up, not even its symbols exist.

(defun type-into-field (name text)
  (clim3:focus (clim3-application::control
                (clim3-application::find-dialog-entry clim3-application::*dialog* name)))
  (clim3-framebuffer:handle-text-input (typing-entry) text))

(defun symbol-known-p (name)
  (not (null (find-symbol name '#:clim3-properties))))

(defproperty command-dialogs.a-form-is-read-at-the-end
    ((place (gen-member :line :dialog :both)) (end (gen-member :finish :cancel)))
    (:suite :clim3.properties.command-dialogs)
  (let* ((*package* (find-package '#:clim3-properties))
         (*asked-table* *form-table*)
         (*evaluated* '())
         (names (list (string (gensym "FORM-A-")) (string (gensym "FORM-B-"))))
         (forms (loop for name in names
                      collect (format nil "(evaluated '~A)" name)))
         (result (ask-for-line
                  (if (eq place :dialog)
                      "forms-keep"
                      (format nil "forms-keep ~A" (first forms)))
                  (list (lambda ()
                          (holds (asking-p))
                          (when (eq place :dialog)
                            (type-into-field 'form (first forms)))
                          (unless (eq place :line)
                            (type-into-field 'other (second forms))))
                        (lambda ()
                          (holds (null *evaluated*))
                          (holds (notany #'symbol-known-p names))
                          (if (eq end :finish)
                              (clim3:finish-dialog)
                              (clim3:cancel-dialog)))))))
    (holds (null *evaluated*))
    (cond ((eq end :cancel)
           (holds (eq result :end-of-script))
           (holds (notany #'symbol-known-p names)))
          (t
           (flet ((form (index)
                    `(evaluated ',(intern (nth index names)))))
             (holds (equal (first result)
                           `(forms-keep ,(form 0)
                                        ,@(if (eq place :line) '() (list :other (form 1)))))))))))

(defproperty command-dialogs.a-form-is-evaluated-once
    ((number (gen-integer-in 0 9)) (line-p (gen-boolean)))
    (:suite :clim3.properties.command-dialogs)
  (let* ((*package* (find-package '#:clim3-properties))
         (*asked-table* *form-table*)
         (*evaluated* '())
         (text (format nil "(evaluated ~D)" number))
         (result (ask-for-line
                  (if line-p (format nil "evaluate-form ~A" text) "evaluate-form")
                  (list (lambda ()
                          (holds (asking-p))
                          (unless line-p
                            (type-into-field 'clim3-command::form text)))
                        (lambda ()
                          (holds (null *evaluated*))
                          (clim3:finish-dialog))))))
    (holds (consp result))
    (holds (null *evaluated*))
    (let ((*standard-output* (make-broadcast-stream)))
      (apply (first (first result)) (rest (first result))))
    (holds (equal (list number) *evaluated*))))

;;; A default that is known while the user is typing, but not for the finished form, is asked
;;; for.

(defun default-for-form (form)
  (if (typep form 'clim3:form-text) 1 (error "There is no default for ~S." form)))

(clim3:define-command asked-form
    ((form clim3:form) (number integer :default (default-for-form form)))
  (record-call 'asked-form form number))

(5am:test (command-dialogs.a-default-for-a-form :suite :clim3.properties.command-dialogs)
  (let* ((*package* (find-package '#:clim3-properties))
         (*asked-table* (clim3:make-command-table :commands '(asked-form)))
         (result (ask-for-line "asked-form (evaluated 1)"
                               (list (lambda ()
                                       (5am:is (equal "1" (offered-value 'number)))
                                       (clim3:finish-dialog))))))
    (5am:is (equal '(asked-form (evaluated 1) clim3:?) (first result)))))

(clim3:define-command asked-color
    ((a integer) (b (member :choices ("red" "blue") :test equal)
                    :default (copy-seq (if (oddp a) "red" "blue"))))
  (record-call 'asked-color a b))

(defproperty command-dialogs.a-choice-offers-the-item-itself
    ((number (gen-integer-in 1 9)))
    (:suite :clim3.properties.command-dialogs :cost :stateful)
  (let ((*asked-table* (clim3:make-command-table :commands '(asked-color))) (item nil))
    (flet ((choose ()
             (let* ((entry (clim3-application::find-dialog-entry (current-dialog) 'b))
                    (choices (clim3:choices (clim3-application::entry-type entry))))
               (setf item (if (oddp number) (first choices) (second choices)))
               (holds (eq item (offered-value 'b))))
             (clim3:finish-dialog)))
      (let ((result (ask-for-line (format nil "asked-color ~D" number) (list #'choose))))
        (holds item)
        (holds (eq item (third (call-of-action (first result)))))))))
