(cl:in-package #:clim3-properties)

;;; Typing the answer to a request. The main property is that nothing but the contents
;;; of the field and the position of the caret matters: a new field with the same
;;; contents shows the same, asks for the same, and gives the same answer.

(defclass typed-person ()
  ((name :initarg :name :reader typed-person-name)))

(defmethod print-object ((person typed-person) stream)
  (print-unreadable-object (person stream :identity t)
    (write-string (typed-person-name person) stream)))

(defmethod clim3:unparse (type (object typed-person) stream view)
  (declare (ignore type view))
  (clim3:write-token (typed-person-name object) stream))

(defun typed-persons (names)
  (loop for name in names collect (make-instance 'typed-person :name name)))

;;; One name is the beginning of another one, one has a space, and two are equal.
(defparameter *typed-persons*
  (typed-persons '("Al" "Alba" "Albavin" "Bo Li" "Bob" "Bob" "Zed")))

(clim3:define-presentation-type typed-name (clim3:member-type) ()
  (:default-initargs :choices *typed-persons* :name-key #'typed-person-name))

(clim3:define-presentation-type typed-span () ())

(defmethod clim3:ptypep (object (type typed-span))
  (typep object '(cons integer integer)))

(defmethod clim3:parse ((type typed-span) buffer view)
  (let ((position (clim3:buffer-position buffer))
        (start (clim3:parse (clim3:ptype 'integer) buffer view)))
    (clim3:parse (clim3:ptype 'member :choices '("to") :test #'equal) buffer view)
    (let ((end (clim3:parse (clim3:ptype 'integer) buffer view)))
      (when (< end start)
        (clim3:signal-parse-error buffer :position position
                                         :message "It ends before it starts."))
      (values (cons start end)))))

(clim3:define-command typed-pay ((amount integer) (person typed-name))
  (record-call 'typed-pay amount person))

(clim3:define-command typed-none ()
  (record-call 'typed-none))

(clim3:define-command typed-span ((span typed-span) (amount integer))
  (record-call 'typed-span span amount))

;;; What is typed for it must not be remembered.
(clim3:define-presentation-type typed-secret (clim3:string-type) ())

(defmethod clim3:history-key ((type typed-secret))
  nil)

(clim3:define-command typed-login ((person typed-name) (secret typed-secret))
  (record-call 'typed-login person secret))

(clim3:define-command typed-secrets ((secrets (sequence :element typed-secret))
                                     (amount integer))
  (record-call 'typed-secrets secrets amount))

(defparameter *typed-table*
  (clim3:make-command-table :commands '(typed-pay typed-none typed-span)
                            :keystrokes '((((#\n)) typed-none))))

(defparameter *secret-table*
  (clim3:make-command-table :commands '(typed-login typed-secrets)))

(defun long-name-p (person)
  (> (length (typed-person-name person)) 2))

(defparameter *typed-types*
  `(integer
    typed-name
    typed-span
    clim3:command
    (or :types (integer typed-name))
    (sequence :element integer)
    (clim3:satisfying :type typed-name :predicate long-name-p)
    t))

(defclass typing-application (clim3:standard-application) ()
  (:default-initargs :command-table *typed-table*))

(defun person-entry (person)
  (clim3-application::object-fragment person (clim3:ptype 'typed-name)))

(defmethod initialize-instance :after ((application typing-application) &key)
  (loop for (key . entries)
          in `((integer "7" "12")
               (typed-name ,(person-entry (sixth *typed-persons*)) "Alba" "gone")
               (clim3:command "typed-pay 5 Zed" "typed-none"))
        do (setf (clim3:input-history application key) entries)))

(defvar *typing-pane*)

(defun typing-session ()
  (clim3-application::session *typing-pane*))

(defun typing-field ()
  (clim3-application::field (typing-session)))

(defun typing-entry ()
  (first (clim3-framebuffer:zone-entries clim3:*port*)))

(defvar *typing-pane-options* '())

(defun make-typing-zone ()
  (clim3:vbox* (apply #'clim3:interactor-pane *typing-pane-options*)
               (clim3-gadgets:text-field)))

(defun other-field ()
  "The text field of the application."
  (find-if-not (lambda (field) (typep field 'clim3-application::interactor-field))
               (zones-in 'clim3-gadgets:text-field
                         (clim3-framebuffer:zone (typing-entry)))
               :from-end t))

(defun call-with-typing (function script &key (command-table *typed-table*))
  "Call FUNCTION while SCRIPT, a list of functions, does what the user would do. Return
a list of the values of FUNCTION, or a keyword that says how it was left."
  (let* ((clim3-ext:*input-context* '())
         (clim3-ext:*command-table* command-table)
         (clim3:*port* (make-instance 'scripted-port :script script))
         (clim3:*application* (make-instance 'typing-application
                                             :command-table command-table))
         (clim3:*key-handler* (make-instance 'clim3-application::application-key-handler))
         (clim3:*button-handler* clim3:*null-button-handler*)
         (clim3-edit:*kill-ring* '())
         (holder (clim3:window (clim3:wrap (make-typing-zone))))
         (*typing-pane* (first (zones-in 'clim3:interactor-pane holder))))
    (clim3:connect holder clim3:*port*)
    (set-test-entry-size (typing-entry) 500 100)
    (let ((result :aborted))
      (catch 'clim3:abort
        (setf result
              (catch 'end-of-script
                (multiple-value-list (funcall function)))))
      result)))

(defun accept-typed (type script &rest options)
  (call-with-typing (lambda () (apply #'clim3:accept type options)) script))

;;; The contents of a field, as something that a new field can be given.

(defun typing-contents ()
  "The text, the objects with their places, and the caret."
  (let ((field (typing-field)))
    (list (clim3-gadgets:value field)
          (rest (buffer-state (clim3-gadgets::buffer field)))
          (clim3-gadgets:caret-index field))))

(defun set-typing-contents (contents)
  (destructuring-bind (text extents caret) contents
    (let ((field (typing-field)))
      (clim3-application::replace-text
       field 0 0 (clim3-edit:make-fragment text extents))
      (clim3-gadgets::operate
       field (lambda () (clim3-gadgets::put-caret field (cons 0 caret))))
      (clim3-application::follow-contents field))))

(defun typing-signature ()
  "What the user sees, and what can be supplied."
  (destructuring-bind (kind argument) (clim3-application::status *typing-pane*)
    (list kind
          (if (eq kind :candidates)
              (loop for candidate in argument
                    collect (cons (clim3-presentation::candidate-name candidate)
                                  (clim3-presentation::candidate-object candidate)))
              argument)
          (clim3-gadgets:wrong-range (typing-field))
          (clim3-gadgets:annotations (typing-field))
          (loop for context in clim3-ext:*input-context*
                collect (list (clim3-presentation:type-description
                               (clim3:input-context-type context))
                              (if (clim3-ext:part-request-p context)
                                  (clim3-application::range context)
                                  (clim3-presentation::default context)))))))

(defparameter *typed-pieces*
  '("a" "Al" "lb" "b" "Bo" "Li" "1" "2" "7" " " " " "," "(" ")" "\"" "\\" "to" "x"
    "typed-pay" "typed-" "none" "typed-span" "yes"))

(defparameter *supplied-objects*
  (append (list 3 40 '(1 . 5) 'typed-none '(typed-pay 5 clim3:?) '(1 2))
          (list (first *typed-persons*) (fourth *typed-persons*) (sixth *typed-persons*))))

(defun supply-for-typing (object)
  (cond ((and (consp object) (eq (first object) 'typed-pay))
         (clim3:supply object 'clim3:command))
        ((eq object 'typed-none)
         (clim3:supply object 'clim3:command-name))
        (t
         (clim3:supply object))))

(defun typing-step-p (step)
  (and (consp step)
       (member (first step) '(:type :key :supply :candidate :caret :compose :away :back
                              :update :paste :clear))
       t))

(defparameter *typing-keys*
  '((#\Tab) (#\Backspace) (:left) (:right) (:home) (:end) (:delete) (#\z :control)
    (#\z :control :shift) (#\k :control) (#\y :control) (:left :shift) (#\Esc)
    (#\y :control :meta) (#\y :meta) (:up) (:down)
    (#\Return)))

(define-generator gen-typing-step () #'typing-step-p
  (frequency (12 (tuple :type (gen-integer-in 0 (1- (length *typed-pieces*)))))
             (9 (tuple :key (apply #'gen-member *typing-keys*)))
             (3 (tuple :key (gen-member '(#\z :control))))
             (4 (tuple :supply (gen-integer-in 0 (1- (length *supplied-objects*)))))
             (2 (tuple :candidate (gen-natural)))
             (3 (tuple :caret (gen-natural)))
             (2 (tuple :compose (gen-boolean)))
             (1 (tuple :away)) (1 (tuple :back))
             (2 (tuple :update))
             (1 (tuple :paste (gen-boolean)))
             (1 (tuple :clear))))

(defun candidate-zones ()
  (zones-in 'clim3:presentation *typing-pane*))

(defun perform-typing-step (step)
  (destructuring-bind (kind &optional argument) step
    (let ((entry (typing-entry))
          (field (typing-field)))
      (ecase kind
        (:type (clim3-framebuffer:handle-text-input
                entry (elt *typed-pieces* argument)))
        (:key (type-keystroke entry argument))
        (:supply (supply-for-typing (elt *supplied-objects* argument)))
        (:candidate
         (let ((zones (candidate-zones)))
           (when zones
             (let ((zone (elt zones (mod argument (length zones)))))
               (clim3:supply (clim3:gem zone) (clim3:presentation-label zone))))))
        (:caret
         (clim3-gadgets::operate
          field (lambda ()
                  (clim3-gadgets::put-caret
                   field (cons 0 (mod argument (1+ (length (clim3-gadgets:value field)))))))))
        (:compose (clim3-framebuffer:handle-composition entry (if argument "ka" "") nil))
        (:away (clim3:focus (other-field)))
        (:back (clim3:focus field))
        (:update
         (clim3:update (clim3:child (clim3-framebuffer:zone entry)) (make-typing-zone)))
        (:paste (setf (clim3:clipboard clim3:*port*) (if argument "12 " "Al"))
         (type-keystroke entry '(#\v :control)))
        (:clear (setf (clim3-gadgets:value field) "")))
      (clim3-application::follow-contents field)
      (clim3-framebuffer:update-entries clim3:*port*))))

(defun new-field-signature (type contents default)
  (let ((signature nil))
    (apply #'accept-typed type
           (list (lambda ()
                   (set-typing-contents contents)
                   (setf signature (typing-signature))))
           default)
    signature))

(defun new-field-answer (type contents step default focused-p)
  "What the same step does to a new field: a list of values, or what it shows."
  (let ((signature nil))
    (let ((result (apply #'accept-typed type
                         (list (lambda () (set-typing-contents contents))
                               (lambda ()
                                 (setf (clim3:focused-zone
                                        (clim3-framebuffer:zone (typing-entry)))
                                       (if focused-p (typing-field) nil))
                                 (perform-typing-step step)
                                 (setf signature (list (typing-contents)
                                                       (typing-signature)))))
                         default)))
      (if (eq result :end-of-script) signature result))))

(defun answer-equal-p (answer1 answer2)
  "Labels are made anew each time, so only the objects are compared."
  (if (and (consp answer1) (consp answer2) (typep (second answer1) 'clim3:presentation-type))
      (equal (first answer1) (first answer2))
      (equal answer1 answer2)))

(defproperty typed-input.nothing-but-the-contents-matters
    ((type (gen-integer-in 0 (1- (length *typed-types*))))
     (default-p (gen-boolean))
     (steps (list (gen-typing-step) :max-length 14)))
    (:suite :clim3.properties.typed-input :cost :stateful)
  (let* ((type (elt *typed-types* type))
         (default (if (and default-p (member type '(integer t))) '(:default 99) '()))
         (before nil)
         (last-step nil)
         (focused-p t))
    (flet ((performer (step)
             (lambda ()
               (setf before (typing-contents)
                     last-step step
                     focused-p (eq (typing-field)
                                   (clim3:focused-zone
                                    (clim3-framebuffer:zone (typing-entry)))))
               (perform-typing-step step)
               (let ((contents (typing-contents))
                     (signature (typing-signature)))
                 (classify (first signature))
                 (cond ((and (equal step '(:key (#\Return))) focused-p)
                        (holds (equal (list contents signature)
                                      (new-field-answer type before step default t))
                               "After ~S with ~S." step before))
                       ;; The message that Return gave stays until something changes.
                       ((not (equal contents before))
                        (holds (equal signature
                                      (new-field-signature type contents default))
                               "After ~S with ~S." step contents)))))))
      (let ((result (apply #'accept-typed type
                           (append (mapcar #'performer steps)
                                   (list (lambda () (clim3:focus (typing-field))))
                                   (list (performer '(:key (#\Return)))))
                           default)))
        (when (consp result)
          (classify :answered)
          (holds (answer-equal-p result
                                 (new-field-answer type before last-step default
                                                   focused-p))
                 "The answer to ~S with ~S." last-step before))
        (when (eq result :aborted)
          (holds (equal last-step '(:key (#\Esc)))))))))

;;; One call of the parser for each thing that the user does. TYPED-COUNTED has the
;;; text of another type.

(defvar *parse-count* 0)

(clim3:define-presentation-type typed-counted ()
  ((inner :initarg :inner :reader typed-inner)))

(defmethod clim3:ptypep (object (type typed-counted))
  (clim3:ptypep object (clim3:ptype (typed-inner type))))

(defmethod clim3:parse ((type typed-counted) buffer view)
  (incf *parse-count*)
  (clim3:parse (clim3:ptype (typed-inner type)) buffer view))

(defproperty typed-input.each-key-is-parsed-once
    ((type (gen-integer-in 0 (1- (length *typed-types*))))
     (steps (list (frequency (4 (tuple :type (gen-integer-in 0 (1- (length *typed-pieces*)))))
                             (3 (tuple :key (gen-member '(:left) '(:right) '(#\Backspace)
                                                        '(:home) '(:left :shift)))))
                  :max-length 15)))
    (:suite :clim3.properties.typed-input :cost :stateful)
  (accept-typed
   `(typed-counted :inner ,(elt *typed-types* type))
   (loop for step in steps
         collect (let ((step step))
                   (lambda ()
                     (let ((*parse-count* 0)
                           (contents (typing-contents)))
                       (perform-typing-step step)
                       (holds (= *parse-count*
                                 (if (equal contents (typing-contents)) 0 1))
                              "After ~S." step)))))))

;;; What Return completes, against a simple model.

(defproperty typed-input.return-completes-a-single-name
    ((names (list (list (gen-member #\a #\b #\A #\Space) :min-length 1 :max-length 4)
                  :min-length 1 :max-length 6))
     (typed (list (gen-member #\a #\b #\B) :min-length 1 :max-length 4)))
    (:suite :clim3.properties.typed-input)
  (let* ((names (loop for name in names collect (coerce name 'string)))
         (persons (typed-persons names))
         (typed (coerce typed 'string))
         (entries (mapcar #'cons names persons))
         (matches (loop for (name . person) in entries
                        when (alexandria:starts-with-subseq typed name :test #'char-equal)
                          collect person))
         (exact (or (cdr (assoc typed entries :test #'string=))
                    (cdr (assoc typed entries :test #'string-equal))))
         (expected (cond (exact) ((null (rest matches)) (first matches)))))
    (let ((result (accept-typed
                   (clim3:ptype 'member :choices persons :name-key #'typed-person-name)
                   (list (lambda ()
                           (clim3-framebuffer:handle-text-input (typing-entry) typed))
                         (lambda () (type-keystroke (typing-entry) '(#\Return)))
                         (lambda ()
                           (holds (eq :error (first (typing-signature)))))))))
      (classify (cond (exact :exact) (expected :completed) (matches :ambiguous) (t :wrong)))
      (if expected
          (holds (and (consp result) (eq expected (first result))))
          (holds (eq result :end-of-script))))))

;;; An object takes the place of the word that the caret is in.

(defproperty typed-input.an-object-replaces-one-word
    ((spaces (list (gen-integer-in 1 3) :min-length 2 :max-length 2))
     (word (gen-integer-in 0 1)) (offset (gen-natural)) (wrong-p (gen-boolean)))
    (:suite :clim3.properties.typed-input)
  (let* ((words (list "typed-pay" "12" (if wrong-p "Alx" "Albavin")))
         (starts (list (+ 9 (first spaces)) (+ 11 (first spaces) (second spaces))))
         (text (format nil "typed-pay~va~a~va~a" (first spaces) "" (second words)
                       (second spaces) "" (third words)))
         (target (elt (rest words) word))
         (start (elt starts word))
         (caret (+ start (mod offset (1+ (length target)))))
         (object (if (zerop word) 345 (third *typed-persons*)))
         (string (if (zerop word) "345" "Albavin")))
    (accept-typed
     'clim3:command
     (list (lambda ()
             (set-typing-contents (list text '() caret))
             (clim3:supply object)
             (destructuring-bind (new-text extents new-caret) (typing-contents)
               (holds (string= new-text
                               (concatenate 'string (subseq text 0 start) string
                                            (subseq text (+ start (length target))))))
               (holds (= new-caret (+ start (length string))))
               (holds (equal (list start new-caret) (butlast (first extents))))
               (type-keystroke (typing-entry) '(#\z :control))
               (holds (string= text (first (typing-contents))))))))))

;;; A command line: the arguments that are missing are asked for one by one, typed or
;;; supplied, and then the command is called.

(defproperty typed-input.missing-arguments-are-asked-for
    ((given (gen-integer-in 0 2)) (typed-p (list (gen-boolean) :min-length 2 :max-length 2))
     (completed-p (gen-boolean)) (amount (gen-integer-in 0 999)))
    (:suite :clim3.properties.typed-input)
  (let* ((person (third *typed-persons*))
         (arguments (list (cons (format nil "~D" amount) amount)
                          (cons (if completed-p "albav" "Albavin") person)))
         (line (format nil "~A~{ ~A~}" (if completed-p "typed-p" "typed-pay")
                       (mapcar #'car (subseq arguments 0 given))))
         (*calls* '())
         (*typing-pane* nil))
    (flet ((typist (string)
             (list (lambda ()
                     (clim3-framebuffer:handle-text-input (typing-entry) string))
                   (lambda () (type-keystroke (typing-entry) '(#\Return))))))
      (call-with-typing
       #'clim3:command-loop
       (append (list (lambda () (clim3:focus (typing-field))))
               (typist line)
               (loop for (string . object) in (nthcdr given arguments)
                     for by-typing-p in (nthcdr given typed-p)
                     append (if by-typing-p
                                (typist string)
                                (list (supply object))))
               (list (lambda ()
                       (holds (equal *calls* (list (list 'typed-pay amount person))))
                       ;; The command line still has the focus.
                       (holds (eq (typing-field)
                                  (clim3:focused-zone
                                   (clim3-framebuffer:zone (typing-entry)))))
                       (holds (string= "" (clim3-gadgets:value (typing-field)))))))))))

(5am:test (typed-input.keystrokes-without-the-focus :suite :clim3.properties.typed-input)
  (let ((*calls* '()))
    (flet ((n () (type-keystroke (typing-entry) '(#\n))))
      (call-with-typing
       #'clim3:command-loop
       (list #'n
             (lambda ()
               (5am:is (equal '((typed-none)) *calls*))
               (clim3:focus (typing-field))
               (n)
               (5am:is (equal "n" (clim3-gadgets:value (typing-field))))
               ;; A key of the table works while a part of a command has been typed.
               (setf (clim3:focused-zone (clim3-framebuffer:zone (typing-entry))) nil))
             #'n
             (lambda () (5am:is (equal '((typed-none) (typed-none)) *calls*))))))))

(defun text-and-return (string)
  (clim3-framebuffer:handle-text-input (typing-entry) string)
  (type-keystroke (typing-entry) '(#\Return)))

;;; An inner request does not disturb an outer one, and the focus goes back.

(5am:test (typed-input.requests-are-nested :suite :clim3.properties.typed-input)
  (let ((inner nil))
    (flet ((text (string)
             (clim3-framebuffer:handle-text-input (typing-entry) string)))
      (5am:is
       (equal
        '(12)
        (butlast
         (accept-typed
          'integer
          (list (lambda ()
                  (text "1")
                  (let ((contents (typing-contents)))
                    (setf inner (clim3:accept 'typed-name))
                    (5am:is (equal contents (typing-contents)))
                    (5am:is (equal '(:hint "Return enters this.")
                                   (clim3-application::status *typing-pane*)))
                    (text "2")
                    (type-keystroke (typing-entry) '(#\Return))))
                (lambda () (text "Zed") (type-keystroke (typing-entry) '(#\Return))))))))
      (5am:is (eq inner (first (last *typed-persons*)))))
    (accept-typed
     'integer
     (list (lambda ()
             (clim3:focus (other-field))
             (clim3:accept 'integer)
             (5am:is (eq (other-field)
                         (clim3:focused-zone
                          (clim3-framebuffer:zone (typing-entry))))))
           (lambda () (text-and-return "5"))))))

;;; Without a pane, and for a modal zone in front of it, there is no field.
(5am:test (typed-input.a-pane-behind-a-modal-zone-is-not-used
           :suite :clim3.properties.typed-input)
  (accept-typed
   'integer
   (list (lambda ()
           (let ((session (typing-session)))
             (clim3:with-modal-zone ((clim3:brick 10 10) :window (clim3-ext:root-zone
                                                                  *typing-pane*))
               (5am:is (eql 4 (clim3:accept 'integer))))
             (5am:is (eq session (typing-session)))))
         (lambda () (clim3:supply 4)))))

;;; The default is only there while there is no text, with or without the focus.
(defproperty typed-input.a-default-is-for-an-empty-field
    ((text (gen-member "" " " "5" "x" "5 x")) (focused-p (gen-boolean)))
    (:suite :clim3.properties.typed-input)
  (let ((result
          (accept-typed
           'integer
           (list (lambda ()
                   (holds (equal "99" (clim3-gadgets:prompt (typing-field))))
                   (unless (string= text "")
                     (clim3-framebuffer:handle-text-input (typing-entry) text))
                   (unless focused-p
                     (setf (clim3:focused-zone (clim3-framebuffer:zone (typing-entry)))
                           nil))
                   (type-keystroke (typing-entry) '(#\Return))))
           :default 99))
        (expected (cond ((string= "" (string-trim " " text)) 99)
                        ((and focused-p (string= text "5")) 5))))
    (holds (equal expected (if (consp result) (first result) nil)))))

;;; An update changes what the application says about the pane, and nothing else.
(defproperty typed-input.an-update-describes-the-pane
    ((old (gen-integer-in 5 40)) (new (gen-integer-in 5 40)) (asking-p (gen-boolean)))
    (:suite :clim3.properties.typed-input)
  (flet ((make (columns)
           ;; The same zones as those of MAKE-TYPING-ZONE.
           (clim3:wrap (clim3:vbox*
                        (clim3:interactor-pane
                         :columns columns
                         :command-prompt (format nil "Prompt ~D" columns))
                        (clim3-gadgets:text-field))))
         (natural-width (zone)
           (clim3-ext:ensure-hsprawl-valid zone)
           (let ((sprawl (clim3:hsprawl zone)))
             (list (clim3-sprawl:min-size sprawl) (clim3-sprawl:size sprawl)
                   (clim3-sprawl:max-size sprawl))))
         (pane (holder)
           (first (zones-in 'clim3:interactor-pane holder))))
    (call-with-typing
     (if asking-p
         (lambda () (clim3:accept 'clim3:command))
         (lambda () (clim3:event-loop clim3:*port*)))
     (list (lambda ()
             (let ((holder (clim3:child (clim3-framebuffer:zone (typing-entry))))
                   (expected (make new)))
               (clim3:update holder (clim3:child (make old)))
               (clim3:update holder (clim3:child (make new)))
               (clim3-framebuffer:update-entries clim3:*port*)
               (let* ((pane (pane holder)) (session (clim3-application::session pane)))
                 (holds (eql asking-p (not (null session))))
                 (with-window (entry expected 500 100)
                   (clim3-framebuffer:update-entry entry)
                   (holds (equalp (natural-width pane) (natural-width (pane expected))))
                   ;; It is the width of the field.
                   (holds (equalp (natural-width pane)
                                  (natural-width
                                   (clim3:child (clim3-application::field-wrap pane)))))))))))))

;;; A pane that the application has removed is not used, even if it is the only one.
(defproperty typed-input.a-removed-pane-is-not-used ((steps (gen-integer-in 0 2)))
    (:suite :clim3.properties.typed-input)
  (let ((used '()))
    (accept-typed 'integer
                  (append
                   (loop repeat steps collect (lambda () nil))
                   (list (lambda ()
                           (let ((old *typing-pane*)
                                 (holder (clim3:child (clim3-framebuffer:zone (typing-entry)))))
                             (setf (clim3:child holder) (clim3-gadgets:text-field))
                             (dolist (command-loop-p '(t nil))
                               (push (eq old (clim3-application::find-interactor
                                              command-loop-p))
                                     used)))))))
    (holds (equal used '(nil nil)))))

;;; The application is told about each answer that a request returns, and what has been
;;; typed says which part of the text stands for which object.

(defvar *noted-answers* '())

(defmethod clim3-ext:note-answer :after
    ((application typing-application) type prompt object label gesture history)
  (declare (ignore prompt label history))
  (push (list (clim3-presentation:type-description type) object gesture) *noted-answers*))

;;; The text of it is two integers, or else any two words, which are not parts.
(clim3:define-presentation-type typed-pair () ())

(defmethod clim3:ptypep (object (type typed-pair))
  (consp object))

(defmethod clim3:parse ((type typed-pair) buffer view)
  (let ((start (clim3:buffer-position buffer))
        (integer (clim3:ptype 'integer)))
    (handler-case (list (nth-value 0 (clim3:parse integer buffer view))
                        (nth-value 0 (clim3:parse integer buffer view)))
      (clim3:parse-error* ()
        (setf (clim3:buffer-position buffer) start)
        (list (clim3:read-text-token buffer) (clim3:read-text-token buffer))))))

(defparameter *typed-lines*
  '((integer "12")
    (t "12" "12")
    (typed-name "Alba")
    ((clim3:satisfying :type typed-name :predicate long-name-p) "Alba" "Alba")
    ((or :types (integer typed-name)) "Zed" "Zed")
    ((sequence :element integer) "(1, 23)" "1" "23")
    (typed-pair "1 23" "1" "23")
    (typed-pair "1 x")
    (typed-span "1 to 5" "1" "to" "5")
    (clim3:command "typed-none" "typed-none")
    (clim3:command "typed-pay 5 Zed" "typed-pay" "5" "Zed")
    (clim3:command "typed-pay 5 \"Bo Li\"" "typed-pay" "5" "\"Bo Li\"")
    (clim3:command "typed-span 1 to 5 7" "typed-span" "1 to 5" "7"))
  "A type, a text, and the parts of the text.")

(defproperty typed-input.an-answer-comes-with-its-parts
    ((line (gen-integer-in 0 (1- (length *typed-lines*))))
     (before (gen-integer-in 0 2)) (after (gen-integer-in 0 2)))
    (:suite :clim3.properties.typed-input)
  (destructuring-bind (type line &rest parts) (elt *typed-lines* line)
    (let ((text (format nil "~va~a~va" before "" line after ""))
          (*noted-answers* '()))
      (call-with-typing
       (lambda ()
         (multiple-value-bind (object label gesture)
             (if (eq type 'clim3:command)
                 (clim3:acquire-action clim3:*application*)
                 (clim3:accept type))
           (declare (ignore label gesture))
           (holds (= 1 (length *noted-answers*)))
           (destructuring-bind (description noted input) (first *noted-answers*)
             (holds (string= description
                             (clim3-presentation:type-description (clim3:ptype type))))
             (holds (eq object noted))
             (holds (typep input 'clim3:typed-input))
             (holds (string= text (clim3-edit:text-string
                                   (clim3:typed-input-text input))))
             (let ((found (clim3:typed-input-parts input)))
               (holds (equal parts (loop for (nil start end) in found
                                         collect (subseq text start end))))
               (loop for (type start end object) in found
                     do (holds (equal object
                                      (clim3:accept-from-string
                                       type (subseq text start end)))))))))
       (list (lambda () (clim3:focus (typing-field)))
             (lambda () (clim3-framebuffer:handle-text-input (typing-entry) text))
             (lambda () (type-keystroke (typing-entry) '(#\Return)))
             (lambda () (holds nil "~S was not accepted." text)))))))

;;; An object in the text is a part of it, and the text has the object.
(5am:test (typed-input.an-object-is-a-part-of-the-answer
           :suite :clim3.properties.typed-input)
  (let ((*noted-answers* '())
        (person (sixth *typed-persons*)))
    (call-with-typing
     (lambda () (clim3:acquire-action clim3:*application*))
     (list (lambda ()
             (clim3:focus (typing-field))
             (clim3-framebuffer:handle-text-input (typing-entry) "typed-pay 5 ")
             (clim3:supply person)
             (type-keystroke (typing-entry) '(#\Return)))))
    (destructuring-bind (action input) (rest (first *noted-answers*))
      (5am:is (equal (list 'typed-pay 5 person) action))
      (5am:is (equal '(12 15) (butlast (first (clim3-edit:text-extents
                                               (clim3:typed-input-text input))))))
      (destructuring-bind (type start end object label)
          (first (last (clim3:typed-input-parts input)))
        (declare (ignore type label))
        (5am:is (equal (list 12 15 person) (list start end object)))))))

;;; An action that interrupts another one is noted when it is its turn. An object that is
;;; not expected is not noted.
(defproperty typed-input.each-answer-is-noted-once
    ((steps (list (gen-member :pay :none 5 7 :person) :max-length 12)))
    (:suite :clim3.properties.typed-input)
  (let ((*noted-answers* '()) (*calls* '())
        (person (third *typed-persons*))
        (expected '()) (missing '()))
    (flet ((object (step)
             (case step
               (:pay '(typed-pay)) (:none '(typed-none)) (:person person) (t step))))
      (call-with-typing
       #'clim3:command-loop
       (loop for step in steps
             collect (let ((step step))
                       (lambda ()
                         (clim3:supply (object step)
                                       (if (member step '(:pay :none))
                                           'clim3:command
                                           nil))))))
      (dolist (step steps)
        (when (case step
                (:pay (setf missing (list :amount :person)) t)
                (:none (setf missing '()) t)
                (:person (when (eq (first missing) :person) (pop missing) t))
                (t (when (eq (first missing) :amount) (pop missing) t)))
          (push (object step) expected)))
      (classify (length expected))
      (holds (equal (mapcar #'second *noted-answers*) expected)))))

;;; A space completes the word before it as Return does, unless that is right as it is.
(defproperty typed-input.space-completes-a-single-name
    ((names (list (list (gen-member #\a #\b #\A #\Space) :min-length 1 :max-length 4)
                  :min-length 1 :max-length 6))
     (typed (list (gen-member #\a #\b #\B) :min-length 1 :max-length 4))
     (way (gen-member :end :quoted :inside)))
    (:suite :clim3.properties.typed-input)
  (let* ((names (loop for name in names collect (coerce name 'string)))
         (typed (format nil "~:[~;\"~]~A" (eq way :quoted) (coerce typed 'string)))
         (word (string-left-trim "\"" typed))
         (matches (remove-if-not (lambda (name)
                                   (alexandria:starts-with-subseq word name
                                                                  :test #'char-equal))
                                 names))
         (completed-p (and (eq way :end)
                           (= 1 (length matches))
                           (not (find #\Space (first matches)))
                           (string-not-equal word (first matches))))
         (completed (if completed-p (first matches) typed)))
    (classify completed-p)
    (accept-typed
     (clim3:ptype 'member :choices (typed-persons names) :name-key #'typed-person-name)
     (list (lambda ()
             (clim3:focus (typing-field))
             (clim3-framebuffer:handle-text-input (typing-entry) typed)
             (when (eq way :inside)
               (type-keystroke (typing-entry) '(:left)))
             (clim3-framebuffer:handle-text-input (typing-entry) " ")
             (let ((position (- (length completed) (if (eq way :inside) 1 0))))
               (holds (string= (clim3-gadgets:value (typing-field))
                               (concatenate 'string (subseq completed 0 position) " "
                                            (subseq completed position)))))
             (when completed-p
               (type-keystroke (typing-entry) '(#\z :control))
               (holds (string= completed (clim3-gadgets:value (typing-field))))
               (type-keystroke (typing-entry) '(#\z :control))
               (holds (string= typed (clim3-gadgets:value (typing-field))))))))))

;;; Whoever types a whole name gets its object, one character after the other, whatever
;;; other names begin like it. A number comes after the name, so there is a space.

(clim3:define-presentation-type typed-followed ()
  ((inner :initarg :inner :reader typed-inner)))

(defmethod clim3:ptypep (object (type typed-followed))
  (consp object))

(defmethod clim3:parse ((type typed-followed) buffer view)
  (list (nth-value 0 (clim3:parse (typed-inner type) buffer view))
        (nth-value 0 (clim3:parse (clim3:ptype 'integer) buffer view))))

(defproperty typed-input.a-whole-name-is-its-object
    ((names (list (list (gen-member #\a #\b #\A #\Space) :min-length 1 :max-length 5)
                  :min-length 1 :max-length 6))
     (index (gen-natural)))
    (:suite :clim3.properties.typed-input)
  (let* ((names (remove-duplicates (loop for name in names collect (coerce name 'string))
                                   :test #'string=))
         (persons (typed-persons names))
         (index (mod index (length names)))
         (text (with-output-to-string (stream)
                 (clim3:write-token (elt names index) stream)
                 (write-string " 5" stream))))
    (holds (equal (list (elt persons index) 5)
                  (first
                   (accept-typed
                    (clim3:ptype 'typed-followed
                                 :inner (clim3:ptype 'member :choices persons
                                                             :name-key #'typed-person-name))
                    (list (lambda ()
                            (clim3:focus (typing-field))
                            (loop for char across text
                                  do (clim3-framebuffer:handle-text-input
                                      (typing-entry) (string char)))
                            (type-keystroke (typing-entry) '(#\Return)))
                          (lambda () (holds nil "~S was not accepted." text)))))))))

;;; While something else is asked for, an object is never put into the text that has been
;;; typed for an outer request, and that one goes on as if nothing had happened.
(defproperty typed-input.an-outer-text-stays-as-it-is
    ((text (gen-member "" "1" "1 to" "1 to 2" "x")) (object (gen-integer-in 0 99))
     (supplied (gen-integer-in 0 99)))
    (:suite :clim3.properties.typed-input)
  (labels ((part-requests ()
             (count-if #'clim3-ext:part-request-p clim3-ext:*input-context*))
           (interrupt ()
             (let ((before (list (typing-contents) (typing-signature))))
               (classify (plusp (part-requests)))
               (holds (eq (fourth *typed-persons*) (clim3:accept 'typed-name)))
               (holds (equal before (list (typing-contents) (typing-signature))))))
           (answer-the-inner-one ()
             (let ((before (typing-contents)))
               (holds (zerop (part-requests)))
               (holds (null (clim3:supply object)))
               (holds (equal before (typing-contents))))
             (clim3:supply (fourth *typed-persons*)))
           (contents-after (interrupted-p)
             "What is in the field when an object has been supplied twice."
             (let ((contents '()))
               (accept-typed
                'typed-span
                (list* (lambda ()
                         (clim3-framebuffer:handle-text-input (typing-entry) text)
                         (when interrupted-p
                           (interrupt))
                         (loop repeat 2
                               do (clim3:supply supplied)
                                  (destructuring-bind (value extents caret)
                                      (typing-contents)
                                    (push (list value (length extents) caret) contents))))
                       (if interrupted-p (list #'answer-the-inner-one) '())))
               contents)))
    (holds (equal (contents-after nil) (contents-after t)))))

;;; Only the names that are right are offered, and Return does not take any other one.
(defproperty typed-input.a-restriction-holds-for-the-names
    ((names (list (list (gen-member #\a #\b) :min-length 1 :max-length 3)
                  :min-length 1 :max-length 6))
     (excluded (gen-integer-in 0 63))
     (typed (list (gen-member #\a #\b) :min-length 1 :max-length 3)))
    (:suite :clim3.properties.typed-input)
  (let* ((names (remove-duplicates (loop for name in names collect (coerce name 'string))
                                   :test #'string=))
         (persons (typed-persons names))
         (allowed (loop for person in persons
                        for index from 0
                        unless (logbitp index excluded) collect person))
         (typed (coerce typed 'string))
         (matches (remove-if-not (lambda (person)
                                   (alexandria:starts-with-subseq
                                    typed (typed-person-name person)))
                                 allowed))
         (named (find typed persons :key #'typed-person-name :test #'string=))
         (expected (cond ((null named) (if (rest matches) nil (first matches)))
                         ((member named allowed) named)
                         ((rest matches) nil)
                         (t (first matches))))
         (limit 1000)
         (type (clim3:ptype 'clim3:satisfying
                            :type (clim3:ptype 'member :choices persons
                                                       :name-key #'typed-person-name)
                            :predicate (lambda (person)
                                         (when (minusp (decf limit))
                                           (throw 'endless :endless))
                                         (member person allowed))))
         (result
           (catch 'endless
             (accept-typed
              type
              (list (lambda ()
                      (clim3-framebuffer:handle-text-input (typing-entry) typed)
                      (holds (null (set-exclusive-or
                                    matches
                                    (mapcar #'clim3-presentation::candidate-object
                                            (clim3-presentation::candidates-at
                                             (clim3-presentation::read-contents type typed)
                                             (length typed))))))
                      (setf limit 1000)
                      (type-keystroke (typing-entry) '(#\Return)))
                    (lambda ()
                      (holds (eq :error (first (typing-signature))))))))))
    (classify (cond (expected :answered) ((and named (null matches)) :excluded) (t :other)))
    (if expected
        (holds (and (consp result) (eq expected (first result))))
        (holds (eq result :end-of-script)))))

;;; Whatever a type says, the return key comes to an end.

(defvar *restless-calls*)

(clim3:define-presentation-type typed-restless ()
  ((wrong-words :initarg :wrong-words :reader restless-wrong-words)
   (answers :initarg :answers :reader restless-answers)))

(defmethod clim3:ptypep (object (type typed-restless))
  (eq object :restless))

(defun note-restless-call ()
  (when (> (incf *restless-calls*) 100)
    (throw 'endless :endless)))

(defun cyclic-elt (list index)
  (elt list (mod index (length list))))

(defmethod clim3:parse ((type typed-restless) buffer view)
  (declare (ignore view))
  (note-restless-call)
  (loop repeat (cyclic-elt (restless-wrong-words type) *restless-calls*)
        do (clim3:read-text-token buffer)
           (clim3:skip-whitespace buffer))
  (let ((position (clim3:buffer-position buffer)))
    (clim3:read-text-token buffer)
    (clim3:signal-parse-error buffer :position position :message "It is never right.")))

(defmethod clim3:completions ((type typed-restless) buffer view)
  (declare (ignore view))
  (note-restless-call)
  (let ((position (clim3:buffer-position buffer))
        ;; There can be nothing yet.
        (typed (handler-case (clim3:read-text-token buffer)
                 (clim3:parse-error* () ""))))
    (values (list (cons (ecase (cyclic-elt (restless-answers type) *restless-calls*)
                          (:same typed)
                          (:longer (concatenate 'string typed "x"))
                          (:shorter (subseq typed 0 (floor (length typed) 2)))
                          (:other (if (string= typed "a") "b" "a"))
                          (:two-words (concatenate 'string typed " x")))
                        :restless))
            position)))

(defproperty typed-input.return-comes-to-an-end
    ((wrong-words (list (gen-integer-in 0 3) :min-length 1 :max-length 4))
     (answers (list (gen-member :same :longer :shorter :other :two-words)
                    :min-length 1 :max-length 4))
     (word-count (gen-integer-in 1 4)) (restricted-p (gen-boolean)))
    (:suite :clim3.properties.typed-input)
  (let* ((*restless-calls* 0)
         (type (clim3:ptype 'typed-restless :wrong-words wrong-words :answers answers))
         (text (format nil "~{~A~^ ~}" (loop repeat word-count collect "ab")))
         (result
           (catch 'endless
             (accept-typed
              (if restricted-p
                  (clim3:ptype 'clim3:satisfying :type type :predicate #'identity)
                  type)
              (list (lambda ()
                      (clim3-framebuffer:handle-text-input (typing-entry) text)
                      (setf *restless-calls* 0)
                      (type-keystroke (typing-entry) '(#\Return)))
                    (lambda ()
                      (classify (string= text (clim3-gadgets:value (typing-field))))
                      (holds (eq :error (first (typing-signature))))))))))
    (holds (eq result :end-of-script))))

;;; Meta-Return hands the line over, whatever is missing in it. Without an action from the
;;; application, everything stays as it is.

(defvar *dialog-calls* '())
(defvar *dialog-action* nil)

(defmethod clim3-ext:complete-command-in-dialog
    ((application typing-application) command-name arguments)
  (cond ((eq *dialog-action* :ask)
         (call-next-method))
        (t
         (push (cons command-name
                     (loop for (name . elements) in arguments
                           collect (list name (coerce elements 'string))))
               *dialog-calls*)
         *dialog-action*)))

(defun field-value ()
  (clim3-gadgets:value (typing-field)))

(clim3:define-command typed-many
    ((a integer) &optional (b integer :default (error "Nobody knows.")) &key (c typed-name) (d integer))
  (record-call 'typed-many a b c d))

(defparameter *dialog-table*
  (clim3:make-command-table :commands '(typed-pay typed-none typed-many)))

(defparameter *dialog-lines*
  '(("typed-pay" typed-pay)
    ("  typed-p  5 " typed-pay (amount "5"))
    ("typed-pay x Zed" typed-pay (amount "x Zed"))
    ("typed-pay 5 nobody" typed-pay (amount "5") (person "nobody"))
    ("typed-pay 5 Zed 6" typed-pay (amount "5") (person "Zed 6"))
    ("typed-pay 5 \"Bo Li\"" typed-pay (amount "5") (person "\"Bo Li\""))
    ("typed-many 1 :d 2 :c Zed" typed-many (a "1") (d "2") (c "Zed"))
    ("typed-many 1 2 :c" typed-many (a "1") (b "2"))
    ("typed-many 1 2 :c Zed :x 5" typed-many (a "1") (b "2") (c "Zed :x 5"))
    ("typed-pay , x" typed-pay (amount ", x"))
    ("typed-none" typed-none)
    ("typed-") ("nothing 5") (""))
  "A line, and what the dialog is told.")

(defproperty typed-input.a-dialog-gets-the-line
    ((line (gen-integer-in 0 (1- (length *dialog-lines*)))) (action-p (gen-boolean)))
    (:suite :clim3.properties.typed-input)
  (destructuring-bind (text . expected) (elt *dialog-lines* line)
    (let* ((*dialog-calls* '())
           (*dialog-action* (if action-p '(typed-none) nil))
           (shown nil)
           (result (call-with-typing
                    (lambda () (clim3:acquire-action clim3:*application*))
                    (list (lambda ()
                            (clim3:focus (typing-field))
                            (clim3-framebuffer:handle-text-input (typing-entry) text)
                            (type-keystroke (typing-entry) '(#\Return :meta))
                            (setf shown (field-value))))
                    :command-table *dialog-table*)))
      (holds (equal *dialog-calls* (if expected (list expected) '())))
      (cond ((and expected action-p)
             (holds (equal result '((typed-none)))))
            (t
             (holds (eq result :end-of-script))
             (holds (string= shown text)))))))

;;; An object in the line is one of the elements.
(5am:test (typed-input.a-dialog-gets-objects :suite :clim3.properties.typed-input)
  (let ((clim3-ext:*command-table* *typed-table*)
        (object (clim3:buffer-object (sixth *typed-persons*))))
    (multiple-value-bind (name arguments)
        (clim3-command::split-command-line
         (concatenate 'vector "typed-pay 5 " (list object) " "))
      (5am:is (eq 'typed-pay name))
      (5am:is (equalp (list (cons 'amount (vector #\5)) (cons 'person (vector object)))
                      arguments)))))

;;; The list of all names. It shows what is possible for the text, one update after the key,
;;; and what stays in it keeps its zone.

(defun run-due-timers ()
  (handle-due-timers clim3:*port*))

(defun typing-possibilities ()
  (clim3-application::possibilities (typing-session)))

(defun shown-possibilities ()
  "A list with an element (CANDIDATE . ZONE) for each name in the list."
  (copy-list (clim3-application::shown (typing-possibilities))))

(defun open-possibilities ()
  (set-test-entry-size (typing-entry) 500 400)
  (clim3:focus (typing-field))
  (type-keystroke (typing-entry) '(#\? :control))
  (clim3-framebuffer:update-entries clim3:*port*))

(defun same-candidates-p (candidates1 candidates2)
  (and (= (length candidates1) (length candidates2))
       (every #'clim3-application::same-candidate-p candidates1 candidates2)))

(defun candidates-of-the-text ()
  (let ((field (typing-field)))
    (multiple-value-bind (elements indices caret) (clim3-application::contents field)
      (declare (ignore indices))
      (clim3-presentation::candidates-at
       (clim3-presentation::read-contents (clim3-application::field-type field) elements)
       caret))))

(defun perform-list-step (step)
  (destructuring-bind (kind &optional argument) step
    (ecase kind
      (:type (clim3-framebuffer:handle-text-input (typing-entry) argument))
      (:key (type-keystroke (typing-entry) argument))
      (:choose
       (let ((shown (shown-possibilities)))
         (unless (null shown)
           (click-zone (typing-entry) (cdr (elt shown (mod argument (length shown)))))))))))

(defproperty typed-input.the-list-follows-the-text
    ((steps (list (frequency
                   (3 (gen-member '(:type "a") '(:type "typed-p") '(:type " ") '(:type "5 ")
                                  '(:type "b") '(:type "zz")))
                   (2 (gen-member '(:key (#\Backspace)) '(:key (:left)) '(:key (:home))
                                  '(:key (:end)) '(:key (#\z :control))))
                   (2 (chain ((index (gen-integer-in 0 5)))
                        (generator (gen-member (list :choose index))))))
                  :max-length 8)))
    (:suite :clim3.properties.typed-input :cost :stateful)
  (call-with-typing
   (lambda () (clim3:acquire-action clim3:*application*))
   (list
    (lambda ()
      (open-possibilities)
      (dolist (step steps)
        (let ((before (shown-possibilities)))
          (perform-list-step step)
          (holds (equal before (shown-possibilities)) "The list did not wait after ~S." step)
          (clim3-framebuffer:update-entries clim3:*port*)
          (run-due-timers)
          (clim3-framebuffer:update-entries clim3:*port*)
          (let ((shown (shown-possibilities)))
            (classify (cond ((null shown) :nothing) ((equal before shown) :same) (t :other)))
            (holds (same-candidates-p (mapcar #'car shown) (candidates-of-the-text)))
            (loop for (candidate . zone) in shown
                  for known = (find candidate before
                                    :key #'car :test #'clim3-application::same-candidate-p)
                  do (holds (or (null known) (eq zone (cdr known))))))
          (holds (not (areas-overlap-p
                       (area-of *typing-pane*)
                       (area-of (clim3-application::typeout (typing-possibilities))))))))
      (let ((text (clim3-gadgets:value (typing-field))))
        (type-keystroke (typing-entry) '(#\Escape))
        (holds (null (typing-possibilities)))
        (holds (string= text (clim3-gadgets:value (typing-field))))
        (holds (null (clim3-application::shown-typeouts clim3:*port*))))))))

;;; A name can be gone when the user clicks on it.

(defvar *changing-names*)

(clim3:define-presentation-type typed-changing () ())

(defmethod clim3:ptypep (object (type typed-changing))
  (member object *changing-names*))

(defun changing-candidates ()
  (loop for name in *changing-names* collect (cons (string-downcase name) name)))

(defmethod clim3:parse ((type typed-changing) buffer view)
  (declare (ignore view))
  (clim3:parse-name (changing-candidates) buffer))

(defmethod clim3:completions ((type typed-changing) buffer view)
  (declare (ignore view))
  (clim3:complete-names (changing-candidates) buffer))

(defproperty typed-input.a-name-that-is-gone-is-refused
    ((index (gen-integer-in 0 2)) (removed (gen-integer-in 0 2)))
    (:suite :clim3.properties.typed-input)
  (let ((*changing-names* '(:one :two :three)))
    (accept-typed
     'typed-changing
     (list
      (lambda ()
        (open-possibilities)
        (let ((shown (shown-possibilities))
              (names *changing-names*))
          (setf *changing-names* (remove (elt names removed) names))
          (run-due-timers)
          (clim3-framebuffer:update-entries clim3:*port*)
          (holds (equal shown (shown-possibilities)))
          (click-zone (typing-entry) (cdr (elt shown index)))
          (cond ((classify (= index removed))
                 (holds (string= "" (clim3-gadgets:value (typing-field))))
                 (holds (equal (clim3-application::status *typing-pane*)
                               (list :error (format nil "~(~A~) can not be chosen any more."
                                                    (elt names index))))))
                (t
                 (holds (string= (string-downcase (elt names index))
                                 (clim3-gadgets:value (typing-field))))))))))))

;;; A click on what says how many more there are shows all of them, and another one hides them.
(5am:test (typed-input.more-names-can-be-shown :suite :clim3.properties.typed-input)
  (let ((persons (typed-persons (loop for i below 30 collect (format nil "p~D" i)))))
    (accept-typed
     (clim3:ptype 'member :choices persons :name-key #'typed-person-name)
     (list (lambda ()
             (set-test-entry-size (typing-entry) 1500 400)
             (clim3-framebuffer:update-entries clim3:*port*)
             (let ((more (first (zones-in 'clim3-application::more-names *typing-pane*))))
               (click-zone (typing-entry) more)
               (5am:is (= 30 (length (shown-possibilities))))
               (clim3-framebuffer:update-entries clim3:*port*)
               (click-zone (typing-entry) more)
               (5am:is (null (typing-possibilities)))))))))

;;; The help.

(clim3:define-presentation-type typed-helped (clim3:integer-type) ())

(defmethod clim3:describe-expected ((type typed-helped) stream view)
  (declare (ignore view))
  (format stream "It counts the sheep.~%Lambs are half a sheep."))

(clim3:define-presentation-type typed-grumpy (clim3:integer-type) ())

(defmethod clim3:describe-expected ((type typed-grumpy) stream view)
  (declare (ignore stream view))
  (error "No help today."))

(clim3:define-command typed-hidden ((secret typed-secret :default "swordfish") (a typed-helped))
  (record-call 'typed-hidden secret a))

(defparameter *help-table*
  (clim3:make-command-table :commands '(probe-named typed-hidden)))

(defun shown-help ()
  (clim3-application::help-lines (typing-possibilities)))

(defun settle-list ()
  (clim3-framebuffer:update-entries clim3:*port*)
  (run-due-timers)
  (clim3-framebuffer:update-entries clim3:*port*))

;;; The defaults in the help are the ones that the command would get, while the text is
;;; typed. Without the argument before it, a default is not known.
(defproperty typed-input.the-help-knows-the-defaults
    ((a (gen-integer-in 0 99)) (b (gen-member nil 7 40)) (list-first-p (gen-boolean)))
    (:suite :clim3.properties.typed-input)
  (call-with-typing
   (lambda () (clim3:acquire-action clim3:*application*))
   (list
    (lambda ()
      (set-test-entry-size (typing-entry) 500 400)
      (clim3:focus (typing-field))
      (clim3-framebuffer:handle-text-input (typing-entry) "probe-named ")
      (when list-first-p
        (type-keystroke (typing-entry) '(#\? :control)))
      (type-keystroke (typing-entry) '(#\/ :control))
      (settle-list)
      (flet ((line-p (line) (member line (shown-help) :test #'string=)))
        (holds (line-p "Probe Named:"))
        (holds (line-p "a: an integer"))
        (holds (line-p "b: an integer"))
        (holds (line-p ":c: an integer (sum)"))
        (clim3-framebuffer:handle-text-input (typing-entry) (format nil "~D " a))
        (settle-list)
        (holds (line-p (format nil "b: an integer, default ~D" (* 2 a))))
        (when b
          (clim3-framebuffer:handle-text-input (typing-entry) (format nil "~D " b))
          (settle-list))
        (holds (line-p (format nil ":c: an integer (sum), default ~D" (+ a (or b (* 2 a))))))
        (holds (find-if (lambda (line) (search "A color." line)) (shown-help))))
      (type-keystroke (typing-entry) '(#\/ :control))
      (holds (null (typing-possibilities)))))
   :command-table *help-table*))

(5am:test (typed-input.the-help-does-not-show-secrets :suite :clim3.properties.typed-input)
  (call-with-typing
   (lambda () (clim3:acquire-action clim3:*application*))
   (list (lambda ()
           (clim3:focus (typing-field))
           (clim3-framebuffer:handle-text-input (typing-entry) "typed-hidden ")
           (type-keystroke (typing-entry) '(#\/ :control))
           (5am:is (find-if (lambda (line) (alexandria:starts-with-subseq "secret: " line))
                            (shown-help)))
           (5am:is (notany (lambda (line) (search "swordfish" line)) (shown-help)))))
   :command-table *help-table*))

(5am:test (typed-input.a-type-can-help :suite :clim3.properties.typed-input)
  (flet ((help (type)
           (let ((lines '()))
             (accept-typed type (list (lambda ()
                                        (clim3:focus (typing-field))
                                        (clim3-framebuffer:handle-text-input
                                         (typing-entry) "1")
                                        (type-keystroke (typing-entry) '(#\/ :control))
                                        (setf lines (shown-help))
                                        (5am:is (string= "1" (clim3-gadgets:value
                                                              (typing-field))))))
                           :default 5)
             (rest lines))))
    (5am:is (equal '("It counts the sheep." "Lambs are half a sheep." "The default is 5.")
                   (help 'typed-helped)))
    (5am:is (equal '("The help for this has failed: No help today." "The default is 5.")
                   (help 'typed-grumpy)))))

;;; Whatever the code of the application does while the help is shown, the user can go on
;;; typing.

(clim3:define-presentation-type typed-mute (clim3:integer-type) ())

(defmethod clim3:unparse ((type typed-mute) object stream view)
  (declare (ignore object stream view))
  (error "It can not be written."))

(clim3:define-presentation-type typed-nameless (clim3:integer-type) ())

(defmethod clim3:describe-type ((type typed-nameless) stream)
  (declare (ignore stream))
  (error "It has no description."))

(clim3:define-command typed-broken-default ((a integer) &key (b integer :default (error "No.")))
  (record-call 'typed-broken-default a b))

(clim3:define-command typed-broken-text ((a integer) &key (b typed-mute :default 3))
  (record-call 'typed-broken-text a b))

(clim3:define-command typed-broken-type ((a integer) &key (b typed-nameless))
  (record-call 'typed-broken-type a b))

(defparameter *broken-table*
  (clim3:make-command-table
   :commands '(typed-broken-default typed-broken-text typed-broken-type)))

(defparameter *broken-lines*
  '(("typed-broken-default" . ":b: an integer")
    ("typed-broken-text" . ":b: The help for this has failed: It can not be written.")
    ("typed-broken-type" . ":b: The help for this has failed: It has no description.")))

(defproperty typed-input.broken-help-costs-nothing
    ((index (gen-integer-in 0 2)) (digits (list (gen-integer-in 0 9) :min-length 1 :max-length 4)))
    (:suite :clim3.properties.typed-input)
  (destructuring-bind (name . line) (elt *broken-lines* index)
    (let ((text (format nil "~A " name)))
      (holds (eq :end-of-script
                 (call-with-typing
                  (lambda () (clim3:acquire-action clim3:*application*))
                  (list (lambda ()
                          (clim3:focus (typing-field))
                          (clim3-framebuffer:handle-text-input (typing-entry) text)
                          (type-keystroke (typing-entry) '(#\/ :control))
                          (dolist (digit digits)
                            (let ((char (princ-to-string digit)))
                              (clim3-framebuffer:handle-text-input (typing-entry) char)
                              (setf text (concatenate 'string text char)))
                            (settle-list)
                            (holds (member line (shown-help) :test #'string=))
                            (holds (string= text (clim3-gadgets:value (typing-field)))))))
                  :command-table *broken-table*))))))

;;; The prompts in the line.

(clim3:define-presentation-type typed-pair-with-prompts () ())

(defmethod clim3:ptypep (object (type typed-pair-with-prompts))
  (typep object '(cons integer integer)))

(defmethod clim3:parse ((type typed-pair-with-prompts) buffer view)
  (let ((start (clim3:parse-part 'integer buffer view :prompt "from")))
    (cons start (nth-value 0 (clim3:parse-part 'integer buffer view
                                               :prompt "to" :default (list start))))))

(clim3:define-command typed-pairs
    ((pair typed-pair-with-prompts :prompt "range") &optional (secret typed-secret :default "pw"))
  (record-call 'typed-pairs pair secret))

(defparameter *prompt-table*
  (clim3:make-command-table
   :commands '(probe-named typed-pairs typed-none)))

(defparameter *prompt-lines*
  '(("probe-named")
    ("probe-named " (12 "(an integer) "))
    ("probe-named x" (12 "(an integer) "))
    ("probe-named 3" (12 "(an integer) "))
    ("probe-named 3 " (12 "(an integer) ") (14 "(an integer, default 6) "))
    ("probe-named 3 4 " (12 "(an integer) ") (14 "(an integer) ") (16 "(keywords) "))
    ("probe-named 3 4 :c " (12 "(an integer) ") (14 "(an integer) ") (19 "(sum) "))
    ("probe-named 3 :c 5" (12 "(an integer) ") (17 "(sum) "))
    ("typed-pairs 1 " (12 "(range) ") (14 "(to, default 1) "))
    ("typed-pairs 1 2" (12 "(range) ") (14 "(to) "))
    ("typed-none "))
  "A line and the prompts in it.")

(defproperty typed-input.prompts-are-in-the-line
    ((line (gen-integer-in 0 (1- (length *prompt-lines*)))) (one-by-one-p (gen-boolean)))
    (:suite :clim3.properties.typed-input)
  (destructuring-bind (text . annotations) (elt *prompt-lines* line)
    (classify (length annotations))
    (call-with-typing
     (lambda () (clim3:acquire-action clim3:*application*))
     (list (lambda ()
             (clim3:focus (typing-field))
             (loop for part in (if one-by-one-p (map 'list #'string text) (list text))
                   do (clim3-framebuffer:handle-text-input (typing-entry) part))
             (holds (equal annotations (clim3-gadgets:annotations (typing-field))))
             (holds (string= text (clim3-gadgets:value (typing-field))))
             (type-keystroke (typing-entry) '(#\Escape))
             (holds (string= "" (clim3-gadgets:value (typing-field))))
             (holds (null (clim3-gadgets:annotations (typing-field))))))
     :command-table *prompt-table*)))

(5am:test (typed-input.a-secret-default-is-not-in-the-line :suite :clim3.properties.typed-input)
  (call-with-typing
   (lambda () (clim3:acquire-action clim3:*application*))
   (list (lambda ()
           (clim3:focus (typing-field))
           (clim3-framebuffer:handle-text-input (typing-entry) "typed-pairs 1 2 ")
           (let ((annotations (clim3-gadgets:annotations (typing-field))))
             (5am:is (= 3 (length annotations)))
             (5am:is (notany (lambda (annotation) (search "pw" (second annotation)))
                             annotations)))))
   :command-table *prompt-table*))

;;; A key that changes neither the prompts nor the status only paints the line.

(defun painted-pixels-outside (entry rectangle function)
  "Call FUNCTION and update the window of ENTRY. Return the number of pixels that this
paints in RECTANGLE, and the first one outside of it as (COLUMN ROW), or NIL."
  (clim3-framebuffer:update-entry entry)
  (let ((before (copy-pixels entry))
        (clim3-framebuffer::*check-pixels-p* nil)
        (inside 0)
        (outside nil))
    (fill (clim3-runtime:storage-vector (shown-pixels entry)) +poison+)
    (funcall function)
    (clim3-framebuffer:update-entry entry)
    (destructuring-bind (left top width height) rectangle
      (loop with new = (shown-pixels entry)
            for index below (array-total-size new)
            do (multiple-value-bind (row column) (floor index (array-dimension new 1))
                 (cond ((= (row-major-aref new index) +poison+)
                        (setf (row-major-aref new index) (row-major-aref before index)))
                       ((and (<= left column (+ left width -1))
                             (<= top row (+ top height -1)))
                        (incf inside))
                       ((null outside)
                        (setf outside (list column row)))))))
    (values inside outside)))

(defparameter *keys-in-a-line*
  '((#\1) (#\2) (#\Space) (#\x) (#\Backspace) (:left) (:right) (:home) (:end) (:left :shift)))

(defproperty typed-input.a-key-paints-only-the-line
    ((line (gen-integer-in 0 (1- (length *prompt-lines*))))
     (keys (list (apply #'gen-member *keys-in-a-line*) :min-length 1 :max-length 5)))
    (:suite :clim3.properties.typed-input)
  (call-with-typing
   (lambda () (clim3:acquire-action clim3:*application*))
   (list (lambda ()
           (clim3:focus (typing-field))
           (clim3-framebuffer:handle-text-input
            (typing-entry) (first (elt *prompt-lines* line)))
           (dolist (key keys)
             (let ((before (subseq (typing-signature) 0 4))
                   (prompts-p (not (null (clim3-gadgets:annotations (typing-field))))))
               (multiple-value-bind (inside outside)
                   (painted-pixels-outside
                    (typing-entry)
                    (rectangle-in-root (clim3-gadgets::field-line (typing-field)))
                    (lambda () (type-keystroke (typing-entry) key)))
                 (cond ((not (equal before (subseq (typing-signature) 0 4)))
                        (classify :something-else-changes))
                       (t
                        (classify (list prompts-p (plusp inside)))
                        (holds (null outside) "~S paints ~S." key outside))))))))
   :command-table *prompt-table*))

;;; The transcript of the pane. Each answer is a line with the prompt and the text, in which
;;; the parts are presentations, but nothing that is secret can be read or clicked.

(defun cells-text (cells)
  (with-output-to-string (stream)
    (loop for (first nil inside) in cells
          do (if (characterp first)
                 (write-char first stream)
                 (write-string (cells-text inside) stream)))))

(defun shown-answers (transcript)
  "A list of the text of each line and of its presentations, each as (TEXT OBJECT)."
  (loop for cells in (transcript-cells transcript)
        collect (cons (cells-text cells)
                      (loop for cell in cells
                            when (eq (first cell) :presented)
                              collect (list (cells-text (third cell)) (second cell))))))

(clim3:define-command typed-writes ((amount integer))
  (format t "~D written" amount))

(defparameter *answer-table*
  (clim3:make-command-table
   :commands '(typed-pay typed-none typed-login typed-secrets typed-writes)))

(defparameter *answers*
  (let ((al (first *typed-persons*)) (alba (second *typed-persons*)))
    `((integer :type "12" "12" ("12" 12))
      (integer :supply 7 "7" ("7" 7))
      (typed-name :type "Alba" "Alba" ("Alba" ,alba))
      (typed-name :supply ,al "Al" ("Al" ,al))
      ((sequence :element integer) :type "(1, 23)" "(1, 23)" ("1" 1) ("23" 23))
      (typed-secret :type "pw" "***")
      (typed-secret :supply "pw" "***")
      (clim3:command :type "typed-none" "typed-none" ("typed-none" typed-none))
      (clim3:command :type "typed-pay 5 Alba" "typed-pay 5 Alba"
                     ("typed-pay" typed-pay) ("5" 5) ("Alba" ,alba))
      (clim3:command :supply (typed-pay 5 ,al) "typed-pay 5 Al"
                     ("typed-pay 5 Al" (typed-pay 5 ,al)))
      (clim3:command :type "typed-login Alba pw" "typed-login Alba ***"
                     ("typed-login" typed-login) ("Alba" ,alba))
      (clim3:command :type "typed-secrets (pw, pw) 5" "typed-secrets (***, ***) 5"
                     ("typed-secrets" typed-secrets) ("5" 5))
      (clim3:command :supply (typed-login ,al "pw") "typed-login Al ***")))
  "A type, a way to answer, the answer, and the text and the presentations in the line.")

(defun ask-for-answer (type)
  (if (eq type 'clim3:command)
      (clim3:acquire-action clim3:*application*)
      (clim3:accept type :prompt "What")))

(defun give-answer (type way answer)
  (ecase way
    (:type
     (clim3:focus (typing-field))
     (clim3-framebuffer:handle-text-input (typing-entry) answer)
     (type-keystroke (typing-entry) '(#\Return)))
    (:supply (clim3:supply answer type))))

(defproperty typed-input.the-transcript-shows-every-answer
    ((answers (list (tuple (gen-integer-in 0 (1- (length *answers*))) (gen-boolean))
                    :max-length 6))
     (limit (gen-member 1 3 100)))
    (:suite :clim3.properties.typed-input)
  "Some requests are aborted first, which is not in the transcript."
  (let ((*typing-pane-options* (list :transcript-lines 4 :transcript-limit limit))
        (lines '())
        (transcript nil)
        (chosen (loop for (index aborted-p) in answers
                      collect (cons aborted-p (elt *answers* index)))))
    (call-with-typing
     (lambda ()
       (setf transcript (clim3-application::transcript *typing-pane*))
       (loop for (aborted-p type nil nil text . presented) in chosen
             do (when aborted-p
                  (catch 'clim3:abort
                    (ask-for-answer type)))
                (ask-for-answer type)
                (classify type)
                (setf lines (last (append lines
                                          (list (cons (format nil "~A: ~A"
                                                              (if (eq type 'clim3:command)
                                                                  "Command"
                                                                  "What")
                                                              text)
                                                      presented)))
                                  limit))
                (holds (equal lines (shown-answers transcript)))))
     (loop for (aborted-p type way answer) in chosen
           append (let ((type type) (way way) (answer answer))
                    (append (if aborted-p
                                (list (lambda () (clim3:abort)))
                                '())
                            (list (lambda () (give-answer type way answer))))))
     :command-table *answer-table*)))

(5am:test (typed-input.commands-write-into-the-transcript :suite :clim3.properties.typed-input)
  (let ((*typing-pane-options* '(:transcript-lines 4))
        (output *standard-output*)
        (transcript nil))
    (call-with-typing
     (lambda ()
       (setf transcript (clim3-application::transcript *typing-pane*))
       (dotimes (i 2)
         (clim3:command-loop-iteration clim3:*application* clim3:*application*)
         (5am:is (eq output *standard-output*))))
     (loop repeat 2
           collect (lambda () (give-answer 'clim3:command :type "typed-writes 5")))
     :command-table *answer-table*)
    (5am:is (equal '("Command: typed-writes 5" "5 written"
                     "Command: typed-writes 5" "5 written")
                   (mapcar #'first (shown-answers transcript))))))

(5am:test (typed-input.a-pane-without-a-transcript-leaves-the-output-alone
           :suite :clim3.properties.typed-input)
  (call-with-typing
   (lambda ()
     (5am:is (null (clim3:interactor-stream clim3:*application*)))
     (5am:is (string= "5 written"
                      (with-output-to-string (*standard-output*)
                        (clim3:command-loop-iteration clim3:*application*
                                                      clim3:*application*)))))
   (list (lambda () (give-answer 'clim3:command :type "typed-writes 5")))
   :command-table *answer-table*))

(5am:test (typed-input.keys-scroll-the-transcript :suite :clim3.properties.typed-input)
  (let ((*typing-pane-options* '(:transcript-lines 4)))
    (call-with-typing
     (lambda ()
       (format (clim3:interactor-stream clim3:*application*) "~{~D~%~}"
               (loop for i below 60 collect i))
       (clim3:accept 'integer))
     (list (lambda ()
             (let ((view (clim3-gadgets:viewport
                          (clim3-application::transcript-scroller *typing-pane*))))
               (flet ((place () (clim3-ext:scroll-position view :vertical)))
                 (set-test-entry-size (typing-entry) 500 300)
                 (clim3-framebuffer:update-entry (typing-entry))
                 (let ((end (clim3-ext:scroll-limit view :vertical)))
                   (5am:is (plusp end))
                   (5am:is (= end (place)))
                   (clim3:focus (typing-field))
                   (type-keystroke (typing-entry) '(:page-up))
                   (5am:is (< (place) end))
                   (5am:is (string= "" (clim3-gadgets:value (typing-field))))
                   (type-keystroke (typing-entry) '(:page-down))
                   (5am:is (= end (place)))))))))))

(defun surviving (pointers)
  (dotimes (i 3)
    (clim3-framebuffer:update-entry (typing-entry)))
  (trivial-garbage:gc :full t)
  (count-if #'trivial-garbage:weak-pointer-value pointers))

(5am:test (typed-input.answers-beyond-the-limit-are-garbage
           :suite :clim3.properties.typed-input)
  (let ((*typing-pane-options* '(:transcript-lines 4 :transcript-limit 3))
        (lines '()))
    (call-with-typing
     (lambda ()
       (let ((transcript (clim3-application::transcript *typing-pane*)))
         (dotimes (i 20)
           (clim3:accept 'integer)
           (push (trivial-garbage:make-weak-pointer
                  (clim3:find-zone transcript (1- (clim3:zone-count transcript))))
                 lines)
           (clim3-framebuffer:update-entry (typing-entry)))
         ;; The stack can contain some of them by accident.
         (5am:is (<= 3 (surviving lines) 6))))
     (loop for i below 20
           collect (let ((i i)) (lambda () (clim3:supply i 'integer)))))
    (5am:is (= 20 (length lines)))))

(5am:test (typed-input.closed-panes-with-transcripts-are-garbage
           :suite :clim3.properties.typed-input)
  (let ((panes '())
        (count nil))
    (call-with-typing
     (lambda ()
       (let ((holder (clim3:child (clim3-framebuffer:zone (typing-entry)))))
         (dotimes (i 12)
           (let ((pane (clim3:interactor-pane :transcript-lines 4)))
             (setf (clim3:child holder) pane)
             (clim3-framebuffer:update-entry (typing-entry))
             (clim3:accept 'integer)
             (push (trivial-garbage:make-weak-pointer pane) panes)))
         (setf (clim3:child holder) (clim3-gadgets:text-field))
         (5am:is (null (clim3:interactor-stream clim3:*application*)))
         (setf count (surviving panes))))
     (loop repeat 12 collect (lambda () (clim3:supply 1 'integer))))
    ;; The stack can contain some of them by accident.
    (5am:is (not (null count)))
    (5am:is (<= (or count 12) 3))))

(5am:test (typed-input.the-pane-used-last-has-the-answers :suite :clim3.properties.typed-input)
  (call-with-typing
   (lambda ()
     (let ((panes (loop repeat 2 collect (clim3:interactor-pane :transcript-lines 4)))
           (holder (clim3:child (clim3-framebuffer:zone (typing-entry)))))
       (setf (clim3:child holder) (clim3:vbox panes))
       (clim3-framebuffer:update-entry (typing-entry))
       (dolist (order (list panes (reverse panes)))
         (loop for pane in order
               for use from 1
               do (setf (clim3-application::last-use pane) use))
         (5am:is (eq (clim3-application::transcript-stream (second order))
                     (clim3:interactor-stream clim3:*application*))))))
   '()))

;;; The text of the transcript can be marked and copied, as it is shown.

(defun transcript-surface ()
  (clim3-ext:parent (clim3-application::transcript *typing-pane*)))

(defun point-inside (zone)
  "Move the pointer to a place near the upper left corner of ZONE."
  (let ((hpos 2) (vpos 2))
    (loop for ancestor = zone then (clim3-ext:parent ancestor)
          while (clim3:zone-p (clim3-ext:parent ancestor))
          do (incf hpos (clim3:hpos ancestor))
             (incf vpos (clim3:vpos ancestor)))
    (clim3-framebuffer:update-entry (typing-entry))
    (clim3-framebuffer:handle-pointer-position (typing-entry) hpos vpos)
    (clim3-framebuffer:update-entry (typing-entry))))

(defproperty typed-input.the-transcript-is-copied-as-it-is-shown
    ((answers (list (gen-integer-in 0 (1- (length *answers*))) :min-length 1 :max-length 5)))
    (:suite :clim3.properties.typed-input)
  (let ((*typing-pane-options* '(:transcript-lines 4))
        (clim3-port::*selections* nil)
        (chosen (loop for index in answers collect (elt *answers* index))))
    (call-with-typing
     (lambda ()
       (loop for (type) in chosen
             do (ask-for-answer type))
       (let ((surface (transcript-surface))
             (transcript (clim3-application::transcript *typing-pane*)))
         (setf (clim3-gadgets::output-anchor surface) (clim3-text::output-start transcript)
               (clim3-gadgets::output-point surface) (clim3-text::output-end transcript))
         (holds (clim3:copy-output-selection surface))
         (holds (equal (format nil "~{~A~^~%~}"
                               (loop for (type nil nil text) in chosen
                                     collect (format nil "~A: ~A"
                                                     (if (eq type 'clim3:command)
                                                         "Command"
                                                         "What")
                                                     text)))
                       (string-right-trim '(#\Newline)
                                          (clim3:clipboard-text clim3:*port*))))))
     (loop for (type way answer) in chosen
           collect (let ((type type) (way way) (answer answer))
                     (lambda () (give-answer type way answer))))
     :command-table *answer-table*)))

(5am:test (typed-input.a-click-answers-and-marking-leaves-the-focus
           :suite :clim3.properties.typed-input)
  (let ((*typing-pane-options* '(:transcript-lines 4))
        (clim3-port::*selections* nil)
        (finished-p nil))
    (call-with-typing
     (lambda ()
       (set-test-entry-size (typing-entry) 500 300)
       (5am:is (eql 12 (clim3:accept 'integer :prompt "What")))
       (5am:is (eql 12 (clim3:accept 'integer :prompt "What")))
       (5am:is (eql 5 (clim3:accept 'integer :prompt "What")))
       (setf finished-p t))
     (list (lambda () (give-answer 'integer :type "12"))
           (lambda ()
             (point-inside (first (zones-in 'clim3-ext:presented-line *typing-pane*)))
             (clim3-framebuffer:handle-button-press (typing-entry) 1 0)
             (5am:fail "The press has not answered."))
           (lambda ()
             (clim3-framebuffer:handle-button-release (typing-entry) 1 0)
             (5am:is (null (clim3:output-selection-string (transcript-surface))))
             (let ((field (typing-field)))
               (clim3:focus field)
               (point-inside (clim3-application::transcript *typing-pane*))
               (clim3-framebuffer:handle-button-press (typing-entry) 1 0 :click-count 2)
               (clim3-framebuffer:handle-button-release (typing-entry) 1 0)
               (5am:is (eq field (clim3:focused-zone (clim3-ext:root-zone field))))
               (type-keystroke (typing-entry) '(#\c :control))
               (5am:is (equal "What" (clim3:clipboard-text clim3:*port*)))
               (give-answer 'integer :type "5")))))
    (5am:is-true finished-p)))

(5am:test (typed-input.an-answer-in-front-of-the-pane-is-in-the-transcript
           :suite :clim3.properties.typed-input)
  (let ((*typing-pane-options* '(:transcript-lines 4))
        (lines nil))
    (call-with-typing
     (lambda ()
       (let ((transcript (clim3-application::transcript *typing-pane*)))
         (clim3:with-modal-zone ((clim3:brick 10 10)
                                 :window (clim3-ext:root-zone *typing-pane*))
           (clim3:accept 'integer :prompt "Inside"))
         (clim3:accept 'integer :prompt "Outside")
         (setf lines (mapcar #'first (shown-answers transcript)))))
     (list (lambda () (clim3:supply 1 'integer)) (lambda () (clim3:supply 2 'integer))))
    (5am:is (equal '("Inside: 1" "Outside: 2") lines))))

(defproperty typed-input.a-wrong-object-leaves-no-line
    ((wrong-count (gen-integer-in 0 3)))
    (:suite :clim3.properties.typed-input)
  "An object that is thrown has not been checked."
  (let ((*typing-pane-options* '(:transcript-lines 4)))
    (call-with-typing
     (lambda ()
       (let ((transcript (clim3-application::transcript *typing-pane*)))
         (holds (eql 7 (clim3:accept 'integer :prompt "What")))
         (holds (equal '("What: 7") (mapcar #'first (shown-answers transcript))))))
     (append (loop repeat wrong-count collect (lambda () (throw :accept "wrong")))
             (list (lambda () (clim3:supply 7 'integer)))))))

;;; The lines of a pane begin at the same place, also in a typein.

(defun zone-left-edge (zone)
  (loop for ancestor = zone then (clim3-ext:parent ancestor)
        while (clim3:zone-p (clim3-ext:parent ancestor))
        sum (clim3:hpos ancestor)))

(defun left-edges (pane)
  "Where the text of the prompt, of the field, of the status line, and of the transcript starts."
  (clim3-framebuffer:update-entry (typing-entry))
  (flet ((edge (class zone)
           (zone-left-edge (first (zones-in class zone)))))
    (append (list (edge 'clim3-text:text (clim3-application::prompt-wrap pane))
                  (+ clim3-gadgets::*text-margin*
                     (edge 'clim3-gadgets::edit-line (clim3-application::field-wrap pane)))
                  (edge 'clim3-text:text (clim3-application::status-wrap pane)))
            (if (null (clim3-application::transcript pane))
                '()
                (list (edge 'clim3-text::row (clim3-application::transcript pane)))))))

(defproperty typed-input.the-lines-of-a-pane-begin-at-the-same-place
    ((text (gen-member "" "Al" "12" "x")) (transcript-p (gen-boolean)) (typein-p (gen-boolean)))
    (:suite :clim3.properties.typed-input)
  (let ((*typing-pane-options* (if transcript-p '(:transcript-lines 4) '()))
        (checked-p nil))
    (call-with-typing
     (lambda ()
       (set-test-entry-size (typing-entry) 500 300)
       (when transcript-p
         (write-line "output" (clim3:interactor-stream clim3:*application*)))
       (when typein-p
         (setf (clim3:child (clim3:child (clim3-framebuffer:zone (typing-entry))))
               (clim3-gadgets:text-field)))
       (clim3:accept 'typed-name))
     (list (lambda ()
             (let* ((pane (if typein-p
                              (first (zones-in 'clim3-application::typein-pane
                                               (clim3-framebuffer:zone (typing-entry))))
                              *typing-pane*))
                    (field (clim3-application::field (clim3-application::session pane))))
               (clim3:focus field)
               (clim3-framebuffer:handle-text-input (typing-entry) text)
               (holds (= 1 (length (remove-duplicates (left-edges pane)))))
               (setf checked-p t)))))
    (holds checked-p)))

(defproperty typed-input.a-transcript-leaves-the-room-to-others
    ((lines (gen-integer-in 1 8)) (height (gen-integer-in 120 700)))
    (:suite :clim3.properties.typed-input)
  (let ((pane (clim3:interactor-pane :transcript-lines lines)) (sponge (clim3:sponge)))
    (with-window (entry (clim3:vbox* sponge pane) 300 height)
      (clim3-framebuffer:update-entry entry)
      (let* ((shown (clim3:height (clim3-application::transcript-frame pane)))
             (wanted (* lines clim3-application::*transcript-line-height*))
             (room (- height (- (clim3:height pane) shown))))
        (holds (= shown (min wanted room)))
        (holds (= (clim3:height sponge) (- room shown)))))))

(defproperty typed-input.a-growing-transcript-gets-the-extra-room
    ((lines (gen-integer-in 1 8)) (extra (gen-integer-in 1 300))
     (command-p (gen-boolean)))
    (:suite :clim3.properties.typed-input)
  (let* ((clim3:*application* (make-instance 'clim3:paned-application))
         (pane (funcall (if command-p #'clim3:command-pane #'clim3:interactor-pane)
                        :transcript-lines lines :grow-transcript-p t
                        :transcript-limit nil))
         (frame (clim3-application::transcript-frame pane)))
    (with-window (entry pane 400 300)
      (let ((before (clim3:height frame)))
        (holds (= (clim3-sprawl:size (clim3:vsprawl frame))
                  (* lines clim3-application::*transcript-line-height*)))
        (set-test-entry-size entry 400 (+ 300 extra))
        (clim3-framebuffer:update-entry entry)
        (holds (= (clim3:height frame) (+ before extra)))
        (set-test-entry-size entry 400 300)
        (clim3-framebuffer:update-entry entry)
        (holds (= (clim3:height frame) before))))))

(5am:def-test typed-input.a-transcript-can-keep-more-than-the-default
    (:suite :clim3.properties.typed-input)
  (let ((*typing-pane-options* '(:transcript-lines 3 :transcript-limit nil)))
    (call-with-typing
     (lambda ()
       (let ((stream (clim3:interactor-stream clim3:*application*)))
         (dotimes (i 2001) (write-line "Line" stream))
         (5am:is (= 2001 (clim3:zone-count (clim3-application::transcript *typing-pane*))))))
     '())))

(defun edge-content (row-count &optional (type 'typed-name))
  "A text field, and rows with presentations that can be scrolled."
  (clim3:vbox*
   (clim3:vsnug (clim3-gadgets:text-field))
   (clim3:vscroll
    (clim3:vbox
     (loop for index below row-count
           collect (clim3:present (elt *typed-persons* (mod index (length *typed-persons*)))
                                  :type type))))))

(defvar *edge-windows*)

(defun edge-window ()
  (first *edge-windows*))

(defun edge-entry (&optional (window (edge-window)))
  (clim3-framebuffer:find-zone-entry clim3:*port* window))

(defun content-field (&optional (window (edge-window)))
  (first (zones-in 'clim3-gadgets:text-field (clim3:child window))))

(defun settle ()
  "Do what is left to do after an event."
  (handle-posted-events clim3:*port*)
  (clim3-framebuffer:update-entries clim3:*port*))

(defun call-with-edges (function script &key (rows 3) (width 300) (height 260)
                                          (window-count 1))
  "Call FUNCTION in an application without panes, as CALL-WITH-TYPING does."
  (let* ((clim3-ext:*input-context* '())
         (clim3-ext:*command-table* *typed-table*)
         (clim3:*port* (make-instance 'scripted-port :script script))
         (clim3:*application* (make-instance 'typing-application))
         (clim3:*key-handler* (make-instance 'clim3-application::application-key-handler))
         (clim3:*button-handler* clim3:*null-button-handler*)
         (clim3-edit:*kill-ring* '())
         (*calls* '())
         (*edge-windows* (loop repeat window-count
                               collect (clim3:window (edge-content rows)))))
    (dolist (window *edge-windows*)
      (clim3:connect window clim3:*port*)
      (set-test-entry-size (edge-entry window) width height)
      ;; The main window is the last one.
      (push window (clim3-application::windows clim3:*application*)))
    (clim3-framebuffer:update-entries clim3:*port*)
    (funcall function)))

(defmacro with-edges ((&rest options) &body body)
  `(call-with-edges (lambda () ,@body) '() ,@options))

(defun run-script (script function)
  "Call FUNCTION while SCRIPT does what the user would do, and return a list of its values,
or a keyword that says how it was left."
  (setf (scripted-port-script clim3:*port*) script)
  (let ((result :aborted))
    (catch 'clim3:abort
      (setf result (catch 'end-of-script
                     (multiple-value-list (funcall function)))))
    result))

(defun press-key (&rest keystroke)
  (type-keystroke (edge-entry) keystroke))

(defun open-windows ()
  (remove-if-not #'edge-entry *edge-windows*))

(defun use-edge-window (window)
  "Have the keyboard and the pointer in WINDOW."
  (dolist (other (open-windows))
    (unless (eq other window)
      (clim3-framebuffer::handle-pointer-leave (edge-entry other))
      (clim3-framebuffer:handle-focus-out (edge-entry other))))
  (clim3-framebuffer:handle-focus-in (edge-entry window))
  (clim3-framebuffer:handle-pointer-position (edge-entry window) 5 5)
  (settle))

(define-generator gen-prompt-place () #'symbolp
  (gen-member nil :documentation :prompt :other-prompt))

(defun prompt-place-panes (place)
  "A list of the pane, if any, that can show the prompt."
  (ecase place
    ((nil) '())
    (:documentation (list (clim3:pointer-documentation-pane)))
    (:prompt (list (clim3:prompt-pane)))
    (:other-prompt (let ((clim3:*application* (make-instance 'typing-application)))
                     (list (clim3:prompt-pane))))))

(defun shows-prompt-p (place)
  (and (member place '(:documentation :prompt)) t))

(defun occurrences (string text)
  (loop for start = (search string text) then (search string text :start2 (1+ start))
        while start count t))

;;; A line for a command can be a form if the command table has EVALUATE-FORM.

(defvar *evaluated* '())

(defun evaluated (value)
  (push value *evaluated*)
  value)

(clim3:define-command forms-name ((name string)) name)

(clim3:define-command forms-keep ((form clim3:form) &key (other clim3:form))
  (push (list form other) *evaluated*))

(defparameter *form-table*
  (clim3:make-command-table :commands '(forms-name forms-keep clim3:evaluate-form)))
