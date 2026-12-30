(cl:in-package #:clim3-properties)

;;; A port the events of which are functions that are given in advance. The
;;; event loop throws to END-OF-SCRIPT when there are none left.

(defclass scripted-port (test-port)
  ((script :initarg :script :initform '() :accessor scripted-port-script)
   (contexts :initform '() :accessor scripted-port-contexts)))

(defmethod clim3:event-loop ((port scripted-port))
  (push (mapcar #'clim3:input-context-type clim3-ext:*input-context*)
        (scripted-port-contexts port))
  (loop
    (clim3-framebuffer:update-entries port)
    (when (null (scripted-port-script port))
      (throw 'end-of-script :end-of-script))
    (funcall (pop (scripted-port-script port)))))

(defun supply (object &optional label)
  (lambda () (clim3:supply object label)))

(defun supply-action (action)
  (supply action 'clim3:command))

(defclass probe-application (clim3:application clim3:view)
  ((command-table :initarg :command-table :accessor clim3:command-table)))

(defmethod clim3:current-view ((application probe-application))
  application)

(defvar *calls*)

(defun record-call (name &rest arguments)
  (push (cons name (remove :none arguments)) *calls*))

(clim3:define-command probe-none (&optional (x t :default :none) (y t :default :none))
  (record-call 'probe-none x y))

(clim3:define-command probe-one
    ((a integer) &optional (x t :default :none) (y t :default :none))
  (record-call 'probe-one a x y))

(clim3:define-command probe-three
    ((a integer) (b symbol) c &optional (x t :default :none) (y t :default :none))
  (record-call 'probe-three a b c x y))

(clim3:define-command probe-abort ()
  (record-call 'probe-abort)
  (throw 'clim3:abort nil))

(clim3:define-command probe-error ()
  (record-call 'probe-error)
  (error "This command always fails."))

(defparameter *probe-types*
  '((probe-none) (probe-one integer) (probe-three integer symbol t)
    (probe-abort) (probe-error)))

(defun probe-table (&optional (names (mapcar #'first *probe-types*)))
  (make-instance 'clim3:list-command-table :command-names names))

(defun run-command-loop (application script &key zone)
  "Run the command loop on SCRIPT, with ZONE in a window if it is not NIL. Return
the calls and the input contexts of the event loop, both in order."
  (let ((clim3:*port* (make-instance 'scripted-port :script script))
        (clim3:*application* application)
        (clim3:*button-handler* clim3:*null-button-handler*)
        (*calls* '()))
    (when zone
      (clim3:connect zone clim3:*port*))
    (catch 'end-of-script
      (clim3:command-loop))
    (values (reverse *calls*) (reverse (scripted-port-contexts clim3:*port*)))))

;;; Arguments of actions. A given argument is :ASK or an integer, and an action
;;; without arguments can be a symbol.

(define-generator gen-probe-name () #'symbolp
  (gen-member 'probe-none 'probe-one 'probe-three))

(define-generator gen-given-argument ()
    (lambda (value) (or (eq value :ask) (integerp value)))
  (frequency (1 (gen-member :ask)) (2 (integer))))

(defun acquired-argument (type index)
  "An object that a request for TYPE can be answered with."
  (ecase type
    (integer index)
    (symbol (nth index '(red green blue white black)))
    ((t) (list :acquired index))))

(defproperty command.missing-arguments-are-acquired
    ((name (gen-probe-name))
     (arguments (list (gen-given-argument) :max-length 5))
     (bare (gen-boolean)))
    (:suite :clim3.properties.command)
  (let* ((types (rest (assoc name *probe-types*)))
         (given (subseq arguments 0 (min (length arguments) (+ 2 (length types)))))
         (count (max (length given) (length types)))
         (asked (loop for index below count
                      when (eq (if (< index (length given)) (nth index given) :ask) :ask)
                        collect index))
         (action (if (and bare (null given))
                     name
                     (cons name (substitute 'clim3:? :ask given)))))
    (flet ((argument-type (index) (if (< index (length types)) (nth index types) t)))
      (classify (list (length asked) :of count))
      (multiple-value-bind (calls contexts)
          (run-command-loop
           (make-instance 'probe-application :command-table (probe-table))
           (cons (supply-action action)
                 (loop for index in asked
                       collect (supply (acquired-argument (argument-type index) index)))))
        (holds (equal calls
                      (list (cons name
                                  (loop for index below count
                                        collect (if (member index asked)
                                                    (acquired-argument
                                                     (argument-type index) index)
                                                    (nth index given)))))))
        (holds (equal contexts
                      (mapcar (lambda (types) (mapcar #'clim3:ptype types))
                              (append '((clim3:command))
                                      (loop for index in asked
                                            collect (list (argument-type index)
                                                          'clim3:command))
                                      '((clim3:command))))))))))

(defproperty command.loop-continues-after-abort
    ((names (list (gen-member 'probe-none 'probe-abort))))
    (:suite :clim3.properties.command)
  (holds (equal (run-command-loop
                 (make-instance 'probe-application :command-table (probe-table))
                 (mapcar #'supply-action names))
                (mapcar #'list names))))

;;; Actions, arguments and requests to abort in any order. An action replaces the
;;; one that still lacks an argument, and an object of a wrong type is ignored.

(define-generator gen-interaction () #'consp
  (frequency
   (3 (tuple :action (gen-probe-name)))
   (6 (tuple :argument (gen-member 1 2 'red 'green "text")))
   (1 (tuple :abort))))

(defun expected-calls (operations)
  (let ((calls '()) (name nil) (types '()) (arguments '()))
    (loop for (kind value) in operations
          do (ecase kind
               (:abort (setf name nil))
               (:action
                (when name (classify :interrupted))
                (setf name value
                      types (rest (assoc value *probe-types*))
                      arguments '()))
               (:argument
                (cond ((and name (typep value (first types)))
                       (classify :accepted)
                       (pop types)
                       (push value arguments))
                      (t (classify :ignored)))))
             (when (and name (null types))
               (push (cons name (reverse arguments)) calls)
               (setf name nil)))
    (reverse calls)))

(defproperty command.actions-interrupt-arguments
    ((operations (list (gen-interaction))))
    (:suite :clim3.properties.command)
  (holds (equal (run-command-loop
                 (make-instance 'probe-application :command-table (probe-table))
                 (loop for (kind value) in operations
                       collect (ecase kind
                                 (:action (supply-action value))
                                 (:argument (supply value))
                                 (:abort (lambda () (throw 'clim3:abort nil))))))
                (expected-calls operations))))

;;; Optional and named arguments with types and defaults.

(clim3:define-command probe-named
    ((a integer) &optional (b integer :default (* 2 a))
     &key (c integer :default (+ a b) :prompt "sum")
          (d symbol :default 'red :documentation "A color."))
  (record-call 'probe-named a b c d))

(defun named-arguments (named)
  "The arguments for NAMED, a list of :C and :D without duplicates."
  (loop for name in named append (ecase name (:c '(:c 40)) (:d '(:d blue)))))

;;; What has not been given yet is left out at the end, and so is its name.
(5am:test (command.the-user-is-told-what-is-given :suite :clim3.properties.command)
  (loop for (arguments text) in '((() "Probe Named")
                                  ((clim3:? clim3:?) "Probe Named")
                                  ((1 clim3:?) "Probe Named 1")
                                  ((1 2 :c clim3:?) "Probe Named 1 2")
                                  ((1 clim3:? :c 40) "Probe Named 1 ? :c 40")
                                  ((1 2 :d clim3:? :c 40) "Probe Named 1 2 :c 40"))
        do (5am:is (equal text (with-output-to-string (stream)
                                 (clim3-presentation:document-supply
                                  (clim3:ptype 'clim3:command)
                                  (cons 'probe-named arguments) stream))))))

(defproperty command.named-arguments-can-be-read-back
    ((a (integer)) (b (integer)) (b-p (gen-boolean))
     (named (gen-member '() '(:c) '(:d) '(:c :d) '(:d :c))))
    (:suite :clim3.properties.command)
  (let* ((*package* (find-package '#:clim3-properties))
         (clim3-ext:*command-table* (probe-table '(probe-named)))
         (arguments (named-arguments named))
         (action `(probe-named ,a ,@(when (or b-p named) (list b)) ,@arguments)))
    (flet ((read-action (text)
             (nth-value 0 (clim3:accept-from-string 'clim3:command text :view nil))))
      (holds (equal action
                    (read-action (clim3:present-to-string action 'clim3:command nil))))
      ;; A named argument can come where an optional one is left out.
      (when named
        (holds (equal `(probe-named ,a ,(* 2 a) ,@arguments)
                      (read-action (format nil "probe-named ~D~{ :~(~A~) ~(~A~)~}"
                                           a arguments))))))))

(defproperty command.defaults-are-those-of-the-call
    ((a (integer)) (b (gen-member nil 7 :ask)) (c (gen-member nil 8 :ask))
     (d (gen-member nil 'blue :ask)))
    (:suite :clim3.properties.command)
  (flet ((given (argument) (if (eq argument :ask) 'clim3:? argument)))
    ;; A named argument needs the one before it.
    (let* ((b (if (and (null b) (or c d)) 7 b))
           (action `(probe-named ,a ,@(when b (list (given b)))
                                 ,@(when d (list :d (given d)))
                                 ,@(when c (list :c (given c)))))
           (final-b (case b ((nil) (* 2 a)) (:ask 11) (t b)))
           (final-c (case c ((nil) (+ a final-b)) (:ask 12) (t c)))
           (final-d (case d ((nil) 'red) (:ask 'green) (t d))))
      (holds (equal (run-command-loop
                     (make-instance 'probe-application
                                    :command-table (probe-table '(probe-named)))
                     (cons (supply-action action)
                           (loop for (argument answer) in `((,b 11) (,c 12) (,d green))
                                 when (eq argument :ask)
                                   collect (supply answer))))
                    (list (list 'probe-named a final-b final-c final-d))))
      (let ((parameters (rest (clim3-ext:command-parameters 'probe-named))))
        (loop for parameter in parameters
              for earlier in (list (list a) (list a final-b) (list a final-b final-c))
              for expected in (list (* 2 a) (+ a final-b) 'red)
              do (holds (equal (list expected t)
                               (multiple-value-list
                                (clim3-ext:parameter-default parameter earlier)))))
        ;; What can not be computed is no default.
        (holds (null (nth-value 1 (clim3-ext:parameter-default (first parameters)
                                                               '(clim3:?)))))))))

(5am:test (command.parameters-are-described :suite :clim3.properties.command)
  (let ((parameters (clim3-ext:command-parameters 'probe-named)))
    (flet ((all (reader) (mapcar reader parameters)))
      (5am:is (equal '(a b c d) (all #'clim3-ext:parameter-name)))
      (5am:is (equal '(:required :optional :key :key) (all #'clim3-ext:parameter-kind)))
      (5am:is (equal '(nil nil :c :d) (all #'clim3-ext:parameter-keyword)))
      (5am:is (equal '("an integer" "an integer" "sum" "a symbol")
                     (all #'clim3-ext:parameter-prompt)))
      (5am:is (equal '(nil nil nil "A color.")
                     (all #'clim3-ext:parameter-documentation)))))
  (dolist (lambda-list '((&key (a integer) &rest b) (&key a &allow-other-keys)
                         ((a integer :initially 5)) (&rest a &key b)
                         ;; What used to be a default.
                         (&optional (a 5)) (&optional (a nil)) (&key (a :none))
                         (&key (a 'red)) (&optional (a "text"))))
    (5am:signals error
      (macroexpand-1 `(clim3:define-command probe-wrong ,lambda-list)))))

;;; A default that can not be computed. B is right for a positive A, C never has one, and
;;; the default of D depends on that of B.

(clim3:define-command probe-partial
    ((a integer) &optional (b integer :default (if (plusp a) (isqrt a) "none"))
     &key (c integer) (d integer :default (1+ b)))
  (record-call 'probe-partial a b c d))

(clim3:define-command probe-late
    ((a integer) &key (b integer :default (isqrt a)) (c t :default (list b)))
  (record-call 'probe-late a b c))

(defproperty command.a-default-that-fails-is-not-replaced ((a (integer)))
    (:suite :clim3.properties.command)
  (let ((clim3-ext:*command-table* (probe-table '(probe-partial)))
        (text (format nil "probe-partial ~D :c 4" a)))
    (handler-case (let ((action (clim3:accept-from-string 'clim3:command text :view nil)))
                    (holds (plusp a))
                    (holds (equal action `(probe-partial ,a ,(isqrt a) :c 4))))
      (clim3:parse-error* (condition)
        (holds (not (plusp a)))
        (holds (= (position #\: text) (clim3:parse-error-position condition)))
        (holds (not (typep condition 'clim3:input-incomplete)))
        (holds (equal "An integer was expected."
                      (clim3:parse-error-message condition))))))
  ;; For a negative A, there is no telling what B is, so no list of it is offered.
  (let* ((offered :nothing)
         (calls (run-command-loop
                 (make-instance 'probe-application
                                :command-table (probe-table '(probe-late)))
                 (list (supply-action `(probe-late ,a :c clim3:?))
                       (lambda ()
                         (setf offered (clim3-presentation::default
                                        (clim3-ext:current-request)))
                         (if (minusp a)
                             (clim3:supply '(probe-late 9 :c 5) 'clim3:command)
                             (clim3:supply 5)))))))
    (holds (equal offered (if (minusp a) '() (list (list (isqrt a))))))
    (holds (equal calls (if (minusp a)
                            '((probe-late 9 3 5))
                            (list (list 'probe-late a (isqrt a) 5)))))))

;;; A program calls a command with optional and named parameters like any other function. A
;;; wrong name is an error before the body has done anything.
(defproperty command.a-direct-call-checks-the-names
    ((a (gen-integer-in 0 9)) (b (gen-member nil 7))
     (names (list (gen-member :c :d :wrong) :max-length 3)))
    (:suite :clim3.properties.command)
  (let* ((*calls* '())
         ;; A name needs the optional argument before it.
         (b (if (and (null b) names) 7 b))
         (named (loop for name in names
                      append (list name (ecase name (:c 40) (:d 'blue) (:wrong 3)))))
         (failure (handler-case (progn (apply 'probe-named a (append (when b (list b)) named))
                                       nil)
                    (error (condition) (princ-to-string condition))))
         (final-b (or b (* 2 a))))
    (classify (cond (failure :wrong) (names :named) (b :optional) (t :required)))
    (cond ((member :wrong names)
           (holds (search *wrong-command-argument* failure))
           (holds (null *calls*)))
          (t
           (holds (null failure))
           (holds (equal *calls* (list (list 'probe-named a final-b
                                             (getf named :c (+ a final-b))
                                             (getf named :d 'red)))))))))
