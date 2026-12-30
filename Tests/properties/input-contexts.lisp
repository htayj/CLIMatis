(cl:in-package #:clim3-properties)

;;; Requests nested at random, and objects that answer one of them.

(defparameter *request-types*
  '(creature animal dog integer (integer :low 0 :high 9) salary
    (or :types (salary dog)) t clim3:command))

(defparameter *presented-objects*
  (list (list (third *animals*) 'dog) (list (second *animals*) 'animal)
        (list (third *animals*) 'creature)
        (list 5 'integer) (list 50 'integer) (list 5 'salary) (list 50 'salary)
        (list 'probe-none 'clim3:command) (list 'probe-none 'symbol)
        (list '(probe-one 1) 'clim3:command)))

(define-generator gen-request () #'consp
  (tuple (apply #'gen-member *request-types*)
         (frequency (4 (gen-member nil)) (1 (gen-member t)))))

(define-generator gen-presented-object ()
    (lambda (index) (typep index '(integer 0)))
  (gen-integer-in 0 (1- (length *presented-objects*))))

(defun reference-request-matches-p (type object label)
  (cond ((typep type '(cons (eql or)))
         (some (lambda (type) (reference-request-matches-p type object label))
               (getf (rest type) :types)))
        ((eq type 'clim3:command)
         (and (or (null label) (eq label 'clim3:command))
              (member (if (consp object) (first object) object)
                      '(probe-none probe-one))))
        (t
         (let ((name (if (consp type) (first type) type)))
           (and (or (null label)
                    (reference-admits-p name label))
                (if (eq name 'salary)
                    (realp object)
                    (reference-member-p object type)))))))

(defun open-requests (requests)
  "The indices and types of the requests that can be answered, innermost first."
  (let ((open '()))
    (loop for (type override-p) in requests
          for index from 0
          do (when override-p (setf open '()))
             (push (list index type) open))
    open))

(defun call-with-requests (requests function &optional (index 0))
  "Return the index of the request that was answered, the object and its label.
Return NIL if FUNCTION returns."
  (if (null requests)
      (progn (funcall function) nil)
      (destructuring-bind ((type override-p) . inner) requests
        (let ((before clim3-ext:*input-context*)
              (inner-result nil))
          (multiple-value-bind (object label)
              (clim3:with-input-context (type :override override-p)
                (setf inner-result (call-with-requests inner function (1+ index)))
                (return-from call-with-requests inner-result))
            (holds (eq before clim3-ext:*input-context*))
            (list index object label))))))

(defproperty input-contexts.innermost-request-is-answered
    ((requests (list (gen-request) :max-length 6))
     (index (gen-presented-object))
     (way (gen-member :supply :supply-with-label :click)))
    (:suite :clim3.properties.input-contexts)
  (destructuring-bind (object label) (nth index *presented-objects*)
    (let* ((clim3-ext:*input-context* '())
           (clim3-ext:*command-table* (probe-table))
           (clim3:*port* (make-instance 'test-port))
           (given-label (if (eq way :supply) nil label))
           (expected (find-if (lambda (request)
                                (reference-request-matches-p
                                 (second request) object given-label))
                              (open-requests requests)))
           (result
             (call-with-requests
              requests
              (lambda ()
                (ecase way
                  (:supply (clim3:supply object))
                  (:supply-with-label (clim3:supply object label))
                  (:click
                   (let ((zone (make-instance 'gem-area :gem object :type label)))
                     (holds (eq (and (clim3:sensitive-p zone) t)
                                (and expected t)))
                     (let ((clim3-ext:*pointed-zone* zone))
                       (clim3:handle-event
                        zone (make-instance 'clim3:button-press-event
                                            :button :button-1))))))))))
      (classify (cond ((null expected) :nothing)
                      ((= (first expected) (1- (length requests))) :innermost)
                      (t :outer)))
      (holds (eql (first result) (first expected)))
      (when result
        (holds (eql (second result) object))
        (holds (eq (third result)
                   (if given-label
                       (clim3:ptype label)
                       (clim3:ptype-of object))))))))

;;; An object that is thrown to :ACCEPT answers the outermost request.
(5am:test (input-contexts.throwing-an-object :suite :clim3.properties.input-contexts)
  (let ((clim3-ext:*input-context* '())
        (clim3:*port* (make-instance 'test-port)))
    (5am:is (equal (list 0 "a" (clim3:ptype 'string))
                   (call-with-requests '((string nil) (integer nil))
                                       (lambda () (throw :accept "a")))))))

;;; ACCEPT with a predicate and a default, on a script.

(defun accept-on-script (script &rest arguments)
  (let ((clim3-ext:*input-context* '())
        (clim3:*port* (make-instance 'scripted-port :script script)))
    (catch 'end-of-script (nth-value 0 (apply #'clim3:accept arguments)))))

(5am:test (input-contexts.accept :suite :clim3.properties.input-contexts)
  (let ((return-key (lambda ()
                      (clim3:submit-keystroke
                       (make-instance 'clim3:standard-key-processor)
                       '(#\Return)))))
    (5am:is (eql 4 (accept-on-script (list (supply 3) (supply "a") (supply 4))
                                     'integer :predicate #'evenp)))
    (5am:is (eql 4 (accept-on-script (list (lambda () (throw :accept 3)) (supply 4))
                                     'integer :predicate #'evenp)))
    (5am:is (eql 8 (accept-on-script (list return-key) 'integer :default 8)))
    (5am:is (eq nil (accept-on-script (list return-key) 'boolean :default nil)))
    (5am:is (eq :end-of-script (accept-on-script (list return-key) 'integer)))))

;;; Translators against a naive search. A translator is given as a list of the
;;; type that it is from, the type that it is to, its gesture, its priority, what
;;; its tester returns, and what its body returns.

(define-generator gen-translator () #'consp
  (tuple (gen-member 'creature 'animal 'dog 'integer 'salary t)
         (gen-member 'creature 'dog 'integer 'salary t 'clim3:command)
         (gen-member :select :describe :menu t)
         (gen-integer-in 0 2)
         (gen-boolean)
         (gen-member 5 50 "a" 'probe-none :no-value :action)))

(defvar *bodies-run*)

(defun make-random-translator (name specification)
  (destructuring-bind (from to gesture priority tester result) specification
    (make-instance 'clim3:translator
      :name name :from-type from :to-type to :gesture gesture :priority priority
      :tester (constantly tester)
      :documentation (format nil "Translator ~D" name)
      :action (eq result :action)
      :function (lambda (object)
                  (declare (ignore object))
                  (push name *bodies-run*)
                  (if (member result '(:no-value :action)) (values) result)))))

(defmacro with-translators ((specifications &optional table) &body body)
  "The names of the translators are their positions."
  `(let ((clim3-ext:*command-table* ,table)
         (clim3-ext:*default-translator-table* (clim3:make-command-table))
         (*bodies-run* '()))
     (loop for specification in ,specifications
           for name from 0
           do (clim3-ext:add-translator (make-random-translator name specification)))
     ,@body))

(defun result-label (to result)
  (cond ((not (eq to t)) to)
        ((integerp result) 'integer)
        ((stringp result) 'string)
        (t 'symbol)))

(defun reference-translators (specifications object label open gesture)
  "A list of the name of each applicable translator and the index of the request."
  (loop for (index type) in open
        append
        (loop for priority from 2 downto 0
              append
              (append
               (and (= priority 0)
                    (member gesture '(t :select))
                    (reference-request-matches-p type object label)
                    (list (list :identity index)))
               (loop for (from to its-gesture its-priority tester result) in specifications
                     for name from 0
                     when (and (= priority its-priority)
                               tester
                               (or (eq gesture t) (eq its-gesture t)
                                   (eq gesture its-gesture))
                               (reference-request-matches-p from object label)
                               (case result
                                 (:no-value nil)
                                 (:action
                                  (or (eq to t) (request-admits-p type to)))
                                 (t
                                  (reference-request-matches-p
                                   type result (result-label to result)))))
                       collect (list name index))))))

(defun request-admits-p (type label)
  (if (typep type '(cons (eql or)))
      (some (lambda (type) (request-admits-p type label)) (getf (rest type) :types))
      (let ((name (if (consp type) (first type) type)))
        (or (reference-reserved-p name label) (reference-admits-p name label)))))

(defun request-objects (open)
  "The requests of OPEN as they are in the input context."
  (loop for (nil type) in open
        collect (make-instance 'clim3:input-context :type (clim3:ptype type)
                                                    :tag (list type))))

(defproperty input-contexts.translators-match-reference
    ((specifications (list (gen-translator) :max-length 6))
     (requests (list (gen-request) :min-length 1 :max-length 3))
     (index (gen-presented-object))
     (gesture (gen-member t :select :describe :menu :edit)))
    (:suite :clim3.properties.input-contexts)
  (with-translators (specifications (probe-table))
    (destructuring-bind (object label) (nth index *presented-objects*)
      (let* ((open (open-requests requests))
             (contexts (request-objects open))
             (zone (make-instance 'gem-area :gem object :type label))
             (before (copy-list (clim3-presentation::effective-translators)))
             (applicable (clim3:applicable-translators zone contexts gesture)))
        (classify (min 2 (length applicable)))
        (holds (equal (clim3-presentation::effective-translators) before))
        (holds (equal (loop for (translator . context) in applicable
                            collect (list (clim3:translator-name translator)
                                          (first (nth (position context contexts) open))))
                      (reference-translators specifications object label open gesture)))
        ;; Neither the body after a failing tester nor an action is run.
        (loop for (nil nil nil nil tester result) in specifications
              for name from 0
              do (when (or (not tester) (eq result :action))
                   (holds (not (member name *bodies-run*)))))
        ;; What is supplied is good for the request that gets it.
        (loop for (translator . context) in applicable
              for (supplied nil gesture)
                = (let ((clim3-ext:*input-context* contexts))
                    (multiple-value-list
                     (catch (clim3-presentation::tag context)
                       (clim3:call-translator translator zone context)
                       :nothing)))
              do (if (clim3-presentation::action-p translator)
                     (holds (eq supplied :nothing))
                     (progn
                       (holds (clim3:ptypep supplied
                                            (clim3:input-context-type context)))
                       (holds (eq gesture (clim3:translator-gesture translator))))))))))

(5am:test (input-contexts.translators-are-replaced
           :suite :clim3.properties.input-contexts)
  (with-translators ('((integer integer :select 0 t 5) (integer integer :select 0 t 5)))
    (let ((new (make-random-translator 0 '(integer integer :menu 0 t 5))))
      (clim3-ext:add-translator new)
      (5am:is (eq new (clim3:find-translator 0)))
      (5am:is (equal '(:identity 0 1)
                     (mapcar #'clim3:translator-name
                             (clim3-presentation::effective-translators))))
      (clim3:remove-translator 0)
      (5am:is (null (clim3:find-translator 0))))))

;;; A diamond, nearest table first, and an unrelated table. The model
;;; always starts over, including after a change to a distant ancestor.

(define-generator gen-translator-change () #'consp
  (tuple (gen-integer-in 0 4) (gen-member :a :b :c)
         (gen-member nil 0 1 2) (gen-member :select nil)))

(defun model-translators (tables)
  (let ((visible (remove-duplicates (loop for i below 4 append (aref tables i))
                                    :key #'clim3:translator-name :from-end t)))
    (loop for priority from 2 downto 0
          append (loop for translator in visible
                       when (= priority (clim3:translator-priority translator))
                         collect translator))))

;;; Interrupt a writer just after the new definition becomes visible.
(defclass interrupted-table (clim3:hashed-command-table) ())

(defmethod (setf clim3-command::own-translators) :after (entries (table interrupted-table))
  (declare (ignore entries))
  (throw 'published nil))

(defproperty input-contexts.translators-belong-to-tables
    ((changes (list (gen-translator-change) :min-length 1 :max-length 12))
     (interrupt-p (gen-boolean)))
    (:suite :clim3.properties.input-contexts)
  (let* ((base (make-instance (if interrupt-p 'interrupted-table 'clim3:hashed-command-table)
                              :command-names (make-hash-table)))
         (left (clim3:make-command-table :inherit-from (list base)))
         (right (clim3:make-command-table :inherit-from (list base)))
         (clim3-ext:*command-table* (clim3:make-command-table
                                      :inherit-from (list left right)))
         (tables (vector clim3-ext:*command-table* left right base (probe-table nil)))
         (model (make-array 5 :initial-element '()))
         (zone (make-instance 'gem-area :gem 5 :type 'integer))
         (contexts (requests '(string))))
    (loop for (index name priority gesture) in changes
          for table = (aref tables index)
          for old = (member name (aref model index) :key #'clim3:translator-name)
          for before = (clim3-presentation::effective-translators)
          do (classify (cond ((= index 4) :unrelated)
                             ((null priority) :remove)
                             (old :replace)
                             (t :add)))
             (let ((new (when priority
                          (make-instance 'clim3:translator
                            :name name :priority priority :gesture gesture
                            :from-type 'integer :to-type 'string
                            :function (constantly "Yes") :documentation "Answer"))))
               (catch 'published
                 (if new
                     (holds (eq new (clim3-ext:add-translator new table)))
                     (clim3:remove-translator name table)))
               (cond ((null new)
                      (setf (aref model index)
                            (remove name (aref model index) :key #'clim3:translator-name)))
                     (old (setf (first old) new))
                     (t (setf (aref model index) (append (aref model index) (list new))))))
             (when (= index 4)
               (holds (eq before (clim3-presentation::effective-translators))))
             (let ((expected (model-translators model)))
               (holds (eq (find name expected :key #'clim3:translator-name)
                          (clim3:find-translator name)))
               (holds (equal (remove nil expected :key #'clim3:translator-gesture)
                             (mapcar #'car (clim3:applicable-translators
                                            zone contexts :select))))
               (holds (equal expected
                             (mapcar #'third (clim3-ext:presentation-menu-entries
                                              zone contexts))))))))

;;; The command and the translator can come from different parents. A
;;; different application having just the same command does not suffice.
(defproperty input-contexts.the-requesting-table-counts
    ((rules-p (gen-boolean)) (commands-p (gen-boolean)) (enabled-p (gen-boolean)))
    (:suite :clim3.properties.input-contexts)
  (with-translators ('())
    (let* ((rules (clim3:make-command-table))
           (commands (probe-table '(probe-none)))
           (parents (append (when rules-p (list rules)) (when commands-p (list commands))))
           (zone (make-instance 'gem-area :gem 5 :type 'integer))
           (contexts (requests '(clim3:command))))
      (clim3:define-translator standalone (integer clim3:command)
          (:command-table clim3-ext:*default-translator-table*) (number)
        (error "A standalone translator was tried in an application."))
      (clim3:define-translator offer (integer clim3:command)
          (:command-table rules :gesture nil :documentation "Offer") (number)
        'probe-none)
      (clim3:define-presentation-menu choices (integer) :command-table rules)
      (clim3:define-drag-translator drag-number (integer integer clim3:command)
          (:command-table rules) (number destination)
        'probe-none)
      (holds (clim3:find-translator 'standalone))
      (holds (null (clim3:find-translator 'offer)))
      (let* ((table (clim3:make-command-table :inherit-from parents))
             (clim3-ext:*command-table* table)
             (clim3:*application* (make-instance 'probe-application :command-table table))
             (active-p (and rules-p commands-p enabled-p))
             (drag (clim3:find-translator 'drag-number rules))
             (offer (clim3:find-translator 'offer rules)))
        (setf (clim3:command-enabled 'probe-none clim3:*application*) enabled-p)
        (holds (null (clim3:find-translator 'standalone)))
        (holds (eq (and rules-p drag)
                   (caar (clim3:applicable-translators zone contexts :select))))
        (when rules-p
          (holds (eq (and active-p 'probe-none)
                     (first (clim3-presentation::translate-drop drag 1 zone
                                                                (first contexts))))))
        (holds (eq (and active-p (clim3:find-translator 'choices rules))
                   (caar (clim3:applicable-translators zone contexts :menu))))
        (holds (equal (when (and rules-p commands-p)
                        (list (list* "Offer" enabled-p offer (first contexts))))
                      (clim3-ext:presentation-menu-entries zone contexts)))))))

(defproperty input-contexts.translator-definitions-need-a-table
    ((form (gen-member '(clim3:define-translator missing (t t) () (x) x)
                       '(clim3:define-drag-translator missing (t t t) () (x y) y)
                       '(clim3:define-presentation-menu missing (t) :gesture :command-table))))
    (:suite :clim3.properties.input-contexts)
  (let ((message (handler-case (progn (macroexpand-1 form) nil)
                   (simple-error (condition) (princ-to-string condition)))))
    (holds (search ":COMMAND-TABLE" message))
    (holds (search "CLIM3-EXT:*DEFAULT-TRANSLATOR-TABLE*" message))))

(defproperty input-contexts.checking-translator-bodies
    ((kind (gen-member :same :different :label :no-values :action))
     (checking-p (gen-boolean)) (drag-p (gen-boolean)))
    (:suite :clim3.properties.input-contexts)
  (let* ((table (probe-table))
         (clim3-ext:*command-table* table)
         (clim3-ext:*check-translators-p* checking-p)
         (zone (make-instance 'gem-area :gem 5 :type 'integer))
         (contexts (requests '(string)))
         (action-p (eq kind :action))
         (calls 0))
    (flet ((answer ()
             (incf calls)
             (ecase kind
               (:same (copy-seq "Answer"))
               (:different (if (oddp calls) "Yes" "No"))
               (:label (values "Answer" (if (oddp calls) 'string t)))
               (:no-values (if (oddp calls) (values) nil))
               (:action nil))))
      (if drag-p
          (clim3:define-drag-translator repeat (integer integer string)
              (:command-table table :action action-p) (a b) (answer))
          (clim3:define-translator repeat (integer string)
              (:command-table table :action action-p) (a) (answer))))
    (let* ((translator (clim3:find-translator 'repeat))
           (message (handler-case
                        (progn
                          (if drag-p
                              (clim3-presentation::translate-drop translator 1 zone
                                                                   (first contexts))
                              (clim3:applicable-translators zone contexts))
                          nil)
                      (simple-error (condition) (princ-to-string condition)))))
      (if (and checking-p (not (member kind '(:same :action))))
          (holds (search "REPEAT" message :test #'char-equal))
          (holds (null message)))
      (holds (= calls (cond (action-p 0) (checking-p 2) (t 1))))
      (when (and action-p (not drag-p))
        (clim3:call-translator translator zone (first contexts))
        (holds (= 1 calls))))))

;;; PRESENT. What the window shows changes while the presentation is highlighted,
;;; and it is the same as before afterwards.

(defproperty input-contexts.presenting-an-object
    ((type (gen-simple-type))
     (seed (gen-integer-in 0 200)))
    (:suite :clim3.properties.input-contexts)
  (let* ((object (object-of-type type seed))
         (presentation (clim3:present object :type type :view nil))
         (label (clim3:presentation-label presentation))
         (clim3-ext:*input-context* '()))
    (holds (eql object (clim3:gem presentation)))
    (holds (null (clim3-ext:parent presentation)))
    (holds (clim3:ptype-admits-p type label))
    (holds (eq (clim3:ptype-of object)
               (clim3:presentation-label (clim3:present object :view nil))))
    (with-connected-zone (zone port entry '(:empty) 120 40)
      (setf (clim3:children zone) presentation)
      (clim3-framebuffer:update-entry entry)
      (let ((before (copy-pixels entry)))
        (clim3-framebuffer:handle-pointer-position entry 5 5)
        (setf clim3-ext:*input-context*
              (list (make-instance 'clim3:input-context
                                   :type (clim3:ptype type) :tag :accept)))
        (clim3-framebuffer:update-entry entry)
        (holds (not (equalp before (copy-pixels entry))))
        (setf clim3-ext:*input-context* '())
        (clim3-framebuffer:update-entry entry)
        (holds (equalp before (copy-pixels entry)))))))

(defproperty input-contexts.characters-have-the-standard-type
    ((object (gen-member #\x #\Newline #\Tab #\é #\λ)))
    (:suite :clim3.properties.input-contexts)
  (holds (eq (clim3:ptype-of object) (clim3:ptype 'character)))
  (holds (string= (clim3:present-to-string object)
                  (clim3:present-to-string object 'character))))

(defproperty input-contexts.accept-default-outside-type
    ((type (gen-member 'string 'pathname 'character 'sequence
                       '(integer :low 1 :high 10) 'integer))
     (default (gen-member nil :none 0 "hi" #\x #P"/tmp/a")))
    (:suite :clim3.properties.input-contexts)
  (let* ((port (make-instance 'test-port))
         (clim3:*port* port)
         (clim3-ext:*input-context* '())
         (seen-prompt nil)
         (ptype (clim3:ptype type))
         (expected-default
           (clim3:present-to-string
            default (if (clim3:ptypep default ptype) ptype (clim3:ptype-of default)))))
    (clim3-ext:post-event
     port
     (list :call nil
           (lambda ()
             (setf seen-prompt
                   (clim3:input-context-prompt (first clim3-ext:*input-context*)))
             (clim3-ext:supply-default))))
    (multiple-value-bind (object label)
        (clim3:accept type :default default)
      (declare (ignore label))
      (holds (eql object default))
      (holds (stringp seen-prompt))
      (holds (search (format nil "[~A]" expected-default) seen-prompt)))))
