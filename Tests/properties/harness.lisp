(cl:in-package #:clim3-properties)

;;; Shrinking repairs. check-it leaves the cached value of mapped and custom
;;; generators stale after shrinking, so a generator nested in one of them
;;; never shrinks. Shrinking a boolean generator returns the generator object
;;; instead of a value, and shrinking a MAP over a constant signals.

(defmethod shrink :around ((generator generator) test)
  (declare (ignore test))
  (setf (check-it:cached-value generator) (call-next-method)))

(defmethod check-it:cached-value ((constant t))
  constant)

(defmethod shrink ((generator check-it::bool-generator) test)
  (let ((value (check-it:cached-value generator)))
    (if (and value (not (funcall test nil)))
        nil
        value)))

;;; Seeds

(defconstant +mask-64+ (1- (expt 2 64)))

(defun mix-64 (integer)
  (let* ((z (logand +mask-64+ (+ integer #x9E3779B97F4A7C15)))
         (z (logand +mask-64+ (* (logxor z (ash z -30)) #xBF58476D1CE4E5B9)))
         (z (logand +mask-64+ (* (logxor z (ash z -27)) #x94D049BB133111EB))))
    (logxor z (ash z -31))))

(defun fnv1a-64 (string)
  (reduce (lambda (hash octet)
            (logand +mask-64+ (* (logxor hash octet) #x100000001B3)))
          (utf-8 string)
          :initial-value #xCBF29CE484222325))

(defun trial-random-state (seed name trial)
  (clim3-runtime:seed-random-state
   (reduce (lambda (hash integer) (mix-64 (logxor hash integer)))
           (list (ldb (byte 64 0) seed)
                 (fnv1a-64 (string name))
                 trial)
           :initial-value 0)))

(defun environment-value (name)
  (let ((value (uiop:getenv name)))
    (if (equal value "") nil value)))

(defun default-seed ()
  (let ((value (environment-value "CLIM3_PROPERTY_SEED")))
    (if value
        (parse-integer value)
        (random (expt 2 62) (make-random-state t)))))

;;; Properties

(defstruct (property (:copier nil))
  (name (error "required") :read-only t)
  (suite nil :read-only t)
  (cost :light :read-only t)
  (max-size nil :read-only t)
  (known-failure nil :read-only t)
  (skip-reason (constantly nil) :read-only t)
  (parameters '() :read-only t)
  (make-generator (error "required") :read-only t)
  (body (error "required") :read-only t))

(defvar *properties* (make-hash-table :test 'equal))
(defvar *pinned-descriptors* (make-hash-table :test 'equal))

(defun find-property (designator)
  (or (gethash (string-upcase designator) *properties*)
      (error "There is no property named ~A." designator)))

(defun register-property (property)
  (setf (gethash (symbol-name (property-name property)) *properties*) property))

(defun suite-includes-p (suite other)
  (or (eq suite other)
      (uiop:string-prefix-p (format nil "~A." suite) (symbol-name other))))

(defun suite-properties (suite)
  (sort (loop for property being the hash-values of *properties*
              when (and (property-suite property)
                        (suite-includes-p suite (property-suite property)))
                collect property)
        #'string< :key #'property-name))

(defmacro defproperty (name (&rest bindings)
                       (&key (suite nil suite-supplied-p) (cost :light)
                             max-size known-failure skip-when)
                       &body body)
  (check-type name (and symbol (not null)))
  (check-type suite (or null keyword))
  (check-type cost (member :light :stateful :heavy :window))
  (check-type max-size (or null (integer 2)))
  (check-type known-failure (or null string))
  (unless suite-supplied-p
    (error "Property ~S needs a :SUITE; NIL keeps it out of every suite." name))
  (loop for binding in bindings
        do (check-type binding (cons symbol (cons t null))))
  (let ((parameters (mapcar #'first bindings)))
    `(progn
       (register-property
        (make-property
         :name ',name :suite ,suite :cost ,cost :max-size ,max-size
         :known-failure ,known-failure
         :skip-reason (lambda () ,skip-when)
         :parameters ',parameters
         :make-generator (lambda () (generator (tuple ,@(mapcar #'second bindings))))
         :body (lambda ,parameters ,@body)))
       ,@(when suite
           `((5am:def-test ,name (:suite ,suite)
               (run-property-test ',name))))
       ',name)))

;;; Budgets

(defstruct (budget (:copier nil))
  (name (error "required") :read-only t)
  (trials (error "required") :read-only t)
  (max-size (error "required") :read-only t)
  (time-cap (error "required") :read-only t))

(defparameter *budgets*
  (list (make-budget :name :quick :trials 100 :max-size 30 :time-cap 10)
        (make-budget :name :deep :trials 5000 :max-size 100 :time-cap 600)))

(defvar *current-budget* nil)

(defun find-budget (designator)
  (if (budget-p designator)
      designator
      (or (find designator *budgets* :key #'budget-name :test #'string-equal)
          (error "Unknown property budget ~S, expected quick or deep." designator))))

(defun default-budget ()
  (or *current-budget*
      (find-budget (or (environment-value "CLIM3_PROPERTY_BUDGET") :quick))))

(defun deep-budget-p ()
  (eq (budget-name (default-budget)) :deep))

(defconstant +min-size+ 2)

(defun property-trials (property budget)
  (ceiling (budget-trials budget)
           (ecase (property-cost property)
             (:light 1) (:stateful 2) (:heavy 4)
             ;; Opening a window takes elapsed time, which the time cap ignores.
             (:window (if (eq (budget-name budget) :deep) 25 5)))))

(defun trial-size (property budget trial)
  (let ((max-size (min (budget-max-size budget)
                       (or (property-max-size property) (budget-max-size budget))))
        (last-trial (max 1 (1- (property-trials property budget)))))
    (+ +min-size+ (floor (* (- max-size +min-size+) (min trial last-trial))
                         last-trial))))

(defun trial-list-size (cost size)
  (max 4 (1+ (cond ((not (eq cost :stateful)) (min size 20))
                   ((<= size 30) (ceiling (* size 40) 30))
                   (t (+ 40 (ceiling (* (- size 30) 260) 70)))))))

;;; What a property body may call

(defvar *violation*)
(defvar *classes*)

(define-condition property-violation (error)
  ((form :initarg :form :reader violation-form)
   (arguments :initarg :arguments :reader violation-arguments)
   (message :initarg :message :reader violation-message))
  (:report (lambda (condition stream)
             (format stream "~S does not hold~:{~%    ~S = ~S~}~@[~%    ~A~]"
                     (violation-form condition) (violation-arguments condition)
                     (violation-message condition)))))

(defun violate (form arguments message)
  (let ((condition (make-condition 'property-violation
                                   :form form :arguments arguments :message message)))
    (when (and (boundp '*violation*) (null *violation*))
      (setf *violation* condition))
    (error condition)))

(defun ordinary-call-p (form environment)
  (and (consp form)
       (symbolp (first form))
       (not (special-operator-p (first form)))
       (not (macro-function (first form) environment))))

(defmacro holds (form &optional control &rest arguments &environment environment)
  (let ((message (when control `(format nil ,control ,@arguments))))
    (if (ordinary-call-p form environment)
        (let ((variables (loop for nil in (rest form) collect (gensym "VALUE"))))
          `(let ,(mapcar #'list variables (rest form))
             (or (,(first form) ,@variables)
                 (violate ',form
                          (list ,@(loop for subform in (rest form)
                                        for variable in variables
                                        unless (constantp subform environment)
                                          collect `(list ',subform ,variable)))
                          ,message))))
        `(or ,form (violate ',form '() ,message)))))

(defun discard ()
  (throw 'discard :discarded))

(defun classify (key)
  (when (boundp '*classes*)
    (pushnew key *classes* :test #'equal))
  key)

;;; Running one trial

(defparameter *minimum-seconds* 2
  "No call of a body or generator is limited to less CPU time than this.")

(defparameter *wall-seconds* 300
  "Elapsed time after which a call that uses no CPU time counts as stuck.")

(define-condition time-limit-exceeded (trial-timeout)
  ((cpu :initarg :cpu :reader time-limit-exceeded-cpu)
   (wall :initarg :wall :reader time-limit-exceeded-wall))
  (:report (lambda (condition stream)
             (format stream "stopped after ~,2F s of CPU time and ~,2F s elapsed"
                     (time-limit-exceeded-cpu condition)
                     (time-limit-exceeded-wall condition)))))

(defun wall-now ()
  (/ (get-internal-real-time) internal-time-units-per-second))

(defun call-with-time-limit (seconds function)
  "Call FUNCTION and signal TIME-LIMIT-EXCEEDED once it has used SECONDS of CPU
time in this thread or *WALL-SECONDS* have elapsed."
  (let ((cpu-start (cpu-now))
        (wall-start (wall-now))
        (wall-limit *wall-seconds*)
        (active t)
        (timer nil))
    (labels ((schedule (cpu wall)
               (funcall timer (max 1/1000 (min (- seconds cpu) (- wall-limit wall)))))
             (check ()
               (when active
                 (let ((cpu (- (cpu-now) cpu-start))
                       (wall (- (wall-now) wall-start)))
                   (if (or (>= cpu seconds) (>= wall wall-limit))
                       (cerror "Continue" 'time-limit-exceeded :cpu cpu :wall wall)
                       (schedule cpu wall))))))
      (call-with-timer
       (lambda (schedule-timer)
         (setf timer schedule-timer)
         (unwind-protect
              (progn (schedule 0 0)
                     (funcall function))
           (setf active nil)))
       #'check))))

(defmacro with-time-limit ((seconds) &body body)
  `(call-with-time-limit ,seconds (lambda () ,@body)))

(defun condition-kind (condition)
  (if (typep condition 'property-violation)
      (list 'property-violation (violation-form condition))
      (list (type-of condition))))

(defun describe-condition (condition)
  (or (ignore-errors
       (let ((*package* (find-package '#:clim3-properties))
             (*print-pretty* nil)
             (*print-length* 50)
             (*print-level* 10))
         (format nil "~S: ~A" (type-of condition) condition)))
      (format nil "~S (cannot be printed)" (type-of condition))))

;;; The caller of a thread constructor may be left before it has a chance
;;; to arrange for the thread to end. Register it with the trial instead.
(defvar *trial-thread-stops*)

(defun make-trial-thread (function &key name)
  (let ((cancelled-p nil))
    (clim3-runtime:without-leaving
      (let ((thread (bt:make-thread (lambda () (unless cancelled-p (funcall function)))
                                    :name name)))
        (when (boundp '*trial-thread-stops*)
          (push (lambda ()
                  ;; A kill before the thread has started can be lost on CCL.
                  (setf cancelled-p t)
                  (when (bt:thread-alive-p thread)
                    ;; The thread may have ended since the check.
                    (handler-case (kill-thread thread) (error () nil))
                    thread))
                *trial-thread-stops*))
        thread))))

(defun check-trial-threads (property returned-p)
  (clim3-runtime:without-leaving
    (let ((threads (remove nil (mapcar #'funcall *trial-thread-stops*)))
          (end (+ (wall-now) 2)))
      (when threads
        (dolist (thread threads)
          (when (< (wall-now) end)
            (join-thread-quietly thread (max 0 (- end (wall-now))))))
        (let ((message (format nil "~S left a live thread: ~{~S~^, ~}.~@[ Still alive: ~S.~]"
                               (property-name property) threads
                               (remove-if-not #'bt:thread-alive-p threads))))
          ;; Never replace the condition or exit that interrupted the trial.
          (if returned-p
              (error "~A" message)
              (format *error-output* "~&~A~%" message)))))))

(defun call-body (property descriptors)
  "Call the body on a copy of DESCRIPTORS and return true if it discarded them.
A violation signals even if the body handled the condition from HOLDS."
  (let ((*violation* nil) (*trial-thread-stops* '()) (returned-p nil))
    (unwind-protect
         (multiple-value-prog1
             (or (catch 'discard
                   (apply (property-body property) (copy-tree descriptors))
                   nil)
                 (when *violation*
                   (error *violation*)))
           (setf returned-p t))
      (when *trial-thread-stops*
        (check-trial-threads property returned-p)))))

(defun run-body (property descriptors state seconds)
  "Return the trapped condition or NIL, whether the trial was discarded and the
keys it was classified under."
  (let ((*classes* '())
        (*random-state* (make-random-state state)))
    (multiple-value-bind (condition discarded)
        (clim3-test-guard:call-guarded
         (lambda ()
           (handler-case (with-time-limit ((max *minimum-seconds* seconds))
                           (values nil (call-body property descriptors)))
             (trapped-condition (condition) condition)))
         (lambda () (make-condition 'clim3-test-guard:test-left)))
      (values condition discarded *classes*))))

(defun generate-descriptors (property generator state size)
  (let ((*random-state* (make-random-state state))
        (*size* size)
        (*list-size* (trial-list-size (property-cost property) size)))
    (copy-tree (generate generator))))

;;; Failures

(defstruct (failure (:copier nil))
  property seed trial size
  (stage :body)
  kind condition
  (descriptors '())
  (shrunk '())
  note)

(defstruct (outcome (:copier nil))
  (status :passed) (trials 0) (discards 0) (classes '()) (failure nil))

(defparameter *shrink-evaluations* 2000)
(defparameter *shrink-seconds* 10)

(defun shrink-descriptors (property generator state kind)
  "Shrink the value cached in GENERATOR. Only a failure of the same KIND counts,
so shrinking cannot move from one defect to another. Return the descriptors and
true if a limit ended the search."
  (let ((deadline (+ (cpu-now) *shrink-seconds*))
        (evaluations 0)
        (cut-short nil))
    (flet ((passes-p (descriptors)
             (cond ((or (>= evaluations *shrink-evaluations*) (>= (cpu-now) deadline))
                    (setf cut-short t))
                   (t
                    (incf evaluations)
                    (let ((condition (run-body property descriptors state
                                               (- deadline (cpu-now)))))
                      (not (and condition
                                (equal kind (condition-kind condition)))))))))
      (loop for previous = (copy-tree (check-it:cached-value generator)) then shrunk
            for shrunk = (copy-tree (shrink generator #'passes-p))
            until (or cut-short (equal previous shrunk))
            finally (return (values shrunk cut-short))))))

(defun shrink-failure (failure generator state)
  (let ((property (failure-property failure))
        (kind (failure-kind failure)))
    (multiple-value-bind (shrunk cut-short)
        (shrink-descriptors property generator state kind)
      (let ((condition (run-body property shrunk state *shrink-seconds*)))
        (cond ((and condition (equal kind (condition-kind condition)))
               (setf (failure-shrunk failure) shrunk
                     (failure-condition failure) (describe-condition condition))
               (when cut-short
                 (setf (failure-note failure) "shrinking stopped at its limit")))
              (t
               (setf (failure-note failure)
                     "the failure did not repeat on the same descriptors")))))))

(defun run-trial (property generator seed trial size seconds)
  "Return :PASSED, :DISCARDED or :FAILED, the failure if any and the keys the
trial was classified under."
  (let* ((state (trial-random-state seed (property-name property) trial))
         (start (cpu-now))
         (failure (make-failure :property property :seed seed :trial trial :size size))
         (descriptors
           (handler-case (with-time-limit ((max *minimum-seconds* seconds))
                           (generate-descriptors property generator state size))
             (trapped-condition (condition)
               (setf (failure-stage failure) :generation
                     (failure-kind failure) (condition-kind condition)
                     (failure-condition failure) (describe-condition condition)
                     (failure-note failure) "the generator failed")
               (return-from run-trial (values :failed failure '()))))))
    (multiple-value-bind (condition discarded classes)
        (run-body property descriptors state (- seconds (- (cpu-now) start)))
      (cond ((null condition)
             (if discarded
                 (values :discarded nil '())
                 (values :passed nil classes)))
            (t
             (setf (failure-kind failure) (condition-kind condition)
                   (failure-condition failure) (describe-condition condition)
                   (failure-descriptors failure) descriptors
                   (failure-shrunk failure) descriptors)
             (if (timeout-p condition)
                 (setf (failure-note failure) "timeouts are not shrunk")
                 (handler-case (shrink-failure failure generator state)
                   (trapped-condition (condition)
                     (setf (failure-note failure)
                           (format nil "shrinking failed with ~A"
                                   (describe-condition condition))))))
             (values :failed failure classes))))))

(defparameter *memory-between-properties* (expt 2 30))

;;; The windows of the tests can reach a generation that is seldom collected, though
;;; nothing needs them any more, and hundreds of them are there at the same time.  An
;;; application has few windows.  What is really kept survives this collection, too, so
;;; the last number tells about it.
(defun collect-old-windows ()
  (let ((before (heap-usage)))
    (when (> before *memory-between-properties*)
      (trivial-garbage:gc :full t)
      (format t "~&PROPERTY-COLLECTION ~D MB, then ~D MB~%"
              (ash before -20) (ash (heap-usage) -20)))))

;;; When a weak table is old and has room for more than about 1600 keys, SBCL collects
;;; none of them until it collects the generation of the table. The tests make thousands
;;; of ports.
(defun forget-old-ports ()
  (setf clim3-framebuffer::*ports*
        (clim3-runtime:make-shared-table #'eq :weakness :key)))

(defun check-property (name &key (seed (default-seed)) (budget (default-budget)))
  "Run the trials of a property up to the first failure and return an OUTCOME."
  (forget-old-ports)
  (collect-old-windows)
  (let* ((property (find-property name))
         (budget (find-budget budget))
         (generator (funcall (property-make-generator property)))
         (wanted (property-trials property budget))
         (deadline (+ (cpu-now) (budget-time-cap budget)))
         (classes (make-hash-table :test 'equal))
         (outcome (make-outcome)))
    (flet ((fail (failure)
             (setf (outcome-status outcome) :failed
                   (outcome-failure outcome) failure)))
      (loop for trial from 0
            for size = (trial-size property budget trial)
            while (and (eq (outcome-status outcome) :passed)
                       (< (outcome-trials outcome) wanted))
            do (multiple-value-bind (status failure keys)
                   (run-trial property generator seed trial size (- deadline (cpu-now)))
                 (dolist (key keys)
                   (incf (gethash key classes 0)))
                 (ecase status
                   (:passed (incf (outcome-trials outcome)))
                   (:failed (fail failure))
                   (:discarded
                    (when (> (incf (outcome-discards outcome))
                             (* 5 (max 10 (outcome-trials outcome))))
                      (fail (make-failure
                             :property property :seed seed :trial trial :size size
                             :stage :discard :kind '(:generator-too-narrow)
                             :condition (format nil "generator too narrow: ~D discarded, ~D accepted"
                                                (outcome-discards outcome)
                                                (outcome-trials outcome))))))))))
    (setf (outcome-classes outcome)
          (sort (alexandria:hash-table-alist classes) #'> :key #'cdr))
    outcome))

;;; Reporting

(defmacro with-descriptor-syntax (&body body)
  `(let ((*package* (find-package '#:clim3-properties))
         (*print-readably* nil) (*print-pretty* nil) (*print-circle* nil)
         (*print-length* nil) (*print-level* nil) (*print-escape* t)
         (*print-base* 10) (*print-radix* nil) (*print-case* :downcase)
         (*read-default-float-format* 'single-float))
     ,@body))

(defun failure-line (failure)
  (format nil "PROPERTY-FAILED ~(~A~) seed=~D trial=~D size=~D"
          (property-name (failure-property failure))
          (failure-seed failure) (failure-trial failure) (failure-size failure)))

(defun report-failure (failure)
  (let* ((property (failure-property failure))
         (name (property-name property)))
    (with-descriptor-syntax
      (format t "~&~A~%" (failure-line failure))
      (when (eq (failure-stage failure) :body)
        (format t "  generated: ~{~S~^ ~}~%  shrunk:    ~{~S~^ ~}~%"
                (failure-descriptors failure) (failure-shrunk failure)))
      (format t "  condition: ~A~%~@[  note:      ~A~%~]"
              (failure-condition failure) (failure-note failure))
      (format t "  replay:    (clim3-properties:replay '~(~A::~A~) :seed ~D :trial ~D :size ~D)~%"
              (package-name (symbol-package name)) name
              (failure-seed failure) (failure-trial failure) (failure-size failure))
      (when (and (eq (failure-stage failure) :body) (property-suite property))
        (format t "  pin:       (define-regression ~(~A.pin-1 ~:*~A~)~{ ~S~})~%"
                name (failure-shrunk failure))))
    (finish-output)))

(defun report-classes (property outcome)
  (when (outcome-classes outcome)
    (with-descriptor-syntax
      (format t "~&PROPERTY-CLASSES ~(~A~) trials=~D discards=~D~:{ ~S=~D~}~%"
              (property-name property)
              (outcome-trials outcome) (outcome-discards outcome)
              (loop for (key . count) in (outcome-classes outcome)
                    collect (list key count))))))

(defun report-known-failure (property evidence)
  (format t "~&PROPERTY-KNOWN-FAILURE ~(~A~) (~A): ~A~%"
          (property-name property) evidence (property-known-failure property))
  (5am:pass))

(defun fail-unexpected-success (property)
  (5am:fail "Unexpected success: ~(~A~) is marked as a known failure (~A)."
            (property-name property) (property-known-failure property)))

;;; Pinned counterexamples

(defvar *loaded-properties-only* nil)

(defmacro define-regression (name property &rest descriptors)
  (check-type name (and symbol (not null)))
  (check-type property (and symbol (not null)))
  (when (and *loaded-properties-only* (not (gethash (symbol-name property) *properties*)))
    (return-from define-regression nil))
  `(let ((5am::*suite* (register-regression ',property ',descriptors)))
     (5am:def-test ,name ()
       (run-regression ',name ',property ',descriptors))))

(defun register-regression (name descriptors)
  "Pin DESCRIPTORS and return the FiveAM suite of the property."
  (let ((property (find-property name)))
    (unless (property-suite property)
      (error "Property ~S belongs to no suite." name))
    (unless (= (length descriptors) (length (property-parameters property)))
      (error "Property ~S takes ~D descriptor~:P, not ~D."
             name (length (property-parameters property)) (length descriptors)))
    (pushnew descriptors (gethash (symbol-name name) *pinned-descriptors*)
             :test #'equal)
    (5am:get-test (property-suite property))))

(defun pinned-descriptors (property)
  (gethash (symbol-name (property-name property)) *pinned-descriptors*))

(defun run-pinned (property descriptors)
  (values (run-body property descriptors (clim3-runtime:seed-random-state 0)
                    (budget-time-cap (find-budget :quick)))))

(defun pinned-failure-p (property)
  (some (lambda (descriptors) (run-pinned property descriptors))
        (pinned-descriptors property)))

(defun run-regression (name property-name descriptors)
  (let* ((property (find-property property-name))
         (skip-reason (funcall (property-skip-reason property)))
         (known (property-known-failure property))
         (condition (unless skip-reason (run-pinned property descriptors))))
    (cond (skip-reason (5am:skip skip-reason))
          ((and condition known) (report-known-failure property name))
          (known (fail-unexpected-success property))
          (condition
           (5am:fail "~A" (with-descriptor-syntax
                            (format nil "~S fails on~{ ~S~}~%~A" property-name
                                    descriptors (describe-condition condition)))))
          (t (5am:pass)))))

;;; Entry points

(defvar *run-seed* nil)
(defvar *image-use* nil)

(defun claim-image (use)
  (when (and *image-use* (not (eq *image-use* use)))
    (error "This image already ran properties as a ~(~A~) run. Use a new one."
           *image-use*))
  (setf *image-use* use))

(defun run-property-test (name)
  (let* ((property (find-property name))
         (known (property-known-failure property))
         (skip-reason (funcall (property-skip-reason property))))
    (cond
      (skip-reason
       (format t "~&PROPERTY-SKIPPED ~(~A~): ~A~%" name skip-reason)
       (5am:skip "~A" skip-reason))
      ((and known (pinned-failure-p property))
       (report-known-failure property "pinned"))
      (t
       (let* ((outcome (check-property name :seed (or *run-seed* (default-seed))))
              (failure (outcome-failure outcome)))
         (when (deep-budget-p)
           (report-classes property outcome))
         (when failure
           (report-failure failure))
         (cond ((and failure known)
                (report-known-failure property (failure-line failure)))
               (known (fail-unexpected-success property))
               (failure
                (5am:fail "~A~%~A" (failure-line failure) (failure-condition failure)))
               (t (5am:pass))))))))

(defun find-suite (designator)
  "Accept a suite name or, for the suites of this system, a module name."
  (let ((name (string-upcase designator)))
    (or (find-if #'5am:get-test
                 (list (alexandria:make-keyword name)
                       (alexandria:make-keyword
                        (format nil "CLIM3.PROPERTIES.~A" name))))
        (error "There is no property suite named ~A." designator))))

(defun print-run-line (seed budget)
  (format t "~&PROPERTY-RUN seed=~D budget=~(~A~) ~(~A~)=~A~%"
          seed (budget-name budget) (lisp-implementation-type) (lisp-implementation-version))
  (finish-output))

(defun run-properties (&key (suite :clim3.properties) budget seed)
  "Run a suite and return true if nothing failed and every test has run."
  (claim-image :normal)
  (let ((*current-budget* (if budget (find-budget budget) (default-budget)))
        (*run-seed* (or seed (default-seed))))
    (print-run-line *run-seed* *current-budget*)
    (multiple-value-bind (results complete-p) (clim3-test-guard:run-tests (find-suite suite))
      (and (5am:explain! results) complete-p))))

(defun replay (name &key seed trial size)
  "Regenerate one trial, print and shrink it as the original run did, then call
the body on the shrunk descriptors with no handlers. Return :PASSED or
:DISCARDED if the trial does not fail."
  (check-type seed integer)
  (check-type trial (integer 0))
  (check-type size (integer 0))
  (let* ((property (find-property name))
         (generator (funcall (property-make-generator property)))
         (state (trial-random-state seed (property-name property) trial)))
    (multiple-value-bind (status failure)
        (run-trial property generator seed trial size *shrink-seconds*)
      (cond ((null failure)
             (format t "~&PROPERTY-REPLAY ~(~A ~A~)~%" (property-name property) status)
             status)
            (t
             (report-failure failure)
             (with-time-limit ((max *minimum-seconds* *shrink-seconds*))
               (if (eq (failure-stage failure) :generation)
                   (generate-descriptors property generator state size)
                   (let ((*random-state* (make-random-state state)))
                     (call-body property (failure-shrunk failure)))))
             (error "The failure did not repeat."))))))

(defun replay-from-string (string)
  (let ((parts (uiop:split-string string :separator ":")))
    (unless (= (length parts) 4)
      (error "Expected NAME:SEED:TRIAL:SIZE, not ~S." string))
    (destructuring-bind (name &rest numbers) parts
      (destructuring-bind (seed trial size) (mapcar #'parse-integer numbers)
        (replay name :seed seed :trial trial :size size)))))

(defun print-check-counts ()
  "Say how often the checking mode could compare a window, and return true unless a fault
could hide because it could not."
  (let* ((counts clim3-framebuffer::*check-counts*)
         (compared (getf counts :compared 0))
         (checked (- (loop for (nil count) on counts by #'cddr sum count)
                     (getf counts :marks-not-believed 0)))
         (enough-p (>= (* 10 compared) (* 9 checked))))
    (when clim3-ext:*check-noted-changes-p*
      (format t "~&PROPERTY-CHECKS~@{ ~(~A~)=~D~}~%"
              :compared compared
              :marks-left (getf counts :marks-left 0)
              :other-answers (getf counts :other-answers 0)
              :marks-not-believed (getf counts :marks-not-believed 0)))
    enough-p))

(declaim (ftype function call-with-planted-defect check-planted-defects))

(defun main (&optional (suite (or (environment-value "CLIM3_PROPERTY_SUITE") :clim3.properties)))
  "Do what the CLIM3_PROPERTY_ environment variables ask for and return true on
success. A failing replay signals the original condition."
  (let ((replay (environment-value "CLIM3_PROPERTY_REPLAY"))
        (defect (environment-value "CLIM3_PROPERTY_DEFECT")))
    (flet ((replay-passes-p ()
             (eq (replay-from-string replay) :passed)))
      (cond ((and replay defect)
             (call-with-planted-defect defect #'replay-passes-p))
            (replay (replay-passes-p))
            ((equal (environment-value "CLIM3_PROPERTY_PLANTED") "1")
             (check-planted-defects suite))
            (t
             (let ((passed-p (run-properties :suite suite))
                   (enough-p (print-check-counts)))
               (and passed-p
                    (or enough-p (not (string-equal suite "marks"))))))))))
