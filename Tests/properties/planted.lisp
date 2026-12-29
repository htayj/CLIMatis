(cl:in-package #:clim3-properties)

(defstruct (planted-defect (:copier nil))
  (name (error "required") :read-only t)
  (suite (error "required") :read-only t)
  (function nil :read-only t)
  (method nil :read-only t)
  (make-replacement (error "required") :read-only t))

(defvar *planted-defects* (make-hash-table :test 'equal))

(defun find-planted-defect (designator)
  (or (gethash (string-upcase designator) *planted-defects*)
      (error "There is no planted defect named ~A." designator)))

(defun register-planted-defect (defect)
  (setf (gethash (symbol-name (planted-defect-name defect)) *planted-defects*) defect))

(defmacro define-planted-defect (name (&key suite function method) replacement)
  "Register a mutant of a function, named as for FDEFINITION, or of a method,
given as (generic-function qualifier* (specializer*)). REPLACEMENT evaluates to
the new function and may call the original with CALL-ORIGINAL."
  (check-type name (and symbol (not null)))
  (check-type suite keyword)
  (unless (alexandria:xor function method)
    (error "Planted defect ~S needs either :FUNCTION or :METHOD." name))
  (alexandria:with-gensyms (original arguments)
    `(progn
       (register-planted-defect
        (make-planted-defect
         :name ',name :suite ,suite :function ',function :method ',method
         :make-replacement
         (lambda (,original)
           (flet ((call-original (&rest ,arguments) (apply ,original ,arguments)))
             (declare (ignorable #'call-original))
             ,replacement))))
       ',name)))

(defun find-designated-method (designator)
  (destructuring-bind (name &rest qualifiers-and-specializers) designator
    (find-method (fdefinition name)
                 (butlast qualifiers-and-specializers)
                 (loop for specializer in (alexandria:lastcar qualifiers-and-specializers)
                       collect (if (typep specializer '(cons (eql eql)))
                                   (sb-mop:intern-eql-specializer
                                    ;; mallet:suppress no-eval -- like DEFMETHOD does
                                    (eval (second specializer)))
                                   (find-class specializer))))))

(defun make-mutant-method (method make-replacement)
  (let ((original (sb-mop:method-function method)))
    (make-instance 'standard-method
                   :qualifiers (method-qualifiers method)
                   :specializers (sb-mop:method-specializers method)
                   :lambda-list (sb-mop:method-lambda-list method)
                   :function (lambda (arguments next-methods)
                               (apply (funcall make-replacement
                                               (lambda (&rest arguments)
                                                 (funcall original arguments next-methods)))
                                      arguments)))))

(defun accepted-arguments (lambda-list)
  "The least and the largest number of positional arguments, what can follow them, which is NIL,
:ANYTHING, or :KEYWORDS, the keywords, and true if other keywords are accepted as well."
  (let ((least 0) (largest 0) (rest nil) (keywords '()) (others-p nil) (section '&required))
    (dolist (parameter lambda-list)
      (case parameter
        ((&optional &aux) (setf section parameter))
        ((&rest &body sb-int:&more) (setf section parameter rest :anything))
        (&key (setf section parameter rest :keywords))
        (&allow-other-keys (setf others-p t))
        (t
         (ecase section
           (&required (incf least) (incf largest))
           (&optional (incf largest))
           (&key (let ((name (if (consp parameter) (first parameter) parameter)))
                   (push (if (consp name) (first name) (alexandria:make-keyword name))
                         keywords)))
           ((&rest &body sb-int:&more &aux))))))
    ;; Every function with keywords accepts this one.
    (values least largest rest (remove :allow-other-keys keywords) others-p)))

(defun accepts-the-same-p (lambda-list other)
  "Return true if a function with LAMBDA-LIST accepts every call of one with OTHER, and does
not take a keyword of it for a positional argument."
  (multiple-value-bind (least largest rest keywords others-p) (accepted-arguments lambda-list)
    (multiple-value-bind (other-least other-largest other-rest other-keywords other-others-p)
        (accepted-arguments other)
      (and (<= least other-least)
           (ecase rest
             (:anything t)
             (:keywords (if (null other-rest)
                            (<= other-largest largest)
                            (and (eq other-rest :keywords)
                                 (= largest other-largest)
                                 (or others-p
                                     (and (not other-others-p)
                                          (subsetp other-keywords keywords))))))
             ((nil) (and (null other-rest) (<= other-largest largest))))))))

(defun stale-reason (defect)
  "What is wrong if the replacement of DEFECT cannot be called like the function or method that
it replaces, or NIL. A test would then only notice the wrong call."
  (let* ((name (planted-defect-function defect))
         (method (unless name (find-designated-method (planted-defect-method defect))))
         (original (if name
                       (sb-introspect:function-lambda-list (fdefinition name))
                       (sb-mop:method-lambda-list method)))
         (replacement (sb-introspect:function-lambda-list
                       (funcall (planted-defect-make-replacement defect)
                                (if name (fdefinition name) (constantly nil))))))
    (unless (accepts-the-same-p replacement original)
      (format nil "it takes ~:A, but ~S takes ~:A"
              replacement (or name (planted-defect-method defect)) original))))

(defun install-planted-defect (defect)
  "Install the mutant and return a function that restores the original."
  (let ((make-replacement (planted-defect-make-replacement defect))
        (name (planted-defect-function defect)))
    (sb-ext:without-package-locks
      (if name
          (let ((original (fdefinition name)))
            (setf (fdefinition name) (funcall make-replacement original))
            (lambda ()
              (sb-ext:without-package-locks
                (setf (fdefinition name) original))))
          (let* ((original (find-designated-method (planted-defect-method defect)))
                 (generic-function (sb-mop:method-generic-function original)))
            (add-method generic-function (make-mutant-method original make-replacement))
            (lambda ()
              (sb-ext:without-package-locks
                (add-method generic-function original))))))))

(defun call-with-planted-defect (name function)
  ;; What the code has found out about classes with the defect is wrong without it.
  (let ((restore (install-planted-defect (find-planted-defect name))))
    (clim3-zone::forget-everything-about-classes)
    (unwind-protect (funcall function)
      (funcall restore)
      (clim3-zone::forget-everything-about-classes))))

(defmacro with-planted-defect ((name) &body body)
  `(call-with-planted-defect ',name (lambda () ,@body)))

(defun suite-planted-defects (suite)
  (sort (loop for defect being the hash-values of *planted-defects*
              when (suite-includes-p suite (planted-defect-suite defect))
                collect defect)
        #'string< :key #'planted-defect-name))

(defun failing-property (properties seed)
  (loop for property in properties
        for failure = (outcome-failure (check-property (property-name property)
                                                       :seed seed :budget :quick))
        when failure
          return failure))

(defun unsound-reason (property)
  "Why PROPERTY is not tried, or NIL."
  (cond ((funcall (property-skip-reason property)))
        ((property-known-failure property)
         (format nil "is a known failure: ~A" (property-known-failure property)))))

(defun sound-properties (properties seed)
  "Those of PROPERTIES that pass on the unmodified code. The second value is true if one
fails that is not known to fail. It is reported like in a normal run."
  (let ((sound '()) (failed-p nil))
    (dolist (property properties (values (nreverse sound) failed-p))
      (let* ((reason (unsound-reason property))
             (failure (if reason nil (failing-property (list property) seed))))
        (when failure
          (setf failed-p t
                reason "fails without a planted defect"))
        (if reason
            (format t "~&PLANTED-SKIPPED ~(~A~): ~A~%" (property-name property) reason)
            (push property sound))
        (when failure
          (report-failure failure))))))

(defun sound-pins (suite)
  "The pinned cases of SUITE that pass on the unmodified code, whatever the seed,
as lists of a property and its descriptors."
  (loop for property in (suite-properties suite)
        unless (or (property-known-failure property)
                   (funcall (property-skip-reason property)))
          append (loop for descriptors in (pinned-descriptors property)
                       for condition = (run-pinned property descriptors)
                       if (null condition)
                         collect (cons property descriptors)
                       else
                         do (format t "~&PLANTED-PIN-DROPPED ~(~A~)~{ ~S~}: ~A~%"
                                    (property-name property) descriptors
                                    (describe-condition condition)))))

(defun catching-pin (pins)
  "The first of PINS that fails and its condition. A timeout does not count,
because it depends on the machine."
  (loop for pin in pins
        for condition = (run-pinned (first pin) (rest pin))
        when (and condition (not (typep condition 'sb-ext:timeout)))
          return (values pin condition)))

(defun planted-part ()
  "The number of a part and that of all parts, from a value such as 2/4 in the environment.
Nothing in the environment is all in one part."
  (let ((value (environment-value "CLIM3_PROPERTY_PLANTED_PART")))
    (if (null value)
        (values 1 1)
        (destructuring-bind (part count)
            (mapcar #'parse-integer (uiop:split-string value :separator "/"))
          (unless (<= 1 part count)
            (error "Expected a part such as 2/4, not ~A." value))
          (values part count)))))

(defun defects-of-part (defects part count)
  "Every defect is in one of the parts. Neighbors are in different ones, because their names
are similar and so is the time that they take."
  (loop for defect in defects
        for index from 0
        when (= (mod index count) (1- part))
          collect defect))

(defun planted-seconds-since (start)
  (/ (- (get-internal-real-time) start) (float internal-time-units-per-second 1.0)))

(defun failing-property-after-pin (pin properties seed)
  "Like FAILING-PROPERTY, but try the property of PIN first, because it probably fails.
Nobody reads the shrunk descriptors when a pinned case has already caught the defect."
  (if (null pin)
      (failing-property properties seed)
      (let ((*shrink-evaluations* 0) (likely (first pin)))
        (failing-property (if (member likely properties)
                              (cons likely (remove likely properties))
                              properties)
                          seed))))

(defun check-planted-defect (defect pins properties seed)
  "Return true if a pinned case catches DEFECT. The random trials of SEED run as
well and are reported, but whether they catch it depends on the seed. A stale defect is not
tried."
  (alexandria:when-let ((reason (stale-reason defect)))
    (format t "~&PLANTED-STALE ~(~A~): ~(~A~)~%" (planted-defect-name defect) reason)
    (finish-output)
    (return-from check-planted-defect (values nil nil)))
  (let ((name (planted-defect-name defect)) (start (get-internal-real-time)) (pin-seconds 0))
    (multiple-value-bind (pin condition failure)
        (call-with-planted-defect
         name
         (lambda ()
           (multiple-value-bind (pin condition) (catching-pin pins)
             (setf pin-seconds (planted-seconds-since start))
             (values pin condition
                     (failing-property-after-pin pin properties seed)))))
      (when pin
        (with-descriptor-syntax
          (format t "~&PLANTED-CAUGHT ~(~A~) by ~(~A~)~{ ~S~}~%  condition: ~A~%"
                  name (property-name (first pin)) (rest pin)
                  (describe-condition condition))))
      (cond ((null failure)
             (format t "~&PLANTED-MISSED ~(~A~) by the random trials of seed ~D~%"
                     name seed))
            (pin
             (format t "  random:    ~A~%" (failure-line failure)))
            (t
             (format t "~&PLANTED-UNPINNED ~(~A~): only random trials catch it~%" name)
             (report-failure failure)))
      (unless (or pin failure)
        (format t "~&PLANTED-SURVIVED ~(~A~)~%" name))
      (format t "~&PLANTED-SECONDS ~(~A~) pins=~,1F trials=~,1F~%"
              name pin-seconds (- (planted-seconds-since start) pin-seconds))
      (finish-output)
      (values (and pin t) (and failure t)))))

(defun check-planted-defects (suite &key (seed (default-seed)))
  "Install each defect of SUITE in turn and run the pinned cases of the defect's
own suite, then its random trials, quick budget. Return true if a pinned case
caught every defect, and no property fails without one. If the environment asks for a
part, only do the defects of that part. Needs CLIM3_PROPERTY_PLANTED=1 and an image
without a normal run."
  (unless (equal (environment-value "CLIM3_PROPERTY_PLANTED") "1")
    (error "CHECK-PLANTED-DEFECTS runs only with CLIM3_PROPERTY_PLANTED=1."))
  (claim-image :planted)
  (end-threads-that-enter-the-debugger)
  (print-run-line seed (find-budget :quick))
  (let* ((start (get-internal-real-time))
         (suite (find-suite suite))
         (defects (multiple-value-call #'defects-of-part
                    (suite-planted-defects suite) (planted-part)))
         (suites (remove-duplicates (mapcar #'planted-defect-suite defects)))
         (pins (loop for name in suites collect (cons name (sound-pins name))))
         (failed-p nil)
         (sound (loop for name in suites
                      collect (multiple-value-bind (properties property-failed-p)
                                  (sound-properties (suite-properties name) seed)
                                (when property-failed-p
                                  (setf failed-p t))
                                (cons name properties))))
         (pinned 0)
         (by-trials 0))
    (format t "~&PLANTED-SECONDS before-the-defects ~,1F~%" (planted-seconds-since start))
    (dolist (defect defects)
      (multiple-value-bind (pinned-p random-p)
          (let ((suite (planted-defect-suite defect)))
            (check-planted-defect defect (cdr (assoc suite pins))
                                  (cdr (assoc suite sound)) seed))
        (when pinned-p (incf pinned))
        (when random-p (incf by-trials))))
    (format t "~&PLANTED-SUMMARY defects=~D pinned=~D random=~D~%"
            (length defects) pinned by-trials)
    (finish-output)
    (and defects (not failed-p) (= pinned (length defects)))))
