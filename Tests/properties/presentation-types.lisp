(cl:in-package #:clim3-properties)

;;; Presentation types against TYPEP and against a naive evaluator.

;;; The garbage collector can change the address of a creature between two times
;;; that it is printed.
(defvar *creature-count* 0)

(defclass creature ()
  ((number :initform (incf *creature-count*) :reader creature-number)))

(defmethod print-object ((creature creature) stream)
  (print-unreadable-object (creature stream :type t)
    (prin1 (creature-number creature) stream)))

(defclass animal (creature) ())
(defclass dog (animal) ())

(clim3:define-presentation-type salary (clim3:real-type) ())
(clim3:define-presentation-type monthly-salary (salary) ())
(clim3:define-presentation-type mood (clim3:symbol-type) ())

(defparameter *animals*
  (list (make-instance 'creature) (make-instance 'animal) (make-instance 'dog)))

(defparameter *probe-objects*
  (append *animals*
          (list 0 7 -3 1/2 2.5 3d0 (expt 2 80) "" "a b" 'red nil t :red #\a
                #p"/tmp/x" '(1 2) #(1 2) '(1 . 2) '(:red :blue) '(7 red))))

(defparameter *lisp-types*
  '(creature animal dog real rational integer float character string symbol keyword
    null boolean t nil pathname number list vector array))

(define-generator gen-probe-object () (lambda (index) (typep index '(integer 0)))
  (gen-integer-in 0 (1- (length *probe-objects*))))

(defun probe-object (index)
  (nth index *probe-objects*))

(defproperty presentation-types.classes-are-types
    ((index (gen-probe-object))
     (name (apply #'gen-member *lisp-types*)))
    (:suite :clim3.properties.presentation-types)
  (let ((object (probe-object index))
        (type (clim3:ptype name)))
    (classify (if (typep object name) :member :other))
    (holds (eq (typep object name) (and (clim3:ptypep object type) t)))
    (holds (eq (typep object name) (and (clim3:ptypep object name) t)))
    (holds (eq type (clim3:ptype type)))
    (holds (eq type (clim3:ptype name)))
    (when (find-class name nil)
      (holds (eq type (clim3:ptype (find-class name)))))
    ;; An object that is presented without a type can be used as whatever it is.
    (holds (eq (typep object name)
               (and (clim3-ext:type-matches-p type object (clim3:ptype-of object)) t)))))

;;; Which labels are admitted. Each type is a set of labels in the reference.

(defparameter *label-names*
  '(creature animal dog real rational integer float number symbol keyword
    boolean null list string t salary monthly-salary mood
    clim3:command clim3:blank-area))

(defun reference-admits-p (type label)
  (flet ((lisp-class-of (name)
           (case name
             ((salary monthly-salary) 'real)
             ((mood keyword boolean) 'symbol)
             ((clim3:command clim3:blank-area) t)
             (t name))))
    (cond ((member type '(salary monthly-salary mood clim3:command clim3:blank-area))
           (subtypep (class-name (class-of (clim3:ptype label))) type))
          ((member label '(clim3:command clim3:blank-area)) nil)
          (t (values (subtypep (lisp-class-of label) (lisp-class-of type)))))))

(defun reference-reserved-p (type label)
  "The names of the reserved types are not those of their classes."
  (and (member type '(clim3:command clim3:blank-area)) (eq type label)))

(defproperty presentation-types.admission-matches-reference
    ((types (tuple (apply #'gen-member *label-names*)
                   (apply #'gen-member *label-names*)
                   (apply #'gen-member *label-names*))))
    (:suite :clim3.properties.presentation-types)
  (destructuring-bind (a b c) types
    (flet ((admits-p (type label)
             (and (clim3:ptype-admits-p type label) t)))
      (holds (admits-p a a))
      (holds (eq (admits-p a b)
                 (if (or (reference-reserved-p a b) (reference-admits-p a b)) t nil)))
      (when (and (admits-p a b) (admits-p b c))
        (classify :chain)
        (holds (admits-p a c))))))

;;; Types that are made of others. A designator is given as such to PTYPE.

(defun type-designator-p (designator)
  (or (symbolp designator)
      (and (consp designator) (symbolp (first designator)))))

(define-generator gen-simple-type () #'type-designator-p
  (frequency
   (3 (gen-member 'integer 'real 'float 'string 'symbol 'boolean 'character 'null 'keyword))
   (2 (tuple (gen-member 'integer 'real) :low (gen-integer-in -9 3)
             :high (gen-integer-in 3 20)))
   (2 (tuple 'member :choices (list (gen-member :red :green 'red "a b" 7)
                                    :min-length 1 :max-length 4)))))

(define-generator gen-type (&optional (depth 2)) #'type-designator-p
  (if (zerop depth)
      (gen-simple-type)
      (flet ((part () (generator (chain () (gen-type (1- depth))))))
        (generator
         (frequency
          (3 (gen-simple-type))
          (1 (tuple 'clim3:subset :choices (list (gen-member :red :green 'red "a b" 7)
                                           :min-length 1 :max-length 4)))
          (1 (tuple 'sequence :element (part)))
          (2 (tuple 'or :types (list (part) :min-length 1 :max-length 3)))
          (1 (tuple 'and :types (list (part) :min-length 1 :max-length 2))))))))

(defun reference-member-p (object designator)
  (destructuring-bind (name &key low high choices element types)
      (if (consp designator) designator (list designator))
    (flet ((list-p () (ignore-errors (and (listp object) (list-length object) t))))
      (case name
        ((integer real) (and (typep object name)
                             (or (null low) (<= low object))
                             (or (null high) (>= high object))))
        (member (find object choices))
        (clim3:subset (and (list-p) (null (set-difference object choices))))
        (sequence (and (or (list-p) (vectorp object))
                       (notany (lambda (part) (not (reference-member-p part element)))
                               object)))
        (or (loop for type in types thereis (reference-member-p object type)))
        (and (loop for type in types always (reference-member-p object type)))
        (t (typep object name))))))

(defproperty presentation-types.membership-matches-reference
    ((type (gen-type))
     (index (gen-probe-object)))
    (:suite :clim3.properties.presentation-types)
  (let ((expected (and (reference-member-p (probe-object index) type) t)))
    (classify (list (if (consp type) (first type) :name) expected))
    (holds (eq (and (clim3:ptypep (probe-object index) (clim3:ptype type)) t)
               expected))
    (holds (plusp (length (clim3-presentation:type-description type))))))

;;; An object with the label of one alternative is not checked against another.
(5am:test (presentation-types.alternatives-are-separate
           :suite :clim3.properties.presentation-types)
  (let ((type (clim3:ptype 'or :types '(salary (integer :low 0 :high 9)))))
    (5am:is (clim3-ext:type-matches-p type 5 (clim3:ptype 'integer)))
    (5am:is (clim3-ext:type-matches-p type 50 (clim3:ptype 'salary)))
    (5am:is (not (clim3-ext:type-matches-p type 50 (clim3:ptype 'integer)))))
  (5am:is (not (clim3-ext:type-matches-p (clim3:ptype 'salary) 5 (clim3:ptype-of 5))))
  (5am:signals error (clim3:ptype 'no-such-type)))

(defparameter *probe-strings*
  '("" "a" "a b" "say \"x\"" "back\\slash" "42" "1.5" "," "(x)" "|" "red" "yes" "none"
    "#\\a" ":red" "é"))

(defparameter *probe-symbols*
  '(red nil t :red |a b| |Mixed| |12| |a,b| || |a:b| clim3:ptype cl:car |x\|y| |"|))

(defun object-of-type (designator seed)
  "Return a member of the type, and true if there is one."
  (destructuring-bind (name &key (low -20) (high 20) choices element types)
      (if (consp designator) designator (list designator))
    (flet ((pick (sequence)
             (values (elt sequence (mod seed (length sequence))) t)))
      (ecase name
        (integer (values (+ low (mod seed (1+ (- high low)))) t))
        (real (let ((integer (+ low (mod seed (1+ (- high low))))))
                (values (case (if (< integer high) (mod seed 4) 0)
                          (0 integer)
                          (1 (+ integer 1/3))
                          (2 (+ integer 0.25))
                          (3 (+ integer 0.1d0)))
                        t)))
        (float (pick '(0.0 1.5 -2.25 1d0 1.0e20 1.0d-30 -3.0d200)))
        (string (pick *probe-strings*))
        (symbol (pick *probe-symbols*))
        (keyword (pick '(:red :green :|a b|)))
        (boolean (pick '(nil t)))
        (character (pick (list #\a #\Space #\( #\) #\, #\" #\| #\\ #\Newline #\é #\# (code-char 0))))
        (null (values nil t))
        (member (pick choices))
        (clim3:subset (values (loop for choice in choices
                              for index from 0
                              when (logbitp index seed) collect choice)
                        t))
        (sequence (let ((members (loop for index below (mod seed 4)
                                       collect (multiple-value-list
                                                (object-of-type element (+ seed index))))))
                    (if (every #'second members)
                        (values (map (if (logbitp 2 seed) 'vector 'list) #'first members) t)
                        (values nil nil))))
        (or (object-of-type (elt types (mod seed (length types))) (floor seed 2)))
        (and (multiple-value-bind (object found-p)
                 (object-of-type (first types) seed)
               (if (and found-p (reference-member-p object designator))
                   (values object t)
                   (values nil nil))))))))
