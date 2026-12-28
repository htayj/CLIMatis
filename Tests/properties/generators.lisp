(cl:in-package #:clim3-properties)

;;; Descriptors

(defgeneric realize-kind (kind arguments)
  (:method (kind arguments)
    (error "No descriptor kind ~S, arguments ~S." kind arguments)))

(defgeneric valid-kind-p (kind arguments)
  (:method (kind arguments)
    (declare (ignore kind arguments))
    nil))

(defmacro define-descriptor (kind lambda-list &key valid realize)
  "Define the descriptor (KIND . LAMBDA-LIST). VALID says whether the arguments
are in the domain; REALIZE builds the object."
  (check-type kind keyword)
  (alexandria:with-gensyms (head arguments)
    `(progn
       (defmethod valid-kind-p ((,head (eql ,kind)) ,arguments)
         (destructuring-bind ,lambda-list ,arguments
           (declare (ignorable ,@(alexandria:mappend
                                  #'alexandria:ensure-list
                                  (set-difference lambda-list lambda-list-keywords))))
           ,valid))
       (defmethod realize-kind ((,head (eql ,kind)) ,arguments)
         (destructuring-bind ,lambda-list ,arguments
           ,realize))
       ,kind)))

(defun realize (descriptor)
  "Build the object DESCRIPTOR stands for. Atoms stand for themselves."
  (if (atom descriptor)
      descriptor
      (realize-kind (first descriptor) (rest descriptor))))

(defun valid-descriptor-p (descriptor)
  (and (consp descriptor)
       (keywordp (first descriptor))
       (ignore-errors (valid-kind-p (first descriptor) (rest descriptor)))
       t))

(defun descriptor-kind-p (descriptor &rest kinds)
  (and (valid-descriptor-p descriptor)
       (member (first descriptor) kinds)
       t))

;;; Named generators. The self-test draws from each of them.

(defun one-line-text (string)
  (format nil "~{~a~^ ~}"
          (remove "" (uiop:split-string string :separator '(#\Newline)) :test #'string=)))

(defvar *generators* '())

(defun register-generator (name domain)
  (setf *generators* (append (remove name *generators* :key #'first)
                             (list (list name domain)))))

(defmacro define-generator (name lambda-list domain &body body)
  "Define the function NAME, which returns a generator and accepts a call without
arguments. BODY ends in a generator expression. DOMAIN evaluates to a predicate
that every generated and shrunk value satisfies."
  `(progn
     (defun ,name ,lambda-list
       ,@(butlast body)
       (generator ,(alexandria:lastcar body)))
     (register-generator ',name ,domain)
     ',name))

;;; Generator classes that stay in their domain under shrinking

(defclass range-generator (generator)
  ((low :initarg :low :reader range-low)
   (high :initarg :high :reader range-high)))

(defmethod generate ((generator range-generator))
  (let ((low (range-low generator)))
    (+ low (random (1+ (- (range-high generator) low))))))

(defmethod shrink ((generator range-generator) test)
  (let ((origin (alexandria:clamp 0 (range-low generator) (range-high generator))))
    (+ origin (shrink (- (check-it:cached-value generator) origin)
                      (lambda (offset) (funcall test (+ origin offset)))))))

(defun gen-integer-in (low high)
  "Integers from LOW to HIGH inclusive, uniform at every trial size. Shrinks
toward the value nearest zero."
  (check-type low integer)
  (check-type high integer)
  (assert (<= low high))
  (make-instance 'range-generator :low low :high high))

(defclass frequency-generator (generator)
  ((alternatives :initarg :alternatives :reader frequency-alternatives)
   (chosen :accessor frequency-chosen)))

(defmethod generate ((generator frequency-generator))
  (let ((alternatives (frequency-alternatives generator)))
    (loop with position = (random (reduce #'+ alternatives :key #'first))
          for (weight alternative) in alternatives
          when (< position weight)
            return (generate (setf (frequency-chosen generator) alternative))
          do (decf position weight))))

(defmethod shrink ((generator frequency-generator) test)
  (let ((chosen (frequency-chosen generator)))
    (if (typep chosen 'generator)
        (shrink chosen test)
        chosen)))

(def-genex-macro frequency (&rest alternatives)
  `(make-instance 'frequency-generator
                  :alternatives
                  (list ,@(loop for (weight expression) in alternatives
                                do (check-type weight (integer 1))
                                collect `(list ,weight (generator ,expression))))))

(defun gen-member (&rest values)
  "One of VALUES, which are returned as given. Shrinks toward the first."
  (let ((values (coerce values 'vector)))
    (generator (map (lambda (index) (aref values index))
                    (gen-integer-in 0 (1- (length values)))))))

;;; Numbers

(define-generator gen-natural () (lambda (value) (typep value '(integer 0)))
  (map #'abs (integer)))

(define-generator gen-boolean () (lambda (value) (typep value 'boolean))
  (gen-member nil t))

(define-generator gen-rational () #'rationalp
  (map #'/ (integer) (gen-integer-in 1 8)))

(define-generator gen-nonzero-rational ()
    (lambda (value) (and (rationalp value) (<= 1/4 (abs value) 6)))
  (map (lambda (sign numerator denominator) (/ (* sign numerator) denominator))
       (gen-member 1 -1) (gen-integer-in 1 6) (gen-integer-in 1 4)))

(define-generator gen-float () (lambda (value) (typep value 'double-float))
  (map (lambda (whole thousandths) (+ whole (/ thousandths 1000d0)))
       (integer) (gen-integer-in 0 999)))
