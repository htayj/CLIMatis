(cl:defpackage #:clim3-test-guard
  (:use #:common-lisp)
  (:export #:call-guarded #:test-left #:run-tests #:defined-tests))

(cl:in-package #:clim3-test-guard)

;;; A test that is left by an ABORT, a THROW, or an EXIT would take the entire run
;;; with it, and the process would end as if everything had passed.

(define-condition test-left (error)
  ()
  (:report "The test was left by an ABORT, a THROW, or an EXIT."))

(defvar *guarded-p* nil
  "True during CALL-GUARDED, in every thread.")
(defvar *exit-called-p* nil
  "True if EXIT has been called during CALL-GUARDED, in any thread.")

(defun call-guarded (function on-exit)
  "Call FUNCTION and return its values. If control leaves it for a place outside of this
call, or if EXIT is called meanwhile, stay here and return the values of ON-EXIT."
  (let ((outer-p *guarded-p*)
        (left-p t))
    (block nil
      (catch 'outside
        (unwind-protect (multiple-value-prog1 (progn (setf *guarded-p* t)
                                                     (funcall function))
                          (setf left-p nil))
          (setf *guarded-p* outer-p)
          (when (or (shiftf *exit-called-p* nil) left-p)
            ;; In SBCL, this ends the unwinding.
            (return (funcall on-exit))))))))

;;; EXIT takes a lock before it unwinds, and with :ABORT it does not unwind, so it must not
;;; begin.
(defun refuse-exit (exit &rest arguments)
  (cond ((not *guarded-p*)
         (apply exit arguments))
        (t
         (setf *exit-called-p* t)
         (if (eq sb-thread:*current-thread* (sb-thread:main-thread))
             (throw 'outside nil)
             (sb-thread:abort-thread)))))

(sb-int:encapsulate 'sb-ext:exit 'guard #'refuse-exit)

(defvar *ended-tests* (make-hash-table))

(defun fail-left-test (test)
  (let ((condition (make-condition 'test-left)))
    (progv '(5am::current-test) (list test)
      (5am::add-result '5am::unexpected-test-failure
                       :test-expr nil :reason (princ-to-string condition) :condition condition)))
  (setf (5am::status test) nil))

(defmethod 5am::run-test-lambda :around ((test 5am::test-case))
  (multiple-value-prog1 (call-guarded (lambda () (call-next-method))
                                      (lambda () (fail-left-test test)))
    (setf (gethash (5am::name test) *ended-tests*) t)))

(defun defined-tests (suite)
  "The names of the tests in SUITE and in the suites inside it."
  (loop for name in (5am::%test-names (5am::tests suite))
        for test = (5am:get-test name)
        if (typep test '5am::test-suite)
          append (defined-tests test)
        else
          collect name))

;;; FiveAM puts a test into the suite NIL if neither the test nor an IN-SUITE before it names
;;; one, and nobody runs that suite.
(defun tests-without-a-suite ()
  (defined-tests (5am:get-test nil)))

(defun run-tests (name)
  "Run the tests of the suite NAME. Return the results, and true if every test that is
defined has ended and none is without a suite."
  (let* ((*ended-tests* (make-hash-table))
         (results (5am:run name))
         (defined (defined-tests (5am:get-test name)))
         (missing (remove-if (lambda (test) (gethash test *ended-tests*)) defined))
         (lost (tests-without-a-suite)))
    (format 5am:*test-dribble* "~&TESTS-RUN ~(~A~) ran=~D defined=~D~%~
                                ~@[  not run:~{ ~(~A~)~}~%~]~@[  without a suite:~{ ~(~A~)~}~%~]"
            name (hash-table-count *ended-tests*) (length defined) missing lost)
    (values results (and defined (null missing) (null lost)))))
