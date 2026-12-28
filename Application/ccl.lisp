(cl:in-package #:clim3-application)

(defun operator-lambda-list (operator)
  (multiple-value-bind (parameters source) (ccl:arglist operator t)
    (values parameters (or (null source) (eq source :unknown)))))
