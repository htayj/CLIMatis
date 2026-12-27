(cl:in-package #:clim3-application)

(defun operator-lambda-list (operator)
  (sb-introspect:function-lambda-list operator))
