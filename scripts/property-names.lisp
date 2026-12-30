;;; Run in separate images: loading the full system first would hide missing files.
(require :asdf)
(asdf:initialize-source-registry
 `(:source-registry (:tree ,(uiop:getcwd)) :inherit-configuration))

(let ((*standard-output* (make-broadcast-stream)))
  (asdf:load-system (if (uiop:getenvp "CLIM3_HEADLESS_SUITES")
                        "clim3-properties/headless" "clim3-properties")))

(cl:in-package #:clim3-properties)

(when (uiop:getenvp "CLIM3_HEADLESS_SUITES")
  (let ((*loaded-properties-only* t))
    (load "Tests/properties/regressions.lisp")))

;;; Each pin is itself a FiveAM test. Compare the registry too, so that a test
;;; with the same name cannot stand in for a missing property.
(dolist (module (uiop:command-line-arguments))
  (let* ((suite (find-suite module))
         (names (clim3-test-guard:defined-tests (5am:get-test suite))))
    (unless names (error "Empty property suite: ~A" module))
    (dolist (property (suite-properties suite))
      (format t "~(~A property ~A~)~%" module (property-name property)))
    (dolist (name names)
      (format t "~(~A test ~A~)~%" module name))))
