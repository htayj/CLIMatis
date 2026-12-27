(require :asdf)

(defvar *root*
  (uiop:pathname-parent-directory-pathname
   (uiop:pathname-directory-pathname *load-truename*)))

(asdf:initialize-source-registry
 `(:source-registry (:tree ,*root*) :inherit-configuration))

(defvar *warnings* '())

(defun record-warning (condition)
  (unless (typep condition '(or sb-kernel:redefinition-warning uiop:compile-condition))
    (pushnew (format nil "~@[~A: ~]~A"
                     (when *compile-file-truename*
                       (uiop:enough-pathname *compile-file-truename* *root*))
                     condition)
             *warnings* :test #'string=)))

;;; Print an error without the very long backtrace of the default hook.
(setf sb-ext:*invoke-debugger-hook*
      (lambda (condition hook)
        (declare (ignore hook))
        (format t "~&~A: ~A~%" (type-of condition) condition)
        (sb-debug:print-backtrace :count 25 :stream *standard-output*)
        (finish-output)
        (uiop:quit 1)))

(defun build ()
  (let ((*standard-output* (make-broadcast-stream))
        (*error-output* (make-broadcast-stream)))
    (handler-bind ((warning #'muffle-warning))
      (dolist (system '("climatis" "clim3-icons" "fiveam" "zpng"))
        (asdf:load-system system))))
  (handler-bind ((warning #'record-warning))
    (setf *compile-verbose* nil)
    (asdf:load-system "clim3-demo-test" :force '("clim3-demo" "clim3-demo-test")))
  (format t "~&Warnings in the demo systems: ~D~%~{  ~A~%~}"
          (length *warnings*) (reverse *warnings*))
  (null *warnings*))

(defun check-changes-if-wanted ()
  (when (uiop:getenvp "CLIM3_CHECK_CHANGES")
    (setf (symbol-value (uiop:find-symbol* "*CHECK-NOTED-CHANGES-P*" "CLIM3-EXT")) t)))

(defun run ()
  (let ((*standard-output* (make-broadcast-stream))
        (*error-output* (make-broadcast-stream)))
    (asdf:load-system "clim3-demo-test"))
  (check-changes-if-wanted)
  (uiop:symbol-call "CLIM3-DEMO-TEST" "MAIN" (uiop:getenv "CLIM3_DEMO_SUITE")))

;;; The line RUN-ENDED says that this has come to its end, because a test can end the process.
(let ((passed nil))
  (unwind-protect
       (progn
         (setf passed (cond ((uiop:getenvp "CLIM3_DEMO_SUITE")
                             (run))
                            ((build)
                             (format t "SUITES~(~{ ~A~}~)~%"
                                     (uiop:symbol-call "CLIM3-DEMO-TEST" "SUITE-NAMES"))
                             t)))
         (format t "~&RUN-ENDED~%"))
    (finish-output)
    (uiop:quit (if passed 0 1))))
