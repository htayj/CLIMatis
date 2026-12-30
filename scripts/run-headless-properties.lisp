(require :asdf)

(defvar *root*
  (uiop:pathname-parent-directory-pathname
   (uiop:pathname-directory-pathname *load-truename*)))

(asdf:initialize-source-registry
 `(:source-registry (:tree ,*root*) :inherit-configuration))

(let ((output (uiop:getenvp "CLIM3_CCL_OUTPUT")))
  (when output
    (asdf:initialize-output-translations
     `(:output-translations (t (,(uiop:parse-native-namestring output) :implementation))
       :ignore-inherited-configuration))))

(asdf:load-system "clim3-properties/headless")

(let ((clim3-properties::*loaded-properties-only* t))
  (load (merge-pathnames "Tests/properties/regressions.lisp" *root*)))

(when (uiop:getenvp "CLIM3_CHECK_CHANGES")
  (setf clim3-ext:*check-noted-changes-p* t))
(when (uiop:getenvp "CLIM3_DISBELIEVE_MARKS")
  (setf clim3-framebuffer::*marks-believed-p* nil))

;;; In the batch mode CCL exits at an error that nobody handles, without
;;; calling *DEBUGGER-HOOK*, which some of the tests establish.
#+ccl
(setf ccl::*batch-flag* nil
      *debugger-hook* (lambda (condition hook)
                        (declare (ignore hook))
                        (format *error-output* "~&Unhandled in ~a: ~a~%"
                                ccl:*current-process* condition)
                        (ccl:print-call-history :detailed-p nil)
                        (finish-output *error-output*)
                        (ccl:quit 1)))

(let ((passed (every #'identity
                     (mapcar #'clim3-properties:main
                             (uiop:split-string (uiop:getenvp "CLIM3_HEADLESS_SUITES"))))))
  (format t "~&RUN-ENDED~%")
  (finish-output)
  (uiop:quit (if passed 0 1)))
