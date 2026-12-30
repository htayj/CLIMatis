(require :asdf)

;;; An orderly exit can wait for a thread that a test has left in disorder.
(sb-sys:enable-interrupt sb-unix:sigterm :default)

(defvar *root*
  (uiop:pathname-parent-directory-pathname
   (uiop:pathname-directory-pathname *load-truename*)))

(asdf:initialize-source-registry
 `(:source-registry (:tree ,*root*) :inherit-configuration))

(defvar *warnings* '())

(defun record-warning (condition)
  (unless (typep condition '(or sb-kernel:uninteresting-redefinition uiop:compile-condition))
    (pushnew (format nil "~@[~A: ~]~A"
                     (when *compile-file-truename*
                       (uiop:enough-pathname *compile-file-truename* *root*))
                     condition)
             *warnings* :test #'string=)))

(defvar *headless* (uiop:getenvp "CLIM3_HEADLESS_SUITES"))
(defvar *system* (if *headless* "clim3-properties/headless" "clim3-properties"))

(defun load-headless-regressions ()
  (progv (list (uiop:find-symbol* "*LOADED-PROPERTIES-ONLY*" "CLIM3-PROPERTIES")) '(t)
    (load (merge-pathnames "Tests/properties/regressions.lisp" *root*))))

(defun build ()
  (dolist (system (if *headless*
                      '("clim3-framebuffer" "clim3-application" "clim3-edit" "check-it" "fiveam")
                      '("clim3-sdl" "clim3-clx-framebuffer" "clim3-gadgets-default" "clim3-command"
                        "clim3-application" "clim3-edit" "clim3-demo" "clim3-image-files" "clim3-pdf"
                        "check-it" "fiveam")))
    (asdf:load-system system))
  (handler-bind ((warning #'record-warning))
    (asdf:load-system *system* :force (list *system*))
    (when *headless* (load-headless-regressions)))
  (format t "~&Warnings in the property system: ~D~%~{  ~A~%~}"
          (length *warnings*) (reverse *warnings*))
  (null *warnings*))

(defun check-changes-if-wanted ()
  (when (uiop:getenvp "CLIM3_CHECK_CHANGES")
    (setf (symbol-value (uiop:find-symbol* "*CHECK-NOTED-CHANGES-P*" "CLIM3-EXT")) t)))

(defun disbelieve-marks-if-wanted ()
  (when (uiop:getenvp "CLIM3_DISBELIEVE_MARKS")
    (setf (symbol-value (uiop:find-symbol* "*MARKS-BELIEVED-P*" "CLIM3-FRAMEBUFFER")) nil)))

;;; Two suite processes can be running together. Collect sooner to limit
;;; their combined peak, but never raise a smaller implementation default.
#+sbcl
(defconstant +suite-gc-interval+ (* 64 1024 1024))

(defun run ()
  #+sbcl
  (unless (uiop:getenvp "CLIM3_PROPERTY_DEFAULT_GC")
    (setf (sb-ext:bytes-consed-between-gcs)
          (min +suite-gc-interval+ (sb-ext:bytes-consed-between-gcs))))
  (let ((*standard-output* (make-broadcast-stream))
        (*error-output* (make-broadcast-stream)))
    (asdf:load-system *system*)
    (when *headless* (load-headless-regressions)))
  (check-changes-if-wanted)
  (disbelieve-marks-if-wanted)
  (if *headless*
      (every #'identity (mapcar (uiop:find-symbol* "MAIN" "CLIM3-PROPERTIES")
                               (uiop:split-string *headless*)))
      (uiop:symbol-call "CLIM3-PROPERTIES" "MAIN")))

;;; The line RUN-ENDED says that this has come to its end, because a test can end the process.
(let ((passed nil))
  (unwind-protect
       (progn
         (setf passed (if (equal (uiop:getenv "CLIM3_PROPERTY_STAGE") "build")
                          (build)
                          (run)))
         (format t "~&RUN-ENDED~%"))
    (finish-output)
    (uiop:quit (if passed 0 1))))
