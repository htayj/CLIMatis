(require :asdf)

(defvar *root*
  (uiop:pathname-parent-directory-pathname
   (uiop:pathname-directory-pathname *load-truename*)))

(asdf:initialize-source-registry
 `(:source-registry (:tree ,*root*) :inherit-configuration))

;;; Only what is in this checkout is compiled anew.
(asdf:initialize-output-translations
 `(:output-translations
   ((,*root* :**/ :*.*.*) (,(uiop:getenv "CLIM3_BUILD_DIRECTORY") :**/ :*.*.*))
   :inherit-configuration))

(defvar *warnings* '())

(defvar *system* nil)

;;; These use names that the library does not have any more.
(defparameter *broken-systems* '("clim3-clouseau" "clim3-layout-test"))

(defun note (condition)
  (pushnew (format nil "~A: ~A" *system* condition) *warnings* :test #'string=))

(defun dependencies (system)
  (loop for dependency in (asdf:system-depends-on (asdf:find-system system))
        when (typep dependency '(or string symbol))
          collect (asdf:coerce-name dependency)))

;;; SBCL says that a function is not defined after everything has been loaded
;;; that is loaded together. So each system is loaded after those that it
;;; depends on, and by itself.
(defun in-order (systems)
  (let ((ordered '()))
    (labels ((visit (system path)
               (unless (or (member system ordered :test #'string=)
                           (member system path :test #'string=)
                           (not (member system systems :test #'string=)))
                 (dolist (dependency (dependencies system))
                   (visit dependency (cons system path)))
                 (push system ordered))))
      (dolist (system systems)
        (visit system '())))
    (reverse ordered)))

(defun build (*system*)
  (handler-case
      (progn
        (dolist (dependency (dependencies *system*))
          (handler-bind ((warning #'muffle-warning))
            (asdf:load-system dependency)))
        (handler-bind ((warning (lambda (condition)
                                  (unless (typep condition
                                                 '(or sb-kernel:uninteresting-redefinition
                                                   uiop:compile-condition))
                                    (note condition)))))
          (asdf:load-system *system*))
        (when (member *system* *broken-systems* :test #'string=)
          (note "builds again, so take it out of *BROKEN-SYSTEMS*")))
    (error (condition)
      (unless (member *system* *broken-systems* :test #'string=)
        (note condition)))))

(mapc #'build (in-order (uiop:command-line-arguments)))

(format t "~&Broken systems, not checked:~{ ~A~}~%"
        (intersection *broken-systems* (uiop:command-line-arguments) :test #'string=))
(format t "~&Warnings: ~D~%~{  ~A~%~}" (length *warnings*) (reverse *warnings*))
(finish-output)
(uiop:quit (if (null *warnings*) 0 1))
