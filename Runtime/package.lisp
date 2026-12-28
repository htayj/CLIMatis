(cl:in-package #:cl-user)

(defpackage #:clim3-runtime
  (:use #:common-lisp)
  (:export #:make-shared-table
	   #:with-locked-table
	   #:storage-vector
	   #:on-restart
	   #:install-page
	   #:seed-random-state
	   #:methods-using-classes))
