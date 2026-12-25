(cl:in-package #:common-lisp-user)

(defpackage #:clim3-update
  (:use #:common-lisp)
  (:import-from #:clim3-zone
		#:partner #:marks #:marked-p #:revision #:memo
		#:+hsprawl-described+ #:+vsprawl-described+
		#:claim #:+visited+ #:+highlighted+ #:+warned+
		#:+known+ #:forget-parent))
