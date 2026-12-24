(cl:in-package #:common-lisp-user)

(defpackage #:clim3-pdf
  (:use #:common-lisp)
  (:import-from #:clim3-port
		#:*hpos* #:*vpos* #:*hstart* #:*vstart* #:*hend* #:*vend*
		#:*zone-hpos* #:*zone-vpos*
		#:with-entire-array #:layout-visible-zones #:connected-port
		#:edge-position #:with-root)
  (:export
   #:pdf-port
   #:with-document
   #:print-page
   #:print-pages
   #:paginate))
