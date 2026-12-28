(in-package #:asdf-user)

(defsystem "clim3-fonts"
  :depends-on ("climatis-packages"
	       "clim3-text-style"
	       "clim3-characters"
	       "clim3-outline"
	       "mf"
	       "camfer"
	       "clim3-icons"
	       "clim3-truetype")
  :serial t
  :components
  ((:file "packages")
   (:file "fontconfig" :if-feature :sbcl)
   (:file "no-fontconfig" :if-feature :ccl)
   (:file "fallback")
   (:file "fonts")))
