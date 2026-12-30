(in-package #:asdf-user)

(defsystem "clim3-fonts"
  :depends-on ("climatis-packages"
	       "clim3-runtime"
	       "clim3-text-style"
	       "clim3-characters"
	       "clim3-outline"
	       "mf"
	       "camfer"
	       "clim3-icons"
	       "clim3-truetype"
	       "babel"
	       "bordeaux-threads")
  :serial t
  :components
  ((:file "packages")
   (:file "fontconfig")
   (:file "fallback")
   (:file "fonts")))
