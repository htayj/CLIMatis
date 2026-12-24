(in-package #:asdf-user)

(defsystem :clim3-fonts
  :depends-on (:climatis-packages
	       :clim3-text-style
	       :mf
	       :camfer
	       :clim3-icons
	       :clim3-truetype)
  :serial t
  :components
  ((:file "packages")
   (:file "fonts")))
