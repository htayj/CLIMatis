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
   (:file "fonts")
   (:module "Bitmap"
    :components ((:static-file "COPYING.misc")
                 (:static-file "COPYING.adobe")
                 (:static-file "README.text")
                 (:static-file "8x13.bdf")
                 (:static-file "8x13B.bdf")
                 (:static-file "8x13O.bdf")
                 (:static-file "helvR14.bdf")
                 (:static-file "helvB14.bdf")
                 (:static-file "helvO14.bdf")
                 (:static-file "helvBO14.bdf")
                 (:static-file "timR14.bdf")
                 (:static-file "timB14.bdf")
                 (:static-file "timI14.bdf")
                 (:static-file "timBI14.bdf")))
   (:file "bitmap-fonts")))
