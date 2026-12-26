(cl:in-package #:asdf-user)

(defsystem "clim3-pdf"
  :depends-on ("climatis-packages"
	       "clim3-port" "clim3-font-port" "clim3-zone" "clim3-layout"
	       "clim3-text"
	       "clim3-sprawl" "clim3-paint" "clim3-color" "clim3-rendering"
	       "clim3-fonts" "clim3-outline" "clim3-truetype" "zpb-ttf" "salza2")
  :serial t
  :components
  ((:file "packages")
   (:file "writer")
   (:file "port")
   (:file "images")
   (:file "drawn-fonts")
   (:file "subset")
   (:file "fonts")
   (:file "paint")
   (:file "pages")))
