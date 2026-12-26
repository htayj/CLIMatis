(cl:in-package #:asdf-user)

;;; Text for the ports that paint with the fonts of CLIM3-FONTS.
(defsystem "clim3-font-port"
  :depends-on ("climatis-packages" "clim3-port" "clim3-characters" "clim3-fonts")
  :components
  ((:file "font-port")))
