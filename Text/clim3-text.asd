(cl:in-package #:asdf-user)

(defsystem "clim3-text"
  :depends-on ("climatis-packages" "trivial-gray-streams"
	       "clim3-zone"
	       "clim3-graphics"
	       "clim3-layout"
	       "clim3-color"
	       "clim3-text-style"
	       "clim3-characters"
	       "clim3-bidi"
	       "clim3-fonts"
	       "clim3-font-port"
	       "clim3-port"
	       "clim3-paint"
	       "clim3-update")
  :serial t
  :components
  ((:file "text-packages")
   (:file "rendition")
   (:file "run-paint")
   (:file "text")
   (:file "line-format")
   (:file "line")
   (:file "paragraph")
   (:file "visual-lines")
   (:file "at")
   (:file "indented")
   (:file "transcript")
   (:file "collector")
   (:file "output-stream")
   (:file "stream-tables")
   (:file "output-places")
   (:file "output-hit")
   (:file "output-motion")
   (:file "output-bands")
   (:file "changes")))
