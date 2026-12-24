(cl:in-package #:asdf-user)

(defsystem :clim3-demo
  :depends-on (:climatis :clim3-icons)
  :serial t
  :components
  ((:file "packages")
   (:file "registry")
   (:file "widgets")
   (:file "launcher")
   (:file "application")
   (:file "boxes")
   (:file "table")
   (:file "scrolling")
   (:file "colors")
   (:file "shapes")
   (:file "images")
   (:file "text")
   (:file "transcript")
   (:file "events")
   (:file "calculator")
   (:file "fifteen")
   (:file "pegs")))
