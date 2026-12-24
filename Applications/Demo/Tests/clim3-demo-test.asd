(cl:in-package #:asdf-user)

(defsystem :clim3-demo-test
  :depends-on (:clim3-demo :fiveam :zpng :bordeaux-threads)
  :serial t
  :components
  ((:file "packages")
   (:file "script-port")
   (:file "support")
   (:file "core-tests")
   (:file "boxes-tests")
   (:file "table-tests")
   (:file "scrolling-tests")
   (:file "colors-tests")
   (:file "shapes-tests")
   (:file "images-tests")
   (:file "text-tests")
   (:file "transcript-tests")
   (:file "events-tests")
   (:file "calculator-tests")
   (:file "fifteen-tests")
   (:file "pegs-tests")
   (:file "stream-tests")
   (:file "chat-tests")))
