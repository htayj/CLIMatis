(cl:in-package #:asdf-user)

(defsystem :clim3-properties
  :depends-on (:clim3-framebuffer :clim3-sdl :clim3-clx-framebuffer :clim3-command :check-it :fiveam :alexandria
	       :bordeaux-threads)
  :serial t
  :components
  ((:file "package")
   (:file "harness")
   (:file "planted")
   (:file "generators")
   (:file "test-port")
   (:file "zones")
   (:file "sprawl")
   (:file "mailbox")
   (:file "calls")
   (:file "keys")
   (:file "events")
   (:file "render")
   (:file "pointer")
   (:file "sensitivity")
   (:file "focus")
   (:file "stateful")
   (:file "sdl")
   (:file "defects")
   (:file "regressions")
   (:file "self-test"))
  :perform (test-op (operation component)
	     (uiop:symbol-call '#:clim3-properties '#:run-properties)))
