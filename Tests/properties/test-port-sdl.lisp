(cl:in-package #:clim3-properties)

(defmethod clim3-ext:standard-key-decoder ((port test-port) key-code modifiers)
  (clim3-sdl:decode-key key-code modifiers))

(defmethod clim3-ext:standard-button-decoder ((port test-port) button-code modifiers)
  (clim3-sdl:decode-button button-code modifiers))
