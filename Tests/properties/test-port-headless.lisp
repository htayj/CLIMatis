(cl:in-package #:clim3-properties)

;;; Decoders for the suites that run without the SDL backend, where a key
;;; code is the code of a character.
(defmethod clim3-ext:standard-key-decoder ((port test-port) key-code modifiers)
  (declare (ignore modifiers))
  (list (code-char key-code)))

(defmethod clim3-ext:standard-button-decoder ((port test-port) button-code modifiers)
  (declare (ignore modifiers))
  (list (case button-code
          (1 :button-1) (2 :button-2) (3 :button-3)
          (t :button-other))))
