(cl:in-package #:clim3-properties)

;;; The parts of the CLX backend that do not need a display.

(defun clx-press-p (press)
  (and (consp press) (= (length press) 5) (every #'integerp press)))

(define-generator gen-clx-press () #'clx-press-p
  (tuple (gen-integer-in 0 1)
         (gen-integer-in 1 3)
         (frequency (4 (gen-integer-in 0 600)) (1 (gen-integer-in 0 100000)))
         (gen-integer-in 0 12) (gen-integer-in 0 12)))

(defun reference-click-count (presses)
  "The click count of the first of PRESSES, which are newest first, each one a
list of a window, a button, a time, and a position."
  (destructuring-bind ((window button time hpos vpos) &rest earlier) presses
    (if (and earlier
             (destructuring-bind (window-2 button-2 time-2 hpos-2 vpos-2)
                 (first earlier)
               (and (= window window-2) (= button button-2)
                    (<= (- time time-2) 500)
                    (<= (abs (- hpos hpos-2)) 5)
                    (<= (abs (- vpos vpos-2)) 5))))
        (1+ (reference-click-count earlier))
        1)))

(defproperty events.clx-clicks-are-counted
    ((start (gen-integer-in 0 #xffffffff))
     (presses (list (gen-clx-press))))
    (:suite :clim3.properties.events)
  (let ((counter (clim3-clx-framebuffer::make-click-counter))
        (time start)
        (earlier '()))
    (loop for (window button delay hpos vpos) in presses
          do (incf time delay)
             (push (list window button time hpos vpos) earlier)
             (let ((count (clim3-clx-framebuffer::count-click
                           counter window button (ldb (byte 32 0) time) hpos vpos)))
               (classify count)
               (holds (= count (reference-click-count earlier)))))))

(defproperty events.clx-buttons-are-decoded
    ((button (gen-integer-in 0 255))
     (state (gen-integer-in 0 #xffff)))
    (:suite :clim3.properties.events)
  (let ((decoded (clim3-ext:standard-button-decoder
                  (make-instance 'clim3-clx-framebuffer::clx-framebuffer-port)
                  button state)))
    (holds (eq (first decoded)
               (if (<= 1 button 9)
                   (alexandria:make-keyword (format nil "BUTTON-~D" button))
                   :button-other)))
    (holds (every #'keywordp (rest decoded)))))

;;; The keymap of the X server decides which modifier is Hyper.

(defparameter *x-modifier-keys*
  '((:super #xffeb #xffec) (:hyper #xffed #xffee) (:num-lock #xff7f) (:other #xffe9)))

(defproperty events.clx-modifiers-follow-the-keymap
    ((keys (list (tuple (gen-integer-in 4 7)
                        (gen-member :super :hyper :hyper :num-lock :other)
                        (gen-integer-in 0 1))
                 :max-length 6))
     (state (gen-integer-in 0 #xffff)))
    (:suite :clim3.properties.events)
  (flet ((names-on (bit)
           (loop for (key-bit name) in keys when (= key-bit bit) collect name)))
    (let ((port (make-instance 'clim3-clx-framebuffer::clx-framebuffer-port))
          (keysyms (loop for bit below 8
                         collect (loop for (key-bit name side) in keys
                                       for sides = (rest (assoc name *x-modifier-keys*))
                                       when (= key-bit bit)
                                         collect (or (nth side sides) (first sides))))))
      (setf (clim3-clx-framebuffer::modifier-names port)
            (clim3-clx-framebuffer::bit-names keysyms))
      (holds (equal (rest (clim3-ext:standard-button-decoder port 1 state))
                    (loop for bit in '(0 2 3 4 5 6 7)
                          for names = (names-on bit)
                          for name = (case bit
                                       (0 :shift)
                                       (2 :control)
                                       (3 :meta)
                                       (t (cond ((member :num-lock names) nil)
                                                ((member :super names) :super)
                                                ((member :hyper names) :hyper)
                                                ((= bit 6) :super))))
                          when (and name (logbitp bit state))
                            collect name))))))

(defparameter *keypad-keysyms*
  '((#xff9e #xffb0) (#xff9c #xffb1) (#xff99 #xffb2) (#xff9b #xffb3) (#xff96 #xffb4)
    (#xff9d #xffb5) (#xff98 #xffb6) (#xff95 #xffb7) (#xff97 #xffb8) (#xff9a #xffb9)
    (#xff9f #xffae))
  "The keysyms of the keys in the order of KEYPAD-KEYSTROKE.")

(defun clx-state-names (state)
  (loop for (bit name) in '((0 :shift) (2 :control) (3 :meta) (6 :super))
        when (logbitp bit state) collect name))

(defproperty events.clx-keypad-follows-num-lock
    ((number (gen-integer-in 0 10))
     (num-lock-bit (gen-member 4 5 7))
     (state (gen-integer-in 0 #xff)))
    (:suite :clim3.properties.events)
  (let ((port (make-instance 'clim3-clx-framebuffer::clx-framebuffer-port)))
    (setf (clim3-clx-framebuffer::num-lock port)
          (clim3-clx-framebuffer::num-lock-mask
           (loop for bit below 8 collect (if (= bit num-lock-bit) '(#xff7f) '()))))
    (holds (equal (clim3-clx-framebuffer::decode-keysyms
                   port (coerce (nth number *keypad-keysyms*) 'vector) state)
                  (keypad-keystroke number (logbitp num-lock-bit state)
                                    (clx-state-names state))))))

(defproperty events.clx-caps-lock-is-not-for-shortcuts
    ((letter (gen-integer-in 0 25))
     (state (gen-integer-in 0 #xff)))
    (:suite :clim3.properties.events)
  (let* ((port (make-instance 'clim3-clx-framebuffer::clx-framebuffer-port))
         (small (+ letter (char-code #\a)))
         (large (+ letter (char-code #\A)))
         (names (loop for (bit name) in '((2 :control) (3 :meta) (6 :super))
                      when (logbitp bit state) collect name))
         (shift-p (logbitp 0 state))
         (capital-p (if (and (null names) (logbitp 1 state)) (not shift-p) shift-p)))
    (holds (equal (clim3-clx-framebuffer::decode-keysyms
                   port (vector small large) state)
                  (cons (code-char (if capital-p large small)) names)))
    ;; Caps Lock leaves the other keys alone.
    (holds (equal (clim3-clx-framebuffer::decode-keysyms
                   port (vector (char-code #\1) (char-code #\!)) state)
                  (cons (if shift-p #\! #\1) names)))))

(defproperty events.clx-keys-without-a-character
    ((key (gen-member '(#(#xff13 #xff6b) :pause) '(#(#xff61 #xff15) :print-screen)
                      '(#(#xff14 #xff14) nil)))
     (state (gen-integer-in 0 #xff)))
    (:suite :clim3.properties.events)
  (destructuring-bind (keysyms name) key
    (holds (equal (clim3-clx-framebuffer::decode-keysyms
                   (make-instance 'clim3-clx-framebuffer::clx-framebuffer-port)
                   keysyms state)
                  (and name (cons name (clx-state-names state)))))))
