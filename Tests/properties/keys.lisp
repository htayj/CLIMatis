(cl:in-package #:clim3-properties)

(defparameter *modifier-order* '(:shift :control :meta :super))

(defun keystroke-p (value)
  (and (consp value)
       (typep (first value) '(or character keyword))
       (equal (rest value)
              (remove-if-not (lambda (name) (member name (rest value)))
                             *modifier-order*))
       (subsetp (rest value) *modifier-order*)))

(define-generator gen-key-argument () (constantly t)
  (frequency (4 (integer))
             (3 (gen-integer-in 0 #x7fffffff))
             (2 (map (lambda (scancode) (logior (ash 1 30) scancode))
                     (gen-integer-in 0 600)))
             (1 (gen-member nil :a "a" 1.5 -1 #\a))))

(define-generator gen-modifier-mask () (lambda (value) (typep value '(integer 0 #xffff)))
  (map (lambda (bits) (reduce #'logior bits :initial-value 0))
       (list (gen-member #x1 #x2 #x40 #x80 #x100 #x200 #x400 #x800 #x1000 #x2000
                         #x4000 #x8000)
             :max-length 5)))

(defun expected-modifiers (mask)
  (loop for (name . bits) in '((:shift #x1 #x2) (:control #x40 #x80)
                               (:meta #x100 #x200) (:super #x400 #x800))
        when (some (lambda (bit) (logtest bit mask)) bits)
          collect name))

(defproperty keys.decode-key-accepts-anything
    ((key-code (gen-key-argument))
     (modifiers (gen-key-argument)))
    (:suite :clim3.properties.keys)
  (let ((keystroke (clim3-sdl:decode-key key-code modifiers)))
    (classify (cond ((null keystroke) :none)
                    ((characterp (first keystroke)) :character)
                    (t :named)))
    (holds (or (null keystroke) (keystroke-p keystroke)))))

(defproperty keys.characters-decode-to-themselves
    ((code (frequency (3 (gen-integer-in 1 127))
                      (2 (gen-integer-in 128 #xd7ff))
                      (1 (gen-integer-in #xe000 #x10ffff))))
     (modifiers (gen-modifier-mask)))
    (:suite :clim3.properties.keys)
  (holds (equal (clim3-sdl:decode-key code modifiers)
                (cons (code-char code) (expected-modifiers modifiers)))))

(defproperty keys.surrogates-and-zero-give-no-keystroke
    ((code (frequency (1 (gen-member 0))
                      (3 (gen-integer-in #xd800 #xdfff))))
     (modifiers (gen-modifier-mask)))
    (:suite :clim3.properties.keys)
  (holds (null (clim3-sdl:decode-key code modifiers))))

(defproperty keys.decode-button-accepts-anything
    ((button (gen-key-argument))
     (modifiers (gen-key-argument)))
    (:suite :clim3.properties.keys)
  (let ((decoded (clim3-sdl:decode-button button modifiers)))
    (holds (keystroke-p decoded))
    (holds (keywordp (first decoded)))))

(defproperty keys.buttons-keep-their-number
    ((button (gen-integer-in 1 9))
     (modifiers (gen-modifier-mask)))
    (:suite :clim3.properties.keys)
  (holds (equal (clim3-sdl:decode-button button modifiers)
                (cons (alexandria:make-keyword (format nil "BUTTON-~D" button))
                      (expected-modifiers modifiers)))))
