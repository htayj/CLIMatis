(cl:in-package #:clim3-properties)

(defparameter *modifier-order* '(:shift :control :meta :super :hyper))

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

(define-generator gen-modifier-mask () (lambda (value) (typep value '(integer 0 #x1ffff)))
  (map (lambda (bits) (reduce #'logior bits :initial-value 0))
       (list (gen-member #x1 #x2 #x40 #x80 #x100 #x200 #x400 #x800 #x1000 #x2000
                         #x4000 #x8000 #x10000)
             :max-length 5)))

(defun expected-modifiers (mask)
  (loop for (name . bits) in '((:shift #x1 #x2) (:control #x40 #x80)
                               (:meta #x100 #x200) (:super #x400 #x800)
                               (:hyper #x10000))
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

;;; SDL has no modifier for the key Hyper, so the driver keeps track of it.

(defparameter *held-key-codes*
  '((:hyper #x20000006 #x20000007) (:super #x400000e3 #x400000e7) (:other #x61)))

(defun key-change-p (change)
  (and (consp change)
       (assoc (first change) *held-key-codes*)
       (= (length change) 4)))

(define-generator gen-key-change () #'key-change-p
  (tuple (gen-member :hyper :hyper :super :other) (gen-integer-in 0 1)
         (gen-integer-in 1 4) (gen-boolean)))

(defun last-names (changes)
  "The names of the keys that are down after CHANGES. The name of a key is the
one that it had when it was pressed, even if the layout has changed since."
  (loop for scancode from 1 to 4
        for (name nil nil down-p) = (find scancode changes :key #'third :from-end t)
        when down-p collect name))

(defproperty keys.hyper-is-down-as-long-as-its-keys
    ((changes (list (gen-key-change)))
     (modifiers (gen-modifier-mask)))
    (:suite :clim3.properties.keys)
  (let ((held '())
        (modifiers (logandc2 modifiers #x10000))
        (names (last-names changes)))
    (loop for (name side scancode down-p) in changes
          do (setf held (clim3-sdl::note-key
                         held (nth side (rest (assoc name *held-key-codes*)))
                         scancode down-p)))
    (let ((complete (clim3-sdl::complete-modifiers modifiers held))
          (hyper-p (member :hyper names)))
      (classify (if hyper-p :hyper :no-hyper))
      (holds (equal (clim3-sdl:modifier-names complete)
                    (append (remove (if (and hyper-p (not (member :super names)))
                                        :super
                                        nil)
                                    (expected-modifiers modifiers))
                            (if hyper-p '(:hyper) '()))))
      ;; Nothing else changes, such as what selects a character.
      (holds (= (logandc2 (logxor modifiers complete) #x10c00) 0)))))

;;; The keypad gives what is printed on its keys. In the usual keymaps, Shift does
;;; not select a meaning, so it is a modifier.

(defparameter *keypad-navigation*
  '(:insert :end :down :page-down :left nil :right :home :up :page-up #\Rubout))

(defun keypad-keystroke (number num-lock-p modifiers)
  "What the key with the digit NUMBER gives, or the one with the point for 10."
  (let ((key (if num-lock-p
                 (char "0123456789." number)
                 (nth number *keypad-navigation*))))
    (and key (cons key modifiers))))

(defproperty keys.keypad-follows-num-lock
    ((number (gen-integer-in 0 10))
     (modifiers (gen-modifier-mask)))
    (:suite :clim3.properties.keys)
  (let ((scancode (case number (0 #x62) (10 #x63) (t (+ #x58 number)))))
    (holds (equal (clim3-sdl:decode-key (logior (ash 1 30) scancode) modifiers)
                  (keypad-keystroke number (logtest #x1000 modifiers)
                                    (expected-modifiers modifiers))))))

;;; Caps Lock selects the character of a key that is typed, but not that of a shortcut.

(defproperty keys.caps-lock-is-not-for-shortcuts
    ((modifiers (gen-modifier-mask)))
    (:suite :clim3.properties.keys)
  (let ((shortcut-p (intersection (expected-modifiers modifiers)
                                  '(:control :meta :super :hyper)))
        (selecting (clim3-sdl::level-modifiers modifiers)))
    (classify (if shortcut-p :shortcut :text))
    (holds (= (logand selecting #x2000)
              (if shortcut-p 0 (logand modifiers #x2000))))
    (holds (= (logandc2 selecting #x2000) (logand modifiers #x5003)))))
