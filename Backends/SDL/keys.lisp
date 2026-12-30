(cl:in-package #:clim3-sdl)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Decoding keys and buttons.
;;;
;;; The key code that this backend passes to HANDLE-KEY-PRESS and
;;; HANDLE-KEY-RELEASE is an SDL key code to which the driver has
;;; already applied the keyboard layout and the modifiers that select
;;; a character, such as the shift key.  The modifier state is an SDL
;;; modifier mask from which the driver has removed the shift modifier
;;; if it was used to select the character, and to which it has added
;;; +MOD-HYPER+ while a key named Hyper is down.

;;; The reader needs the masks in the tables below.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +mod-shift+ #x0003)
  (defconstant +mod-level-5+ #x0004)
  (defconstant +mod-control+ #x00c0)
  (defconstant +mod-alt+ #x0300)
  (defconstant +mod-gui+ #x0c00)
  (defconstant +mod-num+ #x1000)
  (defconstant +mod-caps+ #x2000)
  (defconstant +mod-mode+ #x4000)
  ;; SDL has no modifier for Hyper.  The masks of SDL have 16 bits.
  (defconstant +mod-hyper+ #x10000)

  ;; A key code with this bit set does not correspond to a character.
  (defconstant +scancode-mask+ (ash 1 30)))

(defun modifier-names (modifiers)
  (if (integerp modifiers)
      (loop for (mask name) in '((#.+mod-shift+ :shift)
				 (#.+mod-control+ :control)
				 (#.+mod-alt+ :meta)
				 (#.+mod-gui+ :super)
				 (#.+mod-hyper+ :hyper))
	    when (logtest mask modifiers)
	      collect name)
      '()))

;;; Return the names of all modifiers in MODIFIERS, also of the ones that are
;;; not a part of any keystroke.
(defun held-modifier-names (modifiers)
  (append (modifier-names modifiers)
	  (loop for (mask name) in '((#.+mod-mode+ :level-3-shift)
				     (#.+mod-level-5+ :level-5-shift)
				     (#.+mod-caps+ :caps-lock)
				     (#.+mod-num+ :num-lock))
		when (logtest mask modifiers)
		  collect name)))

;;; The names of the modifier keys by their key codes.  The key code depends
;;; on the layout: the right Alt key is a different key if it is AltGr.
(defparameter *modifier-keys*
  '((#x400000e0 . :control) (#x400000e4 . :control)
    (#x400000e1 . :shift) (#x400000e5 . :shift)
    (#x400000e2 . :meta) (#x400000e6 . :meta)
    (#x20000004 . :meta) (#x20000005 . :meta)
    (#x400000e3 . :super) (#x400000e7 . :super)
    (#x20000006 . :hyper) (#x20000007 . :hyper)
    (#x40000101 . :level-3-shift) (#x20000002 . :level-5-shift)
    (#x40000039 . :caps-lock) (#x40000053 . :num-lock)))

;;; The key codes of the keys whose state the driver keeps track of.
(defparameter *held-key-names*
  '((#x20000006 . :hyper) (#x20000007 . :hyper)
    (#x400000e3 . :super) (#x400000e7 . :super)))

;;; HELD-KEYS is a list with a CONS of the scancode and the name for each
;;; key of *HELD-KEY-NAMES* that is down.  Return what it is after a key has
;;; been pressed or released.  The layout can change while a key is down, so
;;; the key code does not matter for a release.
(defun note-key (held-keys key-code scancode down-p)
  (let ((others (remove scancode held-keys :key #'car))
	(name (cdr (assoc key-code *held-key-names*))))
    (if (and down-p (not (null name)))
	(acons scancode name others)
	others)))

;;; Add the modifier Hyper to MODIFIERS if such a key is down.  In many
;;; layouts, it sets the same modifier of the window system as Super, and
;;; SDL then says that Super is down.
(defun complete-modifiers (modifiers held-keys)
  (cond ((null (rassoc :hyper held-keys))
	 modifiers)
	((null (rassoc :super held-keys))
	 (logior +mod-hyper+ (logandc2 modifiers +mod-gui+)))
	(t
	 (logior +mod-hyper+ modifiers))))

;;; Return the modifiers that select which character a key gives.  Caps Lock
;;; is for writing, so it does not count together with a modifier that makes
;;; a shortcut of the key.
(defun level-modifiers (modifiers)
  (logand modifiers
	  (logior +mod-shift+ +mod-mode+ +mod-level-5+ +mod-num+
		  (if (logtest modifiers (logior +mod-control+ +mod-alt+
						 +mod-gui+ +mod-hyper+))
		      0
		      +mod-caps+))))

;;; Keys that do not correspond to any character.  The value is the
;;; first element of the keystroke, or NIL for a key that does not
;;; give a keystroke at all, such as a modifier key.  For a key of the
;;; keypad with two meanings, it is a CONS of the one with Num Lock and the
;;; one without.
(defparameter *special-keys*
  (let ((table (make-hash-table)))
    (flet ((add (scancode value)
	     (setf (gethash (logior +scancode-mask+ scancode) table) value)))
      (loop for scancode from #x3a to #x45
	    for number from 1
	    do (add scancode (intern (format nil "F~d" number) '#:keyword)))
      (loop for (scancode value)
	      in '((#x46 :print-screen) (#x48 :pause) (#x49 :insert)
		   (#x4a :home) (#x4b :page-up) (#x4d :end) (#x4e :page-down)
		   (#x4f :right) (#x50 :left) (#x51 :down) (#x52 :up)
		   (#x54 #\/) (#x55 #\*) (#x56 #\-) (#x57 #\+)
		   (#x58 #\Return) (#x59 (#\1 . :end)) (#x5a (#\2 . :down))
		   (#x5b (#\3 . :page-down)) (#x5c (#\4 . :left))
		   (#x5d (#\5 . nil)) (#x5e (#\6 . :right))
		   (#x5f (#\7 . :home)) (#x60 (#\8 . :up))
		   (#x61 (#\9 . :page-up)) (#x62 (#\0 . :insert))
		   (#x63 (#\. . #\Rubout)) (#x65 :menu) (#x76 :menu))
	    do (add scancode value)))
    table))

;;; Return the keystroke for KEY-CODE and MODIFIERS, or NIL if they do
;;; not give a keystroke.  A keystroke is a list.  Its first element
;;; is a character, or a keyword symbol for a key that does not
;;; correspond to a character.  The remaining elements are the names
;;; of the modifiers.  This function accepts any arguments.
(defun decode-key (key-code modifiers)
  (let ((num-lock-p (and (integerp modifiers) (logtest +mod-num+ modifiers)))
	(key (cond ((not (typep key-code '(integer 1)))
		    nil)
		   ((logtest +scancode-mask+ key-code)
		    (values (gethash key-code *special-keys*)))
		   ((and (< key-code char-code-limit)
			 (not (<= #xd800 key-code #xdfff)))
		    (code-char key-code))
		   (t
		    nil))))
    (when (consp key)
      (setf key (if num-lock-p (car key) (cdr key))))
    (if (null key)
	nil
	(cons key (modifier-names modifiers)))))

;;; Return what the application can know about a key in addition to its
;;; keystroke, as initialization arguments of a KEY-EVENT.  PLAIN and SHIFTED
;;; are the key codes that the key gives without any modifier and with the
;;; shift key.  The scancodes of SDL are the ones of USB for the keys that
;;; are there.
(defun key-data (scancode plain shifted modifiers)
  (list :physical-key (if (<= 4 scancode 231) scancode nil)
	:base-key (or (cdr (assoc plain *modifier-keys*))
		      (first (decode-key plain 0)))
	:shifted-key (if (logtest +scancode-mask+ shifted)
			 nil
			 (first (decode-key shifted 0)))
	:held-modifiers (held-modifier-names modifiers)))

;;; The button codes of this backend are the ones that the X Window
;;; System uses.  Buttons 1, 2, and 3 are the left, the middle, and
;;; the right button.  Buttons 4 to 7 are generated by the scroll
;;; wheel: up, down, left, and right.  Buttons 8 and 9 are the two
;;; extra buttons that some mice have.  This function accepts any
;;; arguments.
(defun decode-button (button-code modifiers)
  (cons (if (typep button-code '(integer 1 9))
	    (aref #(:button-1 :button-2 :button-3 :button-4 :button-5
		    :button-6 :button-7 :button-8 :button-9)
		  (1- button-code))
	    :button-other)
	(modifier-names modifiers)))
