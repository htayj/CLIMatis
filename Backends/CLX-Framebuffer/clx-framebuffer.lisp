(in-package #:clim3-clx-framebuffer)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Counting clicks.  The X Window System only reports each press.

;;; The longest time in milliseconds, and the longest distance in pixels
;;; in each dimension, between two presses of a multiple click.
(defparameter *click-milliseconds* 500)
(defparameter *click-distance* 5)

(defstruct click-counter
  (count 0)
  (window nil)
  (button nil)
  (time 0)
  (hpos 0)
  (vpos 0))

;;; Take note of a press of BUTTON and return its click count.  TIME is
;;; the one of the X server, which starts again at 0 after 2^32
;;; milliseconds.
(defun count-click (counter window button time hpos vpos)
  (setf (click-counter-count counter)
	(if (and (eql window (click-counter-window counter))
		 (eql button (click-counter-button counter))
		 (<= (ldb (byte 32 0) (- time (click-counter-time counter)))
		     *click-milliseconds*)
		 (<= (abs (- hpos (click-counter-hpos counter)))
		     *click-distance*)
		 (<= (abs (- vpos (click-counter-vpos counter)))
		     *click-distance*))
	    (1+ (click-counter-count counter))
	    1))
  (setf (click-counter-window counter) window
	(click-counter-button counter) button
	(click-counter-time counter) time
	(click-counter-hpos counter) hpos
	(click-counter-vpos counter) vpos)
  (click-counter-count counter))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The port.

(defclass clx-framebuffer-port (clim3-framebuffer:framebuffer-port connection)
  ((%display :accessor display)
   ;; What the reader waits for.  CLX closes the socket itself when some thread
   ;; meets the end of it, and then its number can belong to something else.
   (%descriptor :initform nil :accessor descriptor)
   (%screen :accessor screen)
   (%root :accessor root)
   (%white :accessor white)
   (%black :accessor black)
   ;; Maps names of cursors to X cursors.
   (%cursors :initform (make-hash-table) :reader cursors)
   (%click-counter :initform (make-click-counter) :reader click-counter)
   ;; The names of the lowest bits of a modifier mask.
   (%modifier-names :initform (bit-names '()) :accessor modifier-names)
   ;; The mask of the modifiers that Num Lock sets.
   (%num-lock :initform 0 :accessor num-lock)))

(defun socket-descriptor (display)
  (sb-sys:fd-stream-fd (xlib::display-input-stream display)))

;;; With the lock, interrupts are disabled, and then SBCL does not want
;;; anybody to wait without a timeout.
(defun wait-for-reply (display timeout)
  (if (null timeout)
      (loop for result = (xlib::buffer-input-wait-default display 1)
	    while (eq result :timeout)
	    finally (return result))
      (xlib::buffer-input-wait-default display timeout)))

;;; The number of seconds after which a reply that has begun and does not end
;;; counts as a lost connection.
(defparameter *reply-seconds* 60.0)

(defmethod clim3:make-port ((display-server (eql :clx-framebuffer)))
  (let ((port (make-instance 'clx-framebuffer-port)))
    (setf (display port) (xlib:open-default-display))
    (setf (xlib::display-input-wait-function (display port)) #'wait-for-reply)
    (setf (sb-impl::fd-stream-timeout (xlib::display-input-stream (display port)))
	  *reply-seconds*)
    (setf (xlib:display-after-function (display port))
	  #'xlib:display-finish-output)
    (setf (screen port) (car (xlib:display-roots (display port))))
    (setf (white port) (xlib:screen-white-pixel (screen port)))
    (setf (black port) (xlib:screen-black-pixel (screen port)))
    (setf (root port) (xlib:screen-root (screen port)))
    (find-modifier-names port)
    (setf (descriptor port) (sb-posix:dup (socket-descriptor (display port))))
    (start-reader port)
    port))

(clim3-ext:register-display-server
 :clx-framebuffer 10
 (lambda ()
   (let ((display (uiop:getenv "DISPLAY")))
     (and (not (null display)) (string/= display "")))))

(defclass clx-zone-entry (clim3-framebuffer:zone-entry)
  ((%gcontext :accessor gcontext)
   (%window :accessor window)
   (%generation :initform nil :accessor generation)
   (%image :initform nil :accessor image)))

(defmethod clim3-framebuffer:make-zone-entry
    ((port clx-framebuffer-port) zone)
  (make-instance 'clx-zone-entry :port port :zone zone))

(defmethod clim3-framebuffer:realize-zone-entry
    ((port clx-framebuffer-port) (entry clx-zone-entry) width height)
  (check-type width (unsigned-byte 16))
  (check-type height (unsigned-byte 16))
  (let ((done-p nil))
    (unwind-protect
	 (progn
	   (make-window port entry width height)
	   (setf done-p t))
      ;; What was made of a window that could not be made goes.
      (unless done-p
	(handler-case (discard-window port entry)
	  (error () nil))))))

(defun make-window (port entry width height)
  (unless (with-connection (port)
	    (setf (window entry)
		  (xlib:create-window :parent (root port)
				      :x 0 :y 0 :width width :height height
				      :class :input-output
				      :visual :copy
				      :background (white port)
				      :bit-gravity :north-west
				      :event-mask
				      '(:key-press :key-release
					:button-motion :button-press :button-release
					:enter-window :leave-window :focus-change
					:exposure
					:structure-notify
					:pointer-motion)))
	    (setf (generation entry)
		  (add-window port (xlib:window-id (window entry))))
	    (setf (xlib:wm-protocols (window entry)) '(:wm_delete_window))
	    (xlib:map-window (window entry))
	    (setf (gcontext entry)
		  (xlib:create-gcontext :drawable (window entry)
					:background (white port)
					:foreground (black port)))
	    t)
    (error "The connection to the X server is lost."))
  (setf (clim3-framebuffer:width entry) width
	(clim3-framebuffer:height entry) height))

;;; Destroy what ENTRY has with the X server.  Each part is forgotten when
;;; it is destroyed, so this can be called again after it was left.
(defun discard-window (port entry)
  (with-connection (port)
    (when (slot-boundp entry '%gcontext)
      (xlib:free-gcontext (gcontext entry))
      (slot-makunbound entry '%gcontext))
    (when (slot-boundp entry '%window)
      (xlib:destroy-window (window entry))
      (slot-makunbound entry '%window))
    (unless (null (generation entry))
      (remove-window port (generation entry))
      (setf (generation entry) nil))))

(defmethod clim3-framebuffer:destroy-zone-entry
    ((port clx-framebuffer-port) (entry clx-zone-entry))
  (discard-window port entry))

(defmethod clim3-framebuffer:lost-p ((entry clx-zone-entry))
  (connection-lost-p (clim3-framebuffer:port entry)))

;;; Old window managers only know the characters of ISO 8859-1.
(defun latin-1-codes (string)
  (map '(vector (unsigned-byte 8))
       (lambda (character)
	 (let ((code (char-code character)))
	   (if (< code 256) code (char-code #\?))))
       string))

;;; The elements of the property _NET_WM_ICON are the width, the height, and
;;; the pixels.
(defun icon-cardinals (icon)
  (concatenate '(vector (unsigned-byte 32))
	       (list (array-dimension icon 1) (array-dimension icon 0))
	       (sb-ext:array-storage-vector icon)))

;;; CLX fails in the middle of a request that is longer than the X server
;;; takes, so a long property is sent in pieces.
(defun put-property (port window name data type format)
  (let ((piece (floor (* 32 (- (xlib:display-max-request-length (display port)) 6))
		      format)))
    (loop for start from 0 by piece
	  for end = (min (length data) (+ start piece))
	  for mode = :replace then :append
	  do (xlib:change-property window name data type format
				   :mode mode :start start :end end)
	  while (< end (length data)))))

(defmethod clim3-framebuffer:update-entry-attributes
    ((port clx-framebuffer-port) (entry clx-zone-entry) title icon)
  (let* ((window (window entry))
	 (title (or title "CLIM3"))
	 (latin-1 (latin-1-codes title))
	 (utf-8 (sb-ext:string-to-octets title :external-format :utf-8))
	 (cardinals (if (null icon) nil (icon-cardinals icon))))
    (with-connection (port)
      (put-property port window :wm_name latin-1 :string 8)
      (put-property port window :_net_wm_name utf-8 :utf8_string 8)
      (if (null cardinals)
	  (xlib:delete-property window :_net_wm_icon)
	  (put-property port window :_net_wm_icon cardinals :cardinal 32)))))

(defmethod clim3-framebuffer:close-port ((port clx-framebuffer-port))
  (close-and-join port))

(defmethod shut-down ((port clx-framebuffer-port))
  (let ((descriptor (descriptor port)))
    (unless (null descriptor)
      (sb-alien:alien-funcall
       (sb-alien:extern-alien
	"shutdown" (function sb-alien:int sb-alien:int sb-alien:int))
       descriptor 2))))

(defmethod close-connection ((port clx-framebuffer-port))
  (sb-posix:close (shiftf (descriptor port) nil))
  (xlib:close-display (display port) :abort t))

;;; The numbers of the glyphs in the cursor font.
(defparameter *cursor-glyphs*
  '((:text . 152) (:pointer . 60) (:wait . 150) (:progress . 150)
    (:crosshair . 34) (:move . 52) (:not-allowed . 0)
    (:ew-resize . 108) (:ns-resize . 116)
    (:nwse-resize . 14) (:nesw-resize . 12)))

(defun find-cursor (port name)
  (let ((glyph (cdr (assoc name *cursor-glyphs*))))
    (if (null glyph)
	:none
	(or (gethash name (cursors port))
	    (setf (gethash name (cursors port))
		  (let ((font (xlib:open-font (display port) "cursor")))
		    (prog1 (xlib:create-glyph-cursor
			    :source-font font :source-char glyph
			    :mask-font font :mask-char (1+ glyph)
			    :foreground (xlib:make-color :red 0 :green 0 :blue 0)
			    :background (xlib:make-color :red 1 :green 1 :blue 1))
		      (xlib:close-font font))))))))

(defmethod clim3-ext:set-cursor
    ((port clx-framebuffer-port) window cursor)
  (let ((entry (clim3-framebuffer:find-zone-entry port window)))
    (unless (null entry)
      (let ((window (window entry)))
	(with-connection (port)
	  (setf (xlib:window-cursor window) (find-cursor port cursor)))))))

(defmethod clim3-framebuffer:present
    ((port clx-framebuffer-port) (entry clx-zone-entry) pixel-array)
  (let ((height (array-dimension pixel-array 0))
	(width (array-dimension pixel-array 1)))
    (unless (and (not (null (image entry)))
		 (eq (xlib:image-z-pixarray (image entry)) pixel-array))
      (setf (image entry)
	    (xlib:create-image :bits-per-pixel 32
			       :data pixel-array
			       :depth 24
			       :width width :height height
			       :format :z-pixmap)))
    (with-connection (port)
      (xlib:put-image (window entry) (gcontext entry) (image entry)
		      :x 0 :y 0 :width width :height height))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Keycodes, keysyms, etc.

;;; The keymap decides which modifiers Super and Hyper set.  The value of
;;; each name is its keysyms.
(defparameter *modifier-keysyms*
  '((:super #xffeb #xffec) (:hyper #xffed #xffee)))

(defconstant +num-lock-keysym+ #xff7f)

;;; Return a vector of the names of the 8 modifiers, with NIL for the ones
;;; that are ignored, such as those of the keys that lock.  KEYSYMS is a list
;;; with the keysyms of the keys that set each modifier.  If Super and Hyper
;;; share a modifier, nobody can tell them apart, and it is called Super.
(defun bit-names (keysyms)
  (let ((names (vector :shift nil :control :meta nil nil :super nil)))
    (loop for bit from 4 below 8
	  for bit-keysyms in (nthcdr 4 keysyms)
	  for (name) = (find-if (lambda (entry)
				  (intersection (rest entry) bit-keysyms))
				*modifier-keysyms*)
	  do (cond ((member +num-lock-keysym+ bit-keysyms)
		    (setf (aref names bit) nil))
		   ((not (null name))
		    (setf (aref names bit) name))))
    names))

(defparameter +shift-mask+      #b00000001)
(defparameter +lock-mask+       #b00000010)

;;; Any mask is accepted.  The bits above the lowest 8 are the ones of
;;; the buttons.
(defun decode-modifier-mask (port mask)
  (loop for name across (modifier-names port)
	for i from 0
	when (and (not (null name)) (logbitp i mask))
	  collect name))

;;; Return a mask of the modifiers that Num Lock sets.
(defun num-lock-mask (keysyms)
  (loop for bit from 3
	for bit-keysyms in (nthcdr 3 keysyms)
	sum (if (member +num-lock-keysym+ bit-keysyms) (ash 1 bit) 0)))

(defun find-modifier-names (port)
  (let ((keysyms
	  (loop for keycodes in (multiple-value-list
				 (xlib:modifier-mapping (display port)))
		collect (loop for keycode in keycodes
			      append (loop for index from 0 below 2
					   collect (xlib:keycode->keysym
						    (display port) keycode
						    index))))))
    (setf (modifier-names port) (bit-names keysyms)
	  (num-lock port) (num-lock-mask keysyms))))

;;; The first element of the keystroke for keysyms that are not character
;;; codes, or NIL if there is no keystroke.
(defparameter *special-keysyms*
  (let ((table (make-hash-table)))
    (loop for (keysym key)
	    in '((#xff08 #\Backspace) (#xff09 #\Tab) (#xfe20 #\Tab)
		 (#xff0d #\Return) (#xff8d #\Return) (#xff1b #\Escape)
		 (#xffff #\Rubout) (#xff50 :home) (#xff51 :left) (#xff52 :up)
		 (#xff53 :right) (#xff54 :down) (#xff55 :page-up)
		 (#xff56 :page-down) (#xff57 :end) (#xff63 :insert)
		 (#xff67 :menu) (#xff13 :pause) (#xff14 nil)
		 (#xff61 :print-screen)
		 ;; The keypad.
		 (#xff95 :home) (#xff96 :left) (#xff97 :up) (#xff98 :right)
		 (#xff99 :down) (#xff9a :page-up) (#xff9b :page-down)
		 (#xff9c :end) (#xff9d nil) (#xff9e :insert)
		 (#xff9f #\Rubout) (#xffaa #\*) (#xffab #\+) (#xffac #\,)
		 (#xffad #\-) (#xffae #\.) (#xffaf #\/) (#xffbd #\=))
	  do (setf (gethash keysym table) key))
    (loop for digit from 0 to 9
	  do (setf (gethash (+ #xffb0 digit) table) (digit-char digit)))
    (loop for number from 1 to 12
	  do (setf (gethash (+ #xffbd number) table)
		   (intern (format nil "F~d" number) '#:keyword)))
    table))

;;; The characters of keysyms that are older than Unicode.  Each element has the
;;; first keysym and the characters from there on, with a space where there is
;;; none.
(defparameter *legacy-characters*
  (loop with table = (make-hash-table)
	for (first characters)
	  in '((#x1a1 "Ą˘Ł ĽŚ  ŠŞŤŹ ŽŻ ą˛ł ľśˇ šşťź˝žżŔ  Ă ĹĆ Č Ę Ě  Ď")
	       (#x1d0 "ĐŃŇ  Ő  ŘŮ Ű  Ţ ŕ  ă ĺć č ę ě  ďđńň  ő  řů ű  ţ˙")
	       (#x2a1 "Ħ    Ĥ  İ ĞĴ    ħ    ĥ  ı ğĵ        ĊĈ")
	       (#x2d1 "    Ġ  Ĝ    ŬŜ      ċĉ              ġ  ĝ    ŭŝ")
	       (#x3a2 "ĸŖ ĨĻ   ĒĢŦ      ŗ ĩļ   ēģŧŊ ŋĀ      Į    Ė  Ī Ņ")
	       (#x3d2 "ŌĶ     Ų   ŨŪ ā      į    ė  ī ņōķ     ų   ũū")
	       (#x4a1 "。「」、・ヲァィゥェォャュョッーアイウエオカキクケコサシスセソタチツテトナニヌネノハヒフヘホマミ")
	       (#x4d1 "ムメモヤユヨラリルレロワン゛゜")
	       (#x6a1 "ђѓёєѕіїјљњћќґўџ№ЂЃЁЄЅІЇЈЉЊЋЌҐЎЏ")
	       (#x6c0 "юабцдефгхийклмнопярстужвьызшэщчъЮАБЦДЕФГХИЙКЛМНО")
	       (#x6f0 "ПЯРСТУЖВЬЫЗШЭЩЧЪ")
	       (#x7a1 "ΆΈΉΊΪ ΌΎΫ Ώ  ΅― άέήίϊΐόύϋΰώ     ΑΒΓΔΕΖΗΘΙΚΛΜΝΞΟΠ")
	       (#x7d1 "ΡΣ ΤΥΦΧΨΩ")
	       (#x7e1 "αβγδεζηθικλμνξοπρσςτυφχψω")
	       (#xaa9 "—– ␣ …‥⅓⅔⅕⅖⅗⅘⅙⅚℅  ‒〈.〉    ⅛⅜⅝⅞  ™☓ ◁▷○▯‘’“”℞‰′″")
	       (#xaf1 "†‡✓✗♯♭♂♀☎⌕℗‸‚„")
	       (#x13bc "ŒœŸ"))
	do (loop for char across characters
		 for keysym from first
		 do (unless (char= char #\Space)
		      (setf (gethash keysym table) char)))
	finally (return table)))

;;; Arabic, Hebrew, Thai, and Korean keysyms are in the same order as in
;;; Unicode.  Each element has the first keysym, the last one, and the code of
;;; the first character.
(defparameter *legacy-ranges*
  '((#x5ac #x5ac #x60c) (#x5bb #x5bb #x61b) (#x5bf #x5bf #x61f)
    (#x5c1 #x5da #x621) (#x5e0 #x5f2 #x640) (#xce0 #xcfa #x5d0)
    (#xda1 #xdda #xe01) (#xddf #xded #xe3f) (#xdf0 #xdf9 #xe50)
    (#xea1 #xed3 #x3131) (#x20ac #x20ac #x20ac)))

;;; Return the character that KEYSYM stands for, or NIL if it is a key without
;;; one, such as a dead key or a key for the volume.
(defun keysym-character (keysym)
  (cond ((or (<= #x20 keysym #x7e) (<= #xa0 keysym #xff))
	 (code-char keysym))
	((<= #x01000100 keysym #x0110ffff)
	 (let ((code (- keysym #x01000000)))
	   (if (<= #xd800 code #xdfff) nil (code-char code))))
	(t
	 (loop for (first last code) in *legacy-ranges*
	       when (<= first keysym last)
		 return (code-char (+ code (- keysym first)))
	       finally (return (values (gethash keysym *legacy-characters*)))))))

(defun decode-keysym (keysym)
  (multiple-value-bind (key found-p) (gethash keysym *special-keysyms*)
    (if found-p key (keysym-character keysym))))

(defun keycode-is-modifier-p (port keycode)
  (some (lambda (modifiers)
	  (member keycode modifiers))
	(multiple-value-list (xlib:modifier-mapping (display port)))))

;;; Caps Lock exchanges the two characters of the key of a letter, but not
;;; those of a shortcut.
(defun caps-lock-applies-p (port keysym modifiers)
  (let ((char (decode-keysym keysym)))
    (and (logtest +lock-mask+ modifiers)
	 (characterp char)
	 (both-case-p char)
	 (subsetp (decode-modifier-mask port modifiers) '(:shift)))))

(defun keypad-navigation-keysym-p (keysym)
  (<= #xff95 keysym #xff9f))

;;; Pause and Print Screen have Break and Sys Req as second keysyms, which
;;; Control and Alt select, and not Shift.
(defun first-keysym-only-p (keysym)
  (member keysym '(#xff13 #xff61)))

;;; KEYSYMS is a vector of the first two keysyms of a key.  As in the usual
;;; keymaps, only Num Lock selects the second one of a key of the keypad that
;;; has two meanings, and Shift is a modifier.
(defun decode-keysyms (port keysyms modifiers)
  (let ((first (aref keysyms 0))
	(second (aref keysyms 1)))
    (flet ((keystroke (keysym mask)
	     (let ((key (decode-keysym keysym)))
	       (if (null key)
		   nil
		   (cons key (decode-modifier-mask port mask))))))
      (cond ((keypad-navigation-keysym-p first)
	     (keystroke (if (logtest (num-lock port) modifiers) second first)
			modifiers))
	    ;; The keysym 0 means that Shift does not select another one.
	    ((or (= first second) (= second #xfe20) (zerop second)
		 (first-keysym-only-p first))
	     (keystroke first modifiers))
	    ((caps-lock-applies-p port first modifiers)
	     (keystroke (if (logtest +shift-mask+ modifiers) first second)
			(logandc2 modifiers +shift-mask+)))
	    ((logtest +shift-mask+ modifiers)
	     (keystroke second (logandc2 modifiers +shift-mask+)))
	    (t
	     (keystroke first modifiers))))))

(defmethod clim3-ext:standard-key-decoder
    ((port clx-framebuffer-port) keycode modifiers)
  (check-type keycode (unsigned-byte 8))
  (let ((keysyms (with-connection (port)
		   (if (keycode-is-modifier-p port keycode)
		       nil
		       (vector (xlib:keycode->keysym (display port) keycode 0)
			       (xlib:keycode->keysym (display port) keycode 1))))))
    (if (null keysyms)
	nil
	(decode-keysyms port keysyms modifiers))))

(defmethod clim3-ext:standard-button-decoder
    ((port clx-framebuffer-port) button-code modifiers)
  (cons (if (typep button-code '(integer 1 9))
	    (aref #(:button-1 :button-2 :button-3 :button-4 :button-5
		    :button-6 :button-7 :button-8 :button-9)
		  (1- button-code))
	    :button-other)
	(decode-modifier-mask port modifiers)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Events.

;;; The X server reports each step of the wheel as a press and a release
;;; of one of the buttons 4 to 7.
(defun wheel-button-p (button-code)
  (<= 4 button-code 7))

(defun button-press (port window button-code state time hpos vpos)
  (if (wheel-button-p button-code)
      (destructuring-bind (dx dy)
	  (ecase button-code
	    (4 '(0 -1)) (5 '(0 1)) (6 '(-1 0)) (7 '(1 0)))
	(list :scroll dx dy state hpos vpos dx dy))
      (list :button-press button-code state hpos vpos
	    (count-click (click-counter port)
			 window button-code time hpos vpos))))

;;; Take an event from the X server and queue it.  Return false if there is
;;; none.  What happens to it later does not ask the X server.
(defun read-event (port)
  (flet ((post (kind window &rest arguments)
	   (apply #'queue-event port kind (xlib:window-id window) arguments)
	   t))
    (xlib:event-case ((display port) :timeout 0 :force-output-p nil)
      (:key-press (window code state)
	(post :key-press window code state))
      (:key-release (window code state)
	(post :key-release window code state))
      (:button-press (window code state time x y)
	(post :button-press window code state time x y))
      (:button-release (window code state x y)
	(post :button-release window code state x y))
      ((:motion-notify :enter-notify) (window state x y)
	(post :motion window x y :modifiers state))
      (:leave-notify (window)
	(post :leave window))
      (:focus-in (window)
	(post :focus-in window))
      (:focus-out (window)
	(post :focus-out window))
      (:configure-notify (window width height)
	(post :resize window width height))
      (:client-message (window type data)
	(when (and (eq type :wm_protocols)
		   (eq (xlib:atom-name (display port) (aref data 0))
		       :wm_delete_window))
	  (post :close window))
	t)
      (:mapping-notify (request start count)
	(clim3-ext:post-event port (list :mapping nil request start count))
	t)
      (:exposure (window count)
	(when (zerop count)
	  (post :expose window))
	t)
      (t () t))))

;;; Return true if there will never be anything to read.  CLX does not tell
;;; the end of the file from having nothing to read when it does not wait.
(defun end-of-file-p (descriptor)
  (sb-alien:with-alien ((byte (array sb-alien:char 1)))
    (let ((count (sb-alien:alien-funcall
		  (sb-alien:extern-alien
		   "recv" (function sb-alien:long sb-alien:int (* sb-alien:char)
				    sb-alien:unsigned-long sb-alien:int))
		  descriptor (sb-alien:cast byte (* sb-alien:char)) 1
		  (logior sb-bsd-sockets-internal::msg-peek
			  sb-bsd-sockets-internal::msg-dontwait)))
	  (errno (sb-alien:get-errno)))
      (or (zerop count)
	  (and (minusp count)
	       (not (member errno (list sb-posix:eagain sb-posix:eintr))))))))

(defmethod read-events ((port clx-framebuffer-port))
  (loop while (read-event port))
  (not (or (xlib::display-dead (display port))
	   (end-of-file-p (descriptor port)))))

(defmethod wait-for-input ((port clx-framebuffer-port))
  (sb-sys:wait-until-fd-usable (descriptor port) :input nil nil))

;;; The keymap of CLX and the names of the modifiers.
(defgeneric change-keymap (port request start count))

(defmethod change-keymap ((port clx-framebuffer-port) request start count)
  (with-connection (port)
    (xlib:mapping-notify (display port) request start count)
    (find-modifier-names port)))

(defmethod clim3-framebuffer:event-entry ((port clx-framebuffer-port) event)
  (if (integerp (second event))
      (find (second event) (clim3-framebuffer:zone-entries port)
	    :key #'generation)
      (call-next-method)))

(defun decode-window-event (port entry event)
  (destructuring-bind (kind generation . arguments) event
    (case kind
      (:button-press
       (let ((decoded (apply #'button-press port generation arguments)))
	 (list* (first decoded) entry (rest decoded))))
      (:button-release
       (if (wheel-button-p (first arguments))
	   nil
	   (list* kind entry (append arguments '(1)))))
      (t
       (list* kind entry arguments)))))

(defmethod clim3-framebuffer:decode-event ((port clx-framebuffer-port) event)
  (cond ((integerp (second event))
	 (let ((entry (clim3-framebuffer:event-entry port event)))
	   (if (null entry)
	       nil
	       (decode-window-event port entry event))))
	((eq (first event) :mapping)
	 (apply #'change-keymap port (rest (rest event)))
	 nil)
	((eq (first event) :x-error)
	 (with-simple-restart (continue "Go on.")
	   (error (third event)))
	 nil)
	(t
	 event)))
