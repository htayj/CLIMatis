(cl:in-package #:clim3-gadgets)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Menu items.
;;;
;;; Client code describes an item as one of the following:
;;;
;;;   :DIVIDER                a line between two items
;;;   (LABEL . VALUE)
;;;   (LABEL . OPTIONS)       see below
;;;   any other object        the object is the value, and its printed
;;;                           representation is the label
;;;
;;; OPTIONS is a property list that starts with one of these keywords:
;;;
;;;   :VALUE       the value, by default the label
;;;   :ITEMS       a list of the items of a submenu
;;;   :ENABLED-P   false if the item can not be chosen
;;;   :KEYSTROKES  a sequence of keystrokes that does the same as the item,
;;;                or a string, which is shown beside the label

(defclass menu-item ()
  ((%label :initarg :label :reader label)
   (%value :initarg :value :reader item-value)
   (%submenu :initform '() :initarg :submenu :reader submenu)
   (%submenu-p :initform nil :initarg :submenu-p :reader submenu-p)
   (%enabled-p :initform t :initarg :enabled-p :reader item-enabled-p)
   (%keystrokes :initform nil :initarg :keystrokes :reader keystrokes)))

(defparameter *item-options* '(:value :items :enabled-p :keystrokes))

(defun make-menu-item (label &rest options
		       &key (value label) items (enabled-p t) keystrokes)
  (make-instance 'menu-item
    :label label :value value
    :submenu (parse-menu-items items)
    :submenu-p (not (eq (getf options :items options) options))
    :enabled-p enabled-p
    :keystrokes keystrokes))

(defun parse-menu-item (item)
  (cond ((eq item :divider)
	 item)
	((atom item)
	 (make-menu-item (princ-to-string item) :value item))
	((and (consp (rest item)) (member (second item) *item-options*))
	 (apply #'make-menu-item item))
	(t
	 (make-menu-item (first item) :value (rest item)))))

(defun parse-menu-items (items)
  (mapcar #'parse-menu-item items))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The names of keystrokes.

(defparameter *modifier-names*
  '((:control . "Ctrl+") (:meta . "Alt+") (:super . "Super+")
    (:hyper . "Hyper+") (:shift . "Shift+")))

(defun key-text (key modifiers)
  (cond ((eql key #\Escape) "Esc")
	((eql key #\Rubout) "Delete")
	((eql key #\Space) "Space")
	((not (characterp key))
	 (string-capitalize (substitute #\Space #\- (string key))))
	((not (graphic-char-p key)) (char-name key))
	((null modifiers) (string key))
	(t (string (char-upcase key)))))

;;; Return a string that says how to type SEQUENCE, a list of keystrokes.
(defun keystroke-text (sequence)
  (format nil "~{~a~^ ~}"
	  (loop for (key . modifiers) in sequence
		collect (format nil "~{~a~}~a"
				(loop for (modifier . name) in *modifier-names*
				      when (member modifier modifiers)
					collect name)
				(key-text key modifiers)))))

(defun item-key-text (item)
  (let ((keystrokes (keystrokes item)))
    (cond ((null keystrokes) "")
	  ((stringp keystrokes) keystrokes)
	  (t (keystroke-text keystrokes)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Entries and panels.
;;;
;;; An entry shows an item, and a panel shows the entries of one menu.
;;; The CURRENT entry of a panel is the one that is lit up.  It follows
;;; both the pointer and the keys.  So entries do not handle any event;
;;; the layer does that for all of them.

(defclass menu-entry (decorated gadget)
  ((%item :initarg :item :reader item)
   (%panel :initarg :panel :reader panel)
   (%boxed-p :initform :unknown :accessor boxed-label-p)))

(defmethod clim3-ext:slot-roles append ((zone menu-entry))
  '((%boxed-p :derived)))

(defclass submenu-mark (part)
  ()
  (:default-initargs :hsprawl (clim3-sprawl:sprawl 8 8 8)))

(defmethod clim3-ext:appearance ((zone submenu-mark))
  (role-ink (label-rendition (gadget zone) nil)))

(defmethod clim3-ext:looks-the-same-anywhere-p ((zone submenu-mark))
  t)

(defmethod clim3-ext:paint ((zone submenu-mark))
  (let ((middle (floor (clim3:height zone) 2)))
    (paint-triangle (list (cons 1 (- middle 4))
			  (cons 6 middle)
			  (cons 1 (+ middle 4)))
                    (clim3-ext:appearance zone))))

(defclass menu-panel (clim3:vbox)
  (;; The entries, from top to bottom.
   (%entries :initform '() :accessor entries)
   (%current :initform nil :accessor current)
   ;; The entry of another panel that this one belongs to, or NIL.
   (%opener :initform nil :initarg :opener :reader opener)
   ;; What HIDE-TRANSIENT-ZONE needs.
   (%transient :accessor transient)))

(defmethod backdrop-opacity ((entry menu-entry))
  (if (eq entry (current (panel entry))) 0.6 0))

;;; The same outline painter serves both treatments. Only the extent of
;;; its backdrop differs: the entire row or just the label's ink cell.
(defmethod feedback-treatment ((entry menu-entry))
  (let ((style (treatment :menu)))
    (if (eq style :boxed-label) :outline style)))

(defmethod feedback-ink ((entry menu-entry))
  (if (eq (feedback-treatment entry) :wash) (call-next-method)
      (role-ink 'clim3:menu-item)))

(defparameter *inverse-cell* (clim3:make-rendition :inverse-video t))

;;; A client can supply a paragraph, a presentation or any other text
;;; hierarchy as its label. Recolor that ink too, without reflowing it.
(defmethod clim3-text::feedback-ink ((entry menu-entry))
  (if (and (eq (feedback-treatment entry) :inverse)
           (eq entry (current (panel entry))))
      (role-ink (list 'clim3:menu-item *inverse-cell*))
      (call-next-method)))

(defmethod label-rendition ((entry menu-entry) role)
  (let ((role (or role 'clim3:menu-item)))
    (if (and (eq (feedback-treatment entry) :inverse)
             (eq entry (current (panel entry))))
        (append (if (listp role) role (list role)) (list *inverse-cell*))
        role)))

;;; The current item belongs to the panel, not to its text children.
;;; Both the key and pointer paths change it through this writer. Only
;;; the appearance changes; do not disturb the measured item positions.
(defmethod (setf current) :around (new (panel menu-panel))
  (let ((old (current panel)))
    (prog1 (call-next-method)
      (unless (eq old new)
        (labels ((notice (zone)
                   (clim3-zone::mark-changed zone)
                   (clim3-ext:map-over-children #'notice zone)))
          (when old (notice old))
          (when new (notice new)))))))

(defun entry-content (entry item)
  (metric-border
   :menu-padding
   (clim3:hbox*
    (metric-hframe :menu-edge)
    (clim3:hsnug (clim3:left (coerce-to-label (label item))))
    (if (keystrokes item) (metric-hframe :menu-gap nil :minimum)
        (metric-hframe :menu-empty-gap nil :minimum))
    (clim3:hsnug (clim3:right (text (item-key-text item))))
    (metric-hframe :menu-edge)
    (if (submenu-p item)
        (make-instance 'submenu-mark :gadget entry)
        (metric-hframe :menu-arrow)))))

;;; The system menu has no empty shortcut or arrow column. Reserve the
;;; outline even when the choice is not current, and keep any real hints
;;; outside it. CENTER gives the group its natural size in a full hit row.
(defun boxed-entry-content (entry item backdrop)
  (let* ((label (clim3:left (coerce-to-label (label item))))
         (inset (feedback-thickness entry))
         (cell (make-decorated 'decorated label inset inset (list backdrop))))
    (metric-border
     :menu-padding
     (clim3:center
      (clim3:hbox
       (append (list (metric-hframe :menu-edge) cell)
               (when (keystrokes item)
                 (list (metric-hframe :menu-gap) (text (item-key-text item))))
               (when (submenu-p item)
                 (list (make-instance 'submenu-mark :gadget entry)))
               (list (metric-hframe :menu-edge))))))))

(defmethod clim3-ext:refresh-rendition ((entry menu-entry))
  (let ((boxed-p (eq (treatment :menu) :boxed-label))
        (item (item entry)))
    (unless (eq boxed-p (boxed-label-p entry))
      ;; Only replace our own wrappers. A supplied presentation belongs to
      ;; the caller, and the panel and open submenus still refer to ENTRY.
      (unless (or (eq (boxed-label-p entry) :unknown) (stringp (label item)))
        (setf (clim3:child (clim3-ext:parent (label item))) nil))
      (let* ((backdrop (make-instance 'backdrop :gadget entry))
             (body (if boxed-p (boxed-entry-content entry item backdrop)
                       (entry-content entry item)))
             (cover (make-instance 'cover :gadget entry)))
        (setf (content entry) body
              (clim3:children entry) (if boxed-p (list body cover)
                                         (list body backdrop cover))
              (boxed-label-p entry) boxed-p)))))

(defun make-entry (panel item)
  (let ((entry (make-instance 'menu-entry :item item :panel panel
                              :enabled-p (not (null (item-enabled-p item))))))
    (clim3-ext:refresh-rendition entry)
    entry))

(defun divider ()
  (metric-border :divider-padding (metric-vframe :outline (theme-fill :outline))))

;;; Explicit titles ordinarily get a divider. A banner already has a rule.
(defclass menu-title-divider (clim3:vsnug) ())

(defmethod clim3-ext:refresh-rendition ((zone menu-title-divider))
  (cond ((eq (treatment :title) :banner)
         (when (clim3:child zone) (setf (clim3:child zone) nil)))
        ((null (clim3:child zone)) (setf (clim3:child zone) (divider)))))

(defun menu-title-divider ()
  (let ((zone (make-instance 'menu-title-divider)))
    (clim3-ext:refresh-rendition zone)
    zone))

(defun make-panel (items &key opener title)
  (let* ((panel (make-instance 'menu-panel :opener opener))
	 (zones (loop for item in items
		      collect (if (eq item :divider)
				  (divider)
				  (make-entry panel item)))))
    (setf (entries panel)
	  (remove-if-not (lambda (zone) (typep zone 'menu-entry)) zones))
    (setf (clim3:children panel)
          (if title
              (list* (title-strip title 'clim3:menu-heading) (menu-title-divider) zones)
              (let ((name (and opener (label (item opener)))))
                (cons (title-strip (if (stringp name) name "Menu")
                                   'clim3:menu-heading t)
                      zones))))
    panel))

;;; Return true if ENTRY can be chosen, or if it opens a submenu.
(defun usable-p (entry)
  (and (not (null entry)) (enabled-p entry)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The layer of a menu.
;;;
;;; The first panel is on top, and the last one is the menu itself.  The
;;; ones between them are submenus.
;;;
;;; If a button opened the menu, then the layer captures the pointer, so
;;; that the button can be released on an entry.  If the button is
;;; released before the pointer has moved, then the menu stays, and the
;;; next click chooses an entry.

(defclass menu-layer (transient-layer)
  ((%panels :initform '() :accessor panels)
   ;; The bar and the heading that the menu belongs to, or NIL.
   (%bar :initform nil :initarg :bar :reader bar-of)
   ;; Where the pointer was when the menu was opened, and when it last
   ;; moved.
   (%start :initform nil :accessor start)
   (%previous :initform nil :accessor previous)
   ;; True if the release of a button does something.
   (%armed-p :initform nil :accessor armed-p)
   ;; True if the buttons are up again after the press that opened the menu.
   (%released-p :initform nil :accessor released-p)
   ;; What the user has typed in order to find an entry.
   (%typed :initform "" :accessor typed)
   ;; The timer that scrolls while the pointer is on a strip, or NIL, and
   ;; that strip.
   (%timer :initform nil :accessor timer)
   (%strip :initform nil :accessor active-strip)))

;;; The bar decides what is beside a menu.  The functions return true if
;;; they have done something.

(defgeneric heading-event (bar layer event)
  (:method ((bar null) layer event)
    (declare (ignore layer event))
    nil))

(defgeneric go-to-next-menu (bar layer step)
  (:method ((bar null) layer step)
    (declare (ignore layer step))
    nil))

(defun open-panel (layer items &rest arguments
		   &key anchor side opener title)
  (declare (ignore anchor side))
  (let ((panel (make-panel items :opener opener :title title)))
    (setf (transient panel)
	  (apply #'show-transient-zone layer panel
		 (alexandria:remove-from-plist arguments :opener :title)))
    (push panel (panels layer))
    panel))

(defun close-panel (layer)
  (hide-transient-zone layer (transient (pop (panels layer)))))

(defun close-panels-above (layer panel)
  (loop until (or (null (panels layer)) (eq (first (panels layer)) panel))
	do (close-panel layer)))

(defun open-submenu (layer entry)
  (open-panel layer (submenu (item entry))
	      :anchor entry :side :right :opener entry))

(defun choose (layer entry)
  (leave-layer layer (item-value (item entry)) t))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The pointer.

;;; Several events can be handled before the zones are laid out.
(defun lay-out-panels (layer)
  (mapc #'clim3-ext:ensure-layout-valid (panels layer)))

(defun inside-zone-p (zone event)
  (multiple-value-bind (hpos vpos) (clim3:event-position event zone)
    (and (< -1 hpos (clim3:width zone))
	 (< -1 vpos (clim3:height zone)))))

;;; Return the panel that EVENT is in, or NIL.  The second value is the
;;; entry or the strip that EVENT is on, or NIL.
(defun find-target (layer event)
  (lay-out-panels layer)
  (let ((transient (clim3-ext:floating-at-p layer event)))
    (if (null transient)
	(values nil nil)
	(let ((panel (find transient (panels layer) :key #'transient))
	      (scroll (scroll-of transient)))
	  (values panel
		  (flet ((at-event-p (zone) (inside-zone-p zone event)))
		    (if (at-event-p (viewport scroll))
			(find-if #'at-event-p (entries panel))
			(find-if (lambda (zone)
				   (and (typep zone 'strip) (at-event-p zone)))
				 (clim3:children scroll)))))))))

(defmethod clim3-ext:press-parts ((layer menu-layer))
  (loop for panel in (panels layer)
	append (remove-if-not #'usable-p (entries panel))))

(defmethod clim3-ext:pressed-part ((layer menu-layer) event)
  (nth-value 1 (find-target layer event)))

(defun inside-triangle-p (point a b c)
  (flet ((side (p q)
	   (signum (- (* (- (car q) (car p)) (- (cdr point) (cdr p)))
		      (* (- (cdr q) (cdr p)) (- (car point) (car p)))))))
    (let ((sides (list (side a b) (side b c) (side c a))))
      (not (and (member 1 sides) (member -1 sides))))))

(defun event-place (event)
  (cons (clim3:event-hpos event) (clim3:event-vpos event)))

;;; Return true if the pointer moves towards the submenu that is on top.
;;; On the way, it can cross other entries, which must not close the
;;; submenu.
(defun approaching-submenu-p (layer event)
  (let* ((panel (first (panels layer)))
	 (transient (transient panel))
	 (previous (previous layer))
	 (place (event-place event)))
    (and (not (null (opener panel)))
	 (not (null previous))
	 (not (equal previous place))
	 (let* ((left (clim3:hpos transient))
		(right (+ left (clim3:width transient)))
		(top (clim3:vpos transient))
		(bottom (+ top (clim3:height transient)))
		(edge (cond ((<= (car previous) left) left)
			    ((>= (car previous) right) right)
			    (t nil))))
	   (and (not (null edge))
		(/= (car previous) (car place))
		(inside-triangle-p place previous
				   (cons edge top) (cons edge bottom)))))))

;;; Make ENTRY, which can be NIL, the current one of PANEL.
(defun point-at (layer panel entry)
  (setf (typed layer) "")
  (let ((submenu (find-if (lambda (other)
			    (and (not (null entry)) (eq (opener other) entry)))
			  (panels layer))))
    (close-panels-above layer (or submenu panel))
    (unless (null submenu)
      (setf (current submenu) nil))
    (setf (current panel) entry)
    (when (and (null submenu) (usable-p entry) (submenu-p (item entry)))
      (open-submenu layer entry))))

(defun stop-scrolling (layer)
  (unless (null (timer layer))
    (clim3:cancel (shiftf (timer layer) nil))))

(defparameter *scroll-interval* 1/20)

(defun start-scrolling (layer strip)
  (setf (active-strip layer) strip)
  (when (null (timer layer))
    (setf (timer layer)
	  (clim3:schedule layer *scroll-interval* :repeat *scroll-interval*))))

(defmethod clim3:handle-event ((layer menu-layer) (event clim3:timer-event))
  (let ((strip (active-strip layer)))
    (unless (clim3:scroll-by-units
	     (viewport (gadget strip)) :vertical :line (direction strip))
      (stop-scrolling layer)))
  t)

(defparameter *slop* 4)

(defun note-movement (layer event)
  (let ((start (start layer))
	(place (event-place event)))
    (when (or (null start)
	      (> (abs (- (car place) (car start))) *slop*)
	      (> (abs (- (cdr place) (cdr start))) *slop*))
      (setf (armed-p layer) t))))

(defun follow-pointer (layer event)
  (multiple-value-bind (panel target) (find-target layer event)
    (cond ((typep target 'strip)
	   (start-scrolling layer target))
	  (t
	   (stop-scrolling layer)
	   (cond ((null panel)
		  (or (heading-event (bar-of layer) layer event)
		      (setf (current (first (panels layer))) nil)))
		 ((and (not (eq panel (first (panels layer))))
		       (not (eq target (opener (first (panels layer)))))
		       (approaching-submenu-p layer event))
		  nil)
		 (t
		  (point-at layer panel target)))))))

(defmethod clim3:handle-event ((layer menu-layer) (event clim3:motion-event))
  (note-movement layer event)
  (when (armed-p layer)
    (follow-pointer layer event))
  (setf (previous layer) (event-place event))
  t)

(defmethod clim3:handle-event
    ((layer menu-layer) (event clim3:button-press-event))
  (setf (armed-p layer) t)
  (setf (released-p layer) nil)
  (multiple-value-bind (panel target) (find-target layer event)
    (cond ((and (null panel) (heading-event (bar-of layer) layer event))
	   nil)
	  ((null panel)
	   (dismiss layer))
	  ((typep target 'menu-entry)
	   (point-at layer panel target))))
  t)

;;; A release on something that can not be chosen leaves the menu open.
(defmethod clim3:handle-event
    ((layer menu-layer) (event clim3:button-release-event))
  (when (null (clim3:event-buttons event))
    (setf (released-p layer) t)
    (setf (start layer) nil)
    (stop-scrolling layer)
    (when (shiftf (armed-p layer) nil)
      (multiple-value-bind (panel target) (find-target layer event)
	(cond ((null panel)
	       (unless (heading-event (bar-of layer) layer event)
		 (dismiss layer)))
	      ((and (typep target 'menu-entry)
		    (usable-p target)
		    (not (submenu-p (item target))))
	       (choose layer target))))))
  t)

;;; After the wheel is turned, the entry under the pointer is another one.
(defmethod note-scrolled ((layer menu-layer) event)
  (follow-pointer layer event))

(defmethod clim3:handle-event ((layer menu-layer) (event clim3:scroll-event))
  (let ((panel (find-target layer event)))
    (unless (null panel)
      (clim3:handle-event (viewport (scroll-of (transient panel))) event)))
  t)

;;; The user has given up while a button was down.
(defmethod clim3:handle-event
    ((layer menu-layer) (event clim3:capture-lost-event))
  (unless (released-p layer)
    (dismiss-later layer (clim3-ext:client layer)))
  t)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The keyboard.

(defun show-current (panel entry)
  (setf (current panel) entry)
  (clim3:scroll-into-view entry))

;;; Go to the next entry that can be used, or to the previous one if STEP
;;; is -1.  After the last one comes the first one.
(defun step-current (panel step)
  (let* ((usable (remove-if-not #'usable-p (entries panel)))
	 (position (position (current panel) usable)))
    (unless (null usable)
      (show-current
       panel
       (nth (cond ((not (null position))
		   (mod (+ position step) (length usable)))
		  ((plusp step) 0)
		  (t (1- (length usable))))
	    usable)))))

(defun open-current (layer panel)
  (let ((entry (current panel)))
    (cond ((not (usable-p entry))
	   nil)
	  ((submenu-p (item entry))
	   (step-current (open-submenu layer entry) 1)
	   t)
	  (t
	   nil))))

(defun label-text (entry)
  (let ((label (label (item entry))))
    (if (stringp label) label "")))

;;; Return the next usable entry with a label that starts with PREFIX.
;;; The search starts at the current entry, or after it if there is only
;;; one character, so that typing it again finds the next one.
(defun find-entry (panel prefix)
  (let* ((entries (entries panel))
	 (rest (member (current panel) entries))
	 (start (if (= (length prefix) 1) (rest rest) rest)))
    (find-if (lambda (entry)
	       (and (usable-p entry)
		    (alexandria:starts-with-subseq
		     prefix (label-text entry) :test #'char-equal)))
	     (append start entries))))

(defun type-character (layer panel character)
  (loop for prefix in (list (concatenate 'string (typed layer)
					 (string character))
			    (string character))
	for entry = (find-entry panel prefix)
	do (unless (null entry)
	     (show-current panel entry)
	     (setf (typed layer) prefix)
	     (return))
	finally (setf (typed layer) "")))

(defun handle-menu-key (layer keystroke)
  (let ((panel (first (panels layer)))
	(submenu-p (not (null (rest (panels layer)))))
	(key (if (null (remove :shift (rest keystroke)))
		 (first keystroke)
		 nil)))
    (flet ((forget-typed () (setf (typed layer) "")))
      (cond ((and (eql key #\Space) (string= (typed layer) ""))
	     (setf key #\Return))
	    ((and (characterp key) (graphic-char-p key))
	     (type-character layer panel key)
	     (return-from handle-menu-key)))
      (forget-typed)
      (case key
	(:down (step-current panel 1))
	(:up (step-current panel -1))
	(:home (setf (current panel) nil)
	 (step-current panel 1))
	(:end (setf (current panel) nil)
	 (step-current panel -1))
	(:right (or (open-current layer panel)
		    (go-to-next-menu (bar-of layer) layer 1)))
	(:left (if submenu-p
		   (close-panel layer)
		   (go-to-next-menu (bar-of layer) layer -1)))
	(#\Return
	 (or (open-current layer panel)
	     (when (usable-p (current panel))
	       (choose layer (current panel)))))))))

(defmethod clim3:handle-event
    ((layer menu-layer) (event clim3:key-press-event))
  (cond ((null (clim3:event-keystroke event))
	 nil)
	((not (clim3:event-matches-p event :abort))
	 (stop-scrolling layer)
	 (handle-menu-key layer (clim3:event-keystroke event)))
	((null (rest (panels layer)))
	 (dismiss layer))
	(t
	 (close-panel layer)))
  t)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Function MENU-CHOOSE.

;;; Call OPEN with LAYER in order to open the menu, and let the user choose
;;; one of its items.  Return its value and T, or NIL and NIL.
(defun run-menu (window layer open)
  (let ((port (clim3-ext:parent window))
	(requests (or clim3-ext:*input-context*
		      clim3-presentation:*requests-behind-menu*)))
    (multiple-value-bind (value chosen-p)
	(call-with-transient-layer
	 port window layer
	 (lambda ()
	   (multiple-value-bind (hpos vpos)
	       (clim3-ext:pointer-position port window)
	     (unless (null hpos)
	       (setf (start layer) (cons hpos vpos))))
	   (funcall open layer)
	   (if (null (clim3-ext:pressed-buttons port window))
	       (setf (released-p layer) t)
	       (clim3-ext:capture-pointer port layer layer))
	   (let ((clim3-presentation:*requests-behind-menu* requests))
	     (clim3:event-loop port))
	   nil))
      (if chosen-p (values value t) (values nil nil)))))

(defun find-default (panel default test)
  (find-if (lambda (entry)
	     (and (usable-p entry)
		  (not (submenu-p (item entry)))
		  (funcall test default (item-value (item entry)))))
	   (entries panel)))

;;; Show a menu, and wait until the user has chosen an item.  Return the
;;; value of the item and T.  If the user dismisses the menu, return NIL
;;; and NIL.
;;;
;;; WINDOW is a window, or any zone inside it, and by default the window
;;; that the pointer is in.  HPOS and VPOS are relative to WINDOW, and by
;;; default the position of the pointer.  If ANCHOR is a zone in the window,
;;; the menu is below that zone instead.  LABEL is a string or a zone that is
;;; shown above the items.  If DEFAULT is given, the item with that value is
;;; lit up at the start.
(defun clim3:menu-choose
    (items &key window hpos vpos anchor label
	     (default nil default-p) (test #'eql))
  (let* ((root (transient-window (or window anchor)))
	 (zone (or window root)))
    (multiple-value-bind (pointer-hpos pointer-vpos)
	(clim3-ext:pointer-position (clim3-ext:parent root) zone)
      (multiple-value-bind (origin-hpos origin-vpos scale)
	  (multiple-value-call (lambda (root hpos vpos scale)
				 (declare (ignore root))
				 (values hpos vpos scale))
	    (clim3-ext:root-zone zone))
	(flet ((place (position pointer-position origin)
		 (floor (+ origin (* scale (or position pointer-position 0))))))
	  (let ((area (list (place hpos pointer-hpos origin-hpos)
			    (place vpos pointer-vpos origin-vpos)
			    1 1)))
	    (run-menu
	     root (make-instance 'menu-layer)
	     (lambda (layer)
	       (let* ((panel (open-panel layer (parse-menu-items items)
					 :anchor (or anchor area)
					 :side :below :title label))
		      (entry (if default-p
				 (find-default panel default test)
				 nil)))
		 (unless (null entry)
		   (clim3-ext:ensure-layout-valid panel)
		   (show-current panel entry)))))))))))
