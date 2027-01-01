(cl:in-package #:clim3-gadgets)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The menu of a command table.

;;; Return the items of the menu of COMMAND-TABLE in the form that
;;; MENU-CHOOSE accepts.  The value of an item is an action.  An action that
;;; can not be supplied right now gives an item that is not enabled.
(defun command-table-items
    (command-table &optional (menu (clim3:command-table-menu command-table)))
  (loop for item in menu
	collect (cond ((eq item :divider)
		       item)
		      ((action-item-p item)
		       (destructuring-bind (label action) item
			 (list label :value action
				     :enabled-p (available-p action)
				     :keystrokes (clim3:action-keystrokes
						  command-table action))))
		      (t
		       (list (first item)
			     :items (command-table-items
				     command-table (rest item)))))))

;;; An item of a command table is an action if it has a second element that
;;; is not an item itself.
(defun action-item-p (item)
  (and (null (rest (rest item)))
       (not (eq (second item) :divider))
       (or (symbolp (second item))
	   (symbolp (first (second item))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class MENU-BAR.
;;;
;;; A menu bar shows the outermost items of the menu of a command table.
;;; An item with a submenu is a heading, which opens the submenu.  While it
;;; is open, the pointer and the arrow keys go to the other ones.  The value
;;; that the user chooses is an action, and it is supplied as if a button
;;; had been pressed.
;;;
;;; When the bar has the focus, the arrow keys go from one heading to the
;;; next, and the return key opens the submenu.

(defclass menu-bar (clim3:wrap gadget focus-mixin)
  ((%command-table :initarg :command-table :reader command-table)
   (%orientation :initarg :orientation :reader orientation)
   (%headings :initform '() :accessor headings)
   (%distant-parts :initform '() :accessor distant-parts)
   ;; The heading with the menu that is open, or NIL.
   (%open-heading :initform nil :accessor open-heading)
   ;; The heading that the next key is for.
   (%marked-heading :initform nil :accessor marked-heading)))

(defclass menu-heading (decorated clim3:visit highlight-mixin gadget)
  ((%bar :initarg :bar :reader bar-of)
   ;; The items as in the command table.
   (%menu :initarg :menu :reader menu)))

(defmethod label-rendition ((heading menu-heading) role)
  (or role 'clim3:menu-heading))

(defmethod marked-p ((heading menu-heading))
  (and (focused-p (bar-of heading))
       (eq heading (marked-heading (bar-of heading)))))

(defmethod backdrop-opacity ((heading menu-heading))
  (if (eq heading (open-heading (bar-of heading))) 0.6 (call-next-method)))

;;; An action in the bar itself.
(defclass bar-action (decorated release-action highlight-mixin)
  ((%bar :initarg :bar :reader bar-of)))

(defmethod label-rendition ((action bar-action) role)
  (or role 'clim3:menu-item))

(defmethod active-p ((heading menu-heading))
  (and (active-p (bar-of heading)) (call-next-method)))

(defmethod active-p ((zone bar-action))
  (and (active-p (bar-of zone)) (call-next-method)))

(defmethod clim3:accepts-focus-p ((zone bar-action))
  (and (clim3:accepts-focus-p (bar-of zone)) (call-next-method)))

;;; A cover for an action in the bar that does nothing when the bar itself
;;; is already dimmed.
(defclass bar-action-cover (cover) ())

(defmethod clim3-ext:appearance ((zone bar-action-cover))
  (if (dimmed-p (bar-of (gadget zone))) nil (call-next-method)))

(defmethod clim3-ext:looks-the-same-anywhere-p ((zone bar-action-cover))
  :clipped)

(defmethod clim3-paint:even-part ((zone bar-action-cover))
  (call-next-method))

(defmethod clim3-ext:paint ((zone bar-action-cover))
  (unless (dimmed-p (bar-of (gadget zone)))
    (call-next-method)))

(defun decorate-bar-zone (zone label)
  (let ((content (metric-border :menu-padding
                                (clim3:hbox* (metric-hframe :bar-edge)
                                             (clim3:left (coerce-to-label label))
                                             (metric-hframe :bar-edge)))))
    (setf (content zone) content)
    (setf (clim3:children zone)
	  (append (list content
			(make-instance 'backdrop :gadget zone)
			(make-instance 'focus-mark :gadget zone))
		  (if (typep zone 'menu-heading)
		      '()
		      (list (make-instance 'bar-action-cover :gadget zone)))))
    zone))

(defun make-bar-zone (bar item)
  (cond ((eq item :divider)
	 (if (eq (orientation bar) :horizontal)
             (metric-hframe :bar-gap)
	     (divider)))
	((action-item-p item)
	 (decorate-bar-zone (make-instance 'bar-action
			      :bar bar :action (second item))
			    (first item)))
	(t
	 (decorate-bar-zone (make-instance 'menu-heading
			      :bar bar :menu (rest item))
			    (first item)))))

(defmethod initialize-instance :after ((bar menu-bar) &key)
  (let* ((zones (loop for item in (clim3:command-table-menu (command-table bar))
		      collect (make-bar-zone bar item)))
	 (box (if (eq (orientation bar) :horizontal)
		  (clim3:vsnug (clim3:hbox
				(append (mapcar #'clim3:hsnug zones)
					(list (clim3:sponge)))))
		  (clim3:vbox (mapcar #'clim3:vsnug zones))))
	 (frame (framed box :thickness 0 :background (themed-background)))
	 (cover (make-instance 'cover :gadget bar)))
    (setf (headings bar)
	  (remove-if-not (lambda (zone) (typep zone 'menu-heading)) zones))
    (setf (marked-heading bar) (first (headings bar)))
    (setf (clim3:children frame)
	  (append (clim3:children frame) (list cover)))
    (setf (distant-parts bar) (list cover))
    (setf (clim3:child bar) frame)))

(defun menu-bar (command-table &key (enabled-p t))
  (make-instance 'menu-bar
    :command-table command-table :orientation :horizontal
    :enabled-p enabled-p))

;;; Return a menu that is always there.  Its submenus are opened beside it.
(defun command-menu (command-table &key (orientation :vertical) (enabled-p t))
  (check-type orientation (member :horizontal :vertical))
  (make-instance 'menu-bar
    :command-table command-table :orientation orientation
    :enabled-p enabled-p))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Opening the menu of a heading.

(defun heading-items (heading)
  (parse-menu-items
   (command-table-items (command-table (bar-of heading)) (menu heading))))

(defun show-heading (layer heading items)
  (let ((bar (bar-of heading)))
    (setf (open-heading bar) heading)
    (setf (marked-heading bar) heading)
    (open-panel layer items
		:anchor heading
		:side (if (eq (orientation bar) :horizontal) :below :right))))

(defclass bar-layer (menu-layer)
  (;; Whether an action can be supplied depends on what is asked for when
   ;; the bar is used, so all items are made at that time.
   (%heading-items :initarg :heading-items :reader all-heading-items)))

;;; An update can replace the headings while a menu is open.
(defun known-headings (bar layer)
  (remove-if-not (lambda (heading) (assoc heading (all-heading-items layer)))
		 (headings bar)))

(defun switch-to-heading (layer heading)
  (loop until (null (panels layer))
	do (close-panel layer))
  (show-heading layer heading
		(rest (assoc heading (all-heading-items layer)))))

(defun open-menu (heading &key keyboard-p)
  (let ((bar (bar-of heading)))
    (multiple-value-bind (action chosen-p)
	(unwind-protect
	     (run-menu (transient-window heading)
		       (make-instance 'bar-layer
			 :bar bar
			 :heading-items (loop for heading in (headings bar)
					      collect (cons heading
							    (heading-items
							     heading))))
		       (lambda (layer)
			 (switch-to-heading layer heading)
			 (when keyboard-p
			   (step-current (first (panels layer)) 1))))
	  (setf (open-heading bar) nil))
      (when (and chosen-p (active-p bar))
	(perform action bar)))))

;;; Going over another heading opens its menu.  A press on the heading of
;;; the menu that is open closes it, and a release on any heading leaves
;;; everything as it is.
(defmethod heading-event ((bar menu-bar) layer event)
  (let ((heading (if (eq (clim3:event-window event) (clim3-ext:parent layer))
		     (find-if (lambda (heading) (inside-zone-p heading event))
			      (known-headings bar layer))
		     nil)))
    (cond ((null heading)
	   nil)
	  ((typep event 'clim3:button-release-event)
	   t)
	  ((not (eq heading (open-heading bar)))
	   (switch-to-heading layer heading)
	   t)
	  ((typep event 'clim3:button-press-event)
	   nil)
	  (t
	   (close-panels-above layer (first (last (panels layer))))
	   (setf (current (first (panels layer))) nil)
	   t))))

(defun neighbor (headings heading step)
  (nth (mod (+ (or (position heading headings) 0) step) (length headings))
       headings))

(defmethod go-to-next-menu ((bar menu-bar) layer step)
  (let ((headings (known-headings bar layer)))
    (when (and (eq (orientation bar) :horizontal) (not (null headings)))
      (switch-to-heading layer (neighbor headings (open-heading bar) step))
      (step-current (first (panels layer)) 1)
      t)))

(defmethod clim3:sensitive-p ((heading menu-heading))
  (active-p heading))

(defmethod clim3-ext:accepts-press-p ((heading menu-heading) event)
  (and (clim3:event-matches-p event :select) (clim3:sensitive-p heading)))

(defmethod clim3:handle-event
    ((heading menu-heading) (event clim3:button-press-event))
  (cond ((clim3-ext:accepts-press-p heading event)
	 (open-menu heading)
	 t)
	(t
	 (call-next-method))))

(defmethod clim3:handle-event ((bar menu-bar) (event clim3:key-press-event))
  (let ((heading (marked-heading bar))
	(keystroke (clim3:event-keystroke event)))
    (flet ((key-p (&rest keys)
	     (member keystroke keys :test #'equal)))
      (cond ((or (null heading) (not (active-p bar)))
	     (call-next-method))
	    ((key-p '(:left) '(:up))
	     (setf (marked-heading bar) (neighbor (headings bar) heading -1))
	     t)
	    ((and (key-p '(:down)) (eq (orientation bar) :vertical))
	     (setf (marked-heading bar) (neighbor (headings bar) heading 1))
	     t)
	    ((and (key-p '(:right)) (eq (orientation bar) :horizontal))
	     (setf (marked-heading bar) (neighbor (headings bar) heading 1))
	     t)
	    ((key-p '(:down) '(:right) '(#\Return) '(#\Space))
	     (open-menu heading :keyboard-p t)
	     t)
	    (t
	     (call-next-method))))))
