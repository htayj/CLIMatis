(cl:in-package #:clim3-gadgets)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class OPTION-PANE.
;;;
;;; An option pane is a choice of one item that takes little room.  It
;;; shows the item that is selected, and the others are in a menu that is
;;; opened by the gesture :SELECT, by the space bar, by the return key, and
;;; by the arrow keys that go up and down.
;;;
;;; The pane is as large as its largest label, so that it keeps its size
;;; when the user chooses something else.

(defclass option-pane (choice clim3:visit highlight-mixin)
  ((%deck :accessor deck)
   ;; The layer of the menu while it is open, or NIL.
   (%open-layer :initform nil :accessor open-layer))
  (:default-initargs :mode :one))

;;; All labels are in the pane, but only the one of the selected item has a
;;; size that is not zero.
(defclass option-label (clim3:wrap)
  ((%item :initarg :item :reader item)
   ;; Compare offers without asking the client for labels during layout.
   (%label-string :initarg :label-string :reader label-string)
   (%index :initform 0 :accessor index)))

(defclass option-deck (clim3:pile)
  ((%pane :initarg :pane :reader pane)))

(defmethod clim3-ext:compute-hsprawl ((zone option-deck))
  (clim3-ext:map-over-children #'clim3-ext:ensure-hsprawl-valid zone)
  (setf (clim3-ext:hsprawl zone)
	(if (null (clim3:children zone))
	    (clim3-sprawl:sprawl 0 0 nil)
	    (clim3-sprawl:combine-by-maximum
	     (mapcar #'clim3:hsprawl (clim3:children zone))))))

(defmethod clim3-ext:compute-vsprawl ((zone option-deck))
  (clim3-ext:map-over-children #'clim3-ext:ensure-vsprawl-valid zone)
  (setf (clim3-ext:vsprawl zone)
	(if (null (clim3:children zone))
	    (clim3-sprawl:sprawl 0 0 nil)
	    (clim3-sprawl:combine-by-maximum
	     (mapcar #'clim3:vsprawl (clim3:children zone))))))

(defmethod clim3-ext:compute-vsprawl-for-width ((zone option-deck) width)
  (if (null (clim3:children zone))
      (clim3-sprawl:sprawl 0 0 nil)
      (clim3-sprawl:combine-by-maximum
       (mapcar (lambda (child) (clim3-ext:vsprawl-for-width child width))
	       (clim3:children zone)))))

(defun selected-index (pane)
  (first (selected-indexes pane)))

(defmethod clim3-ext:impose-child-layouts ((zone option-deck))
  (clim3-ext:map-over-children #'clim3-ext:ensure-hsprawl-valid zone)
  (let ((width (clim3:width zone))
	(height (clim3:height zone))
	(selected (selected-index (pane zone))))
    (dolist (child (clim3:children zone))
      (clim3-ext:vsprawl-for-width child width)
      (if (eql (index child) selected)
	  (impose-area child 0 0 width height)
	  (impose-area child 0 0 0 0)))))

;;; Only the label that the user sees is copied.
(defmethod clim3-text::text-of-children ((zone option-deck))
  (let ((shown (find (selected-index (pane zone)) (clim3:children zone)
		     :key #'index)))
    (if (null shown) "" (clim3-text::text-in-zone shown))))

(defclass option-mark (part)
  ()
  (:default-initargs :hsprawl (clim3-sprawl:sprawl 11 11 11)
		     :vsprawl (clim3-sprawl:sprawl 13 13 nil)))

(defmethod clim3-ext:appearance ((zone option-mark))
  (role-ink 'clim3:gadget-label))

(defmethod clim3-ext:looks-the-same-anywhere-p ((zone option-mark))
  t)

(defmethod clim3-ext:paint ((zone option-mark))
  (let ((middle (floor (clim3:height zone) 2))
        (color (role-ink 'clim3:gadget-label)))
    (paint-triangle (list (cons 0 (- middle 2))
			  (cons 5 (- middle 7))
			  (cons 10 (- middle 2)))
		    color)
    (paint-triangle (list (cons 0 (+ middle 2))
			  (cons 5 (+ middle 7))
			  (cons 10 (+ middle 2)))
		    color)))

(defmethod make-item-container ((choice option-pane))
  (setf (deck choice) (make-instance 'option-deck :pane choice))
  (metric-border
   :raise
   (metric-border
    :option-padding (clim3:hbox* (metric-hframe :option-padding)
                                 (deck choice)
                                 (metric-hframe :option-gap)
                                 (make-instance 'option-mark)
                                 (metric-hframe :item-padding)))))

(defmethod make-item-zone ((choice option-pane) item)
  (let ((label (funcall (label-function choice) item)))
    (make-instance 'option-label
      :item item :label-string (when (stringp label) label)
      :child (clim3:left (coerce-to-label label)))))

(defmethod arrange-item-zones ((choice option-pane) zones)
  (setf (clim3:children (deck choice)) zones))

;;; The parts are the ones of a button.
(defmethod initialize-instance :after ((pane option-pane) &key)
  (let ((base (theme-fill :foreground)))
    (setf (clim3:depth base) 200)
    (setf (clim3:children pane)
	  (append (clim3:children pane)
		  (list (raise)
			base
			(make-instance 'backdrop :gadget pane)
			(make-instance 'focus-mark :gadget pane))))))

(defmethod backdrop-opacity ((pane option-pane))
  (if (null (open-layer pane)) (call-next-method) 0.3))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The menu.

(defun option-items (pane)
  (loop for zone across (item-zones pane)
	for index from 0
	;; Only a zone needs a new instance for the menu.
	collect (make-menu-item (or (label-string zone)
				    (funcall (label-function pane) (item zone)))
				:value index)))

;;; The menu is closed when what it offers is not there any more.  A change
;;; that leaves the labels in the same order does not disturb the user.
(defclass option-layer (menu-layer)
  ((%pane :initarg :pane :reader pane)
   (%offered-items :initform '() :initarg :offered-items :accessor offered-items)
   (%offer :initform '() :accessor offer)
   ;; The layer is already detached when RUN-MENU returns.
   (%window :initarg :window :reader offer-window)
   (%outdated-p :initform nil :accessor outdated-p)))

(defun offer-stands-p (layer)
  (let* ((pane (pane layer))
	 (items (items pane))
	 (offered (offered-items layer)))
    (and (eq (clim3-ext:root-zone pane) (offer-window layer))
	 (not (null offered))
	 (= (length items) (length offered) (length (offer layer)))
	 ;; Like labels can stand for different objects.  The user chooses
	 ;; a row of the current pane, not the old object behind that row.
	 (loop for zone across (item-zones pane)
	       for old in offered
	       for entry in (offer layer)
	       for label = (label entry)
	       for text = (label-string zone)
	       always (if (stringp label)
			  (and text (string= text label))
			  (and (null text) (funcall (test pane) (item zone) old)))))))

;;; This happens each time the window is brought up to date.
(defmethod clim3-ext:impose-child-layouts :after ((layer option-layer))
  (unless (or (outdated-p layer) (offer-stands-p layer))
    (setf (outdated-p layer) t)
    (dismiss-later layer (clim3-ext:client layer))))

;;; The value is only changed when the menu is gone, because the client can
;;; transfer control.  The pane can have become inactive while the menu was
;;; open.
(defun choose-option (pane)
  (let* ((window (transient-window pane))
	 (layer (make-instance 'option-layer :window window :pane pane)))
    (multiple-value-bind (index chosen-p)
	(unwind-protect
	     (run-menu window layer
		       (lambda (layer)
			 ;; Releasing capture can change the pane's items.
			 (when (null (items pane)) (dismiss layer))
			 (setf (open-layer pane) layer
			       (offered-items layer) (items pane))
			 (let ((selected (selected-index pane))
			       (panel (open-panel layer (setf (offer layer) (option-items pane))
						  :anchor pane :side :below)))
			   (unless (null selected)
			     (clim3-ext:ensure-layout-valid panel)
			     (show-current panel
					   (nth selected (entries panel)))))))
	  (setf (open-layer pane) nil))
      ;; The menu can end before layout has noticed a changed offer.
      (when (and chosen-p (active-p pane) (not (outdated-p layer))
		 (offer-stands-p layer))
	(click-item pane index :select)))))

(defmethod click-item ((choice option-pane) index gesture)
  (declare (ignore gesture))
  (setf (cursor choice) index)
  (select-indexes choice (list index)))

(defmethod clim3:sensitive-p ((zone option-pane))
  (and (active-p zone) (not (null (items zone)))))

(defmethod clim3-ext:accepts-press-p ((zone option-pane) event)
  (and (clim3:event-matches-p event :select) (clim3:sensitive-p zone)))

(defmethod clim3:handle-event
    ((zone option-pane) (event clim3:button-press-event))
  (cond ((clim3-ext:accepts-press-p zone event)
	 (choose-option zone)
	 t)
	(t
	 (call-next-method))))

(defmethod handle-choice-key ((choice option-pane) keystroke)
  (cond ((member keystroke '((:down) (:up) (#\Space) (#\Return)) :test #'equal)
	 (choose-option choice)
	 t)
	(t
	 nil)))

(defun option-pane (items &key value (label #'princ-to-string) (test #'eql)
			    on-change (enabled-p t))
  (make-instance 'option-pane
    :items items :value value :label label :test test
    :on-change on-change :enabled-p enabled-p))
