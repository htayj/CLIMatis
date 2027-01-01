(cl:in-package #:clim3-gadgets)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; What an update does with gadgets.  See the directory Update.
;;;
;;; The value of a gadget is a description: the data of the application
;;; decides.  What a gadget does is not visible by itself.

(defmethod clim3-ext:slot-roles append ((zone value-gadget))
  '((%value :object) (%on-change :invisible) (%on-drag :invisible)))

(defmethod clim3-ext:slot-roles append ((zone release-action))
  '((%action :invisible)))

;;; These slots follow the pointer and the focus.

(defmethod clim3-ext:slot-roles append ((zone highlight-mixin))
  '((%highlighted-p :derived)))

(defmethod clim3-ext:slot-roles append ((zone focus-mixin))
  '((%focused-p :derived)))

(defmethod clim3-ext:slot-roles append ((zone release-mixin))
  '((%armed-button :derived) (%armed-gesture :derived) (%entered-p :derived)))

(defmethod clim3-ext:slot-roles append ((zone bar-control))
  '((%grab :derived)))

(defmethod clim3-ext:slot-roles append ((zone draggable-scrollbar))
  '((%anchor :derived) (%scroll-position-before :derived)
    (%dragged-to :derived) (%expected-geometry :derived)))

(defmethod clim3-ext:slot-roles append ((zone slider))
  '((%value-before :derived) (%dragged-value :derived)
    (%client-value :derived) (%position-before :derived)
    (%value-text :invisible) (%value-wrap :derived)))

;;; The zone that shows the highlight is the same as long as the gadget is.

(defmethod clim3-ext:slot-roles append ((zone button))
  '((%highlight-wrap :derived)))

(defmethod clim3-ext:slot-roles append ((zone butcon))
  '((%highlight-wrap :derived)))

;;; The menus are made when they are opened.

(defmethod clim3-ext:slot-roles append ((zone menu-bar))
  '((%command-table :invisible) (%headings :derived)
    (%open-heading :derived) (%marked-heading :derived)))

(defmethod clim3-ext:slot-roles append ((zone menu-heading))
  '((%menu :invisible)))

(defmethod clim3-ext:take-over ((old menu-bar) new)
  (let ((position (or (position (marked-heading old) (headings old)) 0)))
    (setf (headings old)
	  (mapcar #'clim3-ext:successor (headings new)))
    (setf (marked-heading old)
	  (if (member (marked-heading old) (headings old))
	      (marked-heading old)
	      (or (nth position (headings old)) (first (headings old)))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Choices.
;;;
;;; The zones of two items correspond to each other if the items are the
;;; same according to the test.  So the zone of an item that is still there
;;; stays, and it gets the new label.

(defmethod clim3-ext:slot-roles append ((zone choice))
  '((%items :derived) (%item-zones :derived) (%item-table :derived)
    (%cursor :derived)))

(defmethod clim3-ext:slot-roles append ((zone item-zone))
  '((%item :object) (%index :derived)))

(defmethod clim3-ext:slot-roles append ((zone list-box))
  '((%rows :derived) (%scroller :derived) (%range-start :derived)))

;;; The menu of an option pane finds out by itself whether it is outdated.
(defmethod clim3-ext:slot-roles append ((zone option-pane))
  '((%deck :derived) (%open-layer :derived)))

(defmethod clim3-ext:slot-roles append ((zone option-label))
  '((%item :object) (%index :derived)))

;;; Two items can be EQUAL and still not be the same, so an item can not be
;;; the key of its zone.
(defun give-keys (old new)
  (loop for zone across (item-zones old)
	for index = (item-index new (item zone))
	do (unless (null index)
	     (let ((new-zone (aref (item-zones new) index)))
	       (when (null (clim3:key new-zone))
		 (setf (clim3:key new-zone) (clim3:key zone))))))
  (loop for zone across (item-zones new)
	do (when (null (clim3:key zone))
	     (setf (clim3:key zone) (make-symbol "ITEM")))))

(defmethod clim3-ext:visit-children :before ((old choice) new)
  (loop for zone across (item-zones old)
	do (when (null (clim3:key zone))
	     (setf (clim3:key zone) (make-symbol "ITEM"))))
  (give-keys old new))

;;; Return the new index of the item zone that had the index INDEX, or the
;;; index that is closest to it if that zone is gone.
(defun moved-index (index old-zones new-zones)
  (let ((position (if (< index (length old-zones))
		      (position (aref old-zones index) new-zones :test #'eq)
		      nil)))
    (or position (max 0 (min index (1- (length new-zones)))))))

(defmethod clim3-ext:take-over ((old choice) new)
  (let ((old-zones (item-zones old))
	(new-zones (map 'vector #'clim3-ext:successor (item-zones new))))
    (setf (slot-value old '%items) (items new))
    (setf (item-table old) (item-table new))
    (setf (item-zones old) new-zones)
    (loop for zone across new-zones
	  for index from 0
	  do (setf (index zone) index))
    (setf (cursor old) (moved-index (cursor old) old-zones new-zones))
    (list old-zones new-zones)))

(defmethod clim3-ext:take-over ((old list-box) new)
  (declare (ignore new))
  (destructuring-bind (old-zones new-zones) (call-next-method)
    (setf (range-start old)
	  (moved-index (range-start old) old-zones new-zones))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Text controls.
;;;
;;; The zones inside belong to the control.  If the client gives the value
;;; that it has given before, or that it has been told since, then the text
;;; stays, and so does everything that the user has done.  Any other value
;;; replaces the text, and the user can undo that.

(defmethod clim3-ext:own-children-p ((zone text-control))
  t)

(defmethod clim3-ext:slot-roles append ((zone text-control))
  '((%content :derived) (%edit-table :invisible)
    (%replaces-marked-text-p :invisible) (%on-selection-change :invisible)
    (%known-value :derived) (%correctable-p :derived)
    (%known-dimensions :derived) (%marked-range :derived) (%showing-prompt-p :derived)
    (%wrong-marks :derived) (%composition :derived)
    (%row-end-position :derived)
    (%caret-on-p :derived) (%blink-timer :derived)
    (%anchor :derived) (%drag-timer :derived)))

(defmethod clim3-ext:slot-roles append ((zone text-field))
  '((%line :derived) (%annotations :derived) (%on-activate :invisible)))

(defmethod clim3-ext:slot-roles append ((zone text-editor))
  '((%rows :derived) (%view :derived) (%goal-hpos :derived)
    (%wraps-p :derived)))

;;; These zones are parts of a control.
(defmethod clim3-ext:slot-roles append ((zone edit-line))
  '((%control :derived) (%chars :derived) (%offset :derived)
    (%measured :derived) (%rows :derived)))

(defmethod clim3-ext:slot-roles append ((zone text-rows))
  '((%control :derived)))

(defmethod clim3-ext:slot-roles append ((zone text-view))
  '((%control :derived) (%shown-before :derived)
    (%top-position :derived) (%top-distance :derived)
    (%top-noted-p :derived)))

;;; The text is in the buffer, and it is only state if the client has not
;;; given it back as the value.
(defmethod clim3-ext:stateful-p ((old text-control) new)
  (or (call-next-method)
      (string/= (value old) (or (slot-value old '%value) ""))))

;;; A value that corrects what the user has done is undone together with it.
(defun take-value (control)
  (let ((given (or (slot-value control '%value) "")))
    (unless (string= given (known-value control))
      (let ((*told-control* (if (correctable-p control) control nil)))
	(setf (value control) given)))
    (setf (correctable-p control) nil)))

;;; The range is one of the value that is given together with it.  If that
;;; is not the text, then a range that was given before has moved with it.
(defun take-wrong-range (control)
  (let ((given (slot-value control '%wrong-range)))
    (when (or (not (equal given (marked-range control)))
	      (and (not (null given))
		   (string= (or (slot-value control '%value) "")
			    (value control))))
      (setf (wrong-range control) given))))

(defgeneric described-dimensions (control))

(defmethod described-dimensions ((control text-field))
  (list (text-style control) (columns control)))

(defmethod described-dimensions ((control text-editor))
  (list (text-style control) (columns control) (shown-row-count control)
	(prompt control)))

(defmethod clim3-ext:take-over ((old text-control) new)
  (declare (ignore new))
  (take-value old)
  (take-wrong-range old)
  (update-prompt-metrics old)
  (let ((dimensions (list (editable-p old) (described-dimensions old))))
    (unless (equal dimensions (known-dimensions old))
      (setf (known-dimensions old) dimensions)
      (forget-text-dimensions old)))
  (note-activity old))

(defmethod clim3-ext:take-over :after ((old text-editor) new)
  (declare (ignore new))
  (update-wrapping old))
