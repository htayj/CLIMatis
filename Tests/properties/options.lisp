(cl:in-package #:clim3-properties)

;;; Option panes against a model: the items, the one that is selected, and the entry of
;;; the menu that is lit up. While the menu is open, the function that runs the
;;; operations is called again by the event loop of the menu.

(define-generator gen-option-operation () #'consp
  (frequency (6 (tuple :open (gen-member :click :down :up :space :return)))
             (6 (tuple :key (gen-member :down :up :home :end :return :space :escape)))
             (4 (tuple :pick (gen-natural)))
             (1 (tuple :outside))
             (2 (tuple :set (gen-natural)))
             (2 (tuple :items (gen-integer-in 0 12) (gen-integer-in 0 12)))
             (1 (tuple :same-items))
             (1 (tuple :enable (gen-boolean)))
             (1 (tuple :remove))))

(defun option-items-from (start count)
  (loop for number from start repeat count collect (format nil "Item ~D" number)))

(defun shown-option (pane)
  "The item with a label that has a size, or NIL. There is at most one."
  (let ((shown (remove-if (lambda (label) (zerop (* (clim3:width label) (clim3:height label))))
                          (coerce (clim3-gadgets::item-zones pane) 'list))))
    (holds (<= (length shown) 1))
    (and shown (clim3-gadgets::item (first shown)))))

(defproperty options.agree-with-model
    ((count (gen-integer-in 0 12)) (start (gen-natural))
     (operations (list (gen-option-operation))))
    (:suite :clim3.properties.options :cost :stateful)
  (let* ((told '())
         (expected-told '())
         (items (option-items-from 0 count))
         (selected (if (plusp count) (nth (mod start count) items) nil))
         (pane (clim3-gadgets:option-pane
                items :value (and selected (string-upcase selected)) :test 'equalp
                      :on-change (lambda (pane value)
                                   (declare (ignore pane))
                                   (push value told))))
         (holder (clim3:wrap (clim3:vsnug (clim3:hsnug pane))))
         (root (clim3:window (clim3:vbox* holder (clim3:sponge))))
         (enabled-p t)
         (here-p t)
         ;; A panel of the model of menus, or NIL.
         (panel nil))
    (with-window (entry root 300 400)
      (labels ((layer ()
                 (first (clim3-ext:layers root)))
               (choose (index)
                 (setf panel nil)
                 (when (and enabled-p here-p)
                   (let ((item (nth index items)))
                     (unless (equal item selected)
                       (setf selected item)
                       (push item expected-told)))))
               (check ()
                 (clim3-framebuffer:update-entry entry)
                 (handle-posted-events (clim3-framebuffer:port entry))
                 (holds (eq (null panel) (null (layer))))
                 (holds (equal selected (clim3-gadgets:value pane)))
                 (holds (equal told expected-told))
                 (when here-p
                   (holds (equal selected (shown-option pane))))
                 (when panel
                   (let* ((shown (first (open-panels entry)))
                          (zones (menu-entry-zones shown))
                          (current (model-panel-current panel)))
                     (holds (= (length zones) (length items)))
                     (holds (eql current
                                 (position (clim3-gadgets::current shown) zones)))
                     (when current
                       (holds (visible-place entry (nth current zones)))))))
               (open-menu (means)
                 (when (and here-p (null panel))
                   (when (and enabled-p items)
                     (setf panel (make-model-panel
                                  (loop for item in items collect (list :leaf t item)))
                           (model-panel-current panel)
                           (position selected items :test #'equal)))
                   (classify (if panel :opened :refused))
                   (cond ((eq means :click)
                          (click-zone entry pane))
                         (t
                          (clim3:focus pane)
                          (type-menu-key entry means)))
                   ;; The menu is closed, or there never was one.
                   (when (and here-p enabled-p items)
                     (holds (eq pane (clim3:focused-zone root))))))
               (perform (operation)
                 (destructuring-bind (kind &optional a b) operation
                   (ecase kind
                     (:open (open-menu a))
                     (:key
                      (when panel
                        (let ((current (model-panel-current panel)))
                          (case a
                            (:down (model-step panel 1))
                            (:up (model-step panel -1))
                            (:home (setf (model-panel-current panel) nil)
                             (model-step panel 1))
                            (:end (setf (model-panel-current panel) nil)
                             (model-step panel -1))
                            (:escape (setf panel nil))
                            (t (when current (choose current)))))
                        (type-menu-key entry a)))
                     (:pick
                      (when panel
                        (let* ((index (mod a (length items)))
                               (zone (nth index (menu-entry-zones
                                                 (first (open-panels entry))))))
                          (clim3:scroll-into-view zone)
                          (clim3-framebuffer:update-entry entry)
                          (choose index)
                          (click-visible-place entry zone))))
                     (:outside
                      (when panel
                        (setf panel nil)
                        (clim3-framebuffer:handle-pointer-position entry 290 390)
                        (clim3-framebuffer:handle-button-press entry 1 0)))
                     (:set
                      (setf selected (and items (nth (mod a (length items)) items))
                            (clim3-gadgets:value pane) selected))
                     (:items
                      (let ((new (option-items-from a b)))
                        (when panel
                          (classify (if (equal new items) :kept :closed)))
                        (unless (equal new items)
                          (setf panel nil))
                        (setf items new
                              selected (find selected new :test #'equal)
                              (clim3-gadgets:items pane) new)))
                     (:same-items
                      (setf (clim3-gadgets:items pane) (mapcar #'copy-seq items)))
                     (:enable
                      (setf enabled-p a
                            (clim3-gadgets:enabled-p pane) a))
                     (:remove
                      (setf (clim3:children holder) nil
                            here-p nil
                            panel nil)))))
               (run ()
                 (check)
                 (loop until (null operations)
                       do (perform (pop operations))
                          (check))))
        (let ((*twin-with-menu* #'run))
          (catch 'away (run)))))))

(defproperty options.keep-their-size ((count (gen-integer-in 1 20)) (value (gen-natural)))
    (:suite :clim3.properties.options)
  (let* ((items (loop for index below count
                      collect (make-string (1+ (mod (* 7 index) 11)) :initial-element #\w)))
         (items (remove-duplicates items :test #'string=))
         (pane (clim3-gadgets:option-pane items :test #'equal)))
    (with-window (entry (clim3:wrap pane) 200 40)
      (flet ((size ()
               (clim3-framebuffer:update-entry entry)
               (multiple-value-list (clim3:natural-size pane))))
        (let ((size (size)))
          (setf (clim3-gadgets:value pane) (nth (mod value (length items)) items))
          (holds (equal size (size)))
          ;; The widest label fits.
          (loop for label across (clim3-gadgets::item-zones pane)
                do (holds (<= (clim3-sprawl:size (clim3:hsprawl label))
                              (clim3-sprawl:size
                               (clim3:hsprawl (clim3-gadgets::deck pane)))))))))))

;;; The menu was opened on one description; the pane can be updated
;;; before the press reaches it, even before the next layout.
(defproperty options.only-the-current-offer-can-be-chosen
    ((change (gen-member :swap :rename :remove :zone :new-zone)) (second-p (gen-boolean)))
    (:suite :clim3.properties.options :cost :stateful)
  (let* ((a (copy-seq "one")) (b (copy-seq "one")) (told '())
         (items (list a b)) (changed-p nil))
    (labels ((label (item)
               (cond ((member change '(:zone :new-zone)) (clim3-gadgets:text item))
                     ((and changed-p (eq change :rename)) "two")
                     (t item)))
             (make-pane ()
               (clim3-gadgets:option-pane items :label #'label
                 :on-change (lambda (pane value) (declare (ignore pane)) (push value told)))))
      (let* ((pane (make-pane)) (holder (clim3:wrap pane)) (root (clim3:window holder)))
        (with-window (entry root 300 200)
          (let ((*twin-with-menu*
                  (lambda ()
                    (clim3-framebuffer:update-entry entry)
                    (type-menu-key entry (if second-p :end :home))
                    (setf changed-p t
                          items (case change
                                  (:swap (reverse items))
                                  (:remove (list a))
                                  (:new-zone (mapcar #'copy-seq items))
                                  (t items)))
                    (clim3:update holder (make-pane))
                    (holds (eq pane (clim3:child holder)))
                    (type-menu-key entry :return))))
            (clim3:focus pane)
            (type-menu-key entry :space))
          (if (member change '(:swap :zone))
              (progn (holds (= 1 (length told)))
                     (holds (eq (first told) (if second-p (second items) (first items)))))
              (holds (null told))))))))
