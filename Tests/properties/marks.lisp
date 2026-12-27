(cl:in-package #:clim3-properties)

;;; What a window shows when only the zones that are marked, and those that must be
;;; asked, are looked at. The reference is the same window after an update that does
;;; not believe any mark.

(defun complete-pixels (entry)
  (setf (clim3-framebuffer::hierarchy entry) nil)
  (clim3-framebuffer:update-entry entry)
  (copy-pixels entry))

(defun holds-complete (entry)
  "The window of ENTRY shows what it shows after a complete update."
  (let ((shown (copy-pixels entry)))
    (holds (equalp shown (complete-pixels entry)))))

(defun marks-believed-p (entry)
  "True if the port will believe the marks at the next update. The port finds that out
at that time, so it must not know it from here."
  (let ((known (clim3-framebuffer::marks-complete-p entry)))
    (prog1 (clim3-framebuffer::zones-to-ask-known-p
            entry (clim3-framebuffer::hierarchy entry))
      (setf (clim3-framebuffer::marks-complete-p entry) known))))

(defun holds-current (entry)
  "The zones in the window of ENTRY are what the port believes that they are.
In contrast to HOLDS-COMPLETE, the port goes on believing the marks, if it does."
  (when (typep (clim3-framebuffer:zone entry) 'clim3-ext:update-mixin)
    (holds-linked (clim3-framebuffer:zone entry)))
  (holds-nodes entry)
  (when (marks-believed-p entry)
    (let ((clim3:*port* (clim3-framebuffer:port entry)))
      ;; Some zones mark something whenever they are asked.
      (clim3-framebuffer::call-checking
       (lambda ()
         (clim3-framebuffer::check-entry entry (clim3-framebuffer::hierarchy entry)
                                         (clim3-framebuffer:width entry)
                                         (clim3-framebuffer:height entry)))
       entry))))

(defun holds-linked (zone)
  "Marking a zone stops at the first one that is listed, so all above it must be, too."
  (clim3-ext:map-over-children
   (lambda (child)
     (when (typep child 'clim3-ext:update-mixin)
       (when (clim3-zone::marked-p child clim3-zone::+listed+)
         (holds (member child (listed-children zone)))
         (holds (or (not (typep (clim3-ext:parent zone) 'clim3-ext:update-mixin))
                    (clim3-zone::marked-p zone clim3-zone::+listed+))))
       (holds-linked child)))
   zone))

(defun call-with-marks-window (root function &key (width 90) (height 70))
  (call-with-damage-window root width height 1
                           (lambda (entry)
                             (clim3-framebuffer:update-entry entry)
                             (funcall function entry))))

(defun color-tile (color &optional (width 12) (height 6))
  (clim3:brick width height (clim3:opaque (aref *zone-colors* (mod color 6)))))

;;; Nothing is looked at when nothing has changed

(defun plain-page ()
  (clim3:vbox
   (append (loop for i below 5
                 collect (clim3:hbox*
                          (clim3-gadgets:button (clim3-gadgets:text (format nil "~D" i))
                                                (constantly nil))
                          (clim3:center (color-tile i))
                          (clim3:paragraph "Some words")))
           (list (clim3:vscroll
                  (let ((tree (clim3:vtree)))
                    (dotimes (i 9 tree)
                      (clim3:insert-zone tree (color-tile i) i))))))))

(defproperty marks.an-idle-window-is-not-looked-at ((updates (gen-integer-in 1 3)))
    (:suite :clim3.properties.marks)
  (call-with-marks-window
   (clim3:window (plain-page))
   (lambda (entry)
     (loop repeat updates
           ;; To check that nothing has changed is to look at everything.
           do (let ((work (let ((clim3-ext:*check-noted-changes-p* nil))
                            (work-of-an-update entry))))
                (holds (every #'eql (list (getf work :layouts) (getf work :nodes-built)
                                          (getf work :nodes-compared)
                                          (getf work :zones-painted))
                              '(0 0 0 0))
                       "~S" work))))))

;;; Classes of an application with methods of their own. Nobody who has the classes of
;;; the library pays for them.

(defclass stubborn-scroll (clim3:scroll) ())
(defmethod clim3-ext:scrollable-p ((zone stubborn-scroll) orientation)
  (declare (ignore orientation))
  nil)

(defclass empty-tree (clim3:vtree) ())
(defmethod clim3:find-zone ((tree empty-tree) position)
  (declare (ignore position))
  nil)

;;; A zone of a class without marks makes the port update the window completely each time.
(defun markless-page ()
  (clim3:brick 5 5 (make-instance 'bare-leaf)))

(defproperty marks.a-mark-without-a-difference-paints-nothing
    ((color (gen-integer-in 0 5)) (depth (gen-integer-in 0 4)) (masked-p (gen-boolean))
     (believed-p (gen-boolean)))
    (:suite :clim3.properties.marks)
  (let* ((tile (color-tile color)) (root tile))
    (loop repeat depth do (setf root (clim3:border 1 root)))
    (call-with-marks-window
     (clim3:window
      (apply #'clim3:vbox* root (if believed-p (plain-page) (markless-page))
             (if masked-p
                 (list (clim3:masked clim3:+red+
                                     (make-array '(9 9) :element-type 'double-float
                                                        :initial-element 0.5d0)))
                 '())))
     (lambda (entry)
       (clim3-framebuffer:update-entry entry)
       (setf (clim3:depth tile) (clim3:depth tile))
       (holds (clim3-zone::changed-p (clim3-framebuffer:zone entry)))
       (let ((work (work-of-an-update entry)))
         (holds (not (clim3-zone::changed-p (clim3-framebuffer:zone entry))))
         (holds (zerop (getf work :zones-painted)) "~S" work)
         (holds (zerop (getf work :pixels-filled)) "~S" work))
       (holds-complete entry)))))

;;; The cover that dims a menu bar is not a child of the bar.

(defun page-with-a-menu-bar (vertical-p)
  (let ((table (clim3:make-command-table
                :commands '(probe-none)
                :menu '(("File" ("Open" probe-none)) ("Edit" ("Step" probe-none))))))
    (if vertical-p
        (clim3-gadgets:command-menu table)
        (clim3-gadgets:menu-bar table))))

(defproperty marks.a-menu-bar-is-dimmed-when-it-changes
    ((vertical-p (gen-boolean)) (changes (list (gen-boolean) :max-length 4)))
    (:suite :clim3.properties.marks)
  (let ((bar (page-with-a-menu-bar vertical-p)))
    (call-with-marks-window
     (clim3:window (clim3:top-left bar))
     (lambda (entry)
       (let ((clim3:*port* (clim3-framebuffer:port entry)))
         (dolist (cover (zones-in 'clim3-gadgets::cover bar))
           (holds (clim3-ext:changes-noted-p cover))))
       (let ((pixels (list t (copy-pixels entry))))
         (dolist (enabled-p changes)
           (setf (clim3-gadgets:enabled-p bar) enabled-p)
           (clim3-framebuffer:update-entry entry)
           (holds (eq (equalp (getf pixels t) (copy-pixels entry)) enabled-p))
           (holds-current entry)))
       (holds-complete entry)))))

(defproperty marks.only-marked-hierarchies-are-built ((descriptor (gen-update-zone)))
    (:suite :clim3.properties.marks)
  (let ((holder (clim3:wrap)) (*update-told* '()))
    (call-with-marks-window
     holder
     (lambda (entry)
       (handler-bind ((clim3:missing-key #'muffle-warning))
         (clim3:update holder (build-update descriptor)))
       (clim3-framebuffer:update-entry entry)
       (clim3-framebuffer:update-entry entry)
       (let ((work (work-of-an-update entry)))
         (holds (zerop (getf work :nodes-built)) "~S" work)
         (holds (zerop (getf work :zones-painted)) "~S" work))))))

;;; Zones of an application that depend on something outside, and that say nothing

(defvar *outside* 0)

(defclass looks-outside (clim3:standard-zone clim3-ext:atomic-mixin) ()
  (:default-initargs :hsprawl (clim3-sprawl:sprawl 12 12 12)
                     :vsprawl (clim3-sprawl:sprawl 6 6 6)))

(defmethod clim3-ext:appearance ((zone looks-outside))
  *outside*)

(defmethod clim3-ext:paint ((zone looks-outside))
  (clim3:paint-opaque (aref *zone-colors* (mod *outside* 6))))

(defclass opaque-looks-outside (clim3:opaque) ())

(defmethod clim3-ext:appearance ((zone opaque-looks-outside))
  (list *outside* (call-next-method)))

(defmethod clim3-ext:paint ((zone opaque-looks-outside))
  (clim3:paint-opaque (aref *zone-colors* (mod *outside* 6))))

(defclass lays-out-outside (clim3:wrap) ())

(defmethod clim3-ext:impose-child-layouts :after ((zone lays-out-outside))
  (setf (clim3-ext:hpos (clim3:child zone)) (mod *outside* 7)))

(defclass places-itself-outside (clim3:wrap) ())

(defmethod (setf clim3-ext:width) :after (width (zone places-itself-outside))
  (declare (ignore width))
  (setf (clim3-ext:hpos zone) (mod *outside* 7)))

(defclass wants-outside (clim3:wrap) ())

(defmethod clim3:hsprawl ((zone wants-outside))
  (let ((size (+ 5 (mod *outside* 9))))
    (clim3-sprawl:sprawl size size size)))

(defclass contains-outside (clim3:pile) ())

(defmethod clim3-ext:map-over-children (function (zone contains-outside))
  (let ((children (clim3:children zone)))
    (unless (null children)
      (funcall function (nth (mod *outside* (length children)) children)))))

(defmethod clim3-ext:map-over-children-top-to-bottom
    (function (zone contains-outside))
  (clim3-ext:map-over-children function zone))

(defmethod clim3-ext:map-over-children-bottom-to-top
    (function (zone contains-outside))
  (clim3-ext:map-over-children function zone))

(defclass scales-outside (clim3:wrap) ())

(defmethod clim3-ext:appearance :around ((zone scales-outside))
  (list (mod *outside* 2) (call-next-method)))

(defmethod clim3-ext:paint :after ((zone scales-outside))
  (when (oddp *outside*)
    (clim3:with-area (0 0 3 3)
      (clim3:paint-opaque (aref *zone-colors* 4)))))

(defun outside-zone (kind)
  (ecase kind
    (:look (make-instance 'looks-outside))
    (:library-look (clim3:brick 12 6 (make-instance 'opaque-looks-outside
                                                    :color (aref *zone-colors* 0))))
    (:layout (make-instance 'lays-out-outside :child (color-tile 1)))
    (:place (clim3:bboard* (make-instance 'places-itself-outside :child (color-tile 2))))
    (:sprawl (clim3:hsnug (make-instance 'wants-outside :child (color-tile 3))))
    (:children (make-instance 'contains-outside :children (list (color-tile 1) (color-tile 4))))
    (:mixed (make-instance 'scales-outside :child (color-tile 5)))))

(defparameter *outside-kinds*
  '(:look :library-look :layout :place :sprawl :children :mixed))

(defproperty marks.undeclared-classes-are-asked
    ((kinds (list (apply #'gen-member *outside-kinds*) :min-length 1 :max-length 4))
     (depth (gen-integer-in 0 3))
     (values (list (gen-integer-in 0 20) :min-length 1 :max-length 4)))
    (:suite :clim3.properties.marks)
  (let ((*outside* 0))
    (call-with-marks-window
     (let ((zone (clim3:hbox (loop for kind in kinds
                                   collect (outside-zone kind)
                                   collect (color-tile 0 3)))))
       (loop repeat depth do (setf zone (clim3:border 1 zone)))
       (clim3:wrap (clim3:vbox* zone (plain-page))))
     (lambda (entry)
       (dolist (value values)
         (setf *outside* value)
         (clim3-framebuffer:update-entry entry)
         (holds-current entry))
       (holds-complete entry)))))

;;; The decision about a zone changes

;;; It is believed until it gets methods of its own.
(defclass plain-opaque (clim3:opaque) ())
(clim3-ext:declare-changes-noted '(plain-opaque))

(defclass moody-button (clim3-gadgets:button) ())

(defmethod clim3-gadgets:active-p ((button moody-button))
  (evenp *outside*))

(defun add-outside-methods ()
  "Give PLAIN-OPAQUE methods that look outside, and return them."
  (flet ((add (function body)
           (let ((method (make-instance
                          'standard-method
                          :qualifiers '() :lambda-list '(zone)
                          :specializers (list (find-class 'plain-opaque))
                          :function (lambda (arguments next-methods)
                                      (declare (ignore arguments next-methods))
                                      (funcall body)))))
             (add-method function method)
             (cons function method))))
    (list (add #'clim3-ext:appearance (lambda () *outside*))
          (add #'clim3-ext:paint
               (lambda ()
                 (clim3:paint-opaque (aref *zone-colors* (mod *outside* 6))))))))

(defproperty marks.what-must-be-asked-can-change
    ((operations (list (gen-member :method :class :command :function :disable :enable)
                       :min-length 1 :max-length 6))
     (values (gen-integer-in 1 5)))
    (:suite :clim3.properties.marks)
  (let* ((*outside* 0)
         (clim3-ext:*input-context* '())
         (methods '())
         (button (clim3-gadgets:button (clim3-gadgets:text "Go") (constantly nil)))
         (holder (clim3:wrap button)))
    (flet ((replace-action (action)
             (unless (typep button 'moody-button)
               (clim3:update holder (clim3-gadgets:button (clim3-gadgets:text "Go") action))
               (setf button (clim3:child holder)))))
      (unwind-protect
           (call-with-marks-window
            (clim3:vbox* holder
                         (clim3:brick 12 6 (make-instance 'plain-opaque
                                                          :color (aref *zone-colors* 0))))
            (lambda (entry)
              (dolist (operation operations)
                (ecase operation
                  (:method (unless methods (setf methods (add-outside-methods))))
                  (:class (change-class button 'moody-button))
                  (:command (replace-action 'no-such-command))
                  (:function (replace-action (constantly t)))
                  (:disable (setf (clim3-gadgets:enabled-p button) nil))
                  (:enable (setf (clim3-gadgets:enabled-p button) t)))
                (clim3-framebuffer:update-entry entry)
                (holds-current entry)
                (incf *outside* values)
                (setf clim3-ext:*input-context*
                      (if (oddp *outside*)
                          (list (make-instance 'clim3:input-context
                                               :type (clim3:ptype 'integer) :tag nil))
                          '()))
                (clim3-framebuffer:update-entry entry)
                (holds-current entry))
              (holds-complete entry)))
        (loop for (function . method) in methods
              do (remove-method function method))))))

;;; A class that has been declared and that does not keep its promise

(defclass forgetful (clim3:standard-zone clim3-ext:atomic-mixin)
  ((color :initform 0 :accessor forgetful-color))
  (:default-initargs :hsprawl (clim3-sprawl:sprawl 0 0 nil)
                     :vsprawl (clim3-sprawl:sprawl 0 0 nil)))

(defmethod clim3-ext:appearance ((zone forgetful))
  (forgetful-color zone))

(defmethod clim3-ext:paint ((zone forgetful))
  (clim3:paint-opaque (aref *zone-colors* (mod (forgetful-color zone) 6))))

(clim3-ext:declare-changes-noted '(forgetful))

(defproperty marks.the-check-finds-a-change-that-was-not-noted
    ((color (gen-integer-in 1 5)) (depth (gen-integer-in 0 4)) (note-p (gen-boolean)))
    (:suite :clim3.properties.marks)
  (let* ((zone (make-instance 'forgetful))
         (root (clim3:brick 20 10 zone)))
    (loop repeat depth do (setf root (clim3:border 1 root)))
    (call-with-marks-window
     (clim3:wrap root)
     (lambda (entry)
       (setf (forgetful-color zone) color)
       (when note-p
         (clim3-ext:note-changed zone))
       (let* ((clim3-ext:*check-noted-changes-p* t)
              (condition (nth-value 1 (ignore-errors
                                       (clim3-framebuffer:update-entry entry) nil))))
         (cond (note-p
                (holds (null condition)))
               (t
                (holds (typep condition 'clim3-ext:change-not-noted))
                (holds (eq (clim3-ext:change-not-noted-zone condition) zone))
                (holds (eq (clim3-ext:change-not-noted-aspect condition) :appearance))
                (holds (search "FORGETFUL" (princ-to-string condition)))))
         ;; The next update is complete.
         (clim3-framebuffer:update-entry entry)
         (holds-complete entry))))))

;;; A layout may give a child one size and then another one, as an application does that
;;; extends the layout of a class of the library. Nothing has changed at the end, although
;;; the child was marked.

(defclass squares-its-child (clim3:sponge) ())

(defmethod clim3-ext:impose-child-layouts :after ((zone squares-its-child))
  (let* ((width (clim3:width zone)) (height (clim3:height zone))
         (size (min width height)) (child (clim3:children zone)))
    (setf (clim3-ext:hpos child) (floor (- width size) 2)
          (clim3-ext:vpos child) (floor (- height size) 2))
    (clim3-ext:impose-size child size size)))

(defclass declared-to-square-its-child (squares-its-child) ())
(clim3-ext:declare-changes-noted '(declared-to-square-its-child))

(defun squared-page (declared-p depth zone)
  (let ((child (clim3:vbox* zone (clim3:hbox* (color-tile 1) (clim3:sponge)))))
    (loop repeat depth do (setf child (clim3:border 1 child)))
    (clim3:wrap (make-instance (if declared-p
                                   'declared-to-square-its-child
                                   'squares-its-child)
                               :children child))))

(defproperty marks.a-layout-can-give-a-child-two-sizes
    ((declared-p (gen-boolean)) (depth (gen-integer-in 0 3)) (color (gen-integer-in 1 5))
     (size (tuple (gen-integer-in 30 90) (gen-integer-in 30 90))))
    (:suite :clim3.properties.marks)
  (let ((zone (make-instance 'forgetful)))
    (call-with-marks-window
     (squared-page declared-p depth zone)
     (lambda (entry)
       (let ((work (let ((clim3-ext:*check-noted-changes-p* nil))
                     (work-of-an-update entry))))
         (classify (if (zerop (getf work :nodes-built)) :nothing-made :nodes-made))
         (holds (zerop (getf work :zones-painted)) "~S" work)
         (holds (zerop (getf work :pixels-filled)) "~S" work))
       (holds (eq (clim3-framebuffer::check-display entry) :compared))
       (holds (not (clim3-zone::changed-p (clim3-framebuffer:zone entry))))
       (setf (forgetful-color zone) color)
       (let ((condition (nth-value 1 (ignore-errors
                                      (clim3-framebuffer::check-display entry) nil))))
         (holds (typep condition 'clim3-ext:change-not-noted) "~A" condition)
         (holds (eq (clim3-ext:change-not-noted-zone condition) zone)))
       (clim3-framebuffer:update-entry entry)
       (holds-complete entry))
     :width (first size) :height (second size))))

;;; The cover of a button with a command must be asked, because nobody marks it when
;;; another kind of object is asked for. The check finds a button for which that is
;;; forgotten, also below a layout that marks something each time.

(defproperty marks.the-check-finds-a-button-that-is-not-asked
    ((forgotten-p (gen-boolean)) (declared-p (gen-boolean)) (depth (gen-integer-in 0 3)))
    (:suite :clim3.properties.marks)
  (flet ((run ()
           (let* ((clim3-ext:*input-context* '())
                  (button (clim3-gadgets:button (clim3-gadgets:text "Go") 'no-such-command)))
             (call-with-marks-window
              (squared-page declared-p depth button)
              (lambda (entry)
                (setf clim3-ext:*input-context*
                      (list (make-instance 'clim3:input-context
                                           :type (clim3:ptype 'integer) :tag nil)))
                (let* ((clim3-ext:*check-noted-changes-p* t)
                       (condition (nth-value 1 (ignore-errors
                                                (clim3-framebuffer:update-entry entry)
                                                nil))))
                  (cond (forgotten-p
                         (holds (typep condition 'clim3-ext:change-not-noted)
                                "~A" condition)
                         (holds (typep (clim3-ext:change-not-noted-zone condition)
                                       'clim3-gadgets::cover)))
                        (t
                         (holds (null condition) "~A" condition)
                         (holds-complete entry)))))))))
    (if forgotten-p
        (with-planted-defect (marks.commands-are-functions) (run))
        (run))))

(defclass forgetful-shelf (clim3:bboard)
  ((shift :initform 0 :accessor shelf-shift)))

(defmethod clim3-ext:impose-child-layouts :after ((zone forgetful-shelf))
  (let ((child (first (clim3:children zone))))
    (setf (clim3-ext:vpos child) (+ 500 (shelf-shift zone)))))

(clim3-ext:declare-changes-noted '(forgetful-shelf))

(defproperty marks.the-check-finds-a-place-that-nobody-can-see
    ((shift (gen-integer-in 1 9)) (note-p (gen-boolean)) (hidden-p (gen-boolean)))
    (:suite :clim3.properties.marks)
  "A visible zone has to place all its children.  What is in a zone that is not visible is
laid out when that zone comes into view."
  (let* ((child (color-tile 1 10 10))
         (shelf (make-instance 'forgetful-shelf
                               :children (list child (color-tile 2 10 10))))
         (root (if hidden-p
                   (make-instance 'forgetful-shelf
                                  :children (list shelf (color-tile 3 10 10)))
                   shelf)))
    (call-with-marks-window
     (clim3:wrap root)
     (lambda (entry)
       (setf (shelf-shift shelf) shift)
       (when note-p
         (clim3-ext:note-changed shelf))
       (let* ((clim3-ext:*check-noted-changes-p* t)
              (condition (nth-value 1 (ignore-errors
                                       (clim3-framebuffer:update-entry entry) nil))))
         (cond ((or note-p hidden-p)
                (holds (null condition) "~A" condition))
               (t
                (holds (typep condition 'clim3-ext:change-not-noted))
                (holds (eq (clim3-ext:change-not-noted-zone condition) child))
                (holds (eq (clim3-ext:change-not-noted-aspect condition) :place)))))
       (clim3-framebuffer:update-entry entry)
       (holds-complete entry)))))

;;; Changes and errors in the middle of an update

(defclass hooked (clim3:wrap clim3:visit)
  (;; NIL, or a list of a moment and a function that is called once.
   (hook :initform nil :accessor hook)))

(defclass hooked-button (clim3-gadgets:button)
  ((hook :initform nil :accessor hook)))

(defun call-hook (zone moment)
  (when (eq (first (hook zone)) moment)
    (funcall (second (shiftf (hook zone) nil)))))

(defmethod clim3-ext:impose-child-layouts :before ((zone hooked))
  (call-hook zone :before-layout))

(defmethod clim3-ext:impose-child-layouts :after ((zone hooked))
  (call-hook zone :after-layout))

(defmethod clim3-ext:appearance :around ((zone hooked))
  (call-hook zone :appearance)
  (call-next-method))

(defmethod clim3-ext:paint :before ((zone hooked))
  (call-hook zone :before-paint))

(defmethod clim3-ext:paint :after ((zone hooked))
  (call-hook zone :after-paint))

(defmethod clim3:enter progn ((zone hooked))
  (call-hook zone :enter))

(defmethod clim3:leave progn ((zone hooked))
  (call-hook zone :leave))

(defmethod clim3-gadgets:active-p :before ((zone hooked-button))
  (call-hook zone :active))

(define-condition hook-error (error) ())

(defun hooked-page ()
  "A root, a list of hooked zones, and a list of functions that change something."
  (let ((hooked '()) (changes '()))
    (labels ((note-change (function) (push function changes))
             (leaf (color)
               (let* ((opaque (clim3:opaque (aref *zone-colors* color)))
                      (brick (clim3:brick 10 5 opaque))
                      (holder (clim3:wrap brick))
                      (board (clim3:bboard* holder)))
                 (note-change (lambda (n)
                                (setf (clim3:color opaque)
                                      (aref *zone-colors* (mod n 6)))))
                 (note-change (lambda (n) (setf (clim3:hpos holder) (mod n 8))))
                 (note-change (lambda (n)
                                (setf (clim3:child holder)
                                      (if (evenp n) brick (color-tile n 7 (+ 2 (mod n 5)))))))
                 (clim3:brick 20 8 board)))
             (hooked (zone)
               (let ((new (make-instance 'hooked :child zone)))
                 (push new hooked)
                 new))
             (button ()
               (let ((new (make-instance 'hooked-button
                                         :label (color-tile 3) :action (constantly nil))))
                 (push new hooked)
                 (note-change (lambda (n)
                                (setf (clim3-gadgets:enabled-p new) (evenp n))))
                 new)))
      (let ((root (hooked
                   (clim3:vbox*
                    (hooked (clim3:hbox* (leaf 0) (hooked (leaf 1))))
                    (leaf 2)
                    (hooked (clim3:pile* (hooked (leaf 3)) (color-tile 5 30 9)))
                    (button)))))
        (values root (reverse hooked) (reverse changes))))))

(defparameter *moments*
  '(:before-layout :after-layout :appearance :before-paint :after-paint
    :enter :leave :active))

(defun change-with (changes index n)
  (funcall (nth (mod index (length changes)) changes) n))

(defproperty marks.changes-during-an-update-are-shown
    ((steps (list (tuple (gen-natural) (gen-integer-in 0 20)
                         (gen-natural) (apply #'gen-member *moments*)
                         (gen-natural) (gen-integer-in 0 20)
                         (gen-member :change :change :error)
                         (gen-integer-in 0 60) (gen-integer-in 0 50))
                  :min-length 1 :max-length 6)))
    (:suite :clim3.properties.marks)
  (multiple-value-bind (root hooked changes) (hooked-page)
    (call-with-marks-window
     root
     (lambda (entry)
       (loop for (change n zone moment hook-change hook-n effect hpos vpos) in steps
             do (change-with changes change n)
                (setf (hook (nth (mod zone (length hooked)) hooked))
                      (list moment
                            (if (eq effect :error)
                                (lambda () (error 'hook-error))
                                (lambda () (change-with changes hook-change hook-n)))))
                (handler-case
                    (progn (clim3-framebuffer:handle-pointer-position entry hpos vpos)
                           (clim3-framebuffer:update-entry entry)
                           (classify moment))
                  (hook-error ()
                    (classify :error)
                    (clim3-framebuffer:update-entry entry)))
                (dolist (zone hooked)
                  (setf (hook zone) nil))
                (holds (not (clim3-zone::changed-p root)))
                (holds-current entry))
       (holds-complete entry)))))

;;; Nothing has happened to the window until its zones are asked. The change is made to
;;; any zone, asked or not, before or after the one that makes it.
(defproperty marks.changes-made-while-asking-are-shown
    ((steps (list (tuple (gen-natural)
                         (gen-member :before-layout :after-layout :appearance)
                         (gen-natural) (gen-integer-in 0 20))
                  :min-length 1 :max-length 6)))
    (:suite :clim3.properties.marks)
  (multiple-value-bind (root hooked changes) (hooked-page)
    (call-with-marks-window
     root
     (lambda (entry)
       (loop for (zone moment change n) in steps
             do (clim3-framebuffer:update-entry entry)
                (holds (not (clim3-zone::changed-p root)))
                (let ((called-p nil)
                      (asked (nth (mod zone (length hooked)) hooked)))
                  (when (typep asked 'hooked-button)
                    (setf moment :active))
                  (setf (hook asked)
                        (list moment (lambda ()
                                       (setf called-p t)
                                       (change-with changes change n))))
                  (clim3-framebuffer:update-entry entry)
                  (holds called-p))
                (holds (not (clim3-zone::changed-p root)))
                (let ((shown (copy-pixels entry)))
                  (holds (equalp shown (complete-pixels entry)))))))))

;;; From a zone to its node in the skeleton

(defun node-of-window (entry zone)
  "The node of ZONE that the port would believe at the next update of ENTRY, or NIL."
  (clim3-framebuffer::current-node
   zone (clim3-framebuffer::skeleton-life (clim3-framebuffer::hierarchy entry))))

(defun all-nodes (entry)
  (let ((nodes '()))
    (labels ((walk (node)
               (push node nodes)
               (mapc #'walk (clim3-framebuffer::skeleton-children node))))
      (walk (clim3-framebuffer::hierarchy entry)))
    nodes))

(defun holds-nodes (entry)
  (let ((hierarchy (clim3-framebuffer::hierarchy entry)))
    (unless (null hierarchy)
      (clim3-framebuffer::check-links entry hierarchy))
    (holds-linked (clim3-framebuffer:zone entry))))

;;; Each step moves a tile, possibly out of the window, or detaches or attaches it.
;;; Then the update can be interrupted when some tile is asked for its appearance.
(defproperty marks.zones-lead-to-their-nodes
    ((steps (list (tuple (gen-member :move :move :attach) (gen-integer-in 0 4)
                         (gen-integer-in -1 3) (gen-member nil nil 0 1 2 3 4))
                  :min-length 1 :max-length 8)))
    (:suite :clim3.properties.marks)
  (let* ((contents (loop for i below 5 collect (color-tile i)))
         (tiles (loop for content in contents
                      collect (make-instance 'hooked :child content)))
         (board (clim3:bboard (copy-list tiles))))
    (loop for tile in tiles
          for i from 0
          do (setf (clim3:vpos tile) (* 8 i)))
    (call-with-marks-window
     (clim3:wrap board)
     (lambda (entry)
       (holds-nodes entry)
       (loop for (operation index n interrupted) in steps
             for tile = (nth index tiles)
             do (ecase operation
                  (:move (setf (clim3:hpos tile) (* 40 n)))
                  (:attach
                   (setf (clim3:children board)
                         (if (member tile (clim3:children board))
                             (remove tile (clim3:children board))
                             (cons tile (clim3:children board))))))
                (unless (null interrupted)
                  (setf (hook (nth interrupted tiles))
                        (list :appearance (lambda () (error 'hook-error)))))
                (handler-case (clim3-framebuffer:update-entry entry)
                  (hook-error ()
                    (classify :interrupted)))
                (dolist (tile tiles)
                  (setf (hook tile) nil))
                (clim3-framebuffer:update-entry entry)
                (holds-nodes entry)
                (loop for tile in tiles
                      for content in contents
                      for visible-p = (and (eq (clim3-ext:parent tile) board)
                                           (<= 0 (clim3:hpos tile) 89))
                      do (holds (eq visible-p (not (null (node-of-window entry tile)))))
                         (holds (eq visible-p
                                    (not (null (node-of-window entry content)))))))))))

;;; A node leads to all that was below it, so nobody may keep one of a skeleton that is
;;; given up.
(defproperty marks.no-zone-keeps-a-node-that-is-given-up
    ((way (gen-member :interruption :other-fonts :disconnection)) (index (gen-integer-in 0 2))
     (detached-p (gen-boolean)) (changed-p (gen-boolean)))
    (:suite :clim3.properties.marks)
  (let* ((tiles (loop for i below 3 collect (make-instance 'hooked :child (color-tile i))))
         (board (clim3:bboard (copy-list tiles)))
         (box (clim3:vbox* (color-tile 5) (color-tile 3)))
         (root (clim3:wrap (clim3:hbox* box board)))
         (zones (all-zones root)))
    (call-with-marks-window
     root
     (lambda (entry)
       (holds (notany #'null (mapcar #'clim3-zone::node zones)))
       ;; The node of the box stays, so another node for its tile is put there before the
       ;; update is interrupted.
       (when changed-p
         (setf (clim3:child (first (clim3:children box))) (color-tile 4)))
       (when detached-p
         (setf (clim3:children board) (remove (nth index tiles) tiles)))
       (ecase way
         (:interruption
          (setf (hook (nth (mod (1+ index) 3) tiles))
                (list :appearance (lambda () (error 'hook-error))))
          (holds (eq (handler-case (clim3-framebuffer:update-entry entry)
                       (hook-error () :interrupted))
                     :interrupted)))
         (:other-fonts (clim3-framebuffer::give-up-hierarchy entry))
         (:disconnection
          (clim3:disconnect root (clim3-framebuffer:port entry))))
       (holds (every #'null (mapcar #'clim3-zone::node zones)))))))

;;; A zone that moves to another window still has the node of the first one until that is
;;; updated. It says nothing about the second one, also not when the zone comes back.
(defproperty marks.a-node-belongs-to-one-window
    ((moves (list (tuple (gen-integer-in 0 2) (gen-boolean) (gen-boolean))
                  :min-length 1 :max-length 6)))
    (:suite :clim3.properties.marks)
  (let* ((tiles (loop for i below 3 collect (color-tile i)))
         (boards (list (clim3:bboard (copy-list tiles)) (clim3:bboard '()))))
    (call-with-marks-window
     (clim3:wrap (first boards))
     (lambda (first-entry)
       (call-with-marks-window
        (clim3:wrap (second boards))
        (lambda (second-entry)
          (let ((entries (list first-entry second-entry)))
            (loop for (index . updated) in moves
                  for tile = (nth index tiles)
                  for old = (clim3-ext:parent tile)
                  for new = (if (eq old (first boards)) (second boards) (first boards))
                  do (setf (clim3:children old) (remove tile (clim3:children old)))
                     (setf (clim3:children new) (cons tile (clim3:children new)))
                     (loop for entry in entries
                           for updated-p in updated
                           do (when updated-p
                                (clim3-framebuffer:update-entry entry)
                                (holds-nodes entry)))
                     (dolist (tile tiles)
                       (loop for entry in entries
                             for node = (node-of-window entry tile)
                             do (holds (or (null node)
                                           (member node (all-nodes entry) :test #'eq)))))
                     (holds (not (and (node-of-window first-entry tile)
                                      (node-of-window second-entry tile)))))
            (dolist (entry entries)
              (clim3-framebuffer:update-entry entry)
              (holds-nodes entry)
              (holds-complete entry)))))))))

;;; The checking mode finds what an update has done wrong

(defun call-with-replaced (name replacement function)
  "Call FUNCTION while the function NAME is REPLACEMENT, which gets the original one and
its arguments."
  (sb-ext:without-package-locks
    (sb-int:encapsulate name 'replaced replacement)
    (unwind-protect (funcall function)
      (sb-int:unencapsulate name 'replaced))))

;;; Its look is unknown because it has no method for APPEARANCE.
(defclass says-nothing (clim3:standard-zone clim3-ext:atomic-mixin) ()
  (:default-initargs :hsprawl (clim3-sprawl:sprawl 9 9 9)
                     :vsprawl (clim3-sprawl:sprawl 9 9 9)))

(defmethod clim3-ext:paint ((zone says-nothing))
  (clim3:paint-opaque clim3:+red+))

(defun known-damage-only (find-damage old new)
  (let ((unknown (clim3-framebuffer::unknown-areas new)))
    (remove-if (lambda (area) (member area unknown :test #'equal))
               (funcall find-damage old new))))

;;; Each fault is made in an update in which some tile gets another color.
(defparameter *faults*
  '((:none)
    (:layout clim3-framebuffer::layout-visible-zones)
    (:damage clim3-framebuffer::damage-of-round)
    (:unknown clim3-framebuffer::damage-of-round)
    (:slot clim3-framebuffer::finish-round)
    (:node) (:place) (:asked) (:due)))

(defun damage-node (fault entry tile asked)
  "Modify a node as an update must not do."
  (let ((node (node-of-window entry tile)))
    (ecase fault
      (:node (setf (clim3-framebuffer::skeleton-children node) '()))
      (:place (setf (clim3-framebuffer::skeleton-area node) (list 0 0 1 1 t)))
      (:due (setf (clim3-zone::marked-p tile clim3-zone::+layout-needed+) t))
      (:asked (clim3-framebuffer::zones-to-ask-known-p
               entry (clim3-framebuffer::hierarchy entry))
       (setf (clim3-framebuffer::skeleton-asked-p (node-of-window entry asked)) nil)))))

(defproperty marks.the-check-finds-each-fault
    ((fault (apply #'gen-member (mapcar #'first *faults*)))
     (depth (gen-integer-in 0 3)) (color (gen-integer-in 1 5)))
    (:suite :clim3.properties.marks)
  (let* ((tile (clim3:brick 12 6 (clim3:opaque (aref *zone-colors* 0))))
         (asked (make-instance 'looks-outside))
         (above (clim3:brick 5 4))
         (box (clim3:vbox* above tile (clim3:hbrick 3) asked (make-instance 'says-nothing)))
         (root box)
         (function (second (assoc fault *faults*))))
    (loop repeat depth do (setf root (clim3:border 1 root)))
    (call-with-marks-window
     (clim3:wrap (clim3:bboard* root))
     (lambda (entry)
       (flet ((change ()
                (setf (clim3:child tile) (clim3:opaque (aref *zone-colors* color)))
                (when (eq fault :layout)
                  ;; The tile must move, and nobody lays it out.
                  (setf (clim3:vsprawl above) (clim3-sprawl:sprawl 11 11 11)))
                (let ((clim3-ext:*check-noted-changes-p* (eq fault :unknown)))
                  (clim3-framebuffer:update-entry entry)))
              (condition-of (function)
                (nth-value 1 (ignore-errors (funcall function) nil))))
         (let* ((update-condition ; mallet:suppress needless-let* -- the order matters
                  (condition-of
                   (lambda ()
                     (if (null function)
                         (change)
                         (call-with-replaced
                          function
                          (lambda (original &rest arguments)
                            (ecase fault
                              ((:damage :slot) nil)
                              ;; It says that everything is laid out.
                              (:layout
                               (dolist (zone (all-zones (first arguments)))
                                 (clim3-zone::unmark zone clim3-zone::+layout-needed+)))
                              (:unknown (apply #'known-damage-only original arguments))))
                          #'change)))))
                (condition
                  (progn
                    (when (member fault '(:node :place :asked :due))
                      (damage-node fault entry tile asked))
                    (condition-of
                     (lambda () (clim3-framebuffer::check-display entry))))))
           (classify fault)
           (case fault
             (:none (holds (null update-condition)) (holds (null condition)))
             (:unknown (holds (typep update-condition 'error)))
             (t (holds (null update-condition) "~A" update-condition)
              (holds (typep condition 'error))))))))))

;;; Nothing is kept for a parent that is not displayed

(defun listed-children (zone)
  (loop for child = (clim3-zone::first-listed zone)
          then (clim3-zone::next-listed child)
        while child collect child))

(defun all-zones (root)
  (let ((zones '()))
    (labels ((walk (zone)
               (push zone zones)
               (clim3-ext:map-over-children #'walk zone)))
      (walk root))
    zones))

(defvar *stop-p* nil)

;;; Few children of a zone are looked at one by one, and many are looked at all together.

(defclass asked-tile (clim3:wrap) ())
(defmethod clim3-ext:appearance :before ((zone asked-tile)))

(defproperty marks.many-children-change-at-once
    ((count (gen-integer-in 1 40)) (index (gen-natural))
     (changes (list (gen-member :one :all :replace :reverse :rotate :remove)))
     (asked-p (gen-boolean)))
    (:suite :clim3.properties.marks)
  (let ((clim3-framebuffer::*maximum-children-to-enter* 16))
    (flet ((tile (i)
             (if asked-p
                 (make-instance 'asked-tile :child (color-tile i 6 5))
                 (color-tile i 6 5))))
      (let ((flow (clim3:flow (loop for i below count collect (tile i)))))
        (call-with-marks-window
         (clim3:wrap flow)
         (lambda (entry)
           (loop for change in changes
                 for n from 1
                 for tiles = (coerce (clim3:children flow) 'list)
                 do (flet ((change-tile (tile)
                             (setf (clim3:child tile) (color-tile n 6 5))))
                      (ecase change
                        (:one (unless (null tiles)
                                (change-tile (elt tiles (mod index (length tiles))))))
                        (:all (mapc #'change-tile tiles))
                        (:replace (setf (clim3:children flow)
                                        (loop for i below count collect (tile (+ i n)))))
                        (:reverse (setf (clim3:children flow) (reverse tiles)))
                        (:rotate (setf (clim3:children flow)
                                       (append (rest tiles)
                                               (subseq tiles 0 (min 1 (length tiles))))))
                        (:remove (setf (clim3:children flow) (rest tiles)))))
                    (clim3-framebuffer:update-entry entry)
                    (holds-nodes entry)
                    (holds (every (lambda (tile)
                                    (or (member tile (coerce (clim3:children flow) 'list))
                                        (null (clim3-zone::node tile))))
                                  tiles)))
           (holds-complete entry)))))))

;;; An application can transfer control when it is asked whether a zone notes its changes.

(defclass answers-or-stops (clim3:wrap) ())
(defmethod clim3-ext:changes-noted-p :before ((zone answers-or-stops))
  (when *stop-p*
    (throw 'stopped nil)))

(defproperty marks.no-node-stays-when-a-question-is-interrupted
    ((color (gen-integer-in 0 5)))
    (:suite :clim3.properties.marks)
  (let* ((tile (color-tile color))
         (root (clim3:wrap (clim3:vbox* tile (make-instance 'answers-or-stops)))))
    (call-with-marks-window
     root
     (lambda (entry)
       (setf (clim3:child tile) (clim3:opaque clim3:+black+))
       (let ((stopped-p t))
         (catch 'stopped
           (let ((*stop-p* t))
             (clim3-framebuffer:update-entry entry)
             (setf stopped-p nil)))
         (holds stopped-p))
       (holds (every #'null (mapcar #'clim3-zone::node (all-zones root))))
       (clim3-framebuffer:update-entry entry)
       (holds-complete entry)))))

;;; New zones get their nodes while the node of their parent is made. When that is
;;; interrupted, nothing leads to these nodes but the zones.
(defclass stops-the-update (clim3:wrap) ())
(defmethod clim3-ext:appearance :before ((zone stops-the-update))
  (when *stop-p*
    (throw 'stopped nil)))

(defproperty marks.new-zones-have-no-node-after-an-interruption
    ((before (gen-integer-in 0 4)) (after (gen-integer-in 0 4)) (depth (gen-integer-in 0 3)))
    (:suite :clim3.properties.marks)
  "Neither the zones next to the one that was interrupted, nor those below them."
  (let ((box (clim3:hbox (list (color-tile 0))))
         (stop (make-instance 'stops-the-update :child (color-tile 1)))
         (tiles (loop for i below (+ before after)
                      for tile = (color-tile i)
                      do (loop repeat depth do (setf tile (clim3:wrap tile)))
                      collect tile)))
    (call-with-marks-window
     (clim3:wrap box)
     (lambda (entry)
       (setf (clim3:children box)
             (append (subseq tiles 0 before) (list stop) (nthcdr before tiles)))
       (catch 'stopped
         (let ((*stop-p* t))
           (clim3-framebuffer:update-entry entry)))
       (holds (every #'null (mapcar #'clim3-zone::node
                                    (mapcan #'all-zones (cons stop (copy-list tiles))))))
       (clim3-framebuffer:update-entry entry)
       (holds-nodes entry)
       (holds-complete entry)))))

(defun add-and-remove (parent kind count)
  "Add COUNT zones to PARENT and remove the oldest ones. Return weak pointers."
  (let ((pointers '()))
    (dotimes (i count pointers)
      (let ((zone (clim3:brick 4 4)))
        (when (< (- count i) 100)
          (push (sb-ext:make-weak-pointer zone) pointers))
        (ecase kind
          (:vbox (setf (clim3:children parent)
                       (append (last (clim3:children parent) 3) (list zone))))
          (:wrap (setf (clim3:child parent) zone))
          (:vtree (clim3:insert-zone parent zone (clim3:zone-count parent))
           (when (> (clim3:zone-count parent) 4)
             (clim3:delete-zone parent 0))))))))

(defproperty marks.nothing-is-kept
    ((kind (gen-member :vbox :wrap :vtree)) (invisible-p (gen-boolean))
     (count (gen-integer-in 1 300)))
    (:suite :clim3.properties.marks)
  (let* ((parent (ecase kind
                   (:vbox (clim3:vbox '())) (:wrap (clim3:wrap)) (:vtree (clim3:vtree))))
         (place (clim3:brick 5 5 parent))
         (board (clim3:bboard* place)))
    (when invisible-p
      (setf (clim3:hpos place) 1000))
    (call-with-marks-window
     (clim3:wrap board)
     (lambda (entry)
       (let ((pointers (add-and-remove parent kind count)))
         (when invisible-p
           (clim3-framebuffer:update-entry entry))
         (dolist (zone (all-zones board))
           (let ((children '()))
             (clim3-ext:map-over-children (lambda (child) (push child children)) zone)
             (holds (subsetp (listed-children zone) children))
             (holds (<= (length (listed-children zone)) (length children)))))
         (when (> count 200)
           (sb-ext:gc :full t)
           ;; The stack is scanned conservatively.
           (holds (< (count-if #'sb-ext:weak-pointer-value pointers) 20))))
       (setf (clim3:hpos place) 0)
       (clim3-framebuffer:update-entry entry)
       (holds-complete entry)))))
