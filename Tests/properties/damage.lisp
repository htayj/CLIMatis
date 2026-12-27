(cl:in-package #:clim3-properties)

;;; Painting only what has changed. Before each update, every pixel of the window
;;; gets a value that no painting gives. Afterwards, the pixels that were presented
;;; as damaged must be those of a complete repaint, the others must still have that
;;; value, and a complete repaint must not have changed them.

(defclass damage-port (test-port)
  (;; The areas that were presented since the last check, or :EVERYTHING.
   (damage :initform '() :accessor port-damage)))

(defmethod clim3-framebuffer:present :after ((port damage-port) entry pixel-array)
  (declare (ignore entry pixel-array))
  (setf (port-damage port) :everything))

(defmethod clim3-framebuffer:present-damage ((port damage-port) entry pixel-array damage)
  (declare (ignore entry pixel-array))
  (holds damage)
  (unless (eq (port-damage port) :everything)
    (setf (port-damage port) (append damage (port-damage port)))))

(defconstant +poison+ #xff123456)

(defun complete-repaint (entry)
  (let ((pixels (make-array (array-dimensions (shown-pixels entry))
                            :element-type '(unsigned-byte 32)))
        (clim3:*port* (clim3-framebuffer:port entry)))
    (clim3-framebuffer::paint-visible-area (clim3-framebuffer:zone entry) pixels)
    pixels))

(defun damaged-pixel-p (damage row column)
  (or (eq damage :everything)
      (loop for (left top right bottom) in damage
              thereis (and (<= left column) (< column right)
                           (<= top row) (< row bottom)))))

(defvar *old-pixels-stay-p* nil
  "True if an update can use the old pixels. Then nothing shows which ones it paints.")

(defun check-damage (entry before &optional expected-damage)
  "Update the window of ENTRY, which shows BEFORE, and return what it shows then.
EXPECTED-DAMAGE is :EVERYTHING, :NOTHING or NIL."
  (let* ((port (clim3-framebuffer:port entry))
         (pixels (shown-pixels entry)))
    (setf (port-damage port) '())
    ;; A window with a new size can keep some of the old pixels.
    (when (multiple-value-bind (width height)
              (clim3-framebuffer::entry-size port entry)
            (equal (array-dimensions pixels) (list height width)))
      (if *old-pixels-stay-p*
          (replace (sb-ext:array-storage-vector pixels) (sb-ext:array-storage-vector before))
          (fill (sb-ext:array-storage-vector pixels) +poison+)))
    (let ((clim3-framebuffer::*check-pixels-p* nil))
      (clim3-framebuffer:update-entry entry))
    (let ((new (shown-pixels entry))
          (expected (complete-repaint entry))
          (damage (port-damage port)))
      (classify (cond ((eq damage :everything) :complete)
                      ((null damage) :nothing)
                      (t :partial)))
      (ecase expected-damage
        ((nil) nil)
        (:nothing (holds (null damage)))
        (:everything
         (holds (or (eq damage :everything) (zerop (array-total-size new))))))
      (unless (equal (array-dimensions new) (array-dimensions before))
        (holds (or (eq damage :everything) (zerop (array-total-size new)))))
      (dotimes (row (array-dimension new 0))
        (dotimes (column (array-dimension new 1))
          (cond ((damaged-pixel-p damage row column)
                 (holds (= (aref new row column) (aref expected row column))
                        "damaged, at row ~D, column ~D" row column))
                (t
                 (holds (= (aref new row column)
                           (if *old-pixels-stay-p* (aref before row column) +poison+))
                        "outside, at row ~D, column ~D" row column)
                 (holds (= (aref before row column) (aref expected row column))
                        "missed, at row ~D, column ~D" row column)))))
      (setf (port-damage port) '())
      (fill (sb-ext:array-storage-vector new) +poison+)
      (let ((clim3-framebuffer::*check-pixels-p* nil))
        (clim3-framebuffer:update-entry entry))
      (holds (null (port-damage port)))
      (holds (every (lambda (pixel) (= pixel +poison+))
                    (sb-ext:array-storage-vector new)))
      (replace (sb-ext:array-storage-vector new)
               (sb-ext:array-storage-vector expected))
      expected)))

;;; Changing things

(defun nth-zone (index predicate root)
  "One of the zones below ROOT that satisfy PREDICATE, or NIL."
  (let ((zones (remove-if-not predicate (zones-in 'clim3:zone root))))
    (if zones (nth (mod index (length zones)) zones) nil)))

(defun free-position-p (zone)
  "True if the client can move ZONE."
  (typep (clim3-ext:parent zone)
         '(or clim3:bboard clim3:scroll clim3:hscroll clim3:vscroll)))

(defun call-with-zone-at (index predicate root function)
  (let ((zone (nth-zone index predicate root)))
    (when zone
      (funcall function zone))))

(defparameter *damage-scales* '(1 2 3/2 5/4 4/3 1/2 7/3 121/120))

(defun damage-operation-p (operation)
  (and (consp operation)
       (member (first operation)
               '(:edit :resize :scale :point :leave :press :release :wheel
                 :focus :insert :type :command :compose
                 :move :depth :color :ink :factor :append :hide))
       t))

(define-generator gen-typing () #'damage-operation-p
  (frequency
   (2 (tuple :focus))
   (5 (tuple :type (gen-integer-in 0 25)))
   (6 (tuple :command (apply #'gen-member *field-commands*) (gen-boolean)))
   (2 (tuple :insert (gen-mixed-text)))
   (1 (tuple :compose (frequency (2 (gen-member "" "x" "xyz")) (1 (gen-mixed-text)))))))

(define-generator gen-damage-event () #'damage-operation-p
  (frequency
   (4 (tuple :point (gen-integer-in 0 70) (gen-integer-in 0 70)))
   (1 (tuple :leave))
   (2 (tuple :press))
   (2 (tuple :release))
   (2 (tuple :wheel (gen-integer-in -2 2) (gen-integer-in -2 2)))
   (2 (gen-typing))))

(define-generator gen-damage-change () #'damage-operation-p
  (frequency
   (2 (tuple :resize (gen-integer-in 0 70) (gen-integer-in 0 70)))
   (1 (tuple :scale (apply #'gen-member *damage-scales*)))
   (5 (tuple :move (gen-natural) (gen-integer-in -9 40) (gen-integer-in -9 40)))
   (4 (tuple :depth (gen-natural) (gen-integer-in -3 3)))
   (3 (tuple :color (gen-natural) (gen-integer-in 0 5)))
   (3 (tuple :ink (gen-natural) (gen-integer-in 0 5)))
   (2 (tuple :factor (gen-natural) (apply #'gen-member *damage-scales*)))
   (2 (tuple :append (gen-natural) (gen-integer-in 0 5)))
   (3 (tuple :hide (gen-natural)))))

(define-generator gen-damage-operation () #'damage-operation-p
  (frequency
   (4 (tuple :edit (gen-update-edit)))
   (3 (gen-damage-event))
   (5 (gen-damage-change))))

(defparameter *damage-inks*
  (let ((color (aref *zone-colors* 1)))
    (vector (clim3:make-pixel color 1/3)
            (clim3:hatch :rising color :spacing 5 :thickness 2)
            (clim3:hatch :falling color :spacing 7)
            (clim3:hatch :horizontal color :spacing 3 :background (aref *zone-colors* 5))
            (clim3:tile (make-array '(3 5) :initial-contents
                                    (loop for row below 3
                                          collect (loop for column below 5
                                                        collect (aref *zone-colors*
                                                                      (mod (+ row column)
                                                                           6))))))
            color)))

(defun any-ink-p (zone)
  "True if ZONE can be painted with a tile. The classes of the demo need a color."
  (typep zone '(and clim3:monochrome
                    (not (or clim3-demo-shapes::canvas clim3-demo-text::measured-text
                             clim3-demo-text::cut-line)))))

(defun operation-keystroke (command shift-p)
  (let ((keystroke (first (command-keystrokes command))))
    (if (and keystroke shift-p (not (member :shift keystroke)))
        (append keystroke '(:shift))
        keystroke)))

(defun apply-damage-operation (entry root operation)
  "Do everything but :EDIT."
  ;; A text control can not follow the pointer while its text gets shorter.
  (when (member (first operation) '(:insert :type :command :compose))
    (clim3-framebuffer:handle-button-release entry 1 0))
  (destructuring-bind (operator &optional a b c) operation
    (ecase operator
      (:resize (set-test-entry-size entry a b))
      (:scale (clim3-framebuffer:change-window-scale entry a))
      (:point (clim3-framebuffer:handle-pointer-position entry a b))
      (:leave (clim3-framebuffer:handle-pointer-leave entry))
      (:press (clim3-framebuffer:handle-button-press entry 1 0))
      (:release (clim3-framebuffer:handle-button-release entry 1 0))
      (:wheel (clim3-framebuffer:handle-scroll entry a b 0))
      (:focus (clim3:focus-next root))
      (:type (clim3-framebuffer:handle-key-press entry (+ 97 a) 0)
       (clim3-framebuffer:handle-text-input entry (string (code-char (+ 97 a)))))
      (:insert (clim3-framebuffer:handle-text-input entry a))
      (:command
       (let ((keystroke (operation-keystroke a b)))
         (when keystroke
           (type-keystroke entry keystroke))))
      (:compose (clim3-framebuffer:handle-composition entry a (length a)))
      (:move
       (call-with-zone-at a #'free-position-p root
                          (lambda (zone)
                            (setf (clim3:hpos zone) b
                                  (clim3:vpos zone) c))))
      (:depth
       (call-with-zone-at a (constantly t) root
                          (lambda (zone) (setf (clim3:depth zone) b))))
      (:color
       (call-with-zone-at a (lambda (zone) (typep zone 'clim3:monochrome)) root
                          (lambda (zone)
                            (setf (clim3:color zone) (aref *zone-colors* b)))))
      (:ink
       (call-with-zone-at a #'any-ink-p root
                          (lambda (zone)
                            (setf (clim3:ink zone) (aref *damage-inks* b)))))
      (:factor
       (call-with-zone-at a (lambda (zone) (typep zone 'clim3:scaled)) root
                          (lambda (zone) (setf (clim3:scale-factor zone) b))))
      (:append
       (call-with-zone-at a (lambda (zone) (typep zone 'clim3-text::row)) root
                          (lambda (zone)
                            (let ((word (update-word b)))
                              (clim3-text::append-chars zone word 0 (length word)
                                                        (update-style b)
                                                        (update-color b))))))
      (:hide
       (call-with-zone-at a (lambda (zone) (eq (type-of zone) 'clim3:wrap)) root
                          (lambda (zone)
                            (unless (eq zone root)
                              (setf (clim3:children zone) nil))))))))

(defun call-with-damage-window (root width height scale function)
  (let* ((port (make-instance 'damage-port))
         (clim3:*port* port)
         (clim3-edit:*kill-ring* '())
         (clim3:*key-handler* clim3:*null-key-handler*)
         (clim3:*button-handler* clim3:*null-button-handler*))
    (clim3:connect root port)
    (let ((entry (clim3-framebuffer:find-zone-entry port root)))
      (clim3-framebuffer:change-window-scale entry scale)
      (set-test-entry-size entry width height)
      (unwind-protect (funcall function entry)
        (clim3:disconnect root port)))))

;;; Every class of zones

;;; The roots here are no windows. A menu could not be shown, and in a window it would run an
;;; event loop that nobody ends. So what would open one is left out.

(defparameter *keys-that-open-menus* '((:down) (:up) (:right) (#\Return) (#\Space)))

(defun opens-menu-p (entry operation)
  "True if a zone can open a menu when OPERATION is applied."
  (destructuring-bind (operator &optional argument shift-p &rest others) operation
    (declare (ignore others))
    (flet ((found-p (type path)
             (some (lambda (zone) (typep zone type)) path)))
      (case operator
        (:press
         (found-p '(or clim3-gadgets::menu-heading clim3-gadgets::option-pane)
                  (clim3-framebuffer::path-at-pointer entry)))
        ;; Text that no zone wants is typed as keys.
        ((:command :insert)
         (and (found-p '(or clim3-gadgets::menu-bar clim3-gadgets::option-pane)
                       (clim3-framebuffer::focus-path entry))
              (if (eq operator :insert)
                  (find #\Space argument)
                  (member (operation-keystroke argument shift-p) *keys-that-open-menus*
                          :test #'equal))))))))

(defun describe-operation-changes (holder entry descriptor operations)
  (let ((shown (progn (clim3:update holder (build-update descriptor))
                      (check-damage entry (copy-pixels entry)))))
    (dolist (operation operations)
      (if (eq (first operation) :edit)
          (progn (setf descriptor (edit-update descriptor (second operation)))
                 (clim3:update holder (build-update descriptor)))
          (unless (opens-menu-p entry operation)
            (apply-damage-operation entry holder operation)))
      (setf shown (check-damage entry shown)))
    (holds (zerop (areas-painted-again entry)))))

(defproperty damage.equals-a-complete-repaint
    ((descriptor (gen-update-zone))
     (operations (list (gen-damage-operation) :max-length 8))
     (width (gen-member 60 30 7 90)) (height (gen-member 40 12 5 80))
     (scale (apply #'gen-member *damage-scales*)))
    (:suite :clim3.properties.damage)
  (let ((holder (clim3:wrap))
        (*update-told* '()))
    (handler-bind ((clim3:missing-key #'muffle-warning))
      (call-with-damage-window
       holder width height scale
       (lambda (entry)
         (describe-operation-changes holder entry descriptor operations))))))

(defun menu-refused-p (kind variant operations)
  "Apply all OPERATIONS to a zone. The first value is true if the last one fails because a
menu can not be shown, and the second one if that was foretold."
  (let ((holder (clim3:wrap))
        (*update-told* '()))
    (handler-bind ((clim3:missing-key #'muffle-warning))
      (call-with-damage-window
       holder 60 40 1
       (lambda (entry)
         (clim3:update holder (build-update (list kind variant nil)))
         (clim3-framebuffer:update-entry entry)
         (dolist (operation (butlast operations))
           (apply-damage-operation entry holder operation))
         (let* ((operation (first (last operations)))
                (foretold-p (opens-menu-p entry operation)))
           (values (handler-case (progn (apply-damage-operation entry holder operation) nil)
                     (simple-error (condition)
                       (if (search "Nothing can be shown on top of" (princ-to-string condition))
                           t
                           (error condition))))
                   foretold-p)))))))

(5am:def-test damage.what-opens-a-menu-is-known (:suite :clim3.properties.damage)
  (let ((refused '()))
    (dolist (kind (mapcar #'update-kind-name *update-kinds*))
      (dolist (variant '(0 1 2 5))
        (dolist (operations (append (loop for h from 3 to 57 by 9
                                          append (loop for v from 3 to 39 by 9
                                                       collect `((:point ,h ,v) (:press))))
                                    (loop for command in *field-commands*
                                          collect `((:focus) (:command ,command nil))
                                          collect `((:focus) (:command ,command t)))
                                    '(((:focus) (:insert "a b")) ((:focus) (:type 3))
                                      ((:focus) (:compose "x")))))
          (multiple-value-bind (refused-p foretold-p) (menu-refused-p kind variant operations)
            (when refused-p
              (push (cons kind (first (last operations))) refused)
              (5am:is-true foretold-p "~s opens a menu for ~s" kind operations))))))
    (dolist (way '((:command-menu :press) (:option-pane :press) (:option-pane :insert "a b")))
      (5am:is (member way refused :test #'equal)))))

;;; Rows of trees. When a node is split or joined, its rows get another parent.

;;; An application can have nodes that paint something.
(defclass painted-leaf (clim3-layout::vleaf)
  ((%color :initform 4 :accessor leaf-color)))
(defclass tree-with-painted-leaves (clim3:vtree) ())

(defmethod 2-3-tree:leaf-class ((tree tree-with-painted-leaves))
  'painted-leaf)

(defmethod clim3-ext:paint :before ((zone painted-leaf))
  (clim3:paint-opaque (aref *zone-colors* (leaf-color zone))))

(defmethod clim3-ext:appearance ((zone painted-leaf))
  (leaf-color zone))

(define-generator gen-row-operation () #'consp
  (frequency (5 (tuple :insert (gen-boolean) (gen-natural) (gen-integer-in 0 5) (gen-integer-in 1 7)))
             (3 (tuple :delete (gen-boolean) (gen-natural)))
             ;; A row goes from one tree to the other.
             (2 (tuple :give (gen-boolean) (gen-natural) (gen-natural)))
             (2 (tuple :color (gen-boolean) (gen-natural) (gen-integer-in 0 5)))
             (2 (tuple :leaf (gen-boolean) (gen-natural) (gen-integer-in 0 5)))
             (3 (tuple :scroll (gen-boolean) (gen-integer-in -60 5)))
             (1 (tuple :depth (gen-boolean) (gen-integer-in -2 2)))))

(defun tree-row (color size)
  "Some rows can be looked through."
  (clim3:brick (+ 14 size) size
               (if (evenp size)
                   (clim3:opaque (aref *zone-colors* color))
                   (clim3:translucent (aref *zone-colors* color) 1/2))))

(defun apply-row-operation (trees operation)
  (destructuring-bind (kind first-p &optional a b c) operation
    (let* ((tree (if first-p (first trees) (second trees)))
           (other (if first-p (second trees) (first trees)))
           (count (clim3:zone-count tree)))
      (flet ((take (position)
               (prog1 (clim3:find-zone tree position)
                 (clim3:delete-zone tree position))))
        (ecase kind
          (:insert (clim3:insert-zone tree (tree-row b c) (mod a (1+ count))))
          (:delete (when (plusp count) (take (mod a count))))
          (:give (when (plusp count)
                   (clim3:insert-zone other (take (mod a count))
                                      (mod b (1+ (clim3:zone-count other))))))
          (:color (when (plusp count)
                    (setf (clim3:children (clim3:find-zone tree (mod a count)))
                          (clim3:opaque (aref *zone-colors* b)))))
          (:leaf (when (plusp count)
                   (let ((leaf (clim3-ext:parent (clim3:find-zone tree (mod a count)))))
                     (when (typep leaf 'painted-leaf)
                       (setf (leaf-color leaf) b)
                       (clim3-ext:note-changed leaf)))))
          (:scroll (if (typep tree 'clim3:vtree)
                       (setf (clim3:vpos tree) a)
                       (setf (clim3:hpos tree) a)))
          (:depth (setf (clim3:depth tree) a)))))))

(defproperty damage.rows-of-trees-that-split
    ((class (gen-member 'clim3:vtree 'clim3:htree 'tree-with-painted-leaves))
     (counts (tuple (gen-integer-in 0 30) (gen-integer-in 0 30)))
     (updates (list (list (gen-row-operation) :min-length 1 :max-length 4)
                    :min-length 1 :max-length 12))
     (scale (gen-member 1 2 3/2 1/2 1/3)))
    (:suite :clim3.properties.damage)
  (let ((trees (loop for count in counts
                     collect (let ((tree (make-instance class)))
                               (dotimes (i count tree)
                                 (clim3:insert-zone tree (tree-row (mod i 6) (1+ (mod i 5))) i)))))
        (between (clim3:brick 9 40 (clim3:opaque clim3:+white+))))
    (setf (clim3:hpos (second trees)) 8
          (clim3:vpos (second trees)) 3
          (clim3:depth (second trees)) 1
          (clim3:depth between) 1/2
          (clim3:hpos between) 5)
    (call-with-damage-window
     (clim3:wrap (clim3:bboard (list* between trees))) 40 40 scale
     (lambda (entry)
       (let ((shown (check-damage entry (copy-pixels entry))))
         (dolist (operations updates)
           (dolist (operation operations)
             (apply-row-operation trees operation))
           (setf shown (check-damage entry shown))))))))

;;; What is scrolled, together with other changes in the same update, and with zones around
;;; it that stay where they are.

(defclass depends-on-its-place (clim3:brick) ()
  (:documentation "A class of an application that says nothing about its look."))

(defmethod clim3-ext:paint :before ((zone depends-on-its-place))
  (clim3:paint-opaque (aref *zone-colors* (mod (floor (+ clim3-port::*zone-hpos*
                                                         clim3-port::*zone-vpos*))
                                               6))))

;;; Whether a class looks the same at every place, and also when it is cut, found out by its
;;; pixels. All classes of the library do. A class that is painted must be among them.

(defclass depends-on-its-cut (clim3:brick) ())

(defmethod clim3-ext:paint :before ((zone depends-on-its-cut))
  (clim3:paint-opaque (aref *zone-colors* (if (< (- clim3-port::*hend* clim3-port::*hstart*)
                                                 (* clim3-ext:*scale* (clim3:width zone)))
                                              1
                                              3))))

(defun library-painters ()
  "The classes of the library that have a method on PAINT."
  (remove-duplicates
   (loop for method in (sb-mop:generic-function-methods #'clim3-ext:paint)
         for class = (first (sb-mop:method-specializers method))
         for package = (package-name (symbol-package (class-name class)))
         when (and (uiop:string-prefix-p "CLIM3" package)
                   (not (uiop:string-prefix-p "CLIM3-DEMO" package))
                   (not (eq (symbol-package (class-name class)) (find-package '#:clim3-properties))))
           collect class)))

(defun painters-in (zone)
  "The classes whose methods paint ZONE and what is in it."
  (let ((painters (library-painters)))
    (remove-duplicates
     (loop for inner in (zones-in 'clim3:zone zone)
           append (intersection painters
                                (sb-mop:class-precedence-list (class-of inner)))))))

(defun pixels-at (zone scale hpos vpos width height)
  "What a window shows when ZONE is at that place in a view of that size."
  (let ((board (clim3:bboard* zone)))
    (setf (clim3:hpos zone) hpos
          (clim3:vpos zone) vpos)
    (unwind-protect
         (call-with-damage-window
          (clim3:wrap (clim3:bboard* (clim3:brick width height board))) (* 120 scale) (* 120 scale) scale
          (lambda (entry)
            (clim3-framebuffer:update-entry entry)
            (copy-pixels entry)))
      (setf (clim3:children board) '()))))

(defun pixels-moved-p (from to scale dh dv area)
  "True if TO shows AREA of FROM, moved by DH, DV. All numbers are units."
  (destructuring-bind (left top right bottom) (mapcar (lambda (place) (* scale place)) area)
    (loop for row from top below bottom
          always (loop for column from left below right
                       always (= (aref from row column)
                                 (aref to (+ row (* scale dv)) (+ column (* scale dh))))))))

(defun place-dependence (zone scale)
  "A list of :PLACE if ZONE looks different at another place, and of :CUT if a part of it does
when the rest is not in view."
  (let ((pixels (pixels-at zone scale 0 0 120 120)))
    (append (unless (pixels-moved-p pixels (pixels-at zone scale 14 20 120 120) scale 14 20
                                    '(0 0 90 90))
              '(:place))
            (unless (pixels-moved-p pixels (pixels-at zone scale -6 -4 30 24) scale -6 -4
                                    '(6 4 36 28))
              '(:cut)))))

(defparameter *kinds-of-the-library*
  (append (loop for kind in *update-kinds*
                append (loop for variant below 6
                             collect (list (update-kind-name kind) variant)))
          '((:submenu-mark 0) (:return-mark 0) (:return-mark 1) (:strips 0)
            (:output-strip 0)
            (:dividers 0) (:dividers 1)))
  "The kinds of the generator, and what it does not have.")

(defun build-zone-of-the-library (name variant)
  (case name
    (:output-strip
     (clim3:brick 20 20 (make-instance 'clim3-gadgets::output-strip :opacity 0.35)))
    (:submenu-mark
     (clim3:brick 20 20 (make-instance 'clim3-gadgets::submenu-mark
                                       :gadget (clim3-gadgets:button
                                                (clim3-gadgets:text "Button")
                                                (constantly nil)))))
    (:return-mark
     (let ((buttons (loop repeat 2
                          collect (clim3-gadgets:button (clim3-gadgets:text "Button")
                                                        (constantly nil)))))
       (clim3:brick 30 20 (make-instance 'clim3-application::return-mark
                                         :gadget (elt buttons variant) :buttons buttons))))
    (:dividers
     (clim3:brick 60 60 (funcall (if (zerop variant)
                                     #'clim3-gadgets:hsplit
                                     #'clim3-gadgets:vsplit)
                                 (list (clim3:opaque clim3:+red+)
                                       (clim3:opaque clim3:+blue+)
                                       (clim3:opaque clim3:+green+)))))
    ;; More is out of view below, so the lower strip has a triangle.
    (:strips
     (clim3:brick 40 70 (clim3-gadgets::overflow-scroll
                         (clim3:brick 40 200 (clim3:opaque clim3:+red+)))))
    (t
     (let ((kind (find name *update-kinds* :key #'update-kind-name)))
       (build-update (list* name variant nil
                            (if (eq (update-kind-arity kind) :none)
                                '()
                                '((:text 1 nil)))))))))

(defun zones-of-the-library ()
  (loop for (name variant) in *kinds-of-the-library*
        collect (build-zone-of-the-library name variant)))

(5am:def-test damage.the-library-looks-the-same-anywhere (:suite :clim3.properties.damage)
  (let ((size (clim3-sprawl:sprawl 40 40 40))
        (clim3:*port* (make-instance 'test-port))
        (seen '())
        (*update-told* '()))
    (flet ((control (class)
             (clim3:wrap (make-instance class :hsprawl size :vsprawl size))))
      (5am:is (equal '(:place :cut) (place-dependence (control 'depends-on-its-place) 1)))
      (5am:is (equal '(:cut) (place-dependence (control 'depends-on-its-cut) 1))))
    (handler-bind ((clim3:missing-key #'muffle-warning))
      (dolist (content (zones-of-the-library))
        (let ((zone (clim3:wrap content)))
          (dolist (scale '(1 2 3/2 1/2))
            (let ((dependence (place-dependence zone scale)))
              (5am:is (null dependence) "~s at scale ~a: ~s" content scale dependence)))
          (setf seen (union seen (painters-in zone))))))
    (5am:is (null (set-difference (library-painters) seen)))))

;;; The same for the inks. A pattern belongs to the zone that is painted with it, so it moves
;;; together with the zone, also if the distance is not a multiple of its period.

(defparameter *moves-of-patterns* '((14 20) (16 32) (30 30))
  "The periods of the patterns are 3, 5 and 7. The second move is a multiple of none, and it
is the one that has an entire number of pixels at the scale 5/4.")

(defun whole-pixels-p (scale &rest distances)
  (every (lambda (distance) (integerp (* scale distance))) distances))

(defun moved-alike-p (zone scale hpos vpos dh dv)
  "True if ZONE at HPOS, VPOS looks the same after a move by DH, DV."
  (pixels-moved-p (pixels-at zone scale hpos vpos 120 120)
                  (pixels-at zone scale (+ hpos dh) (+ vpos dv) 120 120)
                  scale dh dv '(0 0 80 80)))

(defun figures-with-line-styles ()
  (loop for (thickness dashes phase cap joint) in '((1 (3 2) 0 :butt :miter)
                                                    (1 (7 3 1 3) 5/2 :butt :bevel)
                                                    (3 (5 4) 1 :round :round)
                                                    (5/2 () 0 :square :miter))
        for style = (clim3:line-style :thickness thickness :dashes dashes :dash-phase phase
                                      :cap cap :joint joint)
        append (list (clim3:line 2 3 40 27 :line-style style)
                     (clim3:line 3 5 40 5 :line-style style)
                     (clim3:circle 20 20 15 :line-style style)
                     (clim3:rectangle 3 3 35 28 :line-style style))))

(defun zones-with-an-ink ()
  "One zone for each class of the library that has an ink, and figures."
  (let ((classes '())
        (result (figures-with-line-styles)))
    (dolist (content (zones-of-the-library) result)
      (let ((new (find-if (lambda (zone)
                            (and (any-ink-p zone) (not (member (class-of zone) classes))))
                          (zones-in 'clim3:zone content))))
        (when new
          (push (class-of new) classes)
          (push content result))))))

(5am:def-test damage.patterns-move-with-their-zones (:suite :clim3.properties.damage)
  (let ((clim3:*port* (make-instance 'test-port))
        (*update-told* '())
        (scales '(1 2 3/2 1/2 5/4)))
    (dolist (scale scales)
      (5am:is-true (some (lambda (move) (apply #'whole-pixels-p scale move))
                         *moves-of-patterns*)))
    (handler-bind ((clim3:missing-key #'muffle-warning))
      (dolist (content (zones-with-an-ink))
        (let ((zone (clim3:wrap content)))
          (loop for ink across *damage-inks*
                do (dolist (inner (zones-in 'clim3:zone content))
                     (when (any-ink-p inner)
                       (setf (clim3:ink inner) ink)))
                   (dolist (scale scales)
                     ;; From the second place, no edge is at the edge of a pixel for 3/2.
                     (loop for (hpos vpos) in '((0 0) (1 1))
                           do (loop for (dh dv) in *moves-of-patterns*
                                    do (when (whole-pixels-p scale dh dv)
                                         (5am:is-true
                                          (moved-alike-p zone scale hpos vpos dh dv)
                                          "~s with ~s at scale ~a from ~a, ~a by ~a, ~a"
                                          content ink scale hpos vpos dh dv)))))))))
    ;; Without this, the patterns could be too small to be seen.
    (let* ((opaque (clim3:opaque clim3:+white+))
           (zone (clim3:wrap (clim3:brick 40 40 opaque))))
      (setf (clim3:ink opaque) (aref *damage-inks* 4))
      (let ((pixels (pixels-at zone 1 0 0 120 120)))
        (5am:is-false (pixels-moved-p pixels pixels 1 1 0 '(0 0 30 30))))
      ;; Half a pixel is no move: neither rounding shows the same.
      (5am:is-false (whole-pixels-p 3/2 1 0))
      (let ((from (pixels-at zone 3/2 0 0 120 120))
            (to (pixels-at zone 3/2 1 0 120 120)))
        (dolist (distance '(1 2))
          (5am:is-false (pixels-moved-p from to 3/2 (/ distance 3/2) 0 '(0 0 30 30))))))))

(defparameter *scrolled-kinds*
  '(:text :measured-text :image :masked :figure :paragraph :button :text-field :scroller
    :place :framed :plain))

(defun scrolled-row (kind variant)
  (case kind
    (:place (make-instance 'depends-on-its-place
                           :hsprawl (clim3-sprawl:sprawl 20 20 20)
                           :vsprawl (clim3-sprawl:sprawl 7 7 7)))
    (:framed (clim3-gadgets::framed (clim3:brick 25 (* 3 variant))
                                    :thickness (if (evenp variant) 1 9)
                                    :background (aref *zone-colors* variant)))
    (:plain (clim3:brick (+ 9 (* 5 variant)) (1+ variant)
                         (clim3:opaque (aref *zone-colors* variant))))
    (t (build-update (list kind variant nil)))))

(define-generator gen-scrolled-row () #'consp
  (tuple (apply #'gen-member *scrolled-kinds*) (gen-integer-in 0 5)))

(define-generator gen-scrolled-operation () #'consp
  (frequency (8 (tuple :scroll (gen-boolean) (gen-integer-in -12 12) (gen-integer-in -40 40)))
             (2 (tuple :insert (gen-boolean) (gen-natural) (gen-scrolled-row)))
             (2 (tuple :delete (gen-boolean) (gen-natural)))
             (2 (tuple :color (gen-boolean) (gen-natural) (gen-integer-in 0 5)))
             ;; Two zones in the scroller that overlap change their order.
             (2 (tuple :swap (gen-boolean)))
             (1 (tuple :around (gen-integer-in 0 4) (gen-integer-in 0 60)))
             (1 (tuple :point (gen-integer-in 0 90) (gen-integer-in 0 60)))))

(defstruct (scrolled (:copier nil)) scroller rows pair)

(defun make-view-of-rows (container)
  "A view of CONTAINER. In front of the rows are two zones that overlap."
  (let ((pair (loop for color in '(1 3) for i from 0
                    collect (let* ((ink (aref *zone-colors* color))
                                   (zone (clim3:wrap (clim3:brick 14 12 (clim3:opaque ink)))))
                              (setf (clim3:hpos zone) (+ 6 (* 5 i))
                                    (clim3:vpos zone) (+ 4 (* 6 i))
                                    (clim3:depth zone) (- -1 i))
                              zone))))
    (make-scrolled :scroller (clim3:scroll (clim3:pile* (clim3:bboard pair) container))
                   :rows container :pair pair)))

(defun make-scrolled-view (rows vtree-p)
  (let ((rows (loop for (kind variant) in rows
                    collect (clim3:left (scrolled-row kind variant)))))
    (make-view-of-rows (if vtree-p
                           (let ((tree (clim3:vtree)))
                             (loop for row in rows for i from 0
                                   do (clim3:insert-zone tree row i))
                             tree)
                           (clim3:vbox rows)))))

(defun apply-scrolled-operation (views around entry operation)
  (destructuring-bind (kind &optional a b c) operation
    (let* ((view (if a (first views) (second views)))
           (scroller (scrolled-scroller view))
           (rows (scrolled-rows view))
           (tree-p (typep rows 'clim3:vtree))
           (count (if tree-p (clim3:zone-count rows) (length (clim3:children rows)))))
      (ecase kind
        (:scroll (clim3:scroll-by scroller b c))
        (:insert (let ((row (clim3:left (apply #'scrolled-row c)))
                       (position (mod b (1+ count))))
                   (if tree-p
                       (clim3:insert-zone rows row position)
                       (let ((children (clim3:children rows)))
                         (setf (clim3:children rows)
                               (append (subseq children 0 position) (list row)
                                       (nthcdr position children)))))))
        (:delete (when (plusp count)
                   (let ((position (mod b count)))
                     (if tree-p
                         (clim3:delete-zone rows position)
                         (setf (clim3:children rows)
                               (remove (elt (clim3:children rows) position)
                                       (clim3:children rows)))))))
        (:color (let ((zones (remove-if-not #'any-ink-p (zones-in 'clim3:monochrome rows))))
                  (when zones
                    (setf (clim3:color (elt zones (mod b (length zones))))
                          (aref *zone-colors* c)))))
        (:swap (destructuring-bind (first second) (scrolled-pair view)
                 (rotatef (clim3:depth first) (clim3:depth second))))
        (:around (let ((zone (elt around (mod a (length around)))))
                   (setf (clim3:hpos zone) b)))
        (:point (clim3-framebuffer:handle-pointer-position entry a b))))))

(defun zones-around-views ()
  "Zones above the views, between their halves, and behind them."
  (let ((pattern (clim3:opaque clim3:+white+))
        (opacities (make-array '(12 12) :element-type 'double-float :initial-element 0.4d0)))
    (setf (clim3:ink pattern) (aref *damage-inks* 4))
    (loop for (zone width height hpos vpos depth)
            in (list (list (clim3:opaque clim3:+black+) 9 30 30 10 -5)
                     (list (clim3:translucent clim3:+red+ 1/2) 30 6 20 25 -4)
                     (list (clim3:masked clim3:+blue+ opacities) 12 12 50 20 -3)
                     (list (clim3:opaque (aref *zone-colors* 5)) 45 30 0 0 5)
                     (list (clim3:opaque (aref *zone-colors* 4)) 60 50 10 15 6)
                     (list pattern 90 60 0 0 9))
          collect (let ((brick (clim3:brick width height zone)))
                    (setf (clim3:hpos brick) hpos
                          (clim3:vpos brick) vpos
                          (clim3:depth brick) depth)
                    brick))))

(defparameter *scrolled-scales* '(1 1 1 2 3/2 5/4 121/120 6/25 1/3))

(defun scroll-and-check (rows tree-p updates scale)
  "Return what a port did for the updates."
  (let* ((views (loop for list in rows collect (make-scrolled-view list tree-p)))
         (around (zones-around-views))
         (*update-told* '())
         (halves (loop for view in views
                       collect (clim3:brick 45 60 (scrolled-scroller view))))
         (root (clim3:wrap (clim3:pile* (clim3:hbox halves) (clim3:bboard around)))))
    (handler-bind ((clim3:missing-key #'muffle-warning))
      (call-with-damage-window
       root 90 60 scale
       (lambda (entry)
         (clim3-port:call-counting-work
          (lambda ()
            (let ((shown (check-damage entry (copy-pixels entry))))
              (dolist (operations updates)
                (dolist (operation operations)
                  (apply-scrolled-operation views around entry operation))
                (setf shown (check-damage entry shown)))))
          (clim3-framebuffer:port entry)))))))

(defproperty damage.scrolled-contents
    ((rows (tuple (list (gen-scrolled-row) :min-length 3 :max-length 14)
                  (list (gen-scrolled-row) :min-length 3 :max-length 14)))
     (tree-p (gen-boolean))
     (updates (list (list (gen-scrolled-operation) :min-length 1 :max-length 4)
                    :min-length 1 :max-length 8))
     (scale (apply #'gen-member *scrolled-scales*)))
    (:suite :clim3.properties.damage :max-size 30)
  (scroll-and-check rows tree-p updates scale))

;;; Text that is edited, selected and composed

(defproperty damage.typing
    ((field (gen-integer-in 0 5)) (editor (gen-integer-in 0 5))
     (operations (list (frequency (4 (gen-typing)) (1 (gen-damage-event)))
                       :min-length 2 :max-length 30))
     (width (gen-integer-in 40 260)) (height (gen-integer-in 20 90))
     (scale (apply #'gen-member *damage-scales*)))
    (:suite :clim3.properties.damage)
  (let ((holder (clim3:wrap))
        (*update-told* '()))
    (with-test-fonts ()
      (call-with-damage-window
       holder width height scale
       (lambda (entry)
         (describe-operation-changes
          holder entry
          (list :hbox 0 nil (list :text-field field nil) (list :text-editor editor nil))
          operations))))))

;;; Text with glyphs of several fonts and combining characters, behind and in front
;;; of areas that move

(define-generator gen-mixed-zone () #'consp
  (tuple (gen-member :text :line :paragraph) (gen-mixed-text) (gen-text-style)
         (gen-integer-in -5 30) (gen-integer-in -5 30)))

(defun placed-zone (hpos vpos zone)
  "ZONE at a place that the client can change, unlike that of CLIM3:AT."
  (setf (clim3:hpos zone) hpos
        (clim3:vpos zone) vpos)
  zone)

(defun build-mixed-zone (descriptor)
  (destructuring-bind (kind text style hpos vpos) descriptor
    (let ((style (aref *text-styles* style)))
      (placed-zone
       hpos vpos
       (ecase kind
         (:text (clim3-text:text text style (aref *zone-colors* 0)))
         (:line (let ((line (make-instance 'clim3-text:line :style style)))
                  (clim3-text::append-chars line text 0 (length text) style
                                            (aref *zone-colors* 1))
                  line))
         (:paragraph (clim3:brick 40 60 (clim3:paragraph text :style style))))))))

(defproperty damage.mixed-text
    ((zones (list (gen-mixed-zone) :min-length 1 :max-length 3))
     (areas (list (tuple (gen-integer-in 0 60) (gen-integer-in 0 40)
                         (gen-integer-in 1 12) (gen-integer-in 1 3))
                  :min-length 1 :max-length 3))
     (operations (list (gen-damage-change) :min-length 1 :max-length 8))
     (scale (apply #'gen-member *damage-scales*)))
    (:suite :clim3.properties.damage)
  (with-test-fonts ()
    (let ((root (clim3:wrap
                 (apply #'clim3:bboard*
                        (append (loop for (hpos vpos width height) in areas
                                      collect (placed-zone
                                               hpos vpos
                                               (clim3:brick
                                                width height
                                                (clim3:opaque
                                                 (aref *zone-colors* 3)))))
                                (mapcar #'build-mixed-zone zones))))))
      (call-with-damage-window
       root 80 60 scale
       (lambda (entry)
         (let ((shown (check-damage entry (copy-pixels entry))))
           (dolist (operation operations)
             (apply-damage-operation entry root operation)
             (setf shown (check-damage entry shown)))))))))

;;; Damage that is a single row of pixels, at every place in a text with several
;;; lines, before and after the text gets another width or scale

(define-generator gen-mixed-item () #'consp
  (tuple (gen-mixed-text) (gen-text-style) (gen-integer-in 0 5) (gen-boolean)))

(defun check-single-rows (entry)
  (let* ((zone (clim3-framebuffer:zone entry))
         (clim3:*port* (clim3-framebuffer:port entry))
         (expected (complete-repaint entry))
         (width (array-dimension expected 1)))
    (dotimes (row (array-dimension expected 0))
      (let ((pixels (make-array (array-dimensions expected)
                                :element-type '(unsigned-byte 32)
                                :initial-element +poison+)))
        (clim3-framebuffer::paint-area zone pixels (list 0 row width (1+ row)) #xffffff)
        (dotimes (other-row (array-dimension expected 0))
          (dotimes (column width)
            (holds (= (aref pixels other-row column)
                      (if (= other-row row) (aref expected row column) +poison+))
                   "with row ~D damaged, at row ~D, column ~D" row other-row column)))))))

(defproperty damage.single-rows-of-a-paragraph
    ((items (list (gen-mixed-item) :max-length 5))
     (align (gen-member :left :center :right)) (line-spacing (gen-integer-in 0 3))
     (steps (list (tuple (gen-integer-in 1 90) (apply #'gen-member *damage-scales*))
                  :min-length 1 :max-length 4)))
    (:suite :clim3.properties.damage)
  (flet ((make-root ()
           (clim3:wrap
            (clim3:paragraph
             (loop for (text style color newline-p) in items
                   collect (list (format nil "~A~:[~;~%~]" text newline-p)
                                 :style (aref *text-styles* style)
                                 :color (aref *zone-colors* color)))
             :style (aref *text-styles* 0)
             :align align :line-spacing line-spacing)))
         (show (entry width scale)
           (clim3-framebuffer:change-window-scale entry scale)
           (set-test-entry-size entry width 40)
           (check-damage entry (copy-pixels entry))))
    (with-test-fonts ()
      (call-with-damage-window
       (make-root) 1 1 1
       (lambda (entry)
         (loop for (width scale) in steps
               do (let ((shown (show entry width scale)))
                    (check-single-rows entry)
                    (call-with-damage-window
                     (make-root) 1 1 1
                     (lambda (new-entry)
                       (holds (null (first-difference
                                     shown (show new-entry width scale)))))))))))))

;;; Overlapping, hidden and thin zones

(defproperty damage.overlaps-and-thin-zones
    ((descriptor (gen-scaled-hierarchy))
     (operations (list (gen-damage-change) :max-length 10))
     (width (gen-integer-in 1 50)) (height (gen-integer-in 1 50))
     (scale (apply #'gen-member *damage-scales*)))
    (:suite :clim3.properties.damage)
  (with-zone-registry ()
    (let ((root (clim3:wrap (build-zone descriptor))))
      (call-with-damage-window
       root width height scale
       (lambda (entry)
         (let ((shown (check-damage entry (copy-pixels entry))))
           (dolist (operation operations)
             (apply-damage-operation entry root operation)
             (setf shown (check-damage entry shown)))))))))

;;; Many small zones close to each other, most of which overlap. At a small scale
;;; several of them share a pixel, and at an uneven one their edges are between
;;; pixels.

(defun gen-crowd (depth)
  (flet ((size ()
           ;; What is inside a small zone can not be seen.
           (if (zerop depth)
               (generator (frequency (1 (gen-integer-in 0 3)) (1 (gen-integer-in 2 9))))
               (generator (frequency (1 (gen-integer-in 0 3)) (4 (gen-integer-in 5 14))))))
         (content ()
           (if (zerop depth)
               (generator (frequency (3 (tuple :opaque (gen-integer-in 0 5)))
                                     (1 (tuple :translucent (gen-integer-in 0 5)
                                               (gen-integer-in 1 3)))))
               (generator (chain () (gen-crowd (1- depth)))))))
    (generator
     (frequency
      (6 (tuple :bboard (list (tuple (gen-integer-in -2 7) (gen-integer-in -2 7)
                                     (tuple :brick (size) (size) (content)))
                              :min-length 1 :max-length 5)))
      (1 (tuple :scaled (apply #'gen-member *damage-scales*) (content)))
      (1 (tuple :hbox (list (tuple :brick (size) (size) (content))
                            :min-length 1 :max-length 4)))))))

(define-generator gen-crowded-zones () #'zone-descriptor-p
  (frequency (2 (gen-crowd 0)) (2 (gen-crowd 1)) (1 (gen-crowd 2))))

(define-generator gen-small-change () #'damage-operation-p
  (frequency
   (4 (tuple :move (gen-natural) (gen-integer-in -2 7) (gen-integer-in -2 7)))
   (4 (tuple :depth (gen-natural) (gen-integer-in -2 2)))
   (3 (tuple :color (gen-natural) (gen-integer-in 0 5)))
   (3 (tuple :ink (gen-natural) (gen-integer-in 0 5)))
   (1 (tuple :factor (gen-natural) (apply #'gen-member *damage-scales*)))))

(defproperty damage.crowded-zones
    ((descriptor (gen-crowded-zones))
     (operations (list (gen-small-change) :min-length 2 :max-length 50))
     (width (gen-integer-in 1 16)) (height (gen-integer-in 1 16))
     (scale (gen-member 1 1/2 3/4 1/3 5/4 2/3 2 2/5 1/2 1/3)))
    (:suite :clim3.properties.damage)
  (with-zone-registry ()
    (let ((root (clim3:wrap (build-zone descriptor))))
      (call-with-damage-window
       root width height scale
       (lambda (entry)
         (let ((shown (check-damage entry (copy-pixels entry))))
           (dolist (operation operations)
             (apply-damage-operation entry root operation)
             (setf shown (check-damage entry shown)))))))))

;;; Layers in two windows of a port. Several things can happen between two
;;; updates, such as a layer that is closed while what is behind it changes.

(define-generator gen-layer-operation () #'consp
  (frequency
   (3 (tuple :add))
   (6 (tuple :float (tuple (gen-integer-in 0 24) (gen-integer-in 0 24)
                           (gen-integer-in 0 6) (gen-integer-in 0 6))
             (gen-boolean) (gen-member :below :right :center)
             (tuple :brick (gen-integer-in 1 14) (gen-integer-in 1 40)
                    (gen-crowd 0))))
   (2 (tuple :sink (gen-natural)))
   (2 (tuple :remove (gen-natural)))
   (3 (tuple :scroll (gen-natural) (gen-integer-in -3 3)))
   (6 (tuple :change (gen-small-change)))
   (1 (tuple :resize (gen-integer-in 0 30) (gen-integer-in 0 30)))
   (1 (tuple :scale (apply #'gen-member *damage-scales*)))
   (2 (tuple :title (gen-window-title)))
   (1 (tuple :icon (gen-integer-in 0 2)))
   (1 (tuple :refuse-to-close))))

(define-generator gen-layer-step () #'consp
  (list (tuple (gen-boolean) (gen-layer-operation)) :min-length 1 :max-length 3))

(defun close-and-refuse (entry)
  "The window system closes the window of ENTRY, and the application keeps it."
  (let ((port (clim3-framebuffer:port entry)))
    (clim3-framebuffer:destroy-zone-entry port entry)
    (clim3-ext:post-event port (list :closed entry))
    (handler-bind ((clim3:close-requested
                     (lambda (condition)
                       (declare (ignore condition))
                       (invoke-restart 'continue))))
      (handle-posted-events port))))

(defun apply-layer-operation (entry operation)
  (let* ((window (clim3-framebuffer:zone entry))
         (layers (clim3-ext:layers window)))
    (destructuring-bind (kind &optional a b c d) operation
      (ecase kind
        (:add (clim3-ext:add-layer window (make-instance 'clim3-ext:layer)))
        (:float
         (when layers
           (clim3-ext:float-zone
            (first layers) (clim3-ext:fitting-scroll (build-zone d))
            :anchor (or (and b (nth-zone (first a) (constantly t) (clim3:child window)))
                        a)
            :side c)))
        (:sink
         (let ((floating (loop for layer in layers append (clim3:children layer))))
           (when floating
             (let ((zone (nth (mod a (length floating)) floating)))
               (clim3-ext:sink-zone (clim3-ext:parent zone) zone)))))
        (:remove
         (when layers
           (clim3-ext:remove-layer window (nth (mod a (length layers)) layers))))
        (:scroll
         (let ((zone (nth-zone a (lambda (zone) (typep zone 'clim3-ext:fitting-scroll))
                               window)))
           (when zone
             (clim3:scroll-by-units zone :vertical :line b))))
        (:change (apply-damage-operation entry window a))
        (:resize (set-test-entry-size entry a b))
        (:scale (clim3-framebuffer:change-window-scale entry a))
        (:title (setf (clim3:title window) a))
        (:icon (setf (clim3:icon window) (test-icon a)))
        (:refuse-to-close
         (when (test-entry-alive entry)
           (close-and-refuse entry)))))))

(defun expected-layer-damage (operations)
  (cond ((find :refuse-to-close operations :key #'first) :everything)
        ((every (lambda (operation) (member (first operation) '(:title :icon)))
                operations)
         :nothing)))

(defproperty damage.layers
    ((contents (tuple (gen-crowded-zones) (gen-crowded-zones)))
     (steps (list (gen-layer-step) :min-length 2 :max-length 30))
     (width (gen-integer-in 1 26)) (height (gen-integer-in 1 26))
     (scale (gen-member 1 1 1/2 3/2 2 2/3)))
    (:suite :clim3.properties.damage)
  (with-zone-registry ()
    (destructuring-bind (root other-root)
        (loop for content in contents collect (clim3:window (build-zone content)))
      (call-with-damage-window
       root width height scale
       (lambda (entry)
         (let ((port (clim3-framebuffer:port entry)))
           (clim3:connect other-root port)
           (let* ((other (clim3-framebuffer:find-zone-entry port other-root))
                  (entries (list entry other)))
             (set-test-entry-size other height width)
             (dolist (entry entries)
               (check-damage entry (copy-pixels entry)))
             (dolist (step steps)
               (loop for (other-p operation) in step
                     do (apply-layer-operation (if other-p other entry) operation))
               (loop for entry in entries
                     for other-p in '(nil t)
                     for operations = (loop for (p operation) in step
                                            when (eq p other-p) collect operation)
                     do (check-damage entry (copy-pixels entry)
                                      (expected-layer-damage operations))))
             (holds (null (test-port-problems port))))
           (clim3:disconnect other-root port)))))))

;;; Menus, with their own event loops

(defmethod clim3:event-loop :around ((port damage-port))
  (cond ((null *twin-with-menu*)
         (call-next-method))
        (t
         (funcall *twin-with-menu*)
         (throw 'away nil))))

(defproperty damage.menus
    ((operations (list (frequency (6 (gen-twin-operation))
                                  (2 (tuple :menu (gen-twin-items)
                                            (gen-integer-in -10 200)
                                            (gen-integer-in -10 200))))
                       :max-length 30))
     (scale (gen-member 1 3/2 1/2)))
    (:suite :clim3.properties.damage)
  (let ((root (clim3:window (twin-content 0))))
    (call-with-damage-window
     root 200 200 scale
     (lambda (entry)
       (let ((port (clim3-framebuffer:port entry)))
         (labels ((check ()
                    (check-damage entry (copy-pixels entry)))
                  (run ()
                    (check)
                    (loop until (null operations)
                          do (perform (pop operations))
                             (handle-posted-events port)
                             (check)))
                  (perform (operation)
                    (destructuring-bind (kind &optional a b c) operation
                      (ecase kind
                        (:menu
                         (clim3-gadgets::run-menu
                          root (make-instance 'clim3-gadgets::menu-layer)
                          (lambda (layer)
                            (clim3-gadgets::open-panel
                             layer (clim3-gadgets::parse-menu-items a)
                             :anchor (list b c 1 1) :side :below))))
                        (:plain
                         (let ((layer (make-instance 'clim3-gadgets:transient-layer
                                                     :press-dismisses-p a)))
                           (clim3-gadgets:call-with-transient-layer
                            port root layer
                            (lambda ()
                              (clim3-gadgets:show-transient-zone
                               layer (twin-content 0) :side :center)
                              (clim3:event-loop port)))))
                        (:capture nil)
                        ((:throw :error)
                         (when (layers-in-entry entry) (throw 'away nil)))
                        ((:move :leave :resize :content :focus-out :press :release
                          :wheel :key)
                         (perform-twin-operation entry operation))))
                    (classify (if (layers-in-entry entry) :open :closed))))
           (let ((*twin-with-menu* #'run))
             (check)
             (loop until (null operations)
                   do (catch 'away (run))
                      (check)))))))))

;;; What arrives on a real display. The window system gets some frames and not
;;; others, so its buffers are older than the previous update.

(defun change-only-p (operation)
  (not (member (first operation) '(:resize :scale))))

(defproperty damage.display-shows-the-pixels
    ((descriptor (gen-scaled-hierarchy))
     (operations (list (tuple (gen-damage-change) (gen-boolean)) :min-length 2
                                                                 :max-length 14))
     (scale (gen-member 1 2 3/2)))
    (:suite :clim3.properties.damage :cost :window
     :skip-when (displays-skip-reason))
  (with-display-scale ("HEADLESS-1" scale)
    (let ((errors (sdl-errors)))
      (with-sdl-window (zone port entry (list :brick 120 80 descriptor))
        (await-display-scale port entry scale)
        (move-to-corner "HEADLESS-1")
        (sdl-settle port)
        (flet ((check ()
                 (let ((pixels (clim3-sdl:read-window-pixels zone port)))
                   (holds (null (first-difference (shown-pixels entry)
                                                  (complete-repaint entry))))
                   (holds (null (first-difference pixels (shown-pixels entry))))
                   (holds (null (screenshot-difference "HEADLESS-1" pixels))))))
          (loop for (operation wait-p) in operations
                do (when (change-only-p operation)
                     (apply-damage-operation entry zone operation)
                     (clim3-framebuffer:update-entry entry)
                     (when wait-p
                       (clim3:process-events port :timeout 1/50))))
          (check)))
      (holds (eql (sdl-errors) errors)))))

;;; Classes that do not say what they look like

(defvar *fickle-color* 0)

(defclass fickle-zone (clim3:opaque) ())

(defmethod clim3-ext:paint ((zone fickle-zone))
  (clim3:paint-opaque (aref *zone-colors* *fickle-color*)))

(defclass fickle-frame (clim3:wrap) ())

(defmethod clim3-ext:paint ((zone fickle-frame))
  (call-next-method)
  (clim3:with-area (0 0 3 (clim3:height zone))
    (clim3:paint-opaque (aref *zone-colors* *fickle-color*))))

(defproperty damage.unknown-looks-are-painted-again
    ((hpos (gen-integer-in -5 40)) (vpos (gen-integer-in -5 40))
     (frame-p (gen-boolean)) (covered-p (gen-boolean))
     (colors (list (gen-integer-in 0 5) :max-length 5)))
    (:suite :clim3.properties.damage)
  (let* ((*fickle-color* 0)
         (marker (clim3:opaque (aref *zone-colors* 0)))
         (zone (clim3:brick 12 9 (if frame-p
                                     (make-instance 'fickle-frame
                                                    :children (clim3:brick 20 20))
                                     (make-instance 'fickle-zone :color clim3:+black+))))
         (cover (clim3:brick 6 40 (clim3:translucent (aref *zone-colors* 1) 0.5)))
         (root (clim3:bboard (list* (clim3:brick 5 5 marker) zone
                                    (if covered-p (list cover) '())))))
    (setf (clim3:hpos zone) hpos
          (clim3:vpos zone) vpos
          (clim3:depth cover) -1)
    (call-with-damage-window
     root 40 40 1
     (lambda (entry)
       (let ((shown (check-damage entry (copy-pixels entry))))
         (loop for color in colors
               for number from 1
               do (setf *fickle-color* color
                        (clim3:color marker) (aref *zone-colors* (mod number 6)))
                  (setf shown (check-damage entry shown))))))))

;;; Classes that paint something, to be combined with a class of the library that says
;;; what it looks like and whether it hides what is behind it. Such a zone is painted
;;; whenever something else is different.

(defun paint-badge (zone)
  (clim3:with-area (0 0 5 (clim3:height zone))
    (clim3:paint-opaque (aref *zone-colors* *fickle-color*))))

(defclass badge-mixin () ())

(defmethod clim3-ext:paint ((zone badge-mixin))
  (when (next-method-p)
    (call-next-method))
  (paint-badge zone))

(defclass badge-before-mixin () ())

(defmethod clim3-ext:paint :before ((zone badge-before-mixin))
  (paint-badge zone))

(defclass badge-after-mixin () ())

(defmethod clim3-ext:paint :after ((zone badge-after-mixin))
  (paint-badge zone))

(defclass badge-instead-mixin () ())

(defmethod clim3-ext:paint :around ((zone badge-instead-mixin))
  (paint-badge zone))

(defparameter *badge-mixins*
  '(badge-mixin badge-before-mixin badge-after-mixin badge-instead-mixin))

(defun class-with-badge (mixin base badge-first-p)
  (let ((superclasses (if badge-first-p (list mixin base) (list base mixin))))
    (sb-mop:ensure-class (intern (format nil "~{~a-AND-~a~}" superclasses)
                                 '#:clim3-properties)
                         :direct-superclasses superclasses)))

(defproperty damage.mixins-that-paint-are-noticed
    ((mixin (apply #'gen-member *badge-mixins*))
     (base (gen-member 'clim3:opaque 'clim3:translucent)) (badge-first-p (gen-boolean))
     (colors (list (gen-integer-in 0 5) :min-length 1 :max-length 5)))
    (:suite :clim3.properties.damage)
  (let* ((*fickle-color* 0)
         (behind (clim3:opaque (aref *zone-colors* 0)))
         (zone (make-instance (class-with-badge mixin base badge-first-p)
                              :color (aref *zone-colors* 1)))
         (marker (clim3:opaque (aref *zone-colors* 0)))
         (root (clim3:hbox* (clim3:brick 20 15 (clim3:pile* zone behind))
                            (clim3:brick 5 15 marker))))
    (setf (clim3:depth behind) 1)
    (call-with-damage-window
     root 25 15 1
     (lambda (entry)
       (loop for color in (cons 0 colors)
             for number from 1
             do (setf *fickle-color* color
                      (clim3:color marker) (aref *zone-colors* (mod number 6)))
                (clim3-framebuffer:update-entry entry)
                (holds (null (first-difference
                              (shown-pixels entry)
                              (let ((clim3-framebuffer:*hidden-zones-painted-p* t))
                                (complete-repaint entry))))))))))

;;; The example of the specification: the combined class answers for all that it paints.

(defclass counting-badge-mixin ()
  ((%count :initform 0 :accessor badge-count)))

(defmethod clim3-ext:paint :after ((zone counting-badge-mixin))
  (clim3:with-area (0 0 5 (clim3:height zone))
    (clim3:paint-opaque (aref *zone-colors* (badge-count zone)))))

(defclass badged-opaque (clim3:opaque counting-badge-mixin) ())

(defmethod clim3-ext:appearance ((zone badged-opaque))
  (list (badge-count zone) (call-next-method)))

(defmethod clim3-ext:covers-p ((zone badged-opaque))
  (call-next-method))

(defproperty damage.combined-classes-can-answer
    ((counts (list (gen-integer-in 0 5) :min-length 1 :max-length 5)))
    (:suite :clim3.properties.damage)
  (let* ((zone (make-instance 'badged-opaque :color clim3:+red+))
         (root (clim3:wrap zone)))
    (holds (eq :known (clim3-paint:zone-kind zone)))
    (holds (eq :asked (clim3-framebuffer::zone-way zone)))
    ;; Nothing else is different.
    (call-with-damage-window
     root 20 15 1
     (lambda (entry)
       (let ((shown (check-damage entry (copy-pixels entry))))
         (dolist (count counts)
           (setf (badge-count zone) count)
           (setf shown (check-damage entry shown))
           (holds (null (first-difference (shown-pixels entry) (complete-repaint entry))))))))))

;;; The library says what its zones look like, so that not too much is painted.
(defparameter *classes-with-unknown-looks*
  '(clim3:masked clim3-demo-shapes::lamp clim3-demo-shapes::waves
    clim3-demo-text::measured-text clim3-demo-text::cut-line))

(defproperty damage.looks-of-the-library-are-known ((index (gen-natural)))
    (:suite :clim3.properties.damage)
  (let* ((names (remove-if (lambda (name) (member name *abstract-zone-classes*))
                           (zone-classes-of-the-library)))
         (class (find-class (nth (mod index (length names)) names))))
    (unless (sb-mop:class-finalized-p class)
      (sb-mop:finalize-inheritance class))
    (holds (eq (eq :unknown (clim3-paint:compute-kind class))
               (and (member (class-name class) *classes-with-unknown-looks*) t))
           "~S" class)))

;;; A small change paints little.
(defproperty damage.one-zone-is-as-much-as-is-painted
    ((index (gen-integer-in 0 99)) (scale (gen-member 1 2)))
    (:suite :clim3.properties.damage)
  (let* ((zones (loop repeat 100 collect (clim3:opaque (aref *zone-colors* 0))))
         (matrix (make-array '(10 10) :initial-contents
                             (loop for row below 10
                                   collect (loop for column below 10
                                                 collect (clim3:brick
                                                          4 4 (nth (+ (* 10 row) column)
                                                                   zones))))))
         (root (clim3:bboard* (clim3:grid matrix))))
    (call-with-damage-window
     root (* 40 scale) (* 40 scale) scale
     (lambda (entry)
       (check-damage entry (copy-pixels entry))
       (setf (clim3:color (nth index zones)) (aref *zone-colors* 1))
       (setf (port-damage (clim3-framebuffer:port entry)) '())
       (clim3-framebuffer:update-entry entry)
       (multiple-value-bind (row column) (floor index 10)
         (holds (equal (port-damage (clim3-framebuffer:port entry))
                       (list (list (* 4 scale column) (* 4 scale row)
                                   (* 4 scale (1+ column)) (* 4 scale (1+ row)))))))))))

;;; Regions

(define-generator gen-area () #'consp
  (map (lambda (left top width height) (list left top (+ left width) (+ top height)))
       (gen-integer-in 0 60) (gen-integer-in 0 60)
       (gen-integer-in 0 12) (gen-integer-in 0 12)))

(defproperty damage.regions-contain-their-areas
    ((areas (list (gen-area) :max-length 40)))
    (:suite :clim3.properties.damage)
  (let ((region '()))
    (dolist (area areas)
      (setf region (clim3-framebuffer::add-area area region))
      (holds (<= (length region) clim3-framebuffer::*maximum-area-count*)))
    (loop for (left top right bottom) in areas
          do (loop for row from top below bottom
                   do (loop for column from left below right
                            do (holds (damaged-pixel-p region row column)))))
    (when (null (remove-if #'clim3-framebuffer::area-empty-p areas))
      (holds (null region)))))

(define-generator gen-screen-area () #'consp
  (map (lambda (left top width height) (list left top (+ left width) (+ top height)))
       (gen-integer-in -50 5120) (gen-integer-in -50 1440)
       (gen-integer-in 0 5120) (gen-integer-in 0 1440)))

(define-generator gen-any-area () #'consp
  (frequency (1 (gen-area)) (1 (gen-screen-area))))

(defproperty damage.joining-costs-the-pixels-between
    ((area1 (gen-any-area)) (area2 (gen-any-area)))
    (:suite :clim3.properties.damage)
  (holds (= (clim3-framebuffer::joining-cost area1 area2)
            (- (clim3-framebuffer:area-size (clim3-framebuffer::join-areas area1 area2))
               (clim3-framebuffer:area-size area1)
               (clim3-framebuffer:area-size area2)))))

(defproperty damage.demo-monochrome-zones-have-known-appearance
    ((kind (gen-member :lamp :waves :measured-text :cut-line))
     (change-color-p (gen-boolean)))
    (:suite :clim3.properties.damage)
  (let* ((style (clim3:make-text-style :sans :roman 14))
         (demo-zone
           (ecase kind
             (:lamp (make-instance 'clim3-demo-shapes::lamp
                                   :color (clim3:make-color 0.9 0.7 0.2)))
             (:waves (make-instance 'clim3-demo-shapes::waves
                                    :color (clim3:make-color 0.6 0.2 0.4)))
             (:measured-text (make-instance 'clim3-demo-text::measured-text
                                            :style style :chars "Sample"
                                            :color clim3:+black+))
             (:cut-line (make-instance 'clim3-demo-text::cut-line
                                       :style style :chars "Sample text line"
                                       :color clim3:+black+))))
         (placed-demo (if (eq kind :cut-line)
                          (clim3:brick 200 32 demo-zone)
                          demo-zone))
         (other (clim3:opaque clim3:+red+))
         (sibling (clim3:brick 20 20 other))
         (background (clim3:opaque clim3:+white+))
         (root (clim3:pile* (clim3:bboard* placed-demo sibling) background))
         (port (make-instance 'damage-port)))
    (setf (clim3:hpos sibling) 350
          (clim3:vpos sibling) 0
          (clim3:depth background) 100)
    (holds (eq :known (clim3-paint:zone-kind demo-zone)))
    (clim3:connect root port)
    (unwind-protect
         (let ((entry (clim3-framebuffer:find-zone-entry port root)))
           (set-test-entry-size entry 400 260)
           (clim3-framebuffer:update-entry entry)
           (let ((before (copy-pixels entry)))
             ;; Changing an unrelated sibling must not damage the demo zone.
             (setf (clim3:color other) clim3:+blue+)
             (setf before (check-damage entry before))
             (holds (not (eq (port-damage port) :everything)))
             (loop for (left nil nil nil) in (port-damage port)
                   do (holds (>= left 340)))
             ;; Changing the demo zone's color must repaint it accurately.
             (when change-color-p
               (setf (clim3:color demo-zone) clim3:+green+)
               (check-damage entry before))))
      (clim3:disconnect root port))))

;;; A window can get another size in pixels while its size in units stays the same.
(defproperty damage.a-few-pixels-more-or-less
    ((width (gen-integer-in 95 106)) (height (gen-integer-in 95 106))
     (changes (list (tuple (gen-integer-in -3 3) (gen-integer-in -3 3))
                    :min-length 1 :max-length 6))
     (scale (gen-member 1 2 3/2)) (opaque-p (gen-boolean)))
    (:suite :clim3.properties.damage)
  (let* ((brick (clim3:at 2 2 (clim3:brick 8 6 (clim3:opaque (aref *zone-colors* 1)))))
         (root (if opaque-p
                   (clim3:pile* (clim3:bboard* brick) (clim3:opaque (aref *zone-colors* 3)))
                   (clim3:bboard* brick))))
    (call-with-damage-window
     root width height scale
     (lambda (entry)
       (clim3-framebuffer:update-entry entry)
       (let ((shown (copy-pixels entry)))
         (loop for (more-columns more-rows) in changes
               do (incf width more-columns)
                  (incf height more-rows)
                  (set-test-entry-size entry width height)
                  (setf shown (check-damage entry shown))
                  (holds (equal (array-dimensions shown) (list height width)))))))))

(defun interrupted-p (function encapsulations)
  (catch 'interrupted
    (call-with-encapsulations function encapsulations)
    (return-from interrupted-p nil))
  t)

;;; What an array contains when it is new, or used again, is never presented, also
;;; if the update that made it was interrupted.
(defproperty damage.interrupted-resizing
    ((sizes (list (tuple (gen-integer-in 1 60) (gen-integer-in 1 60)
                         (gen-member nil nil :before-painting :while-painting :presenting))
                  :min-length 1 :max-length 8))
     (scale (gen-member 1 2 3/2)) (content (gen-member :nothing :brick :opaque)))
    (:suite :clim3.properties.damage)
  (let ((root (clim3:pile*
               (clim3:bboard*
                (if (eq content :nothing)
                    (clim3:brick 1 1)
                    (clim3:at 1 1 (clim3:brick 5 4 (clim3:opaque (aref *zone-colors* 1))))))
               (if (eq content :opaque)
                   (clim3:opaque (aref *zone-colors* 3))
                   (clim3:wrap)))))
    (call-with-damage-window
     root 30 20 scale
     (lambda (entry)
       (clim3-framebuffer:update-entry entry)
       (let ((shown (copy-pixels entry)))
         (loop for (width height interruption) in sizes
               do (set-test-entry-size entry width height)
                  (when (and interruption
                             (interrupted-p
                              (lambda () (clim3-framebuffer:update-entry entry))
                              (ecase interruption
                                (:before-painting
                                 `((clim3-framebuffer::paint-area
                                    ,(lambda (&rest arguments)
                                       (declare (ignore arguments))
                                       (throw 'interrupted nil)))))
                                (:while-painting
                                 `((clim3-framebuffer::paint-area
                                    ,(lambda (function zone array area background)
                                       (destructuring-bind (left top right bottom) area
                                         (funcall function zone array
                                                  (list left top right (floor (+ top bottom) 2))
                                                  background))
                                       (throw 'interrupted nil)))))
                                (:presenting
                                 `((clim3-framebuffer:present
                                    ,(lambda (&rest arguments)
                                       (declare (ignore arguments))
                                       (throw 'interrupted nil))))))))
                    (classify interruption))
                  ;; Without an interruption, the update has presented the pixels.
                  (unless (or (null interruption) (null (clim3-framebuffer::hierarchy entry)))
                    (setf shown (copy-pixels entry))
                    (holds (null (first-difference shown (complete-repaint entry)))))
                  (setf shown (check-damage entry shown))
                  (holds (equal (array-dimensions shown) (list height width)))))))))

(defun let-go-p (entry)
  (and (zerop (array-total-size (clim3-framebuffer:pixel-array entry)))
       (null (clim3-framebuffer::hierarchy entry))
       (null (clim3-framebuffer::environment entry))
       (null (clim3-framebuffer::motion-zones entry))))

;;; Somebody can keep the entry of a window that is closed, and the window can also be
;;; closed by what its own update calls.
(defproperty damage.closed-windows-let-go
    ((moment (gen-member :between-updates :layout :painting :presenting))
     (interrupted-p (gen-boolean)) (layer-p (gen-boolean)) (again-p (gen-boolean)))
    (:suite :clim3.properties.damage)
  (let* ((port (make-instance 'test-port))
         (clim3:*port* port)
         (brick (clim3:opaque (aref *zone-colors* 1)))
         (root (clim3:window (clim3:pile* (clim3:bboard* (clim3:brick 9 9 brick))
                                          (clim3:opaque (aref *zone-colors* 3))))))
    (clim3:connect root port)
    (let ((entry (clim3-framebuffer:find-zone-entry port root)))
      (set-test-entry-size entry 30 20)
      (clim3-framebuffer:update-entry entry)
      (when layer-p
        (apply-layer-operation entry '(:add)))
      (setf (clim3:color brick) (aref *zone-colors* 2))
      (flet ((close-first (function &rest arguments)
               (clim3:disconnect root port)
               (when interrupted-p
                 (throw 'interrupted nil))
               (apply function arguments)))
        (if (eq moment :between-updates)
            (clim3:disconnect root port)
            (interrupted-p
             (lambda () (clim3-framebuffer:update-entry entry))
             (loop for name in (ecase moment
                                 (:layout '(clim3-framebuffer::layout-visible-zones))
                                 (:painting '(clim3-framebuffer::paint-area))
                                 (:presenting '(clim3-framebuffer:present
                                                clim3-framebuffer:present-damage)))
                   collect (list name #'close-first)))))
      (holds (null (clim3-framebuffer:find-zone-entry port root)))
      (holds (let-go-p entry))
      (when again-p
        (clim3:disconnect root port)
        (clim3-framebuffer:update-entry entry)
        (holds (let-go-p entry)))
      (clim3:connect root port)
      (let ((new-entry (clim3-framebuffer:find-zone-entry port root)))
        (holds (null (first-difference (copy-pixels new-entry)
                                       (complete-repaint new-entry)))))
      (clim3:disconnect root port))))

;;; A window can get narrower and higher at the same time.
(defproperty damage.strips-of-any-new-size
    ((old-width (gen-integer-in 0 9)) (old-height (gen-integer-in 0 9))
     (width (gen-integer-in 0 9)) (height (gen-integer-in 0 9)))
    (:suite :clim3.properties.damage)
  (let ((region (clim3-framebuffer::damage-of-resizing
                 '() old-width old-height width height)))
    (dolist (area region)
      (destructuring-bind (left top right bottom) area
        (holds (and (< -1 left right) (<= right width) (< -1 top bottom) (<= bottom height)))))
    (dotimes (row height)
      (dotimes (column width)
        ;; A region can contain more than what was added to it.
        (holds (or (and (< row old-height) (< column old-width))
                   (damaged-pixel-p region row column))
               "at row ~D, column ~D" row column)))))

;;; A pixel array that changes its size

(defproperty damage.resized-arrays-keep-their-pixels
    ((width (gen-integer-in 0 9)) (height (gen-integer-in 0 9))
     (sizes (list (tuple (gen-integer-in 0 12) (gen-integer-in 0 12) (gen-boolean))
                  :min-length 1 :max-length 8))
     (headers-p (gen-boolean)))
    (:suite :clim3.properties.damage)
  (let ((clim3-framebuffer::*headers-work-p*
          (and headers-p clim3-framebuffer::*headers-work-p*))
        (array (numbered-pixels 0 width height)))
    (loop for (width height keep-p) in sizes
          for number from 1
          do (let* ((before (alexandria:copy-array array))
                    (vector (sb-ext:array-storage-vector array))
                    (new (clim3-framebuffer::resized-pixels array height width keep-p)))
               (holds (typep new '(simple-array (unsigned-byte 32) (* *))))
               (holds (equal (array-dimensions new) (list height width)))
               (holds (= (array-total-size new) (* width height)))
               (when keep-p
                 (dotimes (row (min height (array-dimension before 0)))
                   (dotimes (column (min width (array-dimension before 1)))
                     (holds (= (aref new row column) (aref before row column))))))
               ;; Nobody can use the old array by mistake.
               (when (eq (sb-ext:array-storage-vector new) vector)
                 (classify :used-again)
                 (holds (zerop (array-total-size array))))
               (let ((pixels (numbered-pixels number width height)))
                 (dotimes (row height)
                   (dotimes (column width)
                     (setf (aref new row column) (aref pixels row column))))
                 (holds (null (first-difference new pixels))))
               (setf array new)))))

(5am:def-test damage.headers-work (:suite :clim3.properties.damage)
  (5am:is (clim3-framebuffer::headers-work-p)))
