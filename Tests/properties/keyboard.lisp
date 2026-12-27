(cl:in-package #:clim3-properties)

;;; What is there for the pointer is there for the keys, too.

;;; Scrollers that have the focus.


(defclass moody-field (field-zone)
  ((refuses-p :initform nil :accessor refuses-p)))

(defmethod clim3:accepts-focus-p ((zone moody-field))
  (not (refuses-p zone)))

(defun make-moody-field (child)
  (make-instance 'moody-field :accepts-p nil :children child))

(define-generator gen-scroller-operation () #'consp
  (frequency (4 (tuple :key (gen-member :up :down :home :end :page-up :page-down
                                        :left :right)))
             (3 (tuple :tab))
             (1 (tuple :back-tab))
             (2 (tuple :refuse (gen-boolean)))
             (2 (tuple :contents (gen-integer-in 10 400)))
             (1 (tuple :click))))

(defun model-scroll (position limit page key)
  (max 0 (min limit
              (ecase key
                (:up (- position 20))
                (:down (+ position 20))
                (:page-up (- position page))
                (:page-down (+ position page))
                (:home 0)
                (:end limit)
                ((:left :right) position)))))

(defproperty keyboard.a-scroller-takes-the-focus-if-nothing-inside-does
    ((field-inside-p (gen-boolean))
     (field-around-p (gen-boolean))
     (operations (list (gen-scroller-operation))))
    (:suite :clim3.properties.keyboard)
  "There is a field above the scroller, and perhaps one in it or around it."
  (let* ((*zone-log* '())
         (above (make-moody-field (clim3:brick 60 10)))
         (contents (clim3:brick 60 30))
         (inside (if field-inside-p (make-moody-field contents) nil))
         (scroller (clim3-gadgets:scroller (or inside contents)
                                           :horizontal nil))
         (framed (clim3:vbrick 80 (clim3:wrap scroller)))
         (around (if field-around-p (make-moody-field framed) nil))
         (viewport (clim3-gadgets:viewport scroller))
         (root (clim3:vbox* above
                            (or around framed)
                            (clim3:sponge)))
         (height 30)
         (position 0))
    (with-window (entry root 100 90)
      (flet ((stops ()
               (append (list above)
                       (if field-around-p (list around) '())
                       (cond ((and field-inside-p (not (refuses-p inside)))
                              (list inside))
                             ((and (> height 80) (not field-around-p))
                              (list scroller))
                             (t '())))))
        (loop for (kind argument) in operations
              for focused = (clim3:focused-zone root)
              for page = 60
              do (ecase kind
                   (:key
                    (type-gadget-key entry argument)
                    (when (and focused (not (eq focused above))
                               (member scroller (chain-to-root focused)))
                      (classify (if (eq focused scroller) :own-focus :focus-inside))
                      (setf position (model-scroll position (max 0 (- height 80)) page
                                                   argument))))
                   ((:tab :back-tab)
                    (let ((stops (stops)))
                      (type-gadget-key entry :tab (if (eq kind :tab) '() '(:shift)))
                      ;; One that has the focus keeps its place among the others.
                      (when (or (null focused) (member focused stops))
                        (holds (eq (clim3:focused-zone root)
                                   (neighbor focused (if (eq kind :tab)
                                                         stops
                                                         (reverse stops))))))
                      (setf position (clim3-ext:scroll-position viewport :vertical))))
                   (:refuse (when inside
                              (setf (refuses-p inside) argument)))
                   (:contents (resize-brick contents 60 argument)
                              (setf height argument
                                    position (max 0 (min position (- height 80)))))
                   (:click
                    (clim3-framebuffer:handle-pointer-position entry 5 40)
                    (clim3-framebuffer:handle-button-press entry 1 0)
                    (clim3-framebuffer:handle-button-release entry 1 0)
                    (when (and (not field-inside-p) (not field-around-p))
                      (holds (eq focused (clim3:focused-zone root))))))
                 (clim3-framebuffer:update-entry entry)
                 (holds (= position
                           (clim3-ext:scroll-position viewport :vertical))))))))

(5am:test (keyboard.parts-of-a-list-box-are-not-stops-of-their-own
           :suite :clim3.properties.keyboard)
  (let* ((choice (clim3-gadgets:list-box (loop for i below 40 collect i)))
         (root (clim3:wrap (clim3:vbrick 60 choice))))
    (with-window (entry root 100 60)
      (5am:is (eq choice (clim3:focus-next root)))
      (5am:is (eq choice (clim3:focus-next root))))))

(5am:test (keyboard.a-scroller-shows-that-it-has-the-focus
           :suite :clim3.properties.keyboard)
  (let ((scroller (clim3-gadgets:scroller (clim3:brick 300 300))))
    (with-window (entry scroller 80 60)
      (let ((before (copy-pixels entry)))
        (5am:is-true (clim3:focus scroller))
        (clim3-framebuffer:update-entry entry)
        (5am:is (not (equalp before (copy-pixels entry))))
        (setf (clim3:focused-zone scroller) nil)
        (clim3-framebuffer:update-entry entry)
        (5am:is (equalp before (copy-pixels entry)))))))

;;; The target of the keys, against a model. The model searches every place where
;;; a zone could begin or end, and it uses the descriptors of the module pointing.

(defparameter *target-keys*
  (let ((special (ash 1 30)))
    (list :next (list (logior special #x51) 256)
          :previous (list (logior special #x52) 256)
          :select '(13 0)
          :menu (list (logior special #x65) 0)
          :menu-2 (list (logior special #x43) 1)
          :character (list (char-code #\a) 0)
          :shift (list (logior special #xe1) 0)
          :tab '(9 0))))

(defun press-target-key (entry name)
  (apply #'clim3-framebuffer:handle-key-press entry (getf *target-keys* name)))

(defun shown-target (entry)
  (let ((target (clim3-framebuffer::current-target (clim3-framebuffer:port entry))))
    (and target (clim3-framebuffer::target-zone target))))

(defun zones-the-pointer-can-be-on (root size)
  "The zones of ROOT, which is SIZE wide and high, that are in the path at some pixel."
  (let ((columns '(0)) (rows '(0)) (found (make-hash-table :test #'eq)))
    (dolist (zone (zones-in-order root))
      (multiple-value-bind (root hpos vpos) (clim3-ext:root-zone zone)
        (declare (ignore root))
        (pushnew hpos columns)
        (pushnew (+ hpos (clim3:width zone)) columns)
        (pushnew vpos rows)
        (pushnew (+ vpos (clim3:height zone)) rows)))
    (dolist (hpos columns)
      (dolist (vpos rows)
        (when (and (< -1 hpos size) (< -1 vpos size))
          (clim3-ext:map-over-zones-at-position
           (lambda (zone hpos vpos)
             (declare (ignore hpos vpos))
             (setf (gethash zone found) t))
           root hpos vpos))))
    found))

(defun model-targets (root specifications open)
  "The zones that can be the target, in order."
  (let ((reachable (zones-the-pointer-can-be-on root 60)))
    (remove-if-not
     (lambda (zone)
       (and (typep zone '(or pointing-gem pointing-action))
            (gethash zone reachable)
            (some (lambda (gesture)
                    (find 0 (model-answers zone specifications open gesture)
                          :key #'second))
                  '(:select :menu))))
     (zones-in-order root))))

(define-generator gen-target-operation () #'consp
  (frequency (6 (tuple :key (gen-member :next :next :previous)))
             (3 (tuple :key (gen-member :select :menu :menu-2)))
             (2 (tuple :key (gen-member :character :shift :tab)))
             (2 (tuple :clear (gen-natural)))
             (2 (tuple :add (gen-natural) (gen-presented-object)))
             (2 (tuple :requests (list (gen-request) :min-length 1 :max-length 3)))
             (1 (tuple :no-request))
             (1 (tuple :new-object (gen-natural)))
             (2 (tuple :move (gen-integer-in 0 59) (gen-integer-in 0 59)))
             (1 (tuple :scroll))
             (1 (tuple :focus))
             (1 (tuple :layer))))

(defun requests-of (open)
  (loop for (nil type) in open
        collect (make-instance 'clim3:input-context
                               :type (clim3:ptype type) :tag :accept)))

(defun expected-answer (zone specifications open gesture)
  "What the best translator supplies, as a list, or NIL if there is none."
  (let ((name (first (first (model-answers zone specifications open gesture)))))
    (cond ((null name) nil)
          ((eq name :identity) (list (clim3:gem zone)))
          (t (let ((result (sixth (nth name specifications))))
               (list (if (eq result :action) :nothing result)))))))

(defun check-targets (descriptor specifications requests operations)
  (with-translators (specifications)
    (let* ((*highlighted* '())
           (*pressed* '())
           (clim3-ext:*command-table* (probe-table '(probe-none probe-one)))
           (open (open-requests requests))
           (clim3-ext:*input-context* (requests-of open)))
      (with-connected-zone (zone port entry '(:empty) 60 60)
        (setf (clim3:children zone) (build-pointing descriptor))
        (clim3-framebuffer:update-entry entry)
        (let ((target nil) (last nil) (layer-p nil))
          (flet ((targets () (if layer-p '() (model-targets zone specifications open)))
                 (choose (new) (setf target new last new)))
            (loop
              for (kind argument index) in operations
              for wraps = (remove-if-not (lambda (zone)
                                           (typep zone '(or clim3:wrap clim3:brick)))
                                         (zones-in-order zone))
              for wrap = (nth (mod (if (integerp argument) argument 0) (length wraps))
                              wraps)
              do (ecase kind
                   (:key
                    (case argument
                      ((:next :previous)
                       (let* ((targets (and open (targets)))
                              (reach (zones-the-pointer-can-be-on zone 60))
                              (order (zones-in-order zone))
                              (order (if (eq argument :next) order (reverse order)))
                              (start (and last (gethash last reach)
                                          (member last order)))
                              (new (find-if (lambda (zone) (member zone targets))
                                            (append (rest start) order))))
                         (press-target-key entry argument)
                         (when new
                           (classify (if start :next-one :first-one))
                           (choose new))))
                      ((:select :menu :menu-2)
                       (let* ((gesture (if (eq argument :select) :select :menu))
                              (expected (and target open
                                             (expected-answer target specifications open
                                                              gesture)))
                              (answer (catch :accept
                                        (press-target-key entry argument)
                                        :nothing)))
                         (when expected
                           (classify :acted)
                           (when (clim3:focused-zone zone)
                             (setf target nil)))
                         (holds (eql answer (if expected (first expected) :nothing)))))
                      (t
                       (press-target-key entry argument)
                       (when (and (eq argument :tab) (clim3:focused-zone zone))
                         (setf target nil)))))
                   (:clear (setf (clim3:children wrap) nil))
                   (:add (setf (clim3:children wrap)
                               (build-pointing (list :gem index '(:empty)))))
                   (:requests (setf open (open-requests argument)
                                    clim3-ext:*input-context* (requests-of open)))
                   (:no-request (setf open '() clim3-ext:*input-context* '()))
                   (:new-object
                    (when target
                      (let ((zone (if (typep target 'pointing-gem) target nil)))
                        (when zone
                          (let ((new (first (nth (if (eql (clim3:gem zone) 50) 3 4)
                                                 *presented-objects*))))
                            (setf (slot-value zone 'clim3-presentation::%gem) new
                                  (slot-value zone 'clim3-presentation::%label) 'integer
                                  target nil))))))
                   (:move
                    (let ((before (clim3-framebuffer::pointer-position entry)))
                      (clim3-framebuffer:handle-pointer-position entry argument index)
                      (unless (equal before (cons argument index))
                        (setf target nil))))
                   (:scroll (clim3-framebuffer:handle-scroll entry 0 1 0)
                            (setf target nil))
                   (:focus (let ((field (find-if (lambda (zone)
                                                   (typep zone 'pointing-field))
                                                 (zones-in-order zone))))
                             (when field (clim3:focus field))))
                   (:layer nil))
                 (clim3-framebuffer:update-entry entry)
                 ;; A target that is no longer good is gone for ever, but one that
                 ;; nobody has asked anything about is only not shown.
                 (when (and target
                            (if open
                                (not (member target (targets)))
                                (not (gethash target
                                              (zones-the-pointer-can-be-on zone 60)))))
                   (classify :ended)
                   (setf target nil))
                 (holds (eq (shown-target entry) (and open target)))
                 (when (and open target)
                   (holds (equal *highlighted* (list target)))))))))))

(defproperty keyboard.the-target-matches-a-model
    ((descriptor (gen-pointing))
     (specifications (list (gen-translator) :max-length 3))
     (requests (list (gen-request) :min-length 1 :max-length 3))
     (operations (list (gen-target-operation) :min-length 1 :max-length 12)))
    (:suite :clim3.properties.keyboard)
  (check-targets descriptor specifications requests operations))

;;; The keys and the menu.

(5am:test (keyboard.the-documentation-names-the-keys
           :suite :clim3.properties.keyboard)
  (with-translators ('((integer integer :menu 0 t 5)))
    (let* ((clim3-ext:*command-table* (probe-table))
           (clim3-ext:*input-context* (prompted-contexts 'integer))
           (clim3:*application* (make-instance 'documented-application
                                               :command-table clim3-ext:*command-table*))
           (pane (clim3:pointer-documentation-pane))
           (presentation (clim3:present 50 :type 'integer :view nil))
           (root (clim3:vbox* (clim3:vbrick 30 presentation) pane)))
      (with-window (entry root 300 60)
        (press-target-key entry :next)
        (clim3-framebuffer:update-entry entry)
        (5am:is (eq presentation (shown-target entry)))
        (5am:is (string= "Give integer.   Return: Use 50.   Menu: Translator 0"
                         (shown-text pane)))
        (clim3-framebuffer:handle-pointer-position entry 2 2)
        (clim3-framebuffer:update-entry entry)
        (5am:is (string= "Give integer.   Left button: Use 50.   Right button: Translator 0"
                         (shown-text pane)))))))

(defun call-with-presentations-to-type (objects function)
  "Accept an integer while FUNCTION, which is called with the window and the
presentations of OBJECTS, is the user."
  (let ((presentations (loop for object in objects
                             collect (clim3:present object :view nil))))
    (accept-typed
     'integer
     (list (lambda ()
             (let* ((entry (typing-entry))
                    (wrap (clim3:child (clim3-framebuffer:zone entry)))
                    (child (clim3:child wrap)))
               (setf (clim3:child wrap) nil)
               (setf (clim3:child wrap) (clim3:vbox (append presentations (list child))))
               (clim3-framebuffer:update-entry entry)
               (clim3:focus (typing-field))
               (funcall function entry presentations)))))))

(5am:test (keyboard.a-field-keeps-the-focus-while-one-chooses
           :suite :clim3.properties.keyboard)
  (5am:is (eql 8 (first
                  (call-with-presentations-to-type
                   '(7 "a" 8)
                   (lambda (entry presentations)
                     (press-target-key entry :next)
                     (5am:is (eq (first presentations) (shown-target entry)))
                     (press-target-key entry :next)
                     (5am:is (eq (third presentations) (shown-target entry)))
                     (5am:is (eq (typing-field) (clim3:focused-zone (clim3-framebuffer:zone entry))))
                     (press-target-key entry :select)))))))

(5am:test (keyboard.typing-ends-the-target :suite :clim3.properties.keyboard)
  (5am:is (eql 12 (first
                   (call-with-presentations-to-type
                    '(7)
                    (lambda (entry presentations)
                      (declare (ignore presentations))
                      (press-target-key entry :next)
                      (clim3-framebuffer:handle-key-press entry (char-code #\1) 0)
                      (5am:is (null (shown-target entry)))
                      (clim3-framebuffer:handle-key-press entry (char-code #\2) 0)
                      (press-target-key entry :select)))))))

;;; Only the target is asked, no matter how many other presentations there are.

(defvar *zones-asked*)

(defclass counting-gem (gem-area) ())

(defmethod clim3-ext:key-target-p :before ((zone counting-gem) gestures)
  (declare (ignore gestures))
  (incf *zones-asked*))

(defproperty keyboard.many-presentations-cost-nothing
    ((view-start (gen-integer-in 0 990))
     (steps (gen-integer-in 1 4)))
    (:suite :clim3.properties.keyboard)
  (let* ((*highlighted* '())
         (*zones-asked* 0)
         (clim3-ext:*command-table* (probe-table))
         (clim3-ext:*input-context* (nested-contexts 'integer))
         (tree (clim3:vtree))
         (scroll (clim3:vscroll tree)))
    (loop for i below 1000
          do (clim3:insert-zone tree (make-instance 'counting-gem :gem i
                                       :children (clim3:brick 40 10))
                                i))
    (with-window (entry scroll 40 100)
      (clim3:scroll-to scroll nil (* 10 view-start))
      (clim3-framebuffer:update-entry entry)
      (holds (zerop *zones-asked*))
      (dotimes (i steps)
        (press-target-key entry :next)
        (clim3-framebuffer:update-entry entry))
      (holds (eql (min 999 (+ (min view-start 990) steps -1))
                  (clim3:gem (shown-target entry))))
      (holds (<= *zones-asked* (* 6 steps)))
      (setf *zones-asked* 0)
      (clim3-framebuffer:update-entry entry :force t)
      (holds (<= *zones-asked* 2)))))
