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
             (2 (tuple :wheel (gen-member -1 1 2)))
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
                   (:wheel
                    (clim3-framebuffer:handle-pointer-position entry 5 40)
                    (clim3-framebuffer:handle-scroll entry 0 argument 0)
                    ;; Three lines at a time.
                    (setf position (max 0 (min (+ position (* 60 argument))
                                               (max 0 (- height 80))))))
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
  (with-translators (specifications (probe-table '(probe-none probe-one)))
    (let* ((*highlighted* '())
           (*pressed* '())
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
  (with-translators ('((integer integer :menu 0 t 5)) (probe-table))
    (let* ((clim3-ext:*input-context* (prompted-contexts 'integer))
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

;;; Hints.

(defproperty keyboard.no-hint-label-starts-another-one
    ((count (gen-integer-in 0 400))
     (letters (gen-member "ab" "asd" "asdfghjkl" "asdfghjklqwertyuiopzxcvbnm")))
    (:suite :clim3.properties.keyboard)
  (let* ((labels (clim3-framebuffer::hint-labels count letters))
         (lengths (mapcar #'length labels))
         (sorted (sort (copy-list labels) #'string<)))
    (holds (= count (length labels)))
    (holds (every (lambda (label) (every (lambda (char) (find char letters)) label))
                  labels))
    ;; If one started another, it would come right before one that it starts.
    (loop for (label next) on sorted
          while next do (holds (not (alexandria:starts-with-subseq label next))))
    (when labels
      (let ((longest (reduce #'max lengths)))
        (holds (equal lengths (sort (copy-list lengths) #'<)))
        (holds (<= (- longest (first lengths)) 1))
        ;; One letter less would not be enough.
        (holds (or (= longest 1)
                   (< (expt (length letters) (1- longest)) count)))
        ;; No other short label would leave enough long ones.
        (let ((short (count (1- longest) lengths)))
          (holds (or (= longest 1)
                     (> (- count short 1)
                        (* (length letters)
                           (- (expt (length letters) (1- longest)) short 1))))))))))

(defun type-hint-key (entry char &optional (modifiers 0))
  (clim3-framebuffer:handle-key-press entry (char-code char) modifiers))

(defun show-hints (entry)
  (type-hint-key entry #\j 256))

(defun hints-in (port)
  (let ((set (clim3-framebuffer::hint-set port)))
    (and set (clim3-framebuffer::hint-set-hints set))))

(defun type-label (entry hint &optional (last-modifiers 0))
  (let ((label (clim3-framebuffer::hint-label hint)))
    (loop for char across label
          for i from 1
          do (type-hint-key entry char (if (= i (length label)) last-modifiers 0)))))

(defun pointer-signature (entry)
  (list (clim3-framebuffer::pointer-position entry)
        (clim3-framebuffer::last-position entry)
        (clim3-framebuffer::buttons entry)
        (clim3-framebuffer::entered-zones entry)
        (clim3-framebuffer::highlighted-zone entry)
        (clim3-ext:pointer-window (clim3-framebuffer:port entry))))

(defun paths-in (root size)
  "The different paths in ROOT, innermost zone first, each with a place."
  (let ((columns '(0)) (rows '(0)) (paths '()))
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
          (let ((path '()))
            (clim3-ext:map-over-zones-at-position
             (lambda (zone h v) (declare (ignore h v)) (push zone path))
             root hpos vpos)
            (pushnew (list path hpos vpos) paths :key #'first :test #'equal)))))
    paths))

(defun model-clickable (root specifications open)
  "The zones that take a click somewhere."
  (remove-duplicates
   (loop for (path) in (paths-in root 60)
         for pointed = (model-pointed-zone path specifications open)
         for taker = (model-press path pointed specifications open :select)
         when taker collect taker)))

(defun model-effect (zone specifications open)
  "What a click on ZONE does, as something to compare with EQUAL."
  (if (typep zone 'pointing-field)
      :focus
      (append (first (model-answers zone specifications open :select))
              (list (clim3:gem zone)))))

(defun model-labelled (root specifications open)
  "The clickable zones without those around others that do the same or more."
  (let ((clickable (model-clickable root specifications open))
        (labelled '()))
    (dolist (zone (reverse (zones-in-order root)) labelled)
      (when (member zone clickable)
        (let ((effect (model-effect zone specifications open))
              (inside (loop for other in labelled
                            when (member zone (chain-to-root other))
                              collect (model-effect other specifications open))))
          (unless (or (and (eq effect :focus) inside)
                      (member effect inside :test #'equal))
            (push zone labelled)))))))

(defproperty keyboard.a-hint-is-a-click
    ((descriptor (gen-pointing))
     (specifications (list (gen-translator) :max-length 3))
     (requests (list (gen-request) :min-length 1 :max-length 3))
     (menu-p (gen-boolean))
     (position (gen-member nil '(5 . 5) '(40 . 30))))
    (:suite :clim3.properties.keyboard)
  "What takes a click somewhere has one label, unless there is one inside it that does the
same, and typing it does the same as a click."
  (with-translators (specifications (probe-table '(probe-none probe-one)))
    (let* ((*highlighted* '())
           (*pressed* '())
           (open (open-requests requests))
           (clim3-ext:*input-context* (requests-of open))
           (motions 0)
           (contents (build-pointing descriptor))
           (window (clim3:window
                    (clim3:pile* contents
                                 (clim3:motion (lambda (zone hpos vpos)
                                                 (declare (ignore zone hpos vpos))
                                                 (incf motions)))))))
      (with-window (entry window 60 60)
        (let ((port (clim3-framebuffer:port entry)))
          (when position
            (clim3-framebuffer:handle-pointer-position entry (car position)
                                                       (cdr position)))
          (clim3-framebuffer:update-entry entry)
          (setf motions 0)
          (let ((expected (model-labelled window specifications open)))
            (show-hints entry)
            (when (and (hints-in port)
                       (not (clim3-framebuffer::hint-set-everything-p
                             (clim3-framebuffer::hint-set port))))
              ;; Only what can be an argument has a label at first.
              (let ((targets (model-targets window specifications open)))
                (dolist (hint (hints-in port))
                  (holds (member (clim3-framebuffer::hint-zone hint) targets))))
              (show-hints entry))
            (let ((zones (mapcar #'clim3-framebuffer::hint-zone (hints-in port))))
              (classify (min 3 (length zones)))
              (holds (= (length zones) (length (remove-duplicates zones))))
              (holds (null (set-exclusive-or zones expected))
                     "~S have labels, but ~S take clicks." zones expected))
            (clim3-framebuffer::end-hints port)
            (clim3-framebuffer:update-entry entry)
            (dolist (zone expected)
              (let ((before (pointer-signature entry)))
                (show-hints entry)
                (let ((hint (find zone (hints-in port)
                                  :key #'clim3-framebuffer::hint-zone)))
                  (unless hint
                    (show-hints entry)
                    (setf hint (find zone (hints-in port)
                                     :key #'clim3-framebuffer::hint-zone)))
                  (multiple-value-bind (hpos vpos)
                      (clim3-framebuffer::find-click-place
                       entry zone (clim3-framebuffer::click-event))
                    (setf *pressed* '())
                    (let ((answer (catch :accept
                                    (type-label entry hint (if menu-p 1 0))
                                    :nothing))
                          (pressed (shiftf *pressed* '())))
                      (clim3:process-events port)
                      (holds (null (hints-in port)))
                      (holds (equal before (pointer-signature entry)))
                      (holds (zerop motions))
                      (unless menu-p
                        (holds (equal pressed (list zone))))
                      ;; The same with the pointer.
                      (clim3-framebuffer:handle-pointer-position entry hpos vpos)
                      (clim3-framebuffer:update-entry entry)
                      (holds (eql answer
                                  (catch :accept
                                    (clim3-framebuffer:handle-button-press
                                     entry (if menu-p 3 1) 0)
                                    :nothing)))
                      (holds (equal pressed (shiftf *pressed* '())))
                      (clim3-framebuffer:handle-button-release entry (if menu-p 3 1) 0)
                      (if position
                          (clim3-framebuffer:handle-pointer-position
                           entry (car position) (cdr position))
                          (clim3-framebuffer:handle-pointer-leave entry))
                      (clim3-framebuffer:update-entry entry)
                      (setf motions 0))))))))))))

;;; What the labels cover.

(defun sign-areas (port)
  (loop for hint in (hints-in port)
        for sign = (clim3-framebuffer::hint-sign hint)
        when (and (clim3-ext:parent sign) (plusp (clim3:width sign)))
          collect (multiple-value-bind (root hpos vpos) (clim3-ext:root-zone sign)
                    (declare (ignore root))
                    (list hpos vpos (+ hpos (clim3:width sign))
                          (+ vpos (clim3:height sign))))))

(defproperty keyboard.hints-are-beside-each-other
    ((rows (gen-integer-in 1 20)) (columns (gen-integer-in 1 10))
     (width (gen-integer-in 4 64)) (height (gen-integer-in 4 24))
     (removed (list (gen-natural) :max-length 5))
     (added (gen-integer-in 0 3)))
    (:suite :clim3.properties.keyboard)
  "They do not cover each other, and output that arrives does not change them."
  (let* ((*highlighted* '())
         (clim3-ext:*command-table* (probe-table))
         (clim3-ext:*input-context* (nested-contexts 'integer))
         (gems (loop for i below (* rows columns)
                     collect (make-instance 'gem-area
                               :gem i :children (clim3:brick width height))))
         (rest gems)
         (row-zones (loop repeat rows
                          collect (clim3:hbox (loop repeat columns
                                                    collect (pop rest)))))
         (box (clim3:vbox row-zones))
         (window (clim3:window (clim3:top-left box))))
    (with-window (entry window 640 480)
      (let ((port (clim3-framebuffer:port entry)))
        (flet ((check ()
                 (clim3-framebuffer:update-entry entry)
                 (let ((areas (sign-areas port)))
                   (loop for (area . others) on areas
                         do (holds (<= 0 (first area) (third area) 640))
                            (holds (<= 0 (second area) (fourth area) 480))
                            (dolist (other others)
                              (holds (clim3-framebuffer::empty-area-p
                                      (clim3-framebuffer::area-intersection
                                       area other)))))
                   (length areas))))
          (show-hints entry)
          (holds (= (check) (* rows columns)))
          (let ((before (loop for hint in (hints-in port)
                              collect (cons (clim3-framebuffer::hint-zone hint)
                                            (clim3-framebuffer::hint-label hint))))
                (staying row-zones))
            (dolist (index removed)
              (setf staying (remove (nth (mod index rows) row-zones) staying)))
            (setf (clim3:children box)
                  (append (loop repeat added
                                collect (make-instance 'gem-area :gem 1000
                                          :children (clim3:brick 30 height)))
                          staying))
            (holds (= (check) (* columns (length staying))))
            (holds (equal before
                          (loop for hint in (hints-in port)
                                collect (cons (clim3-framebuffer::hint-zone hint)
                                              (clim3-framebuffer::hint-label hint)))))))))))

(5am:test (keyboard.keys-while-hints-are-shown :suite :clim3.properties.keyboard)
  (let* ((clicks '())
         (window (clim3:window
                  (clim3:hbox (loop for i below 12
                                    collect (let ((i i))
                                              (clim3-gadgets:button
                                               (clim3:brick 20 20)
                                               (lambda (gadget)
                                                 (declare (ignore gadget))
                                                 (push i clicks)))))))))
    (with-window (entry window 400 60)
      (let ((port (clim3-framebuffer:port entry))
            (plain (copy-pixels entry)))
        (flet ((plain-p ()
                 (clim3-framebuffer:update-entry entry)
                 (equalp plain (copy-pixels entry))))
          (show-hints entry)
          (5am:is (= 12 (length (hints-in port))))
          (5am:is (not (plain-p)))
          ;; Two letters are needed, and the first one is taken back.
          (let ((hint (first (last (hints-in port)))))
            (type-hint-key entry (char (clim3-framebuffer::hint-label hint) 0))
            (type-hint-key entry #\Backspace)
            (type-label entry hint)
            (5am:is (equal '(11) clicks)))
          (5am:is-true (plain-p))
          (show-hints entry)
          (type-hint-key entry (code-char 27))
          (5am:is (null (hints-in port)))
          (5am:is-true (plain-p))
          (show-hints entry)
          (type-hint-key entry #\q)
          (5am:is (null (hints-in port)))
          (show-hints entry)
          (clim3-framebuffer:handle-scroll entry 0 1 0)
          (5am:is (null (hints-in port)))
          (5am:is (equal '(11) clicks)))))))

(5am:test (keyboard.hints-while-one-types :suite :clim3.properties.keyboard)
  "Typed text is for the hints and not for the field, and control gives the focus."
  (let* ((field (clim3-gadgets:text-field :value ""))
         (window (clim3:window (clim3:vbox* field (clim3-gadgets:text-field)))))
    (with-window (entry window 200 60)
      (let ((port (clim3-framebuffer:port entry)))
        (clim3:focus field)
        (show-hints entry)
        (let ((other (second (hints-in port))))
          (clim3-framebuffer::handle-text-input
           entry (clim3-framebuffer::hint-label other))
          (5am:is (eq (clim3-framebuffer::hint-zone other)
                      (clim3:focused-zone window))))
        (show-hints entry)
        (type-label entry (first (hints-in port)) 64)
        (5am:is (eq field (clim3:focused-zone window)))
        (5am:is (string= "" (clim3-gadgets:value field)))))))

(5am:test (keyboard.a-menu-that-a-hint-opens-stays-open
           :suite :clim3.properties.keyboard)
  (let* ((pane (clim3-gadgets:option-pane '("one" "two" "three")))
         (window (clim3:window (clim3:top-left pane)))
         (seen '()))
    (with-window (entry window 200 120)
      (let ((port (clim3-framebuffer:port entry)))
        (show-hints entry)
        (labels ((later (count)
                   (clim3-ext:post-event
                    port
                    (list :call nil
                          (lambda ()
                            (cond ((plusp count)
                                   (later (1- count)))
                                  (t
                                   (push (length (clim3-ext:layers port)) seen)
                                   (push (clim3-framebuffer::buttons entry) seen)
                                   (type-hint-key entry (code-char 27)))))))))
          (later 3)
          (type-label entry (first (hints-in port)))
          (clim3:process-events port))
        (5am:is (equal '(() 1) seen))
        (5am:is (null (clim3-ext:layers port)))
        (5am:is (null (clim3-framebuffer::pointer-position entry)))))))

(5am:test (keyboard.a-covered-field-has-no-hint :suite :clim3.properties.keyboard)
  "The prompt of an inner question covers the field of the outer one."
  (with-edges (:height 400)
    (flet ((zones ()
             (settle)
             (clim3-framebuffer::show-hints clim3:*port* t)
             (prog1 (mapcar #'clim3-framebuffer::hint-zone (hints-in clim3:*port*))
               (clim3-framebuffer::end-hints clim3:*port*))))
      (5am:is
       (eql 5 (first
               (run-script
                (list (lambda ()
                        (let ((zones (zones)))
                          (5am:is-true (member (typein-field) zones))
                          (5am:is-true (member (content-field) zones)))
                        (clim3:accept 'pointed-person :prompt "Point!")
                        (clim3:supply 5))
                      (lambda ()
                        (let ((zones (zones)))
                          (5am:is-false (member (typein-field) zones))
                          (5am:is-true (member (content-field) zones)))
                        (clim3:supply (first *typed-persons*))))
                (lambda () (clim3:accept 'integer)))))))))

;;; Menus.

(defun menu-items (descriptions)
  "Each description is (ENABLED-P SIZE), where SIZE is the number of items of a submenu, or
NIL. The value of an item is where it is."
  (loop for (enabled-p size) in descriptions
        for i from 0
        collect (if size
                    (list (format nil "Item ~D" i) :enabled-p enabled-p
                          :items (loop for j below size
                                       collect (list (format nil "Part ~D" j)
                                                     :value (list i j))))
                    (list (format nil "Item ~D" i) :enabled-p enabled-p
                          :value (list i)))))

(defproperty keyboard.each-usable-entry-of-a-menu-has-a-hint
    ((descriptions (list (tuple (gen-member t t t nil) (gen-member nil nil 1 3))
                         :min-length 1 :max-length 6))
     (choices (list (gen-natural) :min-length 2 :max-length 2)))
    (:suite :clim3.properties.keyboard)
  (let ((window (clim3:window (clim3:brick 300 300)))
        (path '())
        (shown nil))
    (with-window (entry window 300 300)
      (let ((port (clim3-framebuffer:port entry)))
        (labels ((usable ()
                   (loop for panel in (clim3-gadgets::panels
                                       (first (clim3-ext:layers port)))
                         append (remove-if-not #'clim3-gadgets::usable-p
                                               (clim3-gadgets::entries panel))))
                 (choose (candidates choice)
                   (let ((zone (nth (mod choice (length candidates)) candidates)))
                     (type-label entry (find zone (hints-in port)
                                             :key #'clim3-framebuffer::hint-zone))))
                 (later (function)
                   (clim3-ext:post-event port (list :call nil function)))
                 (step-into (choices)
                   (clim3-framebuffer:update-entry entry)
                   (show-hints entry)
                   (let* ((usable (usable))
                          (panel (first (clim3-gadgets::panels
                                         (first (clim3-ext:layers port)))))
                          (zones (mapcar #'clim3-framebuffer::hint-zone (hints-in port)))
                          (candidates (remove-if-not
                                       (lambda (zone)
                                         (member zone (clim3-gadgets::entries panel)))
                                       zones)))
                     (setf shown (list usable zones))
                     (cond ((null candidates)
                            (type-hint-key entry (code-char 27))
                            (later (lambda () (type-hint-key entry (code-char 27)))))
                           (t
                            (let ((index (mod (first choices) (length candidates))))
                              (setf path
                                    (append path
                                            (list (position (nth index candidates)
                                                            (clim3-gadgets::entries panel)))))
                              (when (rest choices)
                                (later (lambda ()
                                         (when (clim3-ext:layers port)
                                           (step-into (rest choices))))))
                              (choose candidates (first choices))))))))
          (later (lambda () (step-into choices)))
          (multiple-value-bind (value chosen-p)
              (clim3:menu-choose (menu-items descriptions) :window window :hpos 5 :vpos 5)
            (classify (cond ((not chosen-p) :nothing) ((rest path) :submenu) (t :item)))
            (holds (eq chosen-p (some #'first descriptions)))
            (when chosen-p (holds (equal value path))))
          (destructuring-bind (usable zones) shown
            ;; A submenu can cover all of an entry, but nothing else is without a label.
            (holds (subsetp zones usable))
            (holds (<= (- (length usable) 1) (length zones))))
          (holds (null (clim3-ext:layers port))))))))

;;; The key without a modifier shows hints only where it means nothing else.
(defproperty keyboard.a-plain-key-shows-hints-only-if-it-is-free
    ((binding (gen-member nil :key :prefix)) (field-p (gen-boolean))
     (argument-p (gen-boolean)))
    (:suite :clim3.properties.keyboard)
  "A key of the command table is not free while an argument is asked for either."
  (with-edges (:height 400)
    (let ((field (content-field))
          (table (clim3:make-command-table
                  :inherit-from (list *typed-table*)
                  :keystrokes (ecase binding
                                ((nil) '())
                                (:key '((((#\f)) typed-none)))
                                (:prefix '((((#\f) (#\g)) typed-none))))))
          (result nil)
          (shown-p nil))
      (when field-p (clim3:focus field))
      (let ((clim3-ext:*command-table* table))
        (setf result
              (run-script
               (list (lambda ()
                       (settle)
                       (press-key #\f)
                       (setf shown-p (not (null (hints-in clim3:*port*))))
                       (throw 'end-of-script '(:end))))
               (lambda ()
                 (if argument-p
                     (clim3:accept 'pointed-person)
                     (clim3:accept 'clim3:command))))))
      (let ((command-p (and (eq binding :key) (not field-p) (not argument-p))))
        (classify (cond (field-p :field) (command-p :command)
                        (binding (list binding argument-p)) (t :free)))
        (holds (string= (if field-p "f" "") (clim3-gadgets:value field)))
        (holds (eq shown-p (not (or field-p binding))))
        (holds (eq command-p (not (equal result '(:end)))))))))

(defproperty keyboard.a-scrollbar-has-a-hint-if-it-can-scroll
    ((height (gen-integer-in 10 300)) (width (gen-integer-in 10 300)))
    (:suite :clim3.properties.keyboard)
  (let* ((scroller (clim3-gadgets:scroller (clim3:brick width height)))
         (viewport (clim3-gadgets:viewport scroller))
         (window (clim3:window scroller)))
    (with-window (entry window 120 120)
      (show-hints entry)
      (holds (equal (loop for orientation in '(:horizontal :vertical)
                          when (plusp (clim3-ext:scroll-limit viewport orientation))
                            collect orientation)
                    (sort (loop for hint in (hints-in (clim3-framebuffer:port entry))
                                collect (clim3-gadgets:orientation
                                         (clim3-framebuffer::hint-zone hint)))
                          #'string<))))))

(defproperty keyboard.hints-leave-room-to-read
    ((rows (gen-integer-in 1 8)) (columns (gen-integer-in 1 5))
     (gap (gen-integer-in 34 60)))
    (:suite :clim3.properties.keyboard)
  "No label covers a text if there is room beside the texts."
  (let* ((clim3-ext:*command-table* (probe-table))
         (clim3-ext:*input-context* (nested-contexts 'integer))
         (window (clim3:window
                  (clim3:top-left
                   (clim3:vbox
                    (loop for row below rows
                          collect (clim3:hbox
                                   (loop for column below columns
                                         append (list (clim3:hbrick gap)
                                                      (clim3:present (+ 1000 row column)
                                                                     :type 'integer))))))))))
    (with-window (entry window 640 300)
      (show-hints entry)
      (clim3-framebuffer:update-entry entry)
      (let ((port (clim3-framebuffer:port entry)))
        (holds (= (* rows columns) (length (sign-areas port))))
        (dolist (hint (hints-in port))
          (let ((text (clim3-framebuffer::visible-area
                       entry (first (zones-in 'clim3-text:text
                                              (clim3-framebuffer::hint-zone hint))))))
            (dolist (sign (sign-areas port))
              (holds (not (clim3-framebuffer::areas-meet-p sign text))))))))))

;;; A zone that paints its words itself, and says where they are.
(defclass painted-words (clim3:bboard)
  ((%areas :initarg :areas :reader painted-areas)))

(defmethod clim3-ext:areas-to-read ((zone painted-words))
  (painted-areas zone))

(defun words-with-objects (words kind)
  "A paragraph of WORDS, each one a list of a length and true if it is a presentation, and the
index of the first character and the one after the last of each of the others.  The third
value is a list of where the presentations start.  One of them has two words itself."
  (let* ((paragraph (clim3:paragraph '()))
         (stream (clim3:make-text-output-stream paragraph))
         (index 0)
         (others '())
         (starts '()))
    (loop for (length object-p) in words
          for i from 0
          for size = (if object-p (+ 5 length) length)
          do (when (plusp i)
               (write-char #\Space stream)
               (incf index))
             (when object-p (push index starts))
             (cond ((not object-p)
                    (write-string (make-string size :initial-element #\m) stream)
                    (push (list index (+ index size)) others)
                    (incf index size))
                   ((eq kind :zone)
                    (clim3:with-output-as-zone (stream (clim3:present (+ 100000 i)
                                                                      :type 'integer)))
                    (incf index))
                   (t
                    (clim3:with-output-as-presentation
                        (stream i :type 'integer :wrap (eq kind :wrap))
                      (let ((string (make-string size :initial-element #\o)))
                        (setf (char string 4) #\Space)
                        (write-string string stream)))
                    (incf index (if (eq kind :wrap) size 1)))))
    (finish-output stream)
    (values paragraph others starts)))

(defproperty keyboard.hints-in-a-text-leave-the-other-words-alone
    ((words (list (tuple (gen-integer-in 1 9) (gen-member t nil nil))
                  :min-length 1 :max-length 24))
     (kind (gen-member :zone :line :wrap))
     (width (gen-integer-in 150 500)))
    (:suite :clim3.properties.keyboard)
  "A label is where its presentation begins, and covers no other word."
  (let ((words (loop with left = 8
                     for (length object-p) in words
                     collect (list length (and object-p (not (minusp (decf left))))))))
    (multiple-value-bind (paragraph others starts) (words-with-objects words kind)
      (let* ((clim3-ext:*command-table* (probe-table))
             (clim3-ext:*input-context* (nested-contexts 'integer))
             (window (clim3:window (clim3:brick width 400 paragraph))))
        (with-window (entry window width 400)
          (clim3-framebuffer:update-entry entry)
          (show-hints entry)
          (clim3-framebuffer:update-entry entry)
          (let ((signs (sign-areas (clim3-framebuffer:port entry))))
            (classify (list kind (min 2 (length signs))))
            (holds (= (count-if #'second words) (length signs)))
            (dolist (start starts)
              (multiple-value-bind (left top height)
                  (clim3-ext:paragraph-index-position paragraph start)
                (holds (loop for (hmin vmin hmax vmax) in signs
                             thereis (and (<= hmin left hmax)
                                          (< -1 (- (floor (+ vmin vmax) 2) top) height)))
                       "No label is at character ~D." start)))
            (loop for (start end) in others
                  do (loop for i from start below end
                           do (multiple-value-bind (left top height)
                                  (clim3-ext:paragraph-index-position paragraph i)
                                (let ((right (clim3-ext:paragraph-index-position
                                              paragraph (1+ i) :trailing-p t)))
                                  (loop for (hmin vmin hmax vmax) in signs
                                        for middle = (floor (+ vmin vmax) 2)
                                        do (holds (not (and (< -1 (- middle top) height)
                                                            (< hmin right)
                                                            (< left hmax)))
                                                  "The label ~S covers character ~D."
                                                  (list hmin vmin hmax vmax) i))))))))))))

(5am:test (keyboard.a-hint-beside-a-word-that-breaks :suite :clim3.properties.keyboard)
  "The label is where the presentation begins, not at the corner of all of its lines."
  (let* ((paragraph (clim3:paragraph '()))
         (stream (clim3:make-text-output-stream paragraph)))
    (write-string "mmmm mmmm " stream)
    (clim3:with-output-as-presentation (stream 1 :type 'integer :wrap t)
      (write-string "oooo oooo oooo oooo oooo oooo" stream))
    (finish-output stream)
    (let ((clim3-ext:*command-table* (probe-table))
          (clim3-ext:*input-context* (nested-contexts 'integer))
          (window (clim3:window (clim3:brick 180 200 paragraph))))
      (with-window (entry window 180 200)
        (clim3-framebuffer:update-entry entry)
        (show-hints entry)
        (clim3-framebuffer:update-entry entry)
        (let ((end (clim3-ext:paragraph-index-position paragraph 9 :trailing-p t))
              (start (clim3-ext:paragraph-index-position paragraph 10))
              (sign (first (sign-areas (clim3-framebuffer:port entry)))))
          (5am:is (< 1 (length (clim3-ext:paragraph-lines paragraph 180))))
          (5am:is (= end (first sign)))
          (5am:is (< start (third sign))))))))

;;; A presentation of several lines whose first line is SHIFT units above the window.
(defun sign-of-shifted-lines (shift)
  "The middle row of the label, and the height of a line."
  (let* ((paragraph (clim3:paragraph '()))
         (stream (clim3:make-text-output-stream paragraph)))
    (clim3:with-output-as-presentation (stream 1 :type 'integer :wrap t)
      (write-string "oooo oooo oooo oooo oooo oooo oooo oooo" stream))
    (finish-output stream)
    (let* ((clim3-ext:*command-table* (probe-table))
           (clim3-ext:*input-context* (nested-contexts 'integer))
           (lines (clim3:brick 180 200 paragraph))
           (window (clim3:window (clim3:bboard* lines))))
      (setf (clim3:vpos lines) (- shift))
      (with-window (entry window 180 200)
        (clim3-framebuffer:update-entry entry)
        (show-hints entry)
        (clim3-framebuffer:update-entry entry)
        (destructuring-bind (left top right bottom)
            (first (sign-areas (clim3-framebuffer:port entry)))
          (declare (ignore left right))
          (values (floor (+ top bottom) 2)
                  (nth-value 2 (clim3-ext:paragraph-index-position paragraph 0))))))))

(5am:test (keyboard.a-hint-is-at-a-line-that-is-not-cut-off
           :suite :clim3.properties.keyboard)
  (multiple-value-bind (middle height) (sign-of-shifted-lines 0)
    (5am:is (< 0 middle height)))
  (multiple-value-bind (middle height) (sign-of-shifted-lines 10)
    (5am:is (< (- height 10) middle (- (* 2 height) 10)))))

(5am:test (keyboard.hints-before-the-layout :suite :clim3.properties.keyboard)
  "A text that has been taken out and put back has a size, but no sprawls."
  (let* ((text (clim3-text:text "words" (clim3:text-style :free :sans :roman 12)
                                clim3:+black+))
         (wrap (clim3:wrap text))
         (window (clim3:window (clim3:vbox* wrap (clim3-gadgets:text-field)))))
    (with-window (entry window 200 60)
      (clim3-framebuffer:update-entry entry)
      (setf (clim3:child wrap) nil)
      (setf (clim3:child wrap) text)
      (show-hints entry)
      (clim3-framebuffer:update-entry entry)
      (5am:is (= 1 (length (sign-areas (clim3-framebuffer:port entry))))))))

(5am:test (keyboard.only-the-lines-in-view-are-read :suite :clim3.properties.keyboard)
  (let* ((paragraph (clim3:paragraph (format nil "~{~A~^ ~}" (loop for i below 60 collect i))))
         (window (clim3:window (clim3:brick 80 400 paragraph))))
    (with-window (entry window 80 400)
      (clim3-framebuffer:update-entry entry)
      (let ((all (clim3-ext:areas-to-read paragraph)))
        (5am:is (= 60 (length all)))
        (loop for first below 200 by 7
              do (loop for end from (1+ first) below 220 by 13
                       do (5am:is (equalp (remove-if-not
                                           (lambda (area)
                                             (and (< (second area) end)
                                                  (> (+ (second area) (fourth area)) first)))
                                           all)
                                          (let ((clim3-ext:*rows-in-view* (list first end)))
                                            (clim3-ext:areas-to-read paragraph))))))))))

(5am:test (keyboard.a-zone-says-what-is-to-be-read :suite :clim3.properties.keyboard)
  (flet ((sign (areas &optional (hpos 100))
           (let* ((clim3-ext:*command-table* (probe-table))
                  (clim3-ext:*input-context* (nested-contexts 'integer))
                  (object (clim3:present 100000 :type 'integer))
                  (window (clim3:window (make-instance 'painted-words
                                          :areas areas :children (list object)))))
             (setf (clim3:hpos object) hpos (clim3:vpos object) 40)
             (with-window (entry window 300 100)
               (show-hints entry)
               (clim3-framebuffer:update-entry entry)
               (first (sign-areas (clim3-framebuffer:port entry)))))))
    ;; Nothing in the way, a word that ends 4 units before the presentation, and
    ;; a word on another line.
    (5am:is (= 100 (third (sign '()))))
    (5am:is (= 96 (first (sign '((50 40 46 16))))))
    (5am:is (= 100 (third (sign '((50 10 200 16))))))
    ;; There is no room at the edge of the window.
    (5am:is (<= (third (sign '((250 40 42 16)) 296)) 300))))

(defproperty keyboard.a-hint-is-in-the-row-of-its-zone
    ((rows (gen-integer-in 2 10)) (height (gen-integer-in 20 36)))
    (:suite :clim3.properties.keyboard)
  "In a column of low zones at the edge of the window there is no room beside them."
  (let* ((clim3-ext:*command-table* (probe-table))
         (clim3-ext:*input-context* (nested-contexts 'integer))
         (window (clim3:window
                  (clim3:top-left
                   (clim3:vbox
                    (loop for row below rows
                          collect (clim3:brick 60 height
                                               (clim3:present (+ 1000 row)
                                                              :type 'integer))))))))
    (with-window (entry window 200 420)
      (show-hints entry)
      (clim3-framebuffer:update-entry entry)
      (loop for (nil top nil bottom) in (sign-areas (clim3-framebuffer:port entry))
            for row from 0
            do (holds (<= (* row height) top bottom (* (1+ row) height)))))))

;;; Printed output that can be marked.

(5am:test (keyboard.a-hint-on-output-leaves-the-command-alone
           :suite :clim3.properties.keyboard)
  (let* ((output (clim3:transcript))
         (surface (clim3:selectable-output output))
         (field (clim3-gadgets:text-field))
         (root (clim3:window
                (clim3:vbox* (clim3:vbrick 60 (clim3:vscroll surface)) field))))
    (format (clim3:make-text-output-stream output) "one~%two~%three")
    (with-window (entry root 400 110)
      (let ((port (clim3-framebuffer:port entry)))
        (clim3-framebuffer:update-entry entry)
        (clim3:focus field)
        (clim3-framebuffer:handle-text-input entry "show ")
        (show-hints entry)
        (let ((hints (remove surface (hints-in port)
                             :key #'clim3-framebuffer::hint-zone :test-not #'eq)))
          (5am:is (= 1 (length hints)))
          (clim3-framebuffer:handle-text-input
           entry (clim3-framebuffer::hint-label (first hints))))
        (clim3:process-events port)
        (5am:is (null (hints-in port)))
        (5am:is (eq field (clim3:focused-zone root)))
        (clim3-framebuffer:handle-text-input entry "files")
        (5am:is (string= "show files" (clim3-gadgets:value field)))))))

(5am:test (keyboard.escape-ends-the-mark-and-the-target
           :suite :clim3.properties.keyboard)
  (let* ((clim3-ext:*command-table* (probe-table))
         (clim3-ext:*input-context* (nested-contexts 'integer))
         (output (clim3:transcript))
         (surface (clim3:selectable-output output))
         (root (clim3:window
                (clim3:vbox* (clim3:vbrick 60 (clim3:vscroll surface))
                             (clim3:vsnug (clim3:present 7 :type 'integer))))))
    (write-string "printed word" (clim3:make-text-output-stream output))
    (with-window (entry root 400 110)
      (clim3-framebuffer:update-entry entry)
      (clim3:focus surface)
      (type-keystroke entry '(#\a :meta))
      (5am:is (string= "printed word" (clim3:output-selection-string surface)))
      (press-target-key entry :next)
      (5am:is-true (shown-target entry))
      (5am:is (string= "printed word" (clim3:output-selection-string surface)))
      (type-keystroke entry '(#\Esc))
      (5am:is (null (shown-target entry)))
      (5am:is (member (clim3:output-selection-string surface) '(nil "")
                      :test #'equal)))))

(5am:test (keyboard.the-window-of-a-question-that-moves
           :suite :clim3.properties.keyboard)
  (with-edges (:window-count 2 :height 400)
    (destructuring-bind (first second) *edge-windows*
      (use-edge-window second)
      (run-script
       (list (lambda ()
               (settle)
               (5am:is (eq second (clim3-gadgets::question-window)))
               (close-edge-window second)
               (settle)
               (5am:is (eq first (clim3-gadgets::question-window)))
               (clim3:supply 5)))
       (lambda () (clim3:accept 'integer)))))
  (5am:is (null (clim3-gadgets::question-window))))
