(cl:in-package #:clim3-properties)

;;; What a gadget tells its client, when it is active, how it looks then, and
;;; sliders.

(defproperty gadgets.an-outline-uses-the-current-theme
    ((thickness (gen-integer-in 0 8)) (leave-p (gen-boolean)))
    (:suite :clim3.properties.gadgets)
  (let ((original clim3-gadgets:*theme*)
        (outline (clim3-gadgets:outline))
        (calls 0))
    (flet ((theme (width)
             (incf calls)
             (make-instance 'clim3-gadgets:theme
                            :outline-thickness width :outline-color clim3:+black+))
           (width () (first (clim3-ext:appearance outline))))
      (clim3-gadgets:with-theme ((theme thickness))
        (holds (= thickness (width)))
        (holds (equal (list (1+ thickness) :inner)
                      (multiple-value-list
                       (catch 'leave
                         (clim3-gadgets:with-theme ((theme (1+ thickness)))
                           (when leave-p (throw 'leave (values (width) :inner)))
                           (values (width) :inner))))))
        (holds (= thickness (width))))
      (holds (= 2 calls))
      (holds (eq original clim3-gadgets:*theme*)))))

;;; The base and edges must agree even for an already constructed button.
(5am:test (gadgets.a-button-has-one-effective-theme :suite :clim3.properties.gadgets)
  (let* ((dark (make-instance 'clim3-gadgets-default::theme
                              :foreground-color clim3:+black+ :raise-border-opacity 0))
         (light (make-instance 'clim3-gadgets-default::theme
                               :foreground-color clim3:+white+ :raise-border-opacity 1))
         (button (clim3-gadgets:with-theme (dark)
                   (clim3-gadgets:button (clim3:sponge) (constantly nil)))))
    (clim3-gadgets:with-theme (light)
      (with-window (entry button 60 40)
        (5am:is (= #xffffff (aref (shown-pixels entry) 20 30)))
        (5am:is (= #xffffff (aref (shown-pixels entry) 1 30)))
        (clim3-gadgets:with-theme (dark)
          (clim3-framebuffer:update-entry entry)
          (5am:is (= #x000000 (aref (shown-pixels entry) 20 30)))
          (5am:is (= #x000000 (aref (shown-pixels entry) 1 30))))))))

(5am:test (gadgets.role-defaults-and-general-selection-inks :suite :clim3.properties.gadgets)
  (clim3-gadgets:with-theme ((clim3-gadgets:make-theme :default))
    (let* ((label (clim3-gadgets:text "OK"))
           (button (clim3-gadgets:button label (constantly nil)))
           (pixel (clim3:make-pixel clim3:+red+ 1/2))
           (tile (clim3:tile #2A((#xff000000 #x80ffffff)))))
      (declare (ignore button))
      (setf (clim3-gadgets:gadget-text-color clim3-gadgets:*theme*) clim3:+red+)
      (5am:is (eq clim3:+red+ (clim3:ink label)))
      (setf (clim3:find-rendition 'clim3:button-label)
            (clim3:make-rendition :foreground-ink clim3:+white+))
      (5am:is (eq clim3:+white+ (clim3:ink label)))
      (dolist (ink (list pixel tile))
        (setf (clim3:find-rendition 'clim3:presentation-selection)
              (clim3:make-rendition :background-ink ink))
        (5am:is (eq ink (clim3-gadgets::selection-ink))))
      (5am:is (= 1/4 (clim3:opacity (clim3-gadgets::faded-ink pixel 1/2))))
      (5am:is (= #x40ffffff (aref (clim3:pixels (clim3-gadgets::faded-ink tile 1/2)) 0 1)))
      (5am:is (= #x80ffffff (aref (clim3:pixels tile) 0 1))))))

(5am:test (gadgets.live-switch-retains-selection-and-control-identity :suite :clim3.properties.gadgets)
  (clim3-gadgets:with-theme ((clim3-gadgets:make-theme :default))
    (let* ((field (clim3-gadgets:text-field :value "unfinished"))
           (slider (clim3-gadgets:slider :value 1/2))
           (root (clim3-gadgets:surround (clim3:vbox* field slider))))
      (with-window (entry root 250 100)
        (5am:is (clim3:focus field))
        (clim3-framebuffer:handle-key-press entry (char-code #\a) 256) ; Meta-A
        (5am:is (equal '(0 . 10) (clim3-gadgets:selection-range field)))
        (dolist (profile '(:cadr :genera :medley :default))
          (setf clim3-gadgets:*theme* (clim3-gadgets:make-theme profile))
          (clim3-application::refresh-tree root)
          (clim3-framebuffer:update-entry entry)
          (5am:is (clim3-gadgets::focused-p field))
          (5am:is (equal "unfinished" (clim3-gadgets:selected-text field)))
          (5am:is (= 1/2 (clim3-gadgets:value slider)))
          (5am:is (= (clim3-gadgets:theme-metric clim3-gadgets:*theme* :scrollbar-thickness)
                     (clim3:height (clim3-gadgets:track slider))))
          (5am:is (null (first-difference (shown-pixels entry) (complete-repaint entry)))))))))

(5am:test (gadgets.menu-feedback-respects-zone-labels :suite :clim3.properties.gadgets)
  (clim3-gadgets:with-theme ((clim3-gadgets:make-theme :medley))
    (let* ((label (clim3:paragraph "Open"))
           (item (clim3-gadgets::make-menu-item label :value :open))
           (panel (clim3-gadgets::make-panel (list item)))
           (cell (first (clim3-gadgets::entries panel))))
      (with-window (entry (clim3-gadgets::popup-frame panel) 200 80)
        (let ((plain (copy-pixels entry)) (place (rectangle-in-root cell)))
          (setf (clim3-gadgets::current panel) cell)
          (clim3-framebuffer:update-entry entry)
          (5am:is (eq clim3:+white+ (clim3-text::feedback-ink label)))
          (5am:is (equal place (rectangle-in-root cell)))
          (destructuring-bind (x y width height) place
            (5am:is (= 0 (aref (shown-pixels entry) y x)
                         (aref (shown-pixels entry) (+ y height -1) (+ x width -1))))
            (5am:is (loop for row from y repeat height
                          thereis (loop for col from x repeat width
                                        thereis (= #xffffff (aref (shown-pixels entry) row col))))))
          (setf (clim3-gadgets::current panel) nil)
          (clim3-framebuffer:update-entry entry)
          (5am:is (equalp plain (shown-pixels entry))))))))

;;; Commands.

(defun action-tree-p (tree)
  (typecase tree
    (cons (and (action-tree-p (car tree)) (action-tree-p (cdr tree))))
    (t (member tree '(clim3:? :a 1 nil)))))

(define-generator gen-action-tree (&optional (depth 3)) #'action-tree-p
  (if (zerop depth)
      (generator (gen-member :a 'clim3:? 1))
      (generator
       (frequency (2 (gen-member :a 'clim3:? 1))
                  (2 (list (chain () (gen-action-tree (1- depth))) :max-length 4))))))

(defun reference-filled (tree value)
  (cond ((eq tree 'clim3:?) value)
        ((consp tree) (mapcar (lambda (element) (reference-filled element value)) tree))
        (t tree)))

;;; The types of the requests that can be answered, innermost one first.
(define-generator gen-requests () #'listp
  (gen-member '() '(clim3:command) '(integer clim3:command) '(integer)))

(defun command-wanted-p (types)
  (not (null (member 'clim3:command types))))

(defproperty gadgets.the-value-replaces-each-question-mark-once
    ((arguments (list (gen-action-tree) :max-length 4))
     (value (gen-member 7 'clim3:? '(clim3:? 1)))
     (requests (gen-requests))
     (active-p (gen-boolean)))
    (:suite :clim3.properties.gadgets)
  (let* ((clim3-ext:*input-context* (requests requests))
         (clim3-ext:*command-table*
           (make-instance 'clim3:list-command-table
                          :command-names (if active-p '(first-command) '())))
         (gadget (make-instance 'clim3-gadgets:value-gadget
                                :on-change (cons 'first-command arguments)))
         (supplied (catch :accept
                     (clim3-gadgets:value-changed gadget value)
                     :nothing)))
    (holds (eq (not (null (clim3-gadgets:active-p gadget)))
               (and active-p (command-wanted-p requests))))
    (holds (equal supplied
                  (if (and active-p (command-wanted-p requests))
                      (cons 'first-command (reference-filled arguments value))
                      :nothing)))))

;;; Buttons, as the reasons for being inactive come and go. The pointer rests.

(defun button-operation-p (operation)
  (and (consp operation)
       (member (first operation) '(:enable :requests :commands :click))
       t))

(define-generator gen-button-operation () #'button-operation-p
  (frequency (2 (tuple :enable (gen-boolean)))
             (1 (tuple :requests (gen-requests)))
             (2 (tuple :commands (gen-member :none '() '(first-command))))
             (3 (tuple :click))))

(defproperty gadgets.buttons-are-dimmed-and-dead-when-inactive
    ((maker (gen-member 'clim3-gadgets:button 'clim3-gadgets:butcon))
     (command-p (gen-boolean))
     (operations (list (gen-button-operation))))
    (:suite :clim3.properties.gadgets)
  (let* ((clim3-ext:*input-context* nil)
         (clim3-ext:*command-table* nil)
         (calls 0)
         (button (funcall maker (clim3-gadgets:text "ab")
                          (if command-p
                              'first-command
                              (lambda (gadget)
                                (declare (ignore gadget))
                                (incf calls)))))
         (looks '())
         (enabled-p t)
         (requests '())
         (commands :none))
    (with-window (entry button 60 40)
      (clim3-framebuffer:handle-pointer-position entry 20 20)
      (dolist (operation operations)
        (flet ((active-p ()
                 (and enabled-p
                      (or (not command-p)
                          (and (consp commands) (command-wanted-p requests))))))
          (destructuring-bind (kind &optional argument) operation
            (ecase kind
              (:enable (setf enabled-p argument
                             (clim3-gadgets:enabled-p button) argument))
              (:requests (setf requests argument
                               clim3-ext:*input-context* (requests argument)))
              (:commands
               (setf commands argument
                     clim3-ext:*command-table*
                     (if (eq argument :none)
                         nil
                         (make-instance 'clim3:list-command-table
                                        :command-names argument))))
              (:click
               (let* ((before calls) ; mallet:suppress needless-let* -- the order matters
                      (supplied (catch :accept
                                  (click-zone entry button)
                                  nil)))
                 (classify (if (active-p) :clicked :dead))
                 (holds (eq supplied (and command-p (active-p) 'first-command)))
                 (holds (= calls (if (and (not command-p) (active-p))
                                     (1+ before)
                                     before)))))))
          (clim3-framebuffer:update-entry entry)
          ;; One look for each combination of being active and being dimmed.
          (let* ((dimmed-p (not (or (active-p)
                                    (and enabled-p (null requests)))))
                 (key (list (active-p) dimmed-p))
                 (look (cdr (assoc key looks :test #'equal)))
                 (pixels (copy-pixels entry)))
            (if look
                (holds (equalp look pixels))
                (progn
                  (loop for (nil . other) in looks
                        do (holds (not (equalp other pixels))))
                  (push (cons key pixels) looks)))))))))

;;; Sliders. The position of the bar and the value.

(defun slider-step-p (step)
  (or (null step) (and (realp step) (plusp step))))

(define-generator gen-slider-step () #'slider-step-p
  (gen-member nil 1 2 1/3 7 1/100))

(defun allowed-value-p (value min max step)
  (and (<= min value max)
       (or (null step) (integerp (/ (- value min) step)))))

(defun connected-slider-travel (slider)
  (clim3-gadgets::travel slider))

(defproperty gadgets.slider-positions-and-values-agree
    ((min (gen-integer-in -20 20))
     (range (gen-integer-in 0 60))
     (step (gen-slider-step))
     (orientation (gen-member :horizontal :vertical))
     (positions (list (gen-integer-in -20 220))))
    (:suite :clim3.properties.gadgets)
  (let* ((max (+ min range))
         (slider (clim3-gadgets:slider :min min :max max :step step
                                       :orientation orientation)))
    (with-window (entry slider 200 200)
      (let* ((travel (connected-slider-travel slider))
             (last (clim3-gadgets::last-value slider))
             (values (loop for position in (sort (copy-list positions) #'<)
                           collect (cons position
                                         (clim3-gadgets::value-of-position
                                          slider position travel)))))
        (loop for ((nil . value) . rest) on values
              do (holds (allowed-value-p value min max step))
                 (when rest
                   (holds (if (eq orientation :horizontal)
                              (<= value (cdr (first rest)))
                              (>= value (cdr (first rest)))))))
        (unless (= last min)
          (loop for (position . value) in values
                for limited = (max 0 (min travel position))
                for pixels-per-step = (if step
                                          (/ (* step travel) (- last min))
                                          0)
                do (holds (<= (abs (- (clim3-gadgets::position-of-value
                                       slider value travel)
                                      limited))
                              (+ 1/2 (/ pixels-per-step 2))))))))))

(defproperty gadgets.a-floating-point-slider-reaches-its-end
    ((steps (gen-integer-in 1 200))
     (size (gen-integer-in 1 99)))
    (:suite :clim3.properties.gadgets)
  (let* ((step (/ size 100.0))
         (slider (clim3-gadgets:slider :min 0.0 :max (* steps step) :step step)))
    (holds (= (clim3-gadgets::step-count slider) steps))
    (holds (<= (clim3-gadgets::last-value slider) (* steps step)))))

;;; Using a slider in every way, against what the client was told.

(defun slider-operation-p (operation)
  (and (consp operation)
       (member (first operation)
               '(:press-bar :press :move :release :key :set :enable :resize :lose
                 :escape))
       t))

(define-generator gen-slider-operation () #'slider-operation-p
  (frequency (3 (tuple :press-bar (gen-integer-in 0 12)))
             (1 (tuple :press (gen-integer-in 0 199)))
             (5 (tuple :move (gen-integer-in -30 230)))
             (3 (tuple :release))
             (2 (tuple :key (gen-member :left :right :up :down :home :end
                                        :page-up :page-down)))
             (2 (tuple :set (gen-integer-in 0 10)))
             (1 (tuple :enable (gen-boolean)))
             (1 (tuple :resize (gen-integer-in 60 300)))
             (1 (tuple :lose))
             (1 (tuple :escape))))

(defproperty gadgets.a-slider-tells-its-client
    ((step (gen-member nil 1 5/2))
     (orientation (gen-member :horizontal :vertical))
     (exits-p (gen-boolean))
     (operations (list (gen-slider-operation))))
    (:suite :clim3.properties.gadgets :cost :stateful)
  (let ((told '())
        (slider nil)
        ;; The value that the client has set or has been told last.
        (known 0)
        ;; The same, but values told during a drag count as well.
        (heard 0)
        ;; The value that giving up the drag restores.
        (start 0)
        (down-p nil)
        (size 200)
        ;; True if the button was pressed inside the slider while it was
        ;; active.
        (held-p nil))
    (flet ((tell (kind)
             (lambda (gadget value)
               (holds (eq gadget slider))
               (holds (eql value (clim3-gadgets:value slider)))
               (push (list kind value) told)
               (when exits-p (throw 'exit nil)))))
      (setf slider (clim3-gadgets:slider :min 0 :max 10 :step step
                                         :orientation orientation
                                         :on-change (tell :change)
                                         :on-drag (tell :drag))))
    (with-window (entry slider 200 200)
      (dolist (operation operations)
        (setf told '())
        (let ((before (clim3-gadgets:value slider))
              (was-down-p down-p)
              (was-held-p held-p)
              (active-p (clim3-gadgets:active-p slider)))
          (destructuring-bind (kind &optional argument) operation
            (flet ((move (along)
                     (if (eq orientation :horizontal)
                         (clim3-framebuffer:handle-pointer-position
                          entry along (multiple-value-bind (hpos vpos)
                                          (zone-origin (clim3-gadgets:track slider))
                                        (declare (ignore hpos))
                                        (+ vpos 5)))
                         (clim3-framebuffer:handle-pointer-position
                          entry (+ 5 (zone-origin (clim3-gadgets:track slider))) along)))
                   (bar-in-window ()
                     (multiple-value-bind (hpos vpos)
                         (zone-origin (clim3-gadgets::bar slider))
                       (if (eq orientation :horizontal) hpos vpos))))
              (when (and (member kind '(:press-bar :press)) (not down-p))
                (setf start before))
              (catch 'exit
                (ecase kind
                  (:press-bar
                   (unless down-p
                     (move (+ argument (bar-in-window)))
                     (setf down-p t
                           held-p active-p)
                     (clim3-framebuffer:handle-button-press entry 1 0)
                     (holds (null told))))
                  (:press
                   (unless down-p
                     (move argument)
                     (setf down-p t
                           held-p (and active-p (< argument size)))
                     (clim3-framebuffer:handle-button-press entry 1 0)))
                  (:move (move argument))
                  (:release
                   (when down-p
                     (setf down-p nil
                           held-p nil)
                     (clim3-framebuffer:handle-button-release entry 1 0)))
                  (:lose
                   (setf down-p nil
                         held-p nil)
                   (clim3-framebuffer:handle-focus-out entry))
                  (:escape
                   (when down-p
                     (setf down-p nil
                           held-p nil)
                     (type-gadget-key entry :escape)
                     (clim3-framebuffer:handle-button-release entry 1 0)))
                  (:key
                   (clim3:focus slider)
                   (type-gadget-key entry argument))
                  (:set (unless (= argument before)
                          (setf start argument))
                        (setf (clim3-gadgets:value slider) argument
                              known argument
                              heard argument))
                  (:enable (setf (clim3-gadgets:enabled-p slider) argument))
                  (:resize (setf size argument)
                   (set-test-entry-size entry argument argument)))))
            (let ((after (clim3-gadgets:value slider))
                  (changes (remove :drag told :key #'first)))
              (holds (<= (length told) 1))
              (when (member kind '(:set :enable :resize))
                (holds (null told)))
              (unless (or active-p (and was-held-p (not held-p)))
                (holds (null told)))
              (loop for (nil value) in told
                    do (classify (first (first told)))
                       ;; The bar can go back to where it was.
                       (holds (or (allowed-value-p value 0 10 step)
                                  (member value (list known start)))))
              (when (member kind '(:press :move))
                (holds (eq (null told) (= before after)))
                (holds (null changes)))
              (when told
                (setf heard (second (first told))))
              ;; Losing the pointer, for whatever reason, is not a choice, and
              ;; neither is a release after the slider was disabled.
              (when (and was-held-p (not held-p)
                         (or (not active-p) (not (eq kind :release))))
                (classify (list (if (= before after) :given-up-at-start :given-up)
                                (if active-p :active :disabled)))
                (holds (null changes))
                (holds (= after start heard))
                (setf known after))
              (when changes
                (holds (not (and was-held-p held-p)))
                (setf known (second (first changes))))
              (when (and was-down-p (eq kind :release))
                (classify (if changes :committed :not-committed)))
              ;; When nothing is going on, both sides know the same value.
              (unless down-p
                (holds (= after known)))))
          (clim3-framebuffer:update-entry entry)
          (holds (= (clim3-gadgets::bar-start slider)
                    (clim3-gadgets::position-of-value
                     slider (clim3-gadgets:value slider)
                     (connected-slider-travel slider)))))))))

;;; The bar can be seen, however large the slider is and whatever is next
;;; to it, so that the window looks different when the value does.
(defproperty gadgets.the-bar-of-a-slider-is-visible
    ((orientation (gen-member :horizontal :vertical))
     (label (gen-member nil "x" "A longer label"))
     (width (gen-integer-in 150 300))
     (height (gen-integer-in 150 300)))
    (:suite :clim3.properties.gadgets)
  (let ((slider (clim3-gadgets:slider :min 0 :max 1 :label label
                                      :orientation orientation)))
    (with-window (entry slider width height)
      (let ((before (copy-pixels entry)))
        (setf (clim3-gadgets:value slider) 1)
        (clim3-framebuffer:update-entry entry)
        (holds (not (equalp before
                            (clim3-framebuffer:pixel-array entry))))))))

;;; A gadget inside a presentation. A click that is for the gadget is not for the
;;; presentation, which must not be highlighted then.

(defun gadget-for-pointing (kind)
  "A gadget, and the zone in it to point at."
  (flet ((itself (gadget) (values gadget gadget))
         (ignore-value (gadget &optional value) (declare (ignore gadget value)) nil))
    (ecase kind
      (:button (itself (clim3-gadgets:button (clim3-gadgets:text "ab") #'ignore-value)))
      (:command (itself (clim3-gadgets:button (clim3-gadgets:text "ab") 'first-command)))
      (:disabled (itself (clim3-gadgets:button (clim3-gadgets:text "ab") #'ignore-value
                                               :enabled-p nil)))
      (:toggle (itself (clim3-gadgets:toggle "ab")))
      (:slider (itself (clim3-gadgets:slider)))
      (:item (let ((box (clim3-gadgets:radio-box '(1 2))))
               (values box (aref (clim3-gadgets::item-zones box) 0))))
      (:scrollbar (itself (clim3-gadgets:vscrollbar
                           (clim3:vscroll (clim3:brick 10 1000))))))))

(defproperty gadgets.a-presentation-around-a-gadget-is-not-highlighted
    ((kind (gen-member :button :command :disabled :toggle :slider :item :scrollbar))
     (positions (list (tuple (gen-integer-in 0 199) (gen-integer-in 0 199))))
     (requests (gen-member '(integer clim3:command) '(clim3:command integer) '(integer))))
    (:suite :clim3.properties.gadgets)
  (let ((clim3-ext:*input-context* (requests requests))
        (clim3-ext:*command-table*
          (make-instance 'clim3:list-command-table :command-names '(first-command)))
        (*highlighted* '()))
    (multiple-value-bind (gadget target) (gadget-for-pointing kind)
      (let ((presentation (make-instance 'gem-area
                            :gem 5 :children (clim3:border 40 gadget))))
        (with-window (entry presentation 200 200)
          (destructuring-bind (left top width height) (rectangle-in-root target)
            (loop for (hpos vpos) in (cons (list (+ left (floor width 2))
                                                 (+ top (floor height 2)))
                                           positions)
                  for on-target-p = (and (< -1 (- hpos left) width)
                                         (< -1 (- vpos top) height))
                  for on-gadget-p = (or on-target-p
                                        (destructuring-bind (left top width height)
                                            (rectangle-in-root gadget)
                                          (and (< -1 (- hpos left) width)
                                               (< -1 (- vpos top) height))))
                  for taken-p = (case kind
                                  (:disabled nil)
                                  (:command (and on-target-p
                                                 (command-wanted-p requests)))
                                  (t on-target-p))
                  unless (and on-gadget-p (not on-target-p))
                    do (classify (if taken-p :taken :left))
                       (clim3-framebuffer:handle-pointer-position entry hpos vpos)
                       (clim3-framebuffer:update-entry entry)
                       (holds (eq (not taken-p)
                                  (not (null (member presentation *highlighted*)))))
                       (holds (eql (if taken-p nil 5)
                                   (catch :accept
                                     (clim3-framebuffer:handle-button-press entry 1 0)
                                     nil)))
                       (clim3-framebuffer:handle-pointer-position entry -1 -1)
                       (clim3-framebuffer:handle-button-release entry 1 0))))))))

;;; The focus among gadgets that come and go, and the keys that press a button.

(defun focus-gadget (kind note)
  "A gadget of KIND. NOTE is called when the user operates it."
  (flet ((note (&rest arguments) (declare (ignore arguments)) (funcall note)))
    (ecase kind
      (:button (clim3-gadgets:button (clim3-gadgets:text "ab") #'note))
      (:butcon (clim3-gadgets:butcon (clim3-gadgets:text "ab") #'note))
      (:toggle (clim3-gadgets:toggle "ab" :on-change #'note))
      (:slider (clim3-gadgets:slider :max 10 :step 1 :on-change #'note))
      (:radio-box (clim3-gadgets:radio-box '(1 2) :value 1 :on-change #'note)))))

(defun gadget-focus-operation-p (operation)
  (and (consp operation)
       (member (first operation) '(:tab :back-tab :focus :click :enable :key))
       t))

(define-generator gen-gadget-focus-operation () #'gadget-focus-operation-p
  (frequency (4 (tuple :tab))
             (2 (tuple :back-tab))
             (2 (tuple :focus (gen-natural)))
             (2 (tuple :click (gen-natural)))
             (3 (tuple :enable (gen-natural) (gen-boolean)))
             (4 (tuple :key (gen-member :space :return) (gen-boolean)))))

(defun next-enabled (index step enabled)
  "The index of the enabled gadget that is next to INDEX, which can be NIL."
  (let ((count (length enabled)))
    (loop for i from 1 to count
          for candidate = (mod (cond (index (+ index (* i step)))
                                     ((plusp step) (1- i))
                                     (t (- i)))
                               count)
          when (aref enabled candidate) return candidate
          finally (return index))))

(defproperty gadgets.the-focus-goes-to-active-gadgets
    ((kinds (list (gen-member :button :butcon :toggle :slider :radio-box)
                  :min-length 1 :max-length 5))
     (operations (list (gen-gadget-focus-operation))))
    (:suite :clim3.properties.gadgets)
  (let* ((count (length kinds))
         (calls (make-array count :initial-element 0))
         (gadgets (coerce (loop for kind in kinds
                                for index from 0
                                collect (let ((index index))
                                          (focus-gadget
                                           kind (lambda () (incf (aref calls index))))))
                          'vector))
         (enabled (make-array count :initial-element t))
         (focused nil))
    (when (plusp count)
      (with-window (entry (clim3:vbox (loop for gadget across gadgets
                                            collect (clim3:vsnug (clim3:left gadget))))
                    300 400)
        (dolist (operation operations)
          (destructuring-bind (kind &optional a b) operation
            (let* ((index (and (integerp a) (mod a count)))
                   (gadget (and index (aref gadgets index)))
                   (before (copy-seq calls)))
              (ecase kind
                (:tab (type-gadget-key entry :tab)
                 (setf focused (next-enabled focused 1 enabled)))
                (:back-tab (type-gadget-key entry :tab '(:shift))
                 (setf focused (next-enabled focused -1 enabled)))
                (:focus
                 (holds (eq (or (aref enabled index) (eql index focused))
                            (clim3:focus gadget))
                        "A ~S that is ~:[in~;~]active." (nth index kinds)
                        (aref enabled index))
                 (when (aref enabled index) (setf focused index)))
                (:click
                 (click-zone entry (if (eq (nth index kinds) :slider)
                                       (clim3-gadgets::track gadget)
                                       gadget))
                 ;; A click presses a button, which is all that it is for.
                 (when (and (aref enabled index)
                            (not (member (nth index kinds) '(:button :butcon))))
                   (setf focused index)))
                (:enable (setf (aref enabled index) b
                               (clim3-gadgets:enabled-p gadget) b))
                (:key
                 (clim3-framebuffer:handle-key-press
                  entry (if (eq a :space) 32 13) 0 :repeat-p b)
                 (when focused
                   (let ((pressed-p (and (aref enabled focused) (not b))))
                     (case (nth focused kinds)
                       ((:button :butcon)
                        (classify (if pressed-p :pressed :not-pressed))
                        (when pressed-p (incf (aref before focused))))
                       (t (setf before (copy-seq calls)))))
                   (holds (equalp before calls)))))
              (clim3-framebuffer:update-entry entry)
              (let ((zone (clim3:focused-zone (clim3-framebuffer::zone entry))))
                (holds (eql focused (position zone gadgets))
                       "After ~S, ~S has the focus." operation zone))
              (loop for gadget across gadgets
                    for index from 0
                    do (holds (eq (clim3-gadgets::focused-p gadget)
                                  (eql index focused)))))))))))

;;; A button is sunk while it is held and the pointer is on it.

(define-generator gen-holding () #'consp
  (frequency (3 (tuple :move (gen-boolean)))
             (3 (tuple :press (gen-member 1 1 1 3)))
             (2 (tuple :release (gen-member 1 1 1 3)))
             (1 (tuple :lose))))

(defproperty gadgets.a-held-button-is-sunk
    ((kind (gen-member :button :butcon))
     (operations (list (gen-holding))))
    (:suite :clim3.properties.gadgets)
  (let ((button (focus-gadget kind (constantly nil)))
        (inside-p nil)
        (down '())
        (armed-p nil)
        (looks '()))
    (with-window (entry (clim3:vbox* (clim3:brick 60 40 button) (clim3:brick 60 40))
                  60 80)
      (dolist (operation operations)
        (destructuring-bind (kind &optional argument) operation
          (ecase kind
            (:move
             (setf inside-p argument)
             (clim3-framebuffer:handle-pointer-position entry 30 (if inside-p 20 60)))
            (:press
             (unless (member argument down)
               ;; What has the pointer gets every press.
               (when (and (= argument 1)
                          (or inside-p
                              (eq button (clim3:captured-zone
                                          (clim3-framebuffer:port entry)))))
                 (setf armed-p t))
               (push argument down)
               (clim3-framebuffer:handle-button-press entry argument 0)))
            (:release
             (when (member argument down)
               (setf down (remove argument down))
               (when (= argument 1)
                 (setf armed-p nil))
               (clim3-framebuffer:handle-button-release entry argument 0)))
            (:lose
             (setf down '()
                   armed-p nil)
             (clim3-framebuffer:handle-focus-out entry))))
        (clim3-framebuffer:update-entry entry)
        (let* ((sunk-p (and armed-p inside-p))
               (pixels (copy-pixels entry))
               (key (list sunk-p (not (null (clim3:children
                                             (clim3-gadgets::highlight-wrap button))))))
               (look (cdr (assoc key looks :test #'equal))))
          (classify (cond (sunk-p :sunk) (armed-p :armed) (t :at-rest)))
          (holds (eq sunk-p (clim3-gadgets::pressed-p button)))
          (flet ((brightness (vpos)
                   (loop for byte below 3
                         sum (ldb (byte 8 (* 8 byte)) (aref pixels vpos 30)))))
            (let ((upper (brightness 1)) (lower (brightness 38)))
              (holds (cond (sunk-p (< upper lower))
                           ((eq kind :button) (> upper lower))
                           (t (= upper lower))))))
          (if look
              (holds (equalp look pixels))
              (push (cons key pixels) looks)))))))

;;; The value of a slider as a text.

(defproperty gadgets.a-slider-shows-its-value
    ((orientation (gen-member :horizontal :vertical))
     (range (gen-member '(0 1 nil) '(0 1 1/4) '(-10 10 1) '(0 100 nil) '(-1/2 3 1/10)
                        '(0.0 1.0 0.1) '(5 5 nil)))
     (operations (list (frequency
                        (2 (tuple :set (gen-integer-in 0 100)))
                        (2 (tuple :key (gen-member :left :right :home :end :page-up)))
                        (2 (tuple :drag (gen-integer-in 0 200) (gen-boolean)))))))
    (:suite :clim3.properties.gadgets)
  (destructuring-bind (min max step) range
    (let* ((slider (clim3-gadgets:slider :min min :max max :step step :value min
                                         :orientation orientation :show-value t))
           (digits (clim3-gadgets::digit-count min max step))
           (wrap (clim3-gadgets::value-wrap slider)))
      (with-window (entry slider 200 200)
        (let ((track-width (clim3:width (clim3-gadgets:track slider)))
              (track-height (clim3:height (clim3-gadgets:track slider))))
          (loop for (kind argument give-up-p) in operations
                do (ecase kind
                     (:set (setf (clim3-gadgets:value slider)
                                 (+ min (* (/ argument 100) (- max min)))))
                     (:key (clim3:focus slider)
                      (type-gadget-key entry argument))
                     (:drag
                      (multiple-value-bind (hpos vpos)
                          (zone-origin (clim3-gadgets:track slider))
                        (clim3-framebuffer:handle-pointer-position entry (+ hpos 5)
                                                                   (+ vpos 5))
                        (clim3-framebuffer:handle-button-press entry 1 0)
                        (clim3-framebuffer:handle-pointer-position entry argument
                                                                   argument)
                        (clim3-framebuffer:update-entry entry)
                        (if give-up-p
                            (type-gadget-key entry :escape)
                            (clim3-framebuffer:handle-button-release entry 1 0)))
                      (clim3-framebuffer:handle-button-release entry 1 0)))
                   (clim3-framebuffer:update-entry entry)
                   (let* ((text (shown-text wrap))
                          (point (position #\. text))
                          (sign (if (char= (char text 0) #\-) -1 1))
                          (shown (/ (* sign (parse-integer
                                             (remove-if-not #'digit-char-p text)))
                                    (expt 10 digits))))
                     (holds (= digits (if point (- (length text) point 1) 0)))
                     (holds (<= (abs (- shown (rationalize
                                               (clim3-gadgets:value slider))))
                                (/ 1 2 (expt 10 digits)))))
                   (holds (= track-width
                             (clim3:width (clim3-gadgets:track slider))))
                   (holds (= track-height
                             (clim3:height (clim3-gadgets:track slider))))))))))

(5am:test (gadgets.the-client-can-write-the-value-of-a-slider
           :suite :clim3.properties.gadgets)
  (let ((slider (clim3-gadgets:slider :min 0 :max 90 :step 30 :value 30
                                      :show-value (lambda (value)
                                                    (format nil "~D min" value)))))
    (5am:is (string= "30 min" (shown-text (clim3-gadgets::value-wrap slider))))
    (setf (clim3-gadgets:value slider) 60)
    (5am:is (string= "60 min" (shown-text (clim3-gadgets::value-wrap slider)))))
  (5am:is (equal '("0.25" "-0.5" "-0.05" "3" "12.0")
                 (list (clim3-gadgets::number-text 1/4 2)
                       (clim3-gadgets::number-text -1/2 1)
                       (clim3-gadgets::number-text -0.05 2)
                       (clim3-gadgets::number-text 3.2 0)
                       (clim3-gadgets::number-text 12 1)))))

;;; What shows the focus. It must not look like a frame or like what is selected.

(defparameter *focusable-kinds*
  '(:button :butcon :toggle :slider :radio-box :check-box :list-box :long-list :option-pane
    :heading :bar-action :divider :automatic-scroller :text-field :wrong-field :text-editor))

(defparameter *selecting-kinds* '(:toggle :radio-box :check-box :list-box :long-list))

(defun focusable-gadget (kind selected-p)
  "A gadget of KIND, and the zone in it that gets the focus. SELECTED-P is true if what the
next key is for is also selected."
  (let ((zone
          (ecase kind
            ((:button :butcon :slider) (focus-gadget kind (constantly nil)))
            (:toggle (clim3-gadgets:toggle "ab" :value selected-p))
            (:radio-box (clim3-gadgets:radio-box '(1 2) :value (if selected-p 1 nil)))
            (:check-box (clim3-gadgets:check-box '(1 2) :value (if selected-p '(1) '())))
            (:list-box (clim3-gadgets:list-box '(1 2) :value (if selected-p 1 nil)))
            (:long-list (clim3-gadgets:list-box (loop for i below 50 collect i) :mode :some
                                                :value (if selected-p '(0 1) '())))
            (:option-pane (clim3-gadgets:option-pane '(1 2) :value 1))
            ((:heading :bar-action)
             (clim3-gadgets:menu-bar
              (clim3:make-command-table :commands '(probe-none)
                                        :menu '(("File" ("Open" probe-none))
                                                ("Run" probe-none)))))
            (:divider (clim3-gadgets:hsplit (list (clim3:brick 30 40) (clim3:brick 30 40))))
            (:automatic-scroller
             (clim3-gadgets:scroller (clim3:brick 300 200) :bars :when-needed))
            (:text-field (clim3-gadgets:text-field :value "ab"))
            (:wrong-field (clim3-gadgets:text-field :value "ab" :wrong-range '(0 . 1)))
            (:text-editor (clim3-gadgets:text-editor :value "ab")))))
    (values zone
            (case kind
              (:bar-action (first (zones-in 'clim3-gadgets::bar-action zone)))
              (:divider (first (zones-in 'clim3-gadgets::divider zone)))
              (t zone)))))

(defun call-with-focusable-gadget (kind selected-p function)
  "Call FUNCTION with the entry of a window with a gadget of KIND in a frame, with the gadget,
and with a button that can take the focus away."
  (let* ((clim3-gadgets:*theme* (make-instance 'clim3-gadgets-default::theme))
         (table (clim3:make-command-table :commands '(probe-none)))
         (clim3-ext:*command-table* table)
         (clim3-ext:*input-context*
           (list (make-instance 'clim3:input-context
                                :type (clim3:ptype 'clim3:command) :tag :accept))))
    (progv '(clim3:*application*)
        (list (make-instance 'probe-application :command-table table))
      (multiple-value-bind (zone gadget) (focusable-gadget kind selected-p)
        (let ((other (focus-gadget :button (constantly nil))))
          (with-window (entry (clim3:vbox*
                               (clim3:brick 150 80 (clim3-gadgets:framed zone :padding 1))
                               (clim3:vsnug (clim3:left other)))
                        200 150)
            (clim3-framebuffer:update-entry entry)
            (funcall function entry gadget other)))))))

(defun zones-that-show-the-focus (root)
  (append (remove-if-not (lambda (mark)
                           (clim3-gadgets::marked-p (clim3-gadgets:gadget mark)))
                         (zones-in 'clim3-gadgets::focus-mark root))
          (remove-if-not (lambda (background)
                           (clim3-gadgets::focused-p (clim3-gadgets:gadget background)))
                         (zones-in 'clim3-gadgets::text-background root))))

(defun left-edge (entry zone count)
  "The first COUNT pixels of ZONE, from the left, halfway down."
  (destructuring-bind (left top width height) (rectangle-in-root zone)
    (declare (ignore width))
    (loop for column from left repeat count
          collect (aref (shown-pixels entry) (+ top (floor height 2)) column))))

(defproperty gadgets.the-focus-can-be-seen
    ((kind (apply #'gen-member *focusable-kinds*)) (selected-p (gen-boolean)))
    (:suite :clim3.properties.gadgets)
  (classify kind)
  (call-with-focusable-gadget
   kind selected-p
   (lambda (entry gadget other)
     (let* ((root (clim3-framebuffer:zone entry))
            (color (reference-pixel (clim3-gadgets:focus-color clim3-gadgets:*theme*)))
            (before (copy-pixels entry))
            (places (mapcar #'rectangle-in-root (zones-in 'clim3:zone root))))
       (flet ((color-count (pixels)
                (count color (make-array (array-total-size pixels) :displaced-to pixels
                                         :element-type '(unsigned-byte 32)))))
         (holds (zerop (color-count before)))
         (holds (clim3:focus gadget))
         (clim3-framebuffer:update-entry entry)
         (holds (plusp (color-count (shown-pixels entry))))
         (let ((marks (zones-that-show-the-focus root)))
           (holds (= 1 (length marks)))
           (destructuring-bind (first second third) (left-edge entry (first marks) 3)
             (holds (= color first second))
             (holds (/= color third))
             (when (eq kind :wrong-field)
               (holds (= third (reference-pixel
                                (clim3-gadgets:error-color clim3-gadgets:*theme*)))))))
         (holds (equal places (mapcar #'rectangle-in-root (zones-in 'clim3:zone root))))
         (clim3:focus other)
         (clim3-framebuffer:update-entry entry)
         (destructuring-bind (left top width height) (rectangle-in-root gadget)
           (holds (loop for row from top repeat height
                        always (loop for column from left repeat width
                                     always (= (aref before row column)
                                               (aref (shown-pixels entry) row column)))))))))))

(defproperty gadgets.the-focus-is-no-selection ((kind (apply #'gen-member *selecting-kinds*)))
    (:suite :clim3.properties.gadgets)
  (let ((pictures '()))
    (dolist (selected-p '(nil t))
      (call-with-focusable-gadget
       kind selected-p
       (lambda (entry gadget other)
         (declare (ignore other))
         (push (copy-pixels entry) pictures)
         (clim3:focus gadget)
         (clim3-framebuffer:update-entry entry)
         (push (copy-pixels entry) pictures))))
    (holds (= 4 (length (remove-duplicates pictures :test #'equalp))))))

(defproperty gadgets.a-new-focus-color-is-shown
    ((kind (apply #'gen-member *focusable-kinds*))
     (change (gen-member :color :thickness :reinitialize :theme))
     (thickness (gen-member 0 1 3 4 1/2 3/2)))
    (:suite :clim3.properties.gadgets)
  (call-with-focusable-gadget
   kind nil
   (lambda (entry gadget other)
     (declare (ignore other))
     (clim3:focus gadget)
     (clim3-framebuffer:update-entry entry)
     (let ((before (copy-pixels entry))
           (theme clim3-gadgets:*theme*))
       (ecase change
         (:color (setf (clim3-gadgets:focus-color theme) clim3:+red+))
         (:thickness (setf (clim3-gadgets:focus-thickness theme) thickness))
         (:reinitialize (reinitialize-instance theme :focus-color clim3:+red+
                                                     :focus-thickness thickness))
         (:theme (setf clim3-gadgets:*theme*
                       (make-instance 'clim3-gadgets-default::theme
                                      :focus-color clim3:+red+))))
       (clim3-framebuffer:update-entry entry)
       (holds (not (equalp before (shown-pixels entry))))
       (holds (null (first-difference (shown-pixels entry) (complete-repaint entry))))))))

(5am:def-test gadgets.every-gadget-with-the-focus-is-known (:suite :clim3.properties.gadgets)
  (let ((known '()) (classes '()))
    (dolist (kind *focusable-kinds*)
      (call-with-focusable-gadget
       kind nil
       (lambda (entry gadget other)
         (declare (ignore gadget other))
         (dolist (zone (zones-in 'clim3-gadgets::focus-mixin (clim3-framebuffer:zone entry)))
           (pushnew (class-name (class-of zone)) known)))))
    (labels ((walk (class)
               (pushnew (class-name class) classes)
               (mapc #'walk (sb-mop:class-direct-subclasses class))))
      (walk (find-class 'clim3-gadgets::focus-mixin)))
    (5am:is (null (set-difference
                   (remove-if-not (lambda (name)
                                    (member (symbol-package name)
                                            (list (find-package '#:clim3-gadgets)
                                                  (find-package '#:clim3-gadgets-default))))
                                  classes)
                   (append '(clim3-gadgets::focus-mixin clim3-gadgets::release-action
                             clim3-gadgets:choice clim3-gadgets::box
                             clim3-gadgets:text-control clim3-gadgets:slider)
                           known))))))
