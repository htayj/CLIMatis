(cl:in-package #:clim3-properties)

;;; What a gadget tells its client, when it is active, how it looks then, and
;;; sliders.

(defparameter *gadget-key-codes*
  (append (loop for (name scancode)
                  in '((:home #x4a) (:page-up #x4b) (:end #x4d) (:page-down #x4e)
                       (:right #x4f) (:left #x50) (:down #x51) (:up #x52))
                collect (cons name (logior (ash 1 30) scancode)))
          '((:space . 32) (:tab . 9))))

(defun gadget-modifiers (names)
  (loop for name in names
        sum (ecase name (:shift 1) (:control 64))))

(defun type-gadget-key (entry name &optional modifiers)
  (clim3-framebuffer:handle-key-press
   entry (cdr (assoc name *gadget-key-codes*)) (gadget-modifiers modifiers)))

(defun click-zone (entry zone &optional modifiers)
  (multiple-value-bind (hpos vpos) (zone-origin zone)
    (clim3-framebuffer:handle-pointer-position
     entry (+ hpos (floor (clim3:width zone) 2))
     (+ vpos (floor (clim3:height zone) 2))))
  (clim3-framebuffer:handle-button-press entry 1 (gadget-modifiers modifiers))
  (clim3-framebuffer:handle-button-release entry 1 (gadget-modifiers modifiers)))

(defun copy-pixels (entry)
  (alexandria:copy-array (clim3-framebuffer:pixel-array entry)))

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

(defproperty gadgets.the-value-replaces-each-question-mark-once
    ((arguments (list (gen-action-tree) :max-length 4))
     (value (gen-member 7 'clim3:? '(clim3:? 1)))
     (context (gen-member nil 'integer))
     (active-p (gen-boolean)))
    (:suite :clim3.properties.gadgets)
  (let* ((clim3-ext:*input-context* context)
         (clim3-ext:*command-table*
           (make-instance 'clim3:list-command-table
                          :command-names (if active-p '(first-command) '())))
         (gadget (make-instance 'clim3-gadgets:value-gadget
                                :on-change (cons 'first-command arguments)))
         (supplied (catch :accept
                     (clim3-gadgets:value-changed gadget value)
                     :nothing)))
    (holds (eq (not (null (clim3-gadgets:active-p gadget)))
               (and active-p (null context))))
    (holds (equal supplied
                  (if (and active-p (null context))
                      (cons 'first-command (reference-filled arguments value))
                      :nothing)))))

;;; Buttons, as the reasons for being inactive come and go. The pointer rests.

(defun button-operation-p (operation)
  (and (consp operation)
       (member (first operation) '(:enable :context :commands :click))
       t))

(define-generator gen-button-operation () #'button-operation-p
  (frequency (2 (tuple :enable (gen-boolean)))
             (1 (tuple :context (gen-member nil 'integer)))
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
         (commands :none))
    (with-window (entry button 60 40)
      (clim3-framebuffer:handle-pointer-position entry 20 20)
      (dolist (operation operations)
        (flet ((active-p ()
                 (and enabled-p
                      (or (not command-p)
                          (and (consp commands) (null clim3-ext:*input-context*))))))
          (destructuring-bind (kind &optional argument) operation
            (ecase kind
              (:enable (setf enabled-p argument
                             (clim3-gadgets:enabled-p button) argument))
              (:context (setf clim3-ext:*input-context* argument))
              (:commands
               (setf commands argument
                     clim3-ext:*command-table*
                     (if (eq argument :none)
                         nil
                         (make-instance 'clim3:list-command-table
                                        :command-names argument))))
              (:click
               (let* ((before calls)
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
                                    (and enabled-p (eq commands :none)
                                         (null clim3-ext:*input-context*)))))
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
               '(:press-bar :press :move :release :key :set :enable :resize :lose))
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
             (1 (tuple :lose))))

(defproperty gadgets.a-slider-tells-its-client
    ((step (gen-member nil 1 5/2))
     (orientation (gen-member :horizontal :vertical))
     (exits-p (gen-boolean))
     (operations (list (gen-slider-operation))))
    (:suite :clim3.properties.gadgets :cost :stateful)
  (let* ((told '())
         (slider nil)
         ;; The value that the client has set or has been told last.
         (known 0)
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
                  (:key
                   (clim3:focus slider)
                   (type-gadget-key entry argument))
                  (:set (setf (clim3-gadgets:value slider) argument
                              known argument))
                  (:enable (setf (clim3-gadgets:enabled-p slider) argument))
                  (:resize (setf size argument)
                   (set-test-entry-size entry argument argument)))))
            (let ((after (clim3-gadgets:value slider))
                  (changes (remove :drag told :key #'first)))
              (holds (<= (length told) 1))
              (when (member kind '(:set :enable :resize))
                (holds (null told)))
              (unless active-p
                (holds (null told)))
              (loop for (nil value) in told
                    do (classify (first (first told)))
                       (holds (allowed-value-p value 0 10 step)))
              (when (member kind '(:press :move))
                (holds (eq (null told) (= before after)))
                (holds (null changes)))
              (when changes
                (holds (not (and was-held-p held-p)))
                (setf known (second (first changes))))
              (when (and was-down-p (member kind '(:release :lose)))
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
