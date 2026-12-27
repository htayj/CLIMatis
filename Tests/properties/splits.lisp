(cl:in-package #:clim3-properties)

;;; Zones next to each other with dividers that the user can move.

(defun split-pane (orientation minimum &optional (size (+ minimum 20)))
  (ecase orientation
    (:horizontal (clim3:hframe minimum size nil (clim3:brick 5 5)))
    (:vertical (clim3:vframe minimum size nil (clim3:brick 5 5)))))

(defun make-test-split (orientation minima &rest arguments)
  (apply (ecase orientation
           (:horizontal #'clim3-gadgets:hsplit)
           (:vertical #'clim3-gadgets:vsplit))
         (loop for minimum in minima collect (split-pane orientation minimum))
         arguments))

(defun size-in-split (zone orientation)
  (ecase orientation
    (:horizontal (clim3:width zone))
    (:vertical (clim3:height zone))))

(defun shown-pane-sizes (split orientation)
  (loop for pane in (clim3-gadgets:panes split)
        collect (size-in-split pane orientation)))

(defun split-dividers (split)
  (remove-if-not (lambda (zone) (typep zone 'clim3-gadgets::divider))
                 (clim3:children split)))

(define-generator gen-orientation () #'keywordp
  (gen-member :horizontal :vertical))

;;; What the sizes have to be, without saying how one finds them.

(defun sizes-fit-p (sizes proportions minima size)
  "True if there is a number such that each pane has its proportion times that number, or
its minimum if that is more. Each size can be rounded."
  (and (= (reduce #'+ sizes) size)
       (if (<= size (reduce #'+ minima))
           (every (lambda (size minimum) (<= size (max 1 minimum))) sizes minima)
           (and (every #'>= sizes minima)
                (loop for size in sizes
                      for proportion in proportions
                      for minimum in minima
                      if (> size minimum)
                        do (when (zerop proportion) (return nil))
                        and maximize (/ (1- size) proportion) into least
                      unless (zerop proportion)
                        minimize (/ (1+ size) proportion) into most
                      finally (return (or (null least) (<= least most))))))))

(defproperty splits.sizes-follow-the-proportions
    ((orientation (gen-orientation))
     (minima (list (gen-integer-in 0 60) :min-length 1 :max-length 5))
     (weights (tuple (gen-integer-in 0 7) (gen-integer-in 0 7) (gen-integer-in 0 7)
                     (gen-integer-in 0 7) (gen-integer-in 0 7)))
     (size (gen-integer-in 0 400)))
    (:suite :clim3.properties.splits)
  (let ((proportions (subseq weights 0 (length minima))))
    (when (every #'zerop proportions)
      (discard))
    (let* ((split (make-test-split orientation minima :value proportions))
           (dividers (split-dividers split)))
      (with-window (entry split size size)
        (let ((sizes (shown-pane-sizes split orientation))
              (used (loop for divider in dividers
                          sum (size-in-split divider orientation)))
              (room (- size (* 7 (length dividers)))))
          (holds (= (length dividers) (1- (length minima))))
          (classify (cond ((< room 0) :not-even-the-dividers)
                          ((< room (reduce #'+ minima)) :too-small)
                          (t :fits)))
          (holds (= (+ used (reduce #'+ sizes)) size))
          (when (>= room 0)
            (holds (= used (* 7 (length dividers))))
            (holds (sizes-fit-p sizes proportions minima room))))))))

(defproperty splits.the-window-can-be-made-smaller-and-larger-again
    ((orientation (gen-orientation))
     (minima (list (gen-integer-in 0 60) :min-length 2 :max-length 4))
     (sizes (list (gen-integer-in 0 400) :min-length 1 :max-length 4)))
    (:suite :clim3.properties.splits)
  (let ((split (make-test-split orientation minima)))
    (with-window (entry split 300 300)
      (let ((before (shown-pane-sizes split orientation)))
        (dolist (size (append sizes '(300)))
          (set-test-entry-size entry size size)
          (clim3-framebuffer:update-entry entry))
        (holds (equal (shown-pane-sizes split orientation) before))))))

;;; Using a split in every way, against what the client was told.

(defun split-operation-p (operation)
  (and (consp operation)
       (member (first operation)
               '(:press :move :release :double :key :set :enable :resize :lose
                 :escape :update))
       t))

(define-generator gen-split-operation () #'split-operation-p
  (frequency (4 (tuple :press (gen-integer-in 0 1) (gen-integer-in 0 6)))
             (6 (tuple :move (gen-integer-in -30 330)))
             (3 (tuple :release))
             (2 (tuple :double (gen-integer-in 0 1)))
             (3 (tuple :key (gen-member :left :right :up :down :home :end
                                        :page-up :page-down :return)
                       (gen-integer-in 0 1)))
             (1 (tuple :set (gen-member '(1 1 1) '(1 2 3) '(0 1 0) '(1/2 0.25 4))))
             (1 (tuple :enable (gen-boolean)))
             (1 (tuple :resize (gen-integer-in 0 400)))
             (1 (tuple :lose))
             (1 (tuple :escape))
             (1 (tuple :update))))

(defun type-split-key (entry name)
  (if (eq name :return)
      (clim3-framebuffer:handle-key-press entry 13 0)
      (type-gadget-key entry name)))

(defproperty splits.a-split-tells-its-client
    ((orientation (gen-orientation))
     (minima (tuple (gen-integer-in 0 60) (gen-integer-in 0 60) (gen-integer-in 0 60)))
     (operations (list (gen-split-operation))))
    (:suite :clim3.properties.splits :cost :stateful)
  (let ((told '())
        (split nil)
        (holder (clim3:wrap))
        (default '(1 2 1))
        ;; What the client has set or has been told, without and with what it was
        ;; told during a drag.
        (known '(1 2 1))
        (heard '(1 2 1))
        ;; What giving up the drag restores.
        (start nil)
        (enabled-p t)
        (size 300)
        ;; The number of the divider that is held, and where.
        (held nil)
        (down-p nil))
    (labels ((tell (kind)
               (lambda (gadget value)
                 (holds (eq gadget split))
                 (holds (eql value (clim3-gadgets:value split)))
                 (push (list kind value) told)))
             (describe-split ()
               (make-test-split orientation minima
                                :default default :enabled-p enabled-p
                                :on-change (tell :change) :on-drag (tell :drag)))
             (divider (index)
               (elt (split-dividers split) index))
             (divider-origin (index)
               (if (eq orientation :horizontal)
                   (clim3:hpos (divider index))
                   (clim3:vpos (divider index)))))
      (setf split (describe-split)
            (clim3:child holder) split)
      (with-window (entry holder size size)
        (flet ((move (along)
                 (if (eq orientation :horizontal)
                     (clim3-framebuffer:handle-pointer-position entry along 5)
                     (clim3-framebuffer:handle-pointer-position entry 5 along)))
               (give-up ()
                 (setf held nil)))
          (dolist (operation operations)
            (setf told '())
            (let ((before (clim3-gadgets:value split))
                  (sizes-before (shown-pane-sizes split orientation))
                  (was-held held))
              (destructuring-bind (kind &optional argument offset) operation
                (ecase kind
                  (:press
                   (unless (or down-p (< size 60))
                     (move (+ offset (divider-origin argument)))
                     (setf down-p t)
                     (when enabled-p
                       (setf held (cons argument offset)
                             start before))
                     (clim3-framebuffer:handle-button-press entry 1 0)
                     (holds (null told))))
                  (:double
                   (unless (or down-p (< size 60))
                     (move (+ 3 (divider-origin argument)))
                     (clim3-framebuffer:handle-button-press entry 1 0 :click-count 2)
                     (clim3-framebuffer:handle-button-release entry 1 0 :click-count 2)
                     (when enabled-p
                       (holds (equal (clim3-gadgets:value split) default)))))
                  (:move (move argument))
                  (:release
                   (when down-p
                     (setf down-p nil held nil)
                     (clim3-framebuffer:handle-button-release entry 1 0)))
                  (:lose
                   (setf down-p nil)
                   (give-up)
                   (clim3-framebuffer:handle-focus-out entry))
                  (:escape
                   (when down-p
                     (setf down-p nil)
                     (give-up)
                     (type-gadget-key entry :escape)
                     (clim3-framebuffer:handle-button-release entry 1 0)))
                  (:key
                   (clim3:focus (divider offset))
                   (type-split-key entry argument))
                  (:set (setf (clim3-gadgets:value split) argument
                              start argument
                              known argument
                              heard argument))
                  (:enable (setf enabled-p argument
                                 (clim3-gadgets:enabled-p split) argument))
                  (:resize (setf size argument)
                   (set-test-entry-size entry argument argument))
                  (:update
                   (clim3:update holder (describe-split))
                   (holds (eq (clim3:child holder) split))))
                (let ((after (clim3-gadgets:value split))
                      (changes (remove :drag told :key #'first)))
                  (holds (<= (length told) 1))
                  (when (member kind '(:set :enable :resize :update))
                    (holds (null told)))
                  (when (member kind '(:enable :resize :update))
                    (holds (equal before after)))
                  (unless (or enabled-p was-held (eq kind :set))
                    (holds (null told))
                    (holds (equal before after)))
                  (when told
                    (setf heard (second (first told))))
                  (when (eq kind :move)
                    (holds (null changes))
                    (holds (eq (null told) (equal before after))))
                  (when (and was-held (null held)
                             (or (not enabled-p) (not (eq kind :release))))
                    (classify :given-up)
                    (holds (null changes))
                    (holds (equal after start))
                    (holds (equal after heard))
                    (setf known after))
                  (when changes
                    (classify kind)
                    (setf known (second (first changes))))
                  (unless down-p
                    (holds (equal after known)))
                  (clim3-framebuffer:update-entry entry)
                  (let ((sizes (shown-pane-sizes split orientation))
                        (room (- size 14)))
                    (when (>= room 0)
                      (holds (sizes-fit-p sizes after minima room)))
                    ;; The divider follows the pointer, and only the panes beside
                    ;; it change.
                    (when (and (eq kind :move) held enabled-p
                               (> room (reduce #'+ minima)))
                      (destructuring-bind (index . offset) held
                        (let* ((other (if (zerop index) 2 0))
                               (origin (if (zerop index) 0 (+ (first sizes) 7)))
                               (both (+ (elt sizes index) (elt sizes (1+ index))))
                               (wanted (max (+ origin (elt minima index))
                                            (min (- argument offset)
                                                 (- (+ origin both)
                                                    (elt minima (1+ index)))))))
                          (classify :dragged)
                          (unless (equal after start)
                            (holds (= (elt sizes other) (elt sizes-before other))))
                          (holds (= (divider-origin index) wanted)))))))))))))))

(defproperty splits.keys-move-the-divider
    ((orientation (gen-orientation))
     (keys (list (gen-member :less :more :page-up :page-down :home :end :return))))
    (:suite :clim3.properties.splits)
  (let* ((split (make-test-split orientation '(20 30)))
         (divider (first (split-dividers split)))
         (position 146))
    (with-window (entry split 300 300)
      (clim3:focus divider)
      (dolist (key keys)
        (type-split-key entry
                        (case key
                          (:less (if (eq orientation :horizontal) :left :up))
                          (:more (if (eq orientation :horizontal) :right :down))
                          (t key)))
        (clim3-framebuffer:update-entry entry)
        (setf position
              (max 20 (min (- 300 7 30)
                           (ecase key
                             (:less (- position 8))
                             (:more (+ position 8))
                             (:page-up (- position 80))
                             (:page-down (+ position 80))
                             (:home 0)
                             (:end 300)
                             (:return 146)))))
        (holds (<= (abs (- position (if (eq orientation :horizontal)
                                        (clim3:hpos divider)
                                        (clim3:vpos divider))))
                   ;; The two panes can not get the same.
                   1))
        (setf position (if (eq orientation :horizontal)
                           (clim3:hpos divider)
                           (clim3:vpos divider)))))))

;;; An update, with panes that come and go, and with values that the client
;;; gives or keeps to itself.

(defproperty splits.an-update-keeps-what-the-user-has-set
    ((orientation (gen-orientation))
     (steps (list (frequency
                   (2 (tuple :user (gen-integer-in 0 300)))
                   (1 (tuple :set-back))
                   (1 (tuple :give-up (gen-integer-in 0 300)))
                   (2 (tuple :same))
                   (1 (tuple :give-back))
                   (2 (tuple :value (gen-member nil '(1 3) '(3 1) '(2 2))))
                   (1 (tuple :default (gen-member nil '(1 4) '(4 1))))
                   (1 (tuple :third-pane))))))
    (:suite :clim3.properties.splits)
  (let ((holder (clim3:wrap))
        (value nil)
        (default nil)
        ;; What has been set since the client has given something else, or NIL.
        (set nil))
    (flet ((show ()
             (clim3:update holder (make-test-split orientation '(10 10)
                                                   :value value :default default)))
           (shown ()
             (clim3-gadgets:value (clim3:child holder))))
      (show)
      (with-window (entry holder 300 300)
        (let ((split (clim3:child holder)))
          (loop for (kind argument) in steps
                do (ecase kind
                     (:user
                      (let ((divider (first (split-dividers split)))
                            (before (shown)))
                        (clim3-gadgets::commit-value
                         split (clim3-gadgets::value-for-start split divider argument))
                        (unless (equal before (shown))
                          (setf set (shown)))
                        (when (equal (shown) (or value default '(1 1)))
                          (setf set nil))))
                     (:set-back
                      (clim3-gadgets::set-back split)
                      (setf set (if (equal (shown) (or value default '(1 1)))
                                    nil
                                    (shown))))
                     (:give-up
                      (let ((before (shown)))
                        (setf (clim3-gadgets::value-before split) before)
                        (clim3-gadgets::drag-divider
                         split (first (split-dividers split)) argument)
                        (clim3-gadgets::stop-dragging-divider split nil)
                        (holds (equal before (shown)))))
                     (:same (show))
                     (:give-back
                      (setf value (shown))
                      (unless (null set) (setf set value))
                      (show))
                     (:value
                      (unless (equal argument value)
                        (setf set nil))
                      (setf value argument)
                      (show))
                     (:default (setf default argument) (show))
                     (:third-pane
                      (clim3:update holder (make-test-split orientation '(10 10 10)))
                      (holds (= 3 (length (shown))))
                      (holds (= 2 (length (split-dividers split))))
                      (setf set nil)
                      (show)))
                   (clim3-framebuffer:update-entry entry)
                   (holds (eq (clim3:child holder) split))
                   (holds (equal (shown) (or set value default '(1 1))))
                   (holds (sizes-fit-p (shown-pane-sizes split orientation)
                                       (shown) '(10 10) 293))))))))

(defproperty splits.the-panes-are-updated-during-a-drag
    ((orientation (gen-orientation))
     (third-p (gen-boolean)))
    (:suite :clim3.properties.splits)
  (let ((holder (clim3:wrap))
        (split nil))
    (flet ((show (number count)
             (clim3:update holder
                           (funcall (if (eq orientation :horizontal)
                                        #'clim3-gadgets:hsplit
                                        #'clim3-gadgets:vsplit)
                                    (loop repeat count
                                          collect (clim3:wrap
                                                   (clim3:brick number number)))))))
      (show 5 2)
      (setf split (clim3:child holder))
      (with-window (entry holder 300 300)
        (let ((divider (first (split-dividers split))))
          (flet ((move (along)
                   (if (eq orientation :horizontal)
                       (clim3-framebuffer:handle-pointer-position entry along 5)
                       (clim3-framebuffer:handle-pointer-position entry 5 along))
                   (clim3-framebuffer:update-entry entry)))
            (move (+ 2 (first (shown-pane-sizes split orientation))))
            (clim3-framebuffer:handle-button-press entry 1 0)
            (move 52)
            (holds (equal (shown-pane-sizes split orientation) '(50 243)))
            (show 6 (if third-p 3 2))
            (holds (every (lambda (pane) (= 6 (clim3-sprawl:size
                                               (clim3:hsprawl (clim3:child pane)))))
                          (clim3-gadgets:panes split)))
            (holds (eq divider (first (split-dividers split))))
            (move 102)
            (unless third-p
              (holds (equal (shown-pane-sizes split orientation) '(100 193))))
            (clim3-framebuffer:handle-focus-out entry)
            (clim3-framebuffer:update-entry entry)
            (unless third-p
              (holds (equal (clim3-gadgets:value split) '(1 1))))
            (holds (= (length (clim3-gadgets:value split))
                      (length (clim3-gadgets:panes split))))))))))

;;; The height of a pane can depend on its width.

(defproperty splits.the-height-follows-the-divider
    ((positions (list (gen-integer-in 0 300) :min-length 1 :max-length 5))
     (counts (tuple (gen-integer-in 0 20) (gen-integer-in 0 20))))
    (:suite :clim3.properties.splits)
  (flet ((pane (count)
           (clim3:flow (loop repeat count collect (clim3:brick 20 10)))))
    (let* ((split (clim3-gadgets:hsplit (mapcar #'pane counts)))
           (divider (first (split-dividers split))))
      (with-window (entry (clim3:vscroll split) 300 50)
        (dolist (position positions)
          (setf (clim3-gadgets:value split)
                (clim3-gadgets::value-for-start split divider position))
          (clim3-framebuffer:update-entry entry)
          (let ((fresh (clim3-gadgets:hsplit (mapcar #'pane counts)
                                             :value (clim3-gadgets:value split))))
            (holds (= (clim3-sprawl:size (clim3-ext:vsprawl-for-width split 300))
                      (clim3-sprawl:size (clim3-ext:vsprawl-for-width fresh 300))))
            (holds (= (clim3:height split)
                      (clim3-sprawl:size
                       (clim3-ext:vsprawl-for-width fresh 300))))))))))

(defproperty splits.the-height-is-that-of-the-panes
    ((orientation (gen-orientation))
     (counts (list (gen-integer-in 0 20) :min-length 1 :max-length 4))
     (width (gen-integer-in 60 300)))
    (:suite :clim3.properties.splits)
  (flet ((pane (count)
           (clim3:flow (loop repeat count collect (clim3:brick 20 10))))
         (height-for-width (zone width)
           (clim3-ext:ensure-hsprawl-valid zone)
           (clim3-sprawl:size (clim3-ext:vsprawl-for-width zone width))))
    (let ((split (funcall (ecase orientation
                            (:horizontal #'clim3-gadgets:hsplit)
                            (:vertical #'clim3-gadgets:vsplit))
                          (mapcar #'pane counts))))
      (with-window (entry (clim3:vscroll split) width 50)
        (let ((heights (loop for pane in (clim3-gadgets:panes split)
                             for count in counts
                             collect (height-for-width (pane count) (clim3:width pane)))))
          (holds (= (height-for-width split (clim3:width split))
                    (ecase orientation
                      (:horizontal (reduce #'max heights))
                      (:vertical (+ (reduce #'+ heights)
                                    (* 7 (1- (length counts)))))))))))))

(defproperty splits.a-split-in-a-split-stops-in-time
    ((minima (tuple (gen-integer-in 0 60) (gen-integer-in 0 60) (gen-integer-in 0 60)))
     (position (gen-integer-in 0 400)))
    (:suite :clim3.properties.splits)
  (destructuring-bind (first second third) minima
    (let* ((inner (make-test-split :horizontal (list first second)))
           (outer (clim3-gadgets:hsplit
                   (list inner (split-pane :horizontal third)))))
      (with-window (entry outer 400 100)
        (setf (clim3-gadgets:value outer)
              (clim3-gadgets::value-for-start
               outer (first (split-dividers outer)) position))
        (clim3-framebuffer:update-entry entry)
        (holds (= (clim3:width inner)
                  (max (+ first second 7) (min position (- 400 7 third)))))
        (holds (every #'>= (shown-pane-sizes inner :horizontal)
                      (list first second)))))))

(defproperty splits.wrong-proportions-are-an-error
    ((proportions (gen-member '(1) '(1 2 3) '(0 0) '(-1 2) '(1 nil) 7 '(1 #c(1 1)) "ab"))
     (how (gen-member :value :default :set)))
    (:suite :clim3.properties.splits)
  (flet ((error-p (function)
           (handler-case (progn (funcall function) nil)
             (error () t))))
    (holds (error-p
            (lambda ()
              (if (eq how :set)
                  (setf (clim3-gadgets:value (make-test-split :horizontal '(1 1)))
                        proportions)
                  (make-test-split :horizontal '(1 1) how proportions)))))))

(defproperty splits.the-pointer-shows-what-can-be-moved
    ((orientation (gen-orientation)) (enabled-p (gen-boolean)))
    (:suite :clim3.properties.splits)
  (let ((divider (first (split-dividers
                         (make-test-split orientation '(1 1) :enabled-p enabled-p)))))
    (holds (eq (clim3:cursor divider)
               (cond ((not enabled-p) nil)
                     ((eq orientation :horizontal) :ew-resize)
                     (t :ns-resize))))))
