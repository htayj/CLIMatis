(cl:in-package #:clim3-properties)

;;; Menus against a model. A menu is a list of items, each of them :divider,
;;; (:leaf enabled-p letter) or (:menu enabled-p letter items). The value of an item
;;; is its path, which is a list of indices, outermost first.

(defun menu-descriptor-p (items)
  (every (lambda (item)
           (or (eq item :divider)
               (and (consp item)
                    (ecase (first item)
                      (:leaf t)
                      (:menu (menu-descriptor-p (fourth item)))))))
         items))

(define-generator gen-menu (&optional (depth 3)) #'menu-descriptor-p
  (flet ((leaf () (generator (tuple :leaf (gen-member t t t nil)
                                    (gen-member "a" "ab" "b" "ba")))))
    (if (= depth 1)
        (generator (list (leaf) :max-length 5))
        (flet ((menu () (generator (tuple :menu (gen-member t t t nil)
                                          (gen-member "a" "ab" "b" "ba")
                                          (chain () (gen-menu (1- depth)))))))
          (generator (list (frequency (4 (leaf)) (3 (menu)) (1 (gen-member :divider)))
                           :max-length 5))))))

(defun build-menu (items &optional path)
  (loop with index = -1
        for item in items
        collect (if (eq item :divider)
                    item
                    (destructuring-bind (kind enabled-p label &optional items) item
                      (let ((path (append path (list (incf index)))))
                        (list* label :value path :enabled-p enabled-p
                               (if (eq kind :menu)
                                   (list :items (build-menu items path))
                                   '())))))))

;;; The model is a list of the open panels, innermost first. A panel is a list of its
;;; entries, the index of the current one or NIL, and the index of the entry of the
;;; next outer panel that has opened it.

(defstruct (model-panel (:constructor make-model-panel (entries &optional opener)))
  entries current opener)

(defun model-entries (items)
  (remove :divider items))

(defun model-entry (panel index)
  (and index (nth index (model-panel-entries panel))))

(defun model-usable-p (entry)
  (and entry (second entry)))

(defun model-panel-for (panel index)
  (make-model-panel (model-entries (fourth (model-entry panel index))) index))

(defun usable-indices (panel)
  (loop for entry in (model-panel-entries panel)
        for index from 0
        when (model-usable-p entry) collect index))

(defun model-step (panel step)
  (let ((usable (usable-indices panel))
        (current (model-panel-current panel)))
    (when usable
      (setf (model-panel-current panel)
            (cond ((member current usable)
                   (let ((candidates (if (plusp step) usable (reverse usable))))
                     (or (second (member current candidates)) (first candidates))))
                  ((plusp step) (first usable))
                  (t (first (last usable))))))))

(defvar *typed-prefix*)

(defun model-type (panel character)
  (let ((count (length (model-panel-entries panel)))
        (start (or (model-panel-current panel) nil)))
    (flet ((find-from (prefix first)
             (loop for offset from 0 below count
                   for index = (mod (+ first offset) count)
                   for entry = (model-entry panel index)
                   when (and (model-usable-p entry)
                             (<= (length prefix) (length (third entry)))
                             (string-equal prefix (third entry)
                                           :end2 (length prefix)))
                     return index)))
      (let* ((long (concatenate 'string *typed-prefix* (string character)))
             (long-index (and (> (length long) 1) (plusp count)
                              (find-from long (or start 0))))
             (short-index (and (plusp count)
                               (find-from (string character)
                                          (if start (1+ start) 0)))))
        (cond (long-index
               (setf *typed-prefix* long
                     (model-panel-current panel) long-index))
              (short-index
               (setf *typed-prefix* (string character)
                     (model-panel-current panel) short-index))
              (t
               (setf *typed-prefix* "")))))))

(defun model-path (panels)
  (append (mapcar #'model-panel-opener (rest (reverse panels)))
          (list (model-panel-current (first panels)))))

(defun model-enter-submenu (panels)
  "The panels after opening the submenu of the current entry, or NIL."
  (let* ((panel (first panels))
         (entry (model-entry panel (model-panel-current panel))))
    (when (and (model-usable-p entry) (eq (first entry) :menu))
      (cons (model-panel-for panel (model-panel-current panel)) panels))))

(defun menu-model-key (panels key)
  "The new panels, or the list of :chosen and a path, or :dismissed."
  (let ((panel (first panels)))
    (unless (member key '(:a :b))
      (when (and (eq key :space) (string/= *typed-prefix* ""))
        (setf *typed-prefix* "")
        (return-from menu-model-key panels))
      (unless (eq key :escape)
        (setf *typed-prefix* "")))
    (flet ((open-first ()
             (let ((new (model-enter-submenu panels)))
               (when new
                 (model-step (first new) 1))
               new)))
      (ecase key
        (:a (model-type panel #\a) panels)
        (:b (model-type panel #\b) panels)
        (:down (model-step panel 1) panels)
        (:up (model-step panel -1) panels)
        (:home (setf (model-panel-current panel) nil) (model-step panel 1) panels)
        (:end (setf (model-panel-current panel) nil) (model-step panel -1) panels)
        (:right (or (open-first) panels))
        (:left (if (rest panels) (rest panels) panels))
        (:escape (if (rest panels) (rest panels) :dismissed))
        ((:space :return)
         (or (open-first)
             (if (model-usable-p (model-entry panel (model-panel-current panel)))
                 (list :chosen (model-path panels))
                 panels)))))))

(defun model-point (panels depth index)
  "Point at the entry INDEX of the panel DEPTH, which is 0 for the outermost one."
  (setf *typed-prefix* "")
  (let* ((outer (last panels (1+ depth)))
         (panel (first outer))
         (submenu (first (last panels (+ 2 depth))))
         (open-p (and (> (length panels) (1+ depth))
                      (eql (model-panel-opener submenu) index))))
    (setf (model-panel-current panel) index)
    (cond (open-p
           (setf (model-panel-current submenu) nil)
           (cons submenu outer))
          (t
           (or (model-enter-submenu outer) outer)))))

(define-generator gen-menu-operation () #'consp
  (frequency (6 (tuple :key (gen-member :down :up :right :left :home :end :space
                                        :return :escape :a :b)))
             (5 (tuple :point (gen-natural) (gen-natural)))
             (2 (tuple :click (gen-natural) (gen-natural)))
             (1 (tuple :click-outside))))

(defun type-menu-key (entry key)
  (case key
    (:a (clim3-framebuffer:handle-key-press entry 97 0))
    (:b (clim3-framebuffer:handle-key-press entry 98 0))
    (:return (clim3-framebuffer:handle-key-press entry 13 0))
    (t (type-gadget-key entry key))))

(defun menu-entry-zones (panel)
  (zones-in 'clim3-gadgets::menu-entry panel))

(5am:test (menus.boxed-choice-keeps-row-target :suite :clim3.properties.menus)
  (clim3-gadgets:with-theme ((clim3-gadgets:make-theme :genera))
    (let ((root (clim3:window (make-instance 'watched-zone)))
          (*closed-windows* '()))
      (with-window (entry root 360 180)
        (flet ((run ()
                 (let* ((panel (first (open-panels entry)))
                        (row (first (menu-entry-zones panel)))
                        (text (first (zones-in 'clim3-text:text row)))
                        (box (first (zones-in 'clim3-gadgets::backdrop row)))
                        (place (area-of row)))
                   (type-menu-key entry :down)
                   (clim3-framebuffer:update-entry entry)
                   (5am:is (eq row (clim3-gadgets::current panel)))
                   (5am:is (equal place (area-of row)))
                   (5am:is (= 16 (clim3:height row)))
                   (destructuring-bind (x y w h) (area-of box)
                     (5am:is (equal (list (1+ x) (1+ y) (- w 2) (- h 2))
                                    (area-of text)))
                     (5am:is (< w (clim3:width row)))
                     (5am:is (<= 0 (- (clim3:width row) w (* 2 (- x (first place)))) 1))
                     (5am:is (loop for col from x repeat w
                                   always (zerop (aref (shown-pixels entry) y col))))
                     (5am:is (= #xffffff (aref (shown-pixels entry) y (first place)))))
                   ;; The blank margin still belongs to this choice.
                   (type-menu-key entry :down)
                   (clim3-framebuffer:handle-pointer-position
                    entry (1+ (first place)) (+ 4 (second place)))
                   (clim3-framebuffer:handle-button-press entry 1 0)
                   (clim3-framebuffer:handle-button-release entry 1 0))))
          (let ((*twin-with-menu* #'run))
            (5am:is (eq :refresh
                         (catch 'away
                           (clim3:menu-choose '(("Refresh" . :refresh) "Document Examiner")
                                              :label "The System Menu" :window root))))))))))

(5am:test (menus.switch-treatment-with-zone-label :suite :clim3.properties.menus)
  (clim3-gadgets:with-theme ((clim3-gadgets:make-theme :default))
    (let* ((label (clim3:paragraph "Open"))
           (item (clim3-gadgets::make-menu-item label :keystrokes "Ctrl+O"))
           (panel (clim3-gadgets::make-panel (list item) :title "File"))
           (row (first (menu-entry-zones panel)))
           (root (clim3-gadgets::popup-frame panel)))
      (setf (clim3-gadgets::current panel) row)
      (with-window (entry root 260 90)
        (let ((original (copy-pixels entry)))
          (dolist (profile '(:genera :medley :genera :cadr :default))
            (setf clim3-gadgets:*theme* (clim3-gadgets:make-theme profile))
            (clim3-application::refresh-tree root)
            (clim3-framebuffer:update-entry entry)
            (5am:is (eq row (clim3-gadgets::current panel)))
            (5am:is (eq root (clim3-ext:root-zone label)))
            (let ((box (first (zones-in 'clim3-gadgets::backdrop row)))
                  (divider (first (zones-in 'clim3-gadgets::menu-title-divider panel))))
              (5am:is (eq (eq profile :genera) (zerop (clim3:height divider))))
              (if (eq profile :genera)
                  (5am:is (= (+ 2 (clim3:width label)) (clim3:width box)))
                  (5am:is (equal (area-of row) (area-of box)))))
            (5am:is (null (first-difference (shown-pixels entry) (complete-repaint entry)))))
          (5am:is (equalp original (shown-pixels entry))))))))

(defun check-panels (entry panels)
  (let ((shown (open-panels entry)))
    (holds (= (length shown) (length panels)))
    (loop for panel in shown
          for model in panels
          for zones = (menu-entry-zones panel)
          do (holds (= (length zones) (length (model-panel-entries model))))
             (holds (eql (position (clim3-gadgets::current panel) zones)
                         (model-panel-current model))))))

(defun move-to-zone (entry zone)
  (clim3-framebuffer:update-entry entry)
  (destructuring-bind (hpos vpos width height) (area-of zone)
    (clim3-framebuffer:handle-pointer-position
     entry (+ hpos (floor width 2)) (+ vpos (floor height 2)))))

;;; The entries do not touch each other here, so a movement does not come closer
;;; to a submenu.
(defproperty menus.agree-with-model
    ((items (gen-menu)) (operations (list (gen-menu-operation))))
    (:suite :clim3.properties.menus :cost :stateful)
  (let* ((root (clim3:window (make-instance 'watched-zone)))
         (*closed-windows* '())
         (*typed-prefix* "")
         (panels (list (make-model-panel (model-entries items)))))
    (with-window (entry root 900 700)
      (let ((step nil))
        (labels ((expect (new)
                   (setf panels new))
                 (perform (operation)
                   (destructuring-bind (kind &optional a b) operation
                     (classify (list kind (length panels)))
                     (ecase kind
                       (:key
                        (expect (menu-model-key panels a))
                        (type-menu-key entry a))
                       ((:point :click)
                        (let* ((depth (mod a (length panels)))
                               (panel (first (last panels (1+ depth))))
                               (count (length (model-panel-entries panel))))
                          (unless (zerop count)
                            (let* ((index (mod b count))
                                   (zone (nth index (menu-entry-zones
                                                     (first (last (open-panels entry)
                                                                  (1+ depth))))))
                                   (item (model-entry panel index)))
                              (expect (model-point panels depth index))
                              ;; The first movement can come from anywhere.
                              (move-to-zone entry zone)
                              (move-to-zone entry zone)
                              (clim3-gadgets::point-at
                               (first (clim3-ext:layers root))
                               (first (last (open-panels entry) (1+ depth)))
                               zone)
                              (when (eq kind :click)
                                (clim3-framebuffer:handle-button-press entry 1 0)
                                (check-panels entry panels)
                                (when (and (model-usable-p item)
                                           (eq (first item) :leaf))
                                  (expect (list :chosen (model-path panels))))
                                (clim3-framebuffer:handle-button-release entry 1 0))))))
                       (:click-outside
                        (clim3-framebuffer:handle-pointer-position entry 890 690)
                        (expect :dismissed)
                        (clim3-framebuffer:handle-button-press entry 1 0)))))
                 (run ()
                   (loop until (null operations)
                         do (perform (setf step (pop operations)))
                            (holds (listp panels) "~S leaves the menu open." step)
                            (holds (not (eq (first panels) :chosen))
                                   "~S leaves the menu open." step)
                            (check-panels entry panels))))
          (let* ((*twin-with-menu* #'run)
                 (result (catch 'away
                           (multiple-value-list
                            (clim3:menu-choose (build-menu items)
                                               :window root :hpos 1 :vpos 1)))))
            (cond ((eq panels :dismissed)
                   (holds (equal result '(nil nil))))
                  ((eq (first panels) :chosen)
                   (holds (equal result (list (second panels) t))))
                  (t
                   (holds (null operations))))
            (holds (null (clim3-ext:layers root)))))))))

;;; Every entry can be reached and chosen, however small the window is.

(defun click-visible-place (entry zone)
  (destructuring-bind (hpos vpos) (visible-place entry zone)
    (clim3-framebuffer:handle-pointer-position entry hpos vpos)
    (clim3-framebuffer:handle-button-press entry 1 0)
    (clim3-framebuffer:handle-button-release entry 1 0)))

(defproperty menus.every-entry-can-be-reached
    ((count (gen-integer-in 1 40)) (target (gen-natural))
     (window (tuple (gen-integer-in 20 300) (gen-integer-in 10 300)))
     (means (gen-member :keys :wheel :strip)))
    (:suite :clim3.properties.menus)
  (let ((target (mod target count))
        (root (clim3:window (make-instance 'watched-zone)))
        (now 0)
        (*closed-windows* '()))
    (with-window (entry root (first window) (second window))
      (setf (clim3-port:mailbox-clock
             (clim3-ext:event-queue (clim3-framebuffer:port entry)))
            (lambda () now))
      (flet ((run ()
               (clim3-framebuffer:update-entry entry)
               (let* ((panel (first (open-panels entry)))
                      (zone (nth target (menu-entry-zones panel)))
                      (scroll (clim3-gadgets::scroll-of
                               (clim3-gadgets::transient panel)))
                      (strip (third (clim3:children scroll))))
                 ;; There are no strips when they would take too much room.
                 (when (and (eq means :strip) (zerop (clim3:height strip)))
                   (setf means :wheel))
                 (flet ((turn (function)
                          (loop repeat 2000
                                until (visible-place entry zone)
                                do (funcall function)
                                   (clim3-framebuffer:update-entry entry))))
                   (classify means)
                   (ecase means
                     (:keys
                      (loop repeat (1+ target)
                            do (type-menu-key entry :down)
                               (clim3-framebuffer:update-entry entry))
                      (holds (visible-place entry zone))
                      (type-menu-key entry :return))
                     (:wheel
                      (move-to-zone entry (clim3-gadgets::viewport scroll))
                      (turn (lambda ()
                              (clim3-framebuffer:handle-scroll entry 0 1/4 0)))
                      (click-visible-place entry zone))
                     (:strip
                      (unless (visible-place entry zone)
                        (move-to-zone entry strip)
                        (turn (lambda ()
                                (incf now 1/10)
                                (handle-due-timers
                                 (clim3-framebuffer:port entry)))))
                      (click-visible-place entry zone)))))))
        (let ((*twin-with-menu* #'run))
          (holds (eql (catch 'away
                        (clim3:menu-choose (loop for index below count
                                                 collect (cons (format nil "~D" index)
                                                               index))
                                           :window root :hpos 3 :vpos 3))
                      target)))))))

;;; A menu bar with headings, each of which has some entries, some of them with a
;;; command that is not enabled. The model is the index of the open heading, or NIL.

(defun bar-table (counts)
  (clim3:make-command-table
   :commands '(probe-none probe-one)
   :keystrokes '((((#\k :control)) (probe-one 0 1)))
   :menu (loop for count in counts
               for heading from 0
               collect (list* (format nil "Heading ~D" heading)
                              (loop for index below count
                                    collect (list (format nil "Entry ~D" index)
                                                  (if (= index 3)
                                                      'probe-none
                                                      (list 'probe-one heading
                                                            index))))))))

(define-generator gen-bar-operation () #'consp
  (frequency (5 (tuple :over (gen-natural)))
             (4 (tuple :press (gen-natural)))
             (3 (tuple :release))
             (4 (tuple :key (gen-member :left :right :escape)))
             (3 (tuple :choose (gen-natural)))
             (2 (tuple :drag (gen-natural) (gen-natural)))))

(defproperty menus.a-bar-has-one-open-menu
    ((counts (list (gen-integer-in 1 6) :min-length 1 :max-length 4))
     (operations (list (gen-bar-operation))))
    (:suite :clim3.properties.menus :cost :stateful)
  (let* ((bar (clim3-gadgets:menu-bar (bar-table counts)))
         (root (clim3:window (clim3:vbox* bar (clim3:sponge))))
         (open nil)
         (down-p nil)
         ;; The heading that the pointer is on, or NIL.
         (place nil)
         (clim3-ext:*input-context* (requests '(clim3:command)))
         (clim3-ext:*command-table* (clim3:make-command-table :commands '(probe-one)))
         (expected nil))
    (with-window (entry root 600 400)
      (labels ((heading (index)
                 (nth index (clim3-gadgets::headings bar)))
               (press ()
                 (setf down-p t)
                 (clim3-framebuffer:handle-button-press entry 1 0))
               (release ()
                 (setf down-p nil)
                 (clim3-framebuffer:handle-button-release entry 1 0))
               (check ()
                 (clim3-framebuffer:update-entry entry)
                 (let ((panels (open-panels entry)))
                   (holds (= (length panels) (if open 1 0)))
                   (holds (eq (clim3-gadgets::open-heading bar)
                              (and open (heading open))))
                   (when open
                     (holds (= (length (menu-entry-zones (first panels)))
                               (nth open counts))))))
               (entry-zone (index)
                 (nth index (menu-entry-zones (first (open-panels entry)))))
               (choose (index)
                 (setf place nil)
                 (move-to-zone entry (entry-zone index))
                 (unless (= index 3)
                   (setf expected (list 'probe-one open index)
                         open nil)))
               (go-to-heading (index)
                 (when (and open (not (eql place index)))
                   (setf open index))
                 (setf place index)
                 (move-to-zone entry (heading index)))
               (perform (operation)
                 (destructuring-bind (kind &optional a b) operation
                   (classify (list kind (if open :open :closed) down-p))
                   (ecase kind
                     (:over
                      (go-to-heading (mod a (length counts))))
                     (:press
                      (unless down-p
                        (let ((index (mod a (length counts))))
                          (go-to-heading index)
                          (setf open (if (eql open index) nil index))
                          (press))))
                     (:release
                      ;; The pointer is on the bar.
                      (when down-p (release)))
                     (:key
                      (when open
                        (ecase a
                          (:left (setf open (mod (1- open) (length counts))))
                          (:right (setf open (mod (1+ open) (length counts))))
                          (:escape (setf open nil)))
                        (type-menu-key entry a)
                        ;; With a button down, the window system is told that
                        ;; the drag is over, and the menu closes after that.
                        (handle-posted-events (clim3-framebuffer:port entry))))
                     (:choose
                      (when (and open (not down-p))
                        (choose (mod a (nth open counts)))
                        (press)
                        (release)))
                     (:drag
                      (unless (or open down-p)
                        (go-to-heading (mod a (length counts)))
                        (setf open place)
                        ;; The rest happens in the event loop of the menu.
                        (push (list :drag-to b) operations)
                        (press)))
                     (:drag-to
                      (when (and open down-p)
                        (choose (mod a (nth open counts)))
                        (release)))))
                 (check))
               (run ()
                 (loop until (null operations)
                       do (perform (pop operations)))))
        (let ((*twin-with-menu* #'run))
          (catch 'away
            (loop
              (let ((action (catch :accept (run) :nothing)))
                (when (eq action :nothing)
                  (return))
                (holds (equal action (shiftf expected nil)))
                (setf down-p nil)
                (check)))))
        (holds (null expected))
        (holds (null (clim3-gadgets::open-heading bar)))))))

;;; The keys that are shown beside an entry do what the entry does.
(defproperty menus.keystrokes-are-the-ones-of-the-table
    ((sequences (list (list (tuple (gen-member #\a #\b #\Escape :f1)
                                   (gen-member nil :control :meta))
                            :min-length 1 :max-length 2)
                      :max-length 6)))
    (:suite :clim3.properties.menus)
  (let* ((sequences (loop for sequence in sequences
                          collect (loop for (key modifier) in sequence
                                        collect (list* key (and modifier
                                                                (list modifier))))))
         (sequences (remove-if (lambda (sequence)
                                 (some (lambda (other)
                                         (and (not (eq sequence other))
                                              (eql (mismatch sequence other
                                                             :test #'equal)
                                                   (length sequence))))
                                       sequences))
                               (remove-duplicates sequences :test #'equal)))
         (table (clim3:make-command-table
                 :commands '(probe-one)
                 :keystrokes (loop for sequence in sequences
                                   for index from 0
                                   collect (list sequence
                                                 (list 'probe-one (mod index 3))))
                 :menu (loop for index below 3
                             collect (list (format nil "~D" index)
                                           (list 'probe-one index))))))
    (loop for (nil . options) in (clim3-gadgets:command-table-items table)
          for action = (getf options :value)
          for shown = (getf options :keystrokes)
          for candidates = (loop for sequence in sequences
                                 when (equal (clim3:lookup-keystrokes table sequence)
                                             action)
                                   collect sequence)
          do (cond (candidates
                    (holds (member shown candidates :test #'equal))
                    (holds (= (length shown)
                              (reduce #'min candidates :key #'length))))
                   (t (holds (null shown)))))))

(defproperty menus.disabled-menu-bar-is-dimmed-and-inert
    ((orientation (gen-member :horizontal :vertical))
     (via-initarg-p (gen-boolean))
     (command-disabled-p (gen-boolean))
     (key (gen-member :right :down :return :space)))
    (:suite :clim3.properties.menus)
  (let* ((table (clim3:make-command-table
                 :commands '(probe-none probe-one)
                 :menu '(("File" ("Open" probe-none))
                         ("Edit" ("Step" (probe-one 1)))
                         :divider
                         ("Run" probe-none))))
         (clim3-ext:*command-table* table)
         (clim3-ext:*input-context*
           (list (make-instance 'clim3:input-context
                                :type (clim3:ptype 'clim3:command) :tag :accept)))
         (app (make-instance 'probe-application :command-table table)))
    (progv '(clim3:*application*) (list app)
      (when command-disabled-p
        (setf (clim3:command-enabled 'probe-none app) nil))
      (flet ((make-bar (enabled-p)
               (if (eq orientation :horizontal)
                   (clim3-gadgets:menu-bar table :enabled-p enabled-p)
                   (clim3-gadgets:command-menu table :orientation :vertical
                                                     :enabled-p enabled-p))))
        (let* ((bar (make-bar (not via-initarg-p)))
               (root (clim3:window (clim3:top-left bar))))
          (with-window (entry root 400 240)
            (when via-initarg-p
              (setf (clim3-gadgets:enabled-p bar) t))
            (clim3-framebuffer:update-entry entry)
            (let ((pixels-enabled (copy-pixels entry))
                  (heading (first (clim3-gadgets::headings bar)))
                  (action (first (zones-in 'clim3-gadgets::bar-action bar)))
                  (expected-command-enabled (not command-disabled-p)))
              (holds (eq expected-command-enabled (clim3-gadgets:active-p action)))
              (setf (clim3-gadgets:enabled-p bar) nil)
              (clim3-framebuffer:update-entry entry)
              (let ((pixels-disabled (copy-pixels entry)))
                (holds (not (equalp pixels-disabled pixels-enabled)))
                (holds (not (clim3:accepts-focus-p bar)))
                (holds (not (clim3:accepts-focus-p action)))
                (holds (not (clim3:sensitive-p heading)))
                (holds (not (clim3:sensitive-p action)))
                (unless command-disabled-p
                  (let ((ref (clim3:window
                              (clim3:top-left
                               (clim3:pile*
                                (make-bar t)
                                (let ((c (clim3:translucent
                                          (clim3-gadgets:background-color
                                           clim3-gadgets:*theme*)
                                          (clim3-gadgets:disabled-opacity
                                           clim3-gadgets:*theme*))))
                                  (setf (clim3:depth c) -100)
                                  c))))))
                    (with-window (ref-entry ref 400 240)
                      (clim3-framebuffer:update-entry ref-entry)
                      (holds (equalp pixels-disabled (copy-pixels ref-entry))))))
                ;; Clicking heading or direct action does nothing.
                (let ((opened-p nil)
                      (supplied nil))
                  (let ((*twin-with-menu* (lambda () (setf opened-p t)
                                            (type-menu-key entry :escape))))
                    (move-to-zone entry heading)
                    (clim3-framebuffer:update-entry entry)
                    (holds (not (clim3-gadgets::highlighted-p heading)))
                    (clim3-framebuffer:handle-button-press entry 1 0)
                    (clim3-framebuffer:handle-button-release entry 1 0)
                    (move-to-zone entry action)
                    (clim3-framebuffer:update-entry entry)
                    (holds (not (clim3-gadgets::highlighted-p action)))
                    (setf supplied
                          (catch :accept
                            (clim3-framebuffer:handle-button-press entry 1 0)
                            (clim3-framebuffer:handle-button-release entry 1 0)
                            nil))
                    ;; Key press delivered directly to the bar does nothing.
                    (let ((before-marked (clim3-gadgets::marked-heading bar))
                          (event (make-instance 'clim3:key-press-event
                                                :keystroke (ecase key
                                                             (:right '(:right))
                                                             (:down '(:down))
                                                             (:return '(#\Return))
                                                             (:space '(#\Space))))))
                      (holds (null (clim3:handle-event bar event)))
                      (holds (eq before-marked (clim3-gadgets::marked-heading bar)))))
                  (holds (not opened-p))
                  (holds (null supplied))
                  (holds (null (clim3-ext:layers root))))
                ;; Single command's enabled state is unchanged; re-enabling restores bar.
                (holds (eq expected-command-enabled
                           (clim3:command-enabled 'probe-none app)))
                (setf (clim3-gadgets:enabled-p bar) t)
                (clim3-framebuffer:handle-pointer-leave entry)
                (clim3-framebuffer:update-entry entry)
                (holds (eq expected-command-enabled (clim3-gadgets:active-p action)))
                (holds (equalp (copy-pixels entry) pixels-enabled))))))))))

;;; What had the focus gets it back, but nobody has asked for it, so it stays out of view
;;; if it was there.
(defproperty menus.the-focus-comes-back-without-scrolling
    ((modal-p (gen-boolean))
     (index (gen-integer-in 0 11))
     (position (gen-integer-in 0 240))
     (position-meanwhile (gen-member nil 0 60 240))
     (tab-p (gen-boolean)))
    (:suite :clim3.properties.menus)
  (let* ((*zone-log* '())
         (fields (loop repeat 12 collect (build-field '(:field nil (:empty)))))
         (scroll (clim3:vscroll (clim3:vbox (loop for field in fields
                                                  collect (clim3:brick 180 30 field)))))
         (root (clim3:window scroll))
         (field (nth index fields)))
    (with-window (entry root 200 120)
      (clim3:focus field)
      (clim3:scroll-to scroll nil position)
      (clim3-framebuffer:update-entry entry)
      (classify (if (rectangle-visible-p field root) :in-view :out-of-view))
      (let ((*twin-with-menu*
              (lambda ()
                (clim3-framebuffer:update-entry entry)
                (holds (= 1 (length (clim3-ext:layers root))))
                (holds (= position (clim3-ext:scroll-position scroll :vertical)))
                (when position-meanwhile
                  (setf position position-meanwhile)
                  (clim3:scroll-to scroll nil position))
                (when tab-p
                  (type-gadget-key entry :tab))
                (clim3-framebuffer:update-entry entry)
                (type-gadget-key entry :escape)
                (throw 'away :still-open))))
        (holds (not (eq :still-open
                        (catch 'away
                          (if modal-p
                              (clim3:with-modal-zone
                                  ((clim3-gadgets:toggle "Toggle") :window root)
                                (clim3:event-loop clim3:*port*))
                              (clim3:menu-choose '("One" "Two")
                                                 :window root :hpos 3 :vpos 3)))))))
      (clim3-framebuffer:update-entry entry)
      (holds (null (clim3-ext:layers root)))
      (holds (eq field (clim3:focused-zone root)))
      (holds (= position (clim3-ext:scroll-position scroll :vertical))))))
