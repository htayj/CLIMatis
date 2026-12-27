(cl:in-package #:clim3-properties)

;;; Toggles, radio boxes, check boxes and list boxes against a model, which is a
;;; set of items. The items are strings that are compared by STRING-EQUAL or by
;;; EQUAL, so that an item can be the same as another object.

(defun choice-operation-p (operation)
  (and (consp operation)
       (member (first operation) '(:click :key :set :items :enable :change-of-mind))
       t))

(define-generator gen-choice-operation () #'choice-operation-p
  (frequency (6 (tuple :click (gen-natural)
                       (gen-member '() '() '(:shift) '(:control) '(:shift :control))))
             (6 (tuple :key (gen-member :down :up :space :home :end :page-up :page-down
                                        :right :left)
                       (gen-member '() '() '(:shift) '(:control))))
             (2 (tuple :set (list (gen-natural) :max-length 4)))
             (2 (tuple :items (gen-integer-in 0 40) (gen-integer-in 1 3) (gen-boolean)))
             (1 (tuple :enable (gen-boolean)))
             (1 (tuple :change-of-mind (gen-natural)))))

(defun choice-items (start step count)
  (loop repeat count
        for number from start by step
        collect (format nil "Item ~D" number)))

(defun model-key-target (key cursor count page)
  (let ((target (case key
                  (:up (1- cursor))
                  (:down (1+ cursor))
                  (:page-up (- cursor page))
                  (:page-down (+ cursor page))
                  (:home 0)
                  (:end (1- count))
                  (t nil))))
    (and target (max 0 (min (1- count) target)))))

(defstruct choice-model
  kind mode items (selected '()) (cursor 0) (range-start 0))

(defun model-select (model items)
  (setf (choice-model-selected model)
        (remove-if-not (lambda (item) (member item items :test #'string-equal))
                       (choice-model-items model))))

(defun model-flip (model item)
  (let ((selected (choice-model-selected model)))
    (model-select model (if (member item selected :test #'string-equal)
                            (remove item selected :test #'string-equal)
                            (cons item selected)))))

(defun model-click (model index modifiers)
  (let* ((items (choice-model-items model))
         (item (nth index items)))
    (flet ((move ()
             (setf (choice-model-cursor model) index
                   (choice-model-range-start model) index)))
      (ecase (choice-model-kind model)
        (:radio (move) (model-select model (list item)))
        (:check (move) (model-flip model item))
        (:list
         (cond ((equal modifiers '(:shift :control)))
               ((or (null modifiers) (eq (choice-model-mode model) :one))
                (move)
                (model-select model (list item)))
               ((member :shift modifiers)
                (setf (choice-model-cursor model) index)
                (let ((start (choice-model-range-start model)))
                  (model-select model (subseq items (min start index)
                                              (1+ (max start index))))))
               (t
                (move)
                (model-flip model item))))))))

(defun model-key (model key modifiers page)
  (let* ((count (length (choice-model-items model)))
         (kind (choice-model-kind model))
         (key (if (eq kind :list)
                  key
                  (case key
                    (:right :down) (:left :up)
                    ((:down :up :space) key)
                    (t nil))))
         (target (model-key-target key (choice-model-cursor model) count page))
         (several-p (and (eq kind :list) (eq (choice-model-mode model) :some))))
    (cond ((zerop count) nil)
          ((and modifiers (not several-p)) nil)
          ((and (equal modifiers '(:shift)) (eq key :space)) nil)
          ((eq key :space)
           (model-click model (choice-model-cursor model)
                        (if (and (eq kind :list) (eq (choice-model-mode model) :some))
                            '(:control)
                            '())))
          ((null target) nil)
          ((or (eq kind :check) (equal modifiers '(:control)))
           (setf (choice-model-cursor model) target))
          (t (model-click model target modifiers)))))

(defun model-value (model)
  (ecase (choice-model-mode model)
    (:one (first (choice-model-selected model)))
    (:some (choice-model-selected model))))

(defun choice-zones (choice)
  (coerce (clim3-gadgets::item-zones choice) 'list))

(defun upcase-value (value)
  (if (stringp value) (string-upcase value) (mapcar #'string-upcase value)))

(defproperty choices.match-a-model
    ((kind (gen-member :radio :check :list :multiple-list))
     (standard-test-p (gen-boolean))
     (count (gen-integer-in 0 12))
     (operations (list (gen-choice-operation))))
    (:suite :clim3.properties.choices :cost :stateful)
  (let* ((told '())
         (items (choice-items 0 1 count))
         (test (if standard-test-p 'equalp #'string-equal))
         (on-change (lambda (choice value)
                      (declare (ignore choice))
                      (push value told)))
         (choice (ecase kind
                   (:radio (clim3-gadgets:radio-box items :test test
                                                          :on-change on-change))
                   (:check (clim3-gadgets:check-box items :test test
                                                          :on-change on-change))
                   (:list (clim3-gadgets:list-box items :test test
                                                        :on-change on-change))
                   (:multiple-list
                    (clim3-gadgets:list-box items :test test :mode :some
                                                  :on-change on-change))))
         (model (make-choice-model
                 :kind (if (eq kind :multiple-list) :list kind)
                 :mode (if (member kind '(:check :multiple-list)) :some :one)
                 :items items))
         (enabled-p t))
    (with-window (entry choice 120 (if (member kind '(:radio :check)) 1200 90))
      (dolist (operation operations)
        (setf told '())
        (let ((before (choice-model-selected model))
              (key-p nil))
          (destructuring-bind (operator argument &optional modifiers last) operation
            (let ((item-count (length (choice-model-items model))))
              (ecase operator
                (:click
                 (when (plusp item-count)
                   (let* ((index (mod argument item-count))
                          (zone (nth index (choice-zones choice)))
                          (modifiers (if (eq (choice-model-kind model) :list)
                                         modifiers
                                         '())))
                     (clim3:scroll-into-view zone)
                     (click-zone entry zone modifiers)
                     (when enabled-p
                       (model-click model index modifiers)))))
                (:change-of-mind
                 (when (plusp item-count)
                   (let ((zone (nth (mod argument item-count) (choice-zones choice))))
                     (clim3:scroll-into-view zone)
                     (multiple-value-bind (hpos vpos) (zone-origin zone)
                       (clim3-framebuffer:handle-pointer-position
                        entry (+ hpos 4) (+ vpos 4)))
                     (clim3-framebuffer:handle-button-press entry 1 0)
                     (clim3-framebuffer:handle-pointer-position entry 500 5)
                     (clim3-framebuffer:handle-button-release entry 1 0))))
                (:key
                 (clim3:focus choice)
                 (let ((page (if (and (eq (choice-model-kind model) :list)
                                      (plusp item-count))
                                 (clim3-gadgets::rows-per-page choice)
                                 1)))
                   (type-gadget-key entry argument modifiers)
                   (when enabled-p
                     (setf key-p t)
                     (model-key model argument modifiers page))))
                (:set
                 (let* ((items (and (plusp item-count)
                                    (loop for number in argument
                                          collect (nth (mod number item-count)
                                                       (choice-model-items model)))))
                        (items (if (eq (choice-model-mode model) :one)
                                   (and items (list (first items)))
                                   items)))
                   ;; Objects that are only the same as the items.
                   (setf (clim3-gadgets:value choice)
                         (upcase-value (if (eq (choice-model-mode model) :one)
                                           (or (first items) '())
                                           items)))
                   (model-select model items)))
                (:items
                 (let* ((step modifiers)
                        (new (choice-items argument step 12))
                        (new (if last (reverse new) new))
                        (cursor (nth (choice-model-cursor model)
                                     (choice-model-items model))))
                   (setf (clim3-gadgets:items choice) new
                         (choice-model-items model) new
                         (choice-model-cursor model)
                         (or (and cursor (position cursor new :test #'string-equal))
                             (min (choice-model-cursor model) 11))
                         (choice-model-range-start model) (choice-model-cursor model))
                   (model-select model before)))
                (:enable (setf enabled-p argument
                               (clim3-gadgets:enabled-p choice) argument))))
            (holds (equal (clim3-gadgets:value choice) (model-value model)))
            (holds (= (clim3-gadgets::cursor choice) (choice-model-cursor model)))
            ;; The value consists of the items themselves.
            (holds (every (lambda (item)
                            (member item (clim3-gadgets:items choice) :test #'eq))
                          (alexandria:ensure-list (clim3-gadgets:value choice))))
            (cond ((and (member operator '(:click :key))
                        (not (equal before (choice-model-selected model))))
                   (classify :told)
                   (holds (equal told (list (model-value model)))))
                  (t
                   (holds (null told))))
            (clim3-framebuffer:update-entry entry)
            (let ((zones (choice-zones choice)))
              (holds (equal (mapcar #'clim3-gadgets::item zones)
                            (choice-model-items model)))
              (when (eq (choice-model-kind model) :list)
                (let ((viewport (clim3-gadgets:viewport
                                 (clim3-gadgets::list-scroller choice)))
                      (rows (clim3-gadgets::rows choice)))
                  (holds (equal zones
                                (loop for index below (clim3:zone-count rows)
                                      collect (clim3:find-zone rows index))))
                  (when zones
                    ;; A visible row fills the view.
                    (let ((zone (nth (choice-model-cursor model) zones)))
                      (when (and key-p (not (eq (choice-model-kind model) :check))
                                 (member argument '(:up :down :home :end
                                                    :page-up :page-down))
                                 (or (null modifiers)
                                     (and (equal modifiers '(:control))
                                          (eq (choice-model-mode model) :some))))
                        (classify :moved-by-key)
                        (holds (rectangle-visible-p zone choice))
                        (holds (>= (clim3:width zone) (clim3:width viewport)))))))))))))))

(defproperty choices.items-that-stay-keep-their-rows
    ((first (gen-integer-in 0 20)) (second (gen-integer-in 0 20)) (reverse-p (gen-boolean)))
    (:suite :clim3.properties.choices)
  (let* ((old (loop for number from first repeat 15 collect number))
         (new (loop for number from second repeat 15 collect number))
         (new (if reverse-p (reverse new) new))
         (choice (clim3-gadgets:list-box old)))
    (flet ((rows () (loop for zone in (choice-zones choice)
                          collect (cons (clim3-gadgets::item zone) zone))))
      (let ((before (rows)))
        (setf (clim3-gadgets:items choice) new)
        (loop for (item . zone) in (rows)
              for old-zone = (cdr (assoc item before))
              do (holds (or (null old-zone) (eq zone old-zone))))
        (loop for (nil . zone) in before
              do (holds (eq (null (clim3-ext:parent zone))
                            (not (find zone (rows) :key #'cdr)))))))))

(defproperty choices.what-is-wrong-is-refused
    ((items (list (gen-integer-in 0 6) :max-length 6))
     (value (gen-integer-in 0 6))
     (standard-test-p (gen-boolean)))
    (:suite :clim3.properties.choices)
  (let* ((test (if standard-test-p #'eql (lambda (a b) (= a b))))
         (choice (handler-case (clim3-gadgets:check-box items :test test)
                   (error () nil))))
    (holds (eq (null choice)
               (/= (length items) (length (remove-duplicates items)))))
    (when choice
      (let ((accepted-p (handler-case
                            (progn (setf (clim3-gadgets:value choice) (list value)) t)
                          (error () nil))))
        (holds (eq accepted-p (not (null (member value items)))))
        (holds (equal (clim3-gadgets:value choice)
                      (if accepted-p (list value) '())))))))

(defproperty choices.toggles-flip
    ((initial (gen-member nil t 7))
     (operations (list (gen-member :click :space :set-true :set-false :disable :enable))))
    (:suite :clim3.properties.choices)
  (let* ((told '())
         (toggle (clim3-gadgets:toggle "a" :value initial
                                           :on-change (lambda (toggle value)
                                                        (declare (ignore toggle))
                                                        (push value told))))
         (model (not (null initial)))
         (enabled-p t)
         (looks '()))
    (with-window (entry toggle 60 30)
      ;; Everything below happens with the focus and the pointer in one place.
      (clim3:focus toggle)
      (clim3-framebuffer:handle-pointer-position entry 30 15)
      (dolist (operation operations)
        (setf told '())
        (let ((flips-p (and enabled-p (member operation '(:click :space)) t)))
          (ecase operation
            (:click (click-zone entry toggle))
            (:space (type-gadget-key entry :space))
            ((:set-true :set-false)
             (setf model (eq operation :set-true)
                   (clim3-gadgets:value toggle) (if model 1 nil)))
            ((:enable :disable)
             (setf enabled-p (eq operation :enable)
                   (clim3-gadgets:enabled-p toggle) enabled-p)))
          (when flips-p (setf model (not model)))
          (holds (eq (clim3-gadgets:value toggle) model))
          (holds (equal told (if flips-p (list model) '()))))
        (clim3-framebuffer:update-entry entry)
        (let* ((key (list model enabled-p))
               (pixels (copy-pixels entry))
               (look (assoc key looks :test #'equal)))
          (if look
              (holds (equalp (cdr look) pixels))
              (progn
                (loop for (nil . other) in looks do (holds (not (equalp other pixels))))
                (push (cons key pixels) looks))))))))

;;; The mark of the focus is on one of the items, which must be visible.
(5am:test (choices.the-focus-shows-the-item-with-the-mark
           :suite :clim3.properties.choices)
  (let* ((choice (clim3-gadgets:radio-box (loop for i below 40 collect i) :value 30))
         (scroll (clim3:scroll (clim3:vbox* (clim3:brick 50 300) choice))))
    (with-window (entry scroll 100 80)
      (let ((item (aref (clim3-gadgets::item-zones choice) 30)))
        (clim3:focus choice)
        (clim3-framebuffer:update-entry entry)
        (5am:is-true (rectangle-visible-p item scroll))
        ;; A click does not move the view, although a part of an item is hidden.
        (clim3:scroll-by scroll 0 3)
        (setf (clim3:focused-zone scroll) nil)
        (clim3-framebuffer:update-entry entry)
        (let ((before (view-position scroll)))
          (clim3-framebuffer:handle-pointer-position entry 5 1)
          (clim3-framebuffer:handle-button-press entry 1 0)
          (clim3-framebuffer:handle-button-release entry 1 0)
          (clim3-framebuffer:update-entry entry)
          (5am:is (eq choice (clim3:focused-zone scroll)))
          (5am:is (equal before (view-position scroll))))))))
