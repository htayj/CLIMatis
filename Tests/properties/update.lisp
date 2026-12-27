(cl:in-package #:clim3-properties)

;;; CLIM3:UPDATE, for every class of zones. A description of a hierarchy is
;;;
;;;   (KIND VARIANT KEY . CHILDREN)
;;;
;;; where VARIANT selects one of the looks of the kind, and KEY is NIL or an
;;; integer. After an update to such a description, the window must show what a
;;; new window shows for it, and what the client did not describe must survive.

;;; What the functions of the zones said, newest first.
(defvar *update-told* '())

(defvar *update-kinds* '())

(defstruct (update-kind (:constructor make-update-kind (name arity maker)))
  name arity maker)

(defun find-update-kind (name)
  (find name *update-kinds* :key #'update-kind-name))

(defmacro define-update-kind (name arity (variant &optional (children (gensym)))
                              &body body)
  "BODY returns a new zone. VARIANT is from 0 to 5. CHILDREN is a list of zones,
which has no element if ARITY is :NONE and any number if it is :ANY."
  `(progn
     (setf *update-kinds*
           (append (remove ',name *update-kinds* :key #'update-kind-name)
                   (list (make-update-kind
                          ',name ',arity
                          (lambda (,variant ,children)
                            (declare (ignorable ,variant ,children))
                            ,@body)))))
     ',name))

(defun update-color (variant)
  (let ((color (aref *zone-colors* variant)))
    ;; Sometimes the same object and sometimes an equal one.
    (if (evenp variant)
        color
        (clim3:make-color (clim3:red color) (clim3:green color) (clim3:blue color)))))

(defun update-word (variant)
  (copy-seq (aref #("a" "Wave" "in the fjord" "two words" "" "Tavern") variant)))

(defun update-style (variant)
  (clim3:text-style :free (if (evenp variant) :sans :fixed) :roman (+ 9 variant)))

(defun update-text (variant)
  (clim3-text:text (update-word variant) (update-style variant)
                   (update-color variant)))

(defun teller (kind variant)
  (lambda (&rest arguments)
    (declare (ignore arguments))
    (push (list kind variant) *update-told*)))

(defun update-pair (children)
  "The first of CHILDREN, or something small."
  (or (first children) (clim3:brick 9 7)))

;;; Zones without children

(define-update-kind :opaque :none (v) (clim3:opaque (update-color v)))
(define-update-kind :translucent :none (v)
  (clim3:translucent (update-color v) (/ (1+ v) 7d0)))
(define-update-kind :lighten :none (v) (clim3:lighten (/ (1+ v) 7d0)))
(define-update-kind :darken :none (v) (clim3:darken (/ (1+ v) 7d0)))
(define-update-kind :image :none (v)
  (let ((pixels (make-array (list (+ 2 v) 9))))
    (dotimes (i (array-total-size pixels))
      (setf (row-major-aref pixels i)
            (clim3:make-pixel (aref *zone-colors* (mod (+ i (floor v 2)) 6)) 1d0)))
    (clim3:image pixels)))
(define-update-kind :masked :none (v)
  (clim3:masked (update-color v)
                (make-array '(8 8) :element-type 'double-float
                                   :initial-element (/ (1+ v) 7d0))))
(define-update-kind :text :none (v) (update-text v))
(define-update-kind :figure :none (v)
  (case v
    (0 (clim3:line 0 0 30 20))
    (1 (clim3:circle 12 12 10 :ink (update-color v)))
    (2 (clim3:rectangle 2 3 30 18 :filled t))
    (3 (clim3:arrow 0 0 30 25 :line-style (clim3:line-style :thickness 3)))
    (4 (clim3:arrow 0 0 30 25 :line-style (clim3:line-style :thickness 1)))
    (t (clim3:polygon '((0 . 0) (20 . 4) (9 . 22))))))
(define-update-kind :motion :none (v) (clim3:motion (teller :motion v)))
(define-update-kind :raise :none (v) (clim3-gadgets:raise))
(define-update-kind :sink :none (v) (clim3-gadgets:sink))
(define-update-kind :outline :none (v)
  (clim3-gadgets:outline :thickness (mod v 4) :color (update-color v)))
(define-update-kind :listener :none (v)
  (clim3-demo-events::listener (update-color v) (update-color (- 5 v))))
(define-update-kind :canvas :none (v)
  (let ((color (update-color v)))
    (case v
      ((0 1) (make-instance 'clim3-demo-shapes::lamp :color color))
      (2 (make-instance 'clim3-demo-shapes::waves :color color))
      (t (make-instance 'clim3-demo-shapes::polygon :sides v :hole-p (oddp v)
                                                    :color color)))))
(define-update-kind :measured-text :none (v)
  (make-instance 'clim3-demo-text::measured-text
                 :style (update-style v) :chars (update-word v) :color (update-color v)))
(define-update-kind :cut-line :none (v)
  (make-instance 'clim3-demo-text::cut-line
                 :style (update-style v) :chars (update-word v) :color (update-color v)))
(define-update-kind :response-row :none (v)
  (let ((row (make-instance 'clim3-demo-stream::response-row)))
    (clim3-demo-stream::change-row
     row (aref #(:blank :paragraph :item :code :fence :paragraph) v) (update-word v))
    row))

;;; Zones with one child

(macrolet ((define-simple-kinds (&rest names)
             `(progn
                ,@(loop for name in names
                        collect `(define-update-kind
                                     ,(alexandria:make-keyword name) :one (v children)
                                   (,(intern (string name) '#:clim3)
                                    (first children)))))))
  (define-simple-kinds wrap sponge hsponge vsponge hsnug vsnug center left right top
    bottom top-left top-right bottom-left bottom-right))

;;; A figure is made with the position of its ink.  For a scroll zone that would be
;;; how far it has been scrolled, and that is state.
(defun update-scrollee (children)
  (let ((child (first children)))
    (unless (null child)
      (setf (clim3:hpos child) 0
            (clim3:vpos child) 0))
    child))

(define-update-kind :scroll :one (v children)
  (clim3:scroll (update-scrollee children)))
(define-update-kind :hscroll :one (v children)
  (clim3:hscroll (update-scrollee children)))
(define-update-kind :vscroll :one (v children)
  (clim3:vscroll (update-scrollee children)))
(define-update-kind :following-vscroll :one (v children)
  (clim3:following-vscroll (update-scrollee children)))
;;; Nothing to see, but in a paragraph it moves the words.
(define-update-kind :spacer :none (v) (clim3:brick (* 9 v) 0))
(define-update-kind :brick :one (v children)
  (clim3:brick (+ 10 (* 9 v)) (- 50 (* 7 v)) (first children)))
(define-update-kind :hbrick :one (v children)
  (clim3:hbrick (+ 10 (* 9 v)) (first children)))
(define-update-kind :vbrick :one (v children)
  (clim3:vbrick (+ 10 (* 7 v)) (first children)))
(define-update-kind :frame :one (v children)
  (clim3:frame v (* 8 v) 60 (- 5 v) 20 (+ 30 v) (first children)))
(define-update-kind :hframe :one (v children)
  (clim3:hframe v (* 8 v) 60 (first children)))
(define-update-kind :vframe :one (v children)
  (clim3:vframe v (* 8 v) 60 (first children)))
(define-update-kind :border :one (v children)
  (clim3:border v (update-pair children)))
(define-update-kind :at :one (v children)
  (clim3:at (* 7 v) (* 5 v) (update-pair children)
            :halign (if (evenp v) :left :center)))
(defparameter *update-factors* #(1 2 3/2 1/2 5/4 7/3))

(define-update-kind :scaled :one (v children)
  (clim3:scaled (aref *update-factors* v) (update-pair children)))
(define-update-kind :window :one (v children)
  (clim3:window (update-pair children) :title (princ-to-string v)))
(define-update-kind :square :one (v children)
  (make-instance (if (evenp v)
                     'clim3-demo-fifteen::square
                     'clim3-demo-pegs::square)
                 :children (update-pair children)))
(define-update-kind :presentation :one (v children)
  (make-instance 'clim3:standard-presentation
                 :gem v :type (clim3:ptype 'integer) :content (first children)))
(define-update-kind :presented-line :none (v)
  (let ((stream (clim3:make-text-output-stream (clim3:transcript))))
    (clim3:with-output-to-zone (stream)
      (clim3:with-output-as-presentation (stream v)
        (write-string (update-word v) stream)))))
(define-update-kind :flowing-presentation :none (v)
  (let* ((row (clim3:paragraph "Value: " :style (update-style v)))
         (stream (clim3:make-text-output-stream row)))
    (clim3:with-output-as-presentation (stream v :wrap t)
      (format stream "~A ~D ~A" (update-word v) v (update-word v)))
    (write-string "." stream)
    row))
(define-update-kind :presented-block :none (v)
  (let ((stream (clim3:make-text-output-stream (clim3:transcript))))
    (clim3:with-output-to-zone (stream)
      (clim3:with-output-as-presentation (stream v)
        (format stream "~A~%~D" (update-word v) v)))))
(define-update-kind :framed :one (v children)
  (clim3-gadgets:framed (update-pair children)
                        :padding v :thickness (mod v 3)
                        :background (if (evenp v) (update-color v) nil)))
(define-update-kind :shadowed :one (v children)
  (clim3-gadgets:shadowed (update-pair children) :offset v :opacity (/ (1+ v) 7.0)))
(define-update-kind :labelled :one (v children)
  (clim3-gadgets:labelled (update-pair children) (update-word (mod v 4))
                          :side (aref #(:top :left :bottom :right :top :left) v)))
(define-update-kind :spot-zone :one (v children)
  (let ((color (update-color v)))
    (make-instance 'clim3-demo-pegs::spot-zone
                   :gem v :color color :children (clim3:opaque color))))
(define-update-kind :planet-row :none (v)
  (make-instance 'clim3-demo-gadgets::planet-row :gem v))
(define-update-kind :tile :none (v)
  (let ((background (clim3:opaque (update-color v))))
    (setf (clim3:depth background) 100)
    (make-instance (if (evenp v)
                       'clim3-demo-fifteen::tile
                       'clim3-demo-fifteen::movable-tile)
                   :number v :color (update-color v) :background background
                   :children (list background (clim3:center (update-text v))))))

;;; Zones with any children

(define-update-kind :hbox :any (v children) (clim3:hbox children))
(define-update-kind :vbox :any (v children) (clim3:vbox children))
(define-update-kind :pile :any (v children)
  (loop for child in children
        for depth from 0
        do (setf (clim3:depth child) (if (evenp v) depth (- depth))))
  (clim3:pile children))
(define-update-kind :bboard :any (v children)
  (loop for child in children
        for index from 0
        do (setf (clim3:hpos child) (* v index 5)
                 (clim3:vpos child) (* (- 5 v) index 4)))
  (clim3:bboard children))
(define-update-kind :flow :any (v children)
  (clim3:flow children :hspacing v :vspacing (- 5 v)
                       :align (aref #(:top :center :bottom) (mod v 3))
                       :uniform (> v 3)))
(define-update-kind :grid :any (v children)
  (let ((columns (max 1 (min (length children) (1+ (mod v 3))))))
    (clim3:grid
     (let* ((rest (or children (list (clim3:brick 3 3))))
            (grid (make-array (list (ceiling (length rest) columns) columns))))
       (dotimes (index (array-total-size grid) grid)
         (setf (row-major-aref grid index) (or (pop rest) (clim3:brick 5 5))))))))
(define-update-kind :table :any (v children)
  (clim3:table (loop for child in children
                     for index from 0
                     collect (list child (update-text (mod (+ v index) 6))))
               :columns (list (list :align (if (evenp v) :left :right)) '(:align :center))
               :hspacing v :vspacing (- 5 v)
               :row-zone (if (< v 2)
                             nil
                             (lambda (index)
                               (let ((zone (clim3:opaque (update-color
                                                          (mod (+ v index) 6)))))
                                 (setf (clim3:key zone)
                                       (clim3:key (nth index children)))
                                 zone)))))
(define-update-kind :vtree :any (v children)
  (update-tree (if (evenp v)
                   (clim3:vtree)
                   (make-instance 'clim3-demo-scrolling::row-column))
               children))
(define-update-kind :htree :any (v children) (update-tree (clim3:htree) children))
(define-update-kind :follow-scroll :any (v children)
  (let ((scroller (make-instance 'clim3-demo:follow-scroll)))
    (dolist (child children)
      (clim3-demo::append-row scroller child))
    (clim3:hbrick 60 (clim3-demo::follow-zone scroller "row"))))
(define-update-kind :demo-page :one (v children)
  (clim3-demo::make-page (aref #(0 20 60 200 200 1000) v) (first children)))
(define-update-kind :graph :any (v children)
  (let ((count (length children)))
    (clim3:graph (if children '(0) '())
                 :children (lambda (index)
                             (loop for child from (1+ (* index (1+ (mod v 3))))
                                   repeat (1+ (mod v 3))
                                   when (< child count)
                                     collect child))
                 :node (lambda (index) (elt children index))
                 :merge-duplicates t
                 :orientation (if (< v 3) :horizontal :vertical)
                 :generation-spacing (+ 8 v) :sibling-spacing v
                 :ink (update-color v))))
(define-update-kind :paragraph :any (v children)
  (clim3:paragraph
   (append (list (update-word v))
           (loop for child in children
                 collect child
                 collect " and "))
   :style (update-style v) :color (update-color v)
   :align (aref #(:left :center :right) (mod v 3))))
(define-update-kind :message-row :none (v)
  (clim3-demo-chat::make-row (update-word v) (update-word (- 5 v)) (update-color v)
                             (update-word (floor v 2))))
(define-update-kind :selectable-output :any (v children)
  (clim3:selectable-output
   (clim3:paragraph (cons (update-word v) children) :style (update-style v))))
(define-update-kind :transcript :any (v children)
  (let* ((transcript (clim3:transcript :wrap (evenp v)))
         (stream (clim3:make-text-output-stream transcript)))
    (clim3:with-margins (stream :left (* 3 (floor v 2)) :right (mod v 3))
      (loop repeat v
            for index from v
            do (write-string (update-word (mod index 6)) stream)
               (when (oddp index)
                 (terpri stream)))
      (dolist (child children)
        (clim3:with-output-as-zone (stream child :block (> v 3)))))
    transcript))

(defun update-tree (tree children)
  (loop for child in children
        for index from 0
        do (clim3:insert-zone tree child index))
  tree)

;;; Gadgets

(define-update-kind :button :one (v children)
  (clim3-gadgets:button (if children (first children) (update-text v))
                        (teller :button v) :enabled-p (< v 4)))
(define-update-kind :command-button :one (v children)
  (make-instance 'clim3-demo:command-button
                 :label (if children (first children) (update-text v))
                 :action (teller :command-button v) :enabled-p (< v 4)))
(define-update-kind :calculator-key :one (v children)
  (make-instance 'clim3-demo-calculator::key
                 :label (if children (first children) (update-text v))
                 :action (teller :calculator-key v) :enabled-p (< v 4)))
(define-update-kind :butcon :one (v children)
  (clim3-gadgets:butcon (if children (first children) (update-text v))
                        (teller :butcon v) :enabled-p (< v 4)))
(define-update-kind :toggle :none (v)
  (clim3-gadgets:toggle (update-word (mod v 4)) :value (evenp v)
                                                :on-change (teller :toggle v)
                                                :enabled-p (< v 4)))

(defun update-items (variant)
  (loop for index from (floor variant 2) below (+ 3 variant)
        collect (format nil "Item ~D" index)))

(define-update-kind :radio-box :none (v)
  (clim3-gadgets:radio-box (update-items v)
                           :test 'equal :value (nth (mod v 2) (update-items v))
                           :orientation (if (< v 4) :vertical :horizontal)
                           :on-change (teller :radio-box v)))
(define-update-kind :check-box :none (v)
  (clim3-gadgets:check-box (update-items v)
                           :test #'equal :value (last (update-items v) (mod v 3))
                           :on-change (teller :check-box v)))
(define-update-kind :list-box :none (v)
  (clim3-gadgets:list-box (update-items v)
                          :test 'equal :mode :some
                          :value (last (update-items v) (mod v 3))
                          :on-change (teller :list-box v)))
(define-update-kind :option-pane :none (v)
  (clim3-gadgets:option-pane (update-items v)
                             :test 'equal :value (nth (mod v 2) (update-items v))
                             :enabled-p (/= v 4)
                             :on-change (teller :option-pane v)))
(define-update-kind :slider :none (v)
  (clim3-gadgets:slider :min 0 :max (+ 5 v) :value v :show-value t
                        :orientation (if (< v 4) :horizontal :vertical)
                        :on-change (teller :slider v)))
;;; An action is only dimmed when something is asked for.
(define-update-kind :command-menu :none (v)
  (clim3-gadgets:command-menu
   (clim3:make-command-table
    :commands '(probe-none probe-abort)
    :menu (loop for index from (mod v 2) below (+ 2 v)
                collect (case (mod index 3)
                          (0 (list (format nil "Menu ~D" index)
                                   '("None" probe-none)))
                          (1 (list (format nil "Item ~D" index) 'probe-abort))
                          (2 :divider))))
   :orientation (if (< v 4) :horizontal :vertical)))
(define-update-kind :pointer-documentation-pane :none (v)
  (clim3:pointer-documentation-pane :default (update-word (mod v 4))))
;;; What such a pane shows is also a matter of its application, which stays the same.
(defvar *update-application*
  (make-instance 'clim3:paned-application
                 :title "Title"
                 :command-table (clim3:make-command-table
                                 :commands '(probe-none)
                                 :menu '(("Menu" ("None" probe-none))))))
(define-update-kind :status-pane :none (v)
  (let ((clim3:*application* *update-application*))
    (clim3:status-pane :default (update-word v))))
(define-update-kind :title-pane :none (v)
  (let ((clim3:*application* *update-application*))
    (clim3:title-pane :style (if (zerop v) nil (update-style v)))))
(define-update-kind :prompt-pane :none (v)
  (let ((clim3:*application* *update-application*))
    (clim3:prompt-pane :default (update-word v) :command-loop-p (oddp v))))
(define-update-kind :dialog-place :none (v)
  (clim3:dialog-place))
(define-update-kind :menu-bar-pane :none (v)
  (let ((clim3:*application* *update-application*))
    (clim3:menu-bar-pane :enabled-p (evenp v))))
(define-update-kind :command-pane :none (v)
  (let ((clim3:*application* *update-application*))
    (clim3:command-pane :prompt (update-word v) :columns (+ 3 v)
                        :transcript-lines (if (evenp v) nil v)
                        :grow-transcript-p (> v 2))))
(define-update-kind :output-pane :none (v)
  (let ((clim3:*application* *update-application*))
    (clim3:output-pane :lines (1+ v))))
(define-update-kind :interactor-pane :none (v)
  (clim3:interactor-pane :command-prompt (update-word v) :columns (+ 3 v)
                         :focused-p (oddp v)
                         :transcript-lines (if (evenp v) nil v)
                         :grow-transcript-p (> v 2)))
(define-update-kind :text-field :none (v)
  (clim3-gadgets:text-field :value (update-word v) :prompt (update-word v)
                            :columns (+ 3 v) :hidden-p (= v 3)
                            :editable-p (/= v 2) :enabled-p (/= v 4)
                            :wrong-range (if (oddp v) (cons 0 (min v 2)) nil)
                            :on-change (teller :text-field v)))
(define-update-kind :typed-field :none (v)
  (clim3:typed-field (elt '(integer string) (mod v 2))
                     :value (if (oddp v) (update-word v) v)
                     :columns (+ 3 v) :enabled-p (/= v 4)
                     :on-change (teller :typed-field v)))
(define-update-kind :mixer :none (v)
  (make-instance 'clim3-demo-dialogs::mixer
                 :value (update-color v) :enabled-p (/= v 4)
                 :on-change (teller :mixer v)))
(define-update-kind :text-editor :none (v)
  (clim3-gadgets:text-editor :value (format nil "~a~%~a" (update-word v) v)
                             :columns (+ 3 v) :rows (1+ (mod v 3))
                             :wrong-range (if (oddp v) (cons 0 (min v 2)) nil)
                             :editable-p (/= v 2) :enabled-p (/= v 4)
                             :on-change (teller :text-editor v)))
(defun update-split (maker variant children)
  (funcall maker children
           :default (loop for index from 0 below (length children)
                          collect (1+ (mod (* index variant) 3)))
           :value (if (evenp variant)
                      nil
                      (loop for index from 0 below (length children)
                            collect (+ variant index)))
           :enabled-p (/= variant 4)
           :on-change (teller :split variant)))
(define-update-kind :hsplit :any (v children)
  (update-split #'clim3-gadgets:hsplit v children))
(define-update-kind :vsplit :any (v children)
  (update-split #'clim3-gadgets:vsplit v children))
(define-update-kind :scroller :one (v children)
  (clim3-gadgets:scroller (update-pair (list (update-scrollee children)))
                          :horizontal (/= (mod v 3) 1) :vertical (/= (mod v 3) 2)
                          :bars (if (< v 3) :always :when-needed)))
(define-update-kind :plain-scrollbars :one (v children)
  (let ((scroll (clim3:scroll (update-scrollee children))))
    (clim3:vbox*
     (clim3:hbox* scroll (clim3:vscrollbar scroll (clim3:brick 6 6 (clim3:opaque
                                                                    (update-color v)))))
     (clim3:hscrollbar scroll (clim3:brick 6 6 (clim3:opaque (update-color v)))))))

;;; Building

(defun update-descriptor-p (descriptor)
  (and (consp descriptor)
       (ignore-errors
        (destructuring-bind (name variant key &rest children) descriptor
          (let ((kind (find-update-kind name)))
            (and kind
                 (typep variant '(integer 0 5))
                 (typep key '(or null (integer 0)))
                 (ecase (update-kind-arity kind)
                   (:none (null children))
                   (:one (null (rest children)))
                   (:any t))
                 (every #'update-descriptor-p children)))))
       t))

(defun distinct-keys (descriptors)
  "DESCRIPTORS without the keys that occur before."
  (loop with keys = '()
        for (name variant key . children) in descriptors
        collect (list* name variant
                       (if (member key keys) nil (progn (push key keys) key))
                       children)))

(defun build-update (descriptor)
  (destructuring-bind (name variant key &rest children) descriptor
    (let ((zone (funcall (update-kind-maker (find-update-kind name))
                         variant (mapcar #'build-update (distinct-keys children)))))
      (if (null key)
          zone
          (clim3:keyed key zone)))))

(defun update-kind-names (&rest arities)
  (loop for kind in *update-kinds*
        when (member (update-kind-arity kind) arities)
          collect (update-kind-name kind)))

;;; A key is less likely than none for most of a hierarchy, but the children of
;;; one zone can all have one.
(define-generator gen-update-zone (&optional (depth 3)) #'update-descriptor-p
  (flet ((key () (gen-member nil nil nil 0 1 2 3 4 5 6))
         (child () (generator (chain () (gen-update-zone (1- depth))))))
    (let ((leaf (generator (tuple (apply #'gen-member (update-kind-names :none))
                                  (gen-integer-in 0 5) (key)))))
      (if (zerop depth)
          leaf
          (generator
           (frequency
            (2 leaf)
            ;; Words move when a zone between them changes, also if it is hidden.
            (2 (map (lambda (variant key children)
                      (list* :paragraph variant key children))
                    (gen-integer-in 0 5) (key)
                    (list (tuple (gen-member :spacer :image :text)
                                 (gen-integer-in 0 5) (key))
                          :min-length 1 :max-length 4)))
            (3 (tuple (apply #'gen-member (update-kind-names :one))
                      (gen-integer-in 0 5) (key) (child)))
            (4 (map (lambda (name variant key children)
                      (list* name variant key children))
                    (apply #'gen-member (update-kind-names :any))
                    (gen-integer-in 0 5) (key)
                    (list (child) :max-length 5)))))))))

;;; Changing a description

(defun map-update-nodes (function descriptor)
  "DESCRIPTOR with each node, parents first, replaced by what FUNCTION returns
for its number and the node."
  (let ((number -1))
    (labels ((walk (node)
               (destructuring-bind (name variant key &rest children)
                   (funcall function (incf number) node)
                 (list* name variant key (mapcar #'walk children)))))
      (walk descriptor))))

(defun count-update-nodes (descriptor)
  (1+ (reduce #'+ (mapcar #'count-update-nodes (cdddr descriptor)))))

(defun permuted (list seed)
  (let ((rest (copy-list list)))
    (loop while rest
          collect (let ((element (nth (mod seed (length rest)) rest)))
                    (setf seed (floor seed 2)
                          rest (remove element rest :test #'eq :count 1))
                    element))))

(defun update-edit-p (edit)
  (and (consp edit)
       (member (first edit) '(:variant :permute :remove :insert :become :nothing))
       t))

(define-generator gen-update-edit () #'update-edit-p
  (frequency (4 (tuple :variant (gen-natural) (gen-integer-in 0 5)))
             (3 (tuple :permute (gen-natural) (gen-integer-in 0 200)))
             (2 (tuple :remove (gen-natural) (gen-integer-in 0 9)))
             (3 (tuple :insert (gen-natural) (gen-integer-in 0 9) (gen-update-zone 1)))
             (1 (tuple :become (gen-natural) (gen-update-zone 1)))
             (1 (tuple :nothing 0))))

(defun edit-update (descriptor edit)
  (destructuring-bind (operator number &optional argument new) edit
    (let ((number (mod number (count-update-nodes descriptor))))
      (map-update-nodes
       (lambda (index node)
         (destructuring-bind (name variant key &rest children) node
           (let ((any-p (eq :any (update-kind-arity (find-update-kind name))))
                 (position (min (or (and (integerp argument) argument) 0)
                                (length children))))
             (cond ((/= index number) node)
                   ((eq operator :variant) (list* name argument key children))
                   ((eq operator :become) argument)
                   ((not any-p) node)
                   (t
                    (list* name variant key
                           (ecase operator
                             (:nothing children)
                             (:permute (permuted children argument))
                             (:remove (append (subseq children 0 position)
                                              (rest (nthcdr position children))))
                             (:insert (append (subseq children 0 position)
                                              (list new)
                                              (nthcdr position children))))))))))
       descriptor))))

;;; Checking

(defun fresh-pixels (make-zone width height)
  "What a new window shows for the zone that MAKE-ZONE returns."
  (let ((zone nil))
    (with-window (entry (setf zone (clim3:wrap)) width height)
      (setf (clim3:children zone) (funcall make-zone))
      (clim3-framebuffer:update-entry entry)
      (copy-pixels entry))))

(defun check-update-hierarchy (root)
  "Signal a violation unless ROOT contains only zones that belong there."
  (labels ((walk (zone)
             (holds (not (typep zone 'clim3-update::stand-in)))
             (holds (null (clim3-zone::partner zone)))
             (clim3-ext:map-over-children
              (lambda (child)
                (holds (eq zone (clim3-ext:parent child)) "~S" child)
                (walk child))
              zone)))
    (walk root)))

(defparameter *update-width* 160)
(defparameter *update-height* 120)

(defmacro with-update-window ((holder entry &optional (width '*update-width*)
                                            (height '*update-height*))
                              &body body)
  `(let ((,holder (clim3:wrap))
         (*update-told* '()))
     (with-window (,entry ,holder ,width ,height)
       ,@body)))

(defun update-and-compare (holder entry make-zone)
  (clim3:update holder (funcall make-zone))
  (clim3-framebuffer:update-entry entry)
  (check-update-hierarchy holder)
  (holds (null (first-difference
                (clim3-framebuffer:pixel-array entry)
                (fresh-pixels make-zone *update-width* *update-height*)))))

(defproperty update.shows-what-a-new-window-shows
    ((descriptor (gen-update-zone))
     (edits (list (gen-update-edit) :max-length 6))
     (height (gen-member 12 30 120)))
    (:suite :clim3.properties.update)
  (let ((*update-height* height))
    (with-update-window (holder entry)
      ;; The harness only traps a SERIOUS-CONDITION.
      (handler-bind ((clim3:missing-key
                       (lambda (warning) (error "Unexpected warning: ~A" warning))))
        (update-and-compare holder entry (lambda () (build-update descriptor)))
        (dolist (edit edits)
          (setf descriptor (edit-update descriptor edit))
          (update-and-compare holder entry (lambda () (build-update descriptor))))))))

(defproperty update.any-two-hierarchies
    ((descriptors (list (gen-update-zone 2) :min-length 2 :max-length 4)))
    (:suite :clim3.properties.update)
  (with-update-window (holder entry)
    (dolist (descriptor descriptors)
      (update-and-compare holder entry (lambda () (build-update descriptor))))))

;;; Each kind, alone, from each of its variants to each other one.
(defproperty update.each-kind-can-change
    ((name (apply #'gen-member (update-kind-names :none :one :any)))
     (variants (list (gen-integer-in 0 5) :min-length 2 :max-length 5)))
    (:suite :clim3.properties.update)
  (with-update-window (holder entry)
    (dolist (variant variants)
      (update-and-compare
       holder entry
       (lambda ()
         (build-update
          (list* name variant nil
                 (ecase (update-kind-arity (find-update-kind name))
                   (:none '())
                   (:one (list (list :text variant nil)))
                   (:any (loop for index from 0 to variant
                               collect (list :text index index)))))))))))

;;; Every class of zones is known here. When this fails for a new class, define
;;; a kind that makes such a zone, and methods on the functions of the directory
;;; Update if the class needs them.

(defparameter *abstract-zone-classes*
  '(clim3:zone clim3:standard-zone clim3:input clim3:monochrome clim3:scrollbar
    clim3-layout::fixed-position clim3-layout::node clim3-layout::inner-node
    clim3-layout::leaf clim3-layout::2-node clim3-layout::3-node clim3-layout::tree
    clim3-text::row clim3-demo-shapes::canvas
    ;; Only the subclass for a flowing presentation is made by the stream.
    clim3-text::inline-line
    clim3-gadgets::part clim3-gadgets::decorated clim3-gadgets::box
    clim3-gadgets:text-control
    clim3-gadgets:choice clim3-gadgets:selection-mark clim3-gadgets:slider
    clim3-gadgets:split
    clim3-gadgets-default::bar clim3-gadgets-default::ditch
    clim3-gadgets-default::mark
    ;; Only made by layout under the wash, never by the client of UPDATE.
    clim3-gadgets::output-strip
    ;; It takes the place of another zone before the update is done.
    clim3-update::stand-in
    ;; Only layers contain these, and the client can not update a layer.
    clim3-ext:layer clim3-ext:floating clim3-ext:fitting-scroll
    clim3-gadgets:transient-layer clim3-gadgets::transient-zone
    clim3-gadgets::overflow-scroll clim3-gadgets::overflow-viewport
    clim3-gadgets::strip
    clim3-gadgets::menu-layer clim3-gadgets::bar-layer
    clim3-gadgets::option-layer clim3-presentation::drag-layer
    clim3-framebuffer::hint-layer
    clim3-gadgets::menu-panel clim3-gadgets::menu-entry
    clim3-gadgets::submenu-mark clim3-application::column
    clim3-application::return-mark
    clim3-application::following-pane
    ;; An application makes it once, and never while something is updated.
    clim3-application::display-pane
    ;; It is only there while something is asked for.
    clim3-application::interactor-field clim3:field clim3-application::dialog-field
    clim3-application::dialog-frame clim3-application::dialog-window
    clim3-application::picker-zone clim3-application::picker-button
    clim3-gadgets::overlay clim3-application::typein
    clim3-application::typein-pane clim3-application::typeout
    clim3-application::typeout-output
    clim3-application::possibility clim3-application::line-button
    clim3-application::more-names clim3-application::history-line
    clim3-application::edge-column))

(defun zone-classes-of-the-library ()
  (let ((classes '()))
    (labels ((walk (class)
               (unless (member class classes)
                 (push class classes)
                 (mapc #'walk (sb-mop:class-direct-subclasses class)))))
      (walk (find-class 'clim3:zone)))
    (remove (find-package '#:clim3-properties) (mapcar #'class-name classes)
            :key #'symbol-package)))

(defun zone-classes-of-the-kinds (variants)
  (let ((classes '()))
    (dolist (kind *update-kinds* classes)
      (dotimes (variant variants)
        (with-update-window (holder entry)
          (clim3:update
           holder
           (build-update
            (list* (update-kind-name kind) variant nil
                   (ecase (update-kind-arity kind)
                     (:none '())
                     (:one '((:text 0 nil)))
                     (:any (loop repeat 9 collect (list :text 0 nil)))))))
          (labels ((walk (zone)
                     (pushnew (class-name (class-of zone)) classes)
                     (clim3-ext:map-over-children #'walk zone)))
            (walk holder)))))))

;;; Every trial gives the same answer, and it takes a while to find.
(defvar *classes-of-the-kinds* nil)

(defproperty update.every-class-of-zones-is-tested ((variants (gen-member 6)))
    (:suite :clim3.properties.update :cost :window)
  (holds (null (set-difference (zone-classes-of-the-library)
                               (append (or *classes-of-the-kinds*
                                           (setf *classes-of-the-kinds*
                                                 (zone-classes-of-the-kinds
                                                  variants)))
                                       *abstract-zone-classes*)))))

;;; What the client did not describe survives. The model maps the number of an
;;; item to what the user has done to its row.

(defclass noted-zone (clim3:opaque clim3:focusable)
  ((%note :initform 0 :accessor note)
   (%number :initarg :number :reader noted-number)))

(defun zones-in (class zone)
  (let ((zones '()))
    (labels ((walk (zone)
               (when (typep zone class)
                 (push zone zones))
               (clim3-ext:map-over-children #'walk zone)))
      (walk zone))
    (nreverse zones)))

(defun update-row (number variant)
  (clim3:hbox*
   (make-instance 'noted-zone :number number :color (update-color variant)
                              :hsprawl (clim3-sprawl:sprawl 8 8 8))
   (clim3:brick 20 20 (clim3:scroll (clim3:brick 40 3000 (clim3:opaque
                                                         (update-color variant)))))
   (clim3-gadgets:radio-box (permuted (list 0 1 2) variant)
                            :on-change (teller number variant))
   (clim3-gadgets:button (update-text variant) (teller number variant))))

(defun update-rows (container numbers variant memo-p)
  (let ((rows (loop for number in numbers
                    collect (let ((number number))
                              (cond (memo-p
                                     (clim3:memo-zone (number (list number variant))
                                       (update-row number variant)))
                                    ((eq container :rows-with-keys)
                                     (update-row number variant))
                                    (t
                                     (clim3:keyed number (update-row number variant))))))))
    ;; An odd variant is a table with another alignment, which puts other zones
    ;; around the cells, or a tree of another class.
    (if (eq container :rows-with-keys)
        (clim3:table (mapcar #'list rows)
                     :row-zone (lambda (index)
                                 (clim3:keyed (nth index numbers) (clim3:sponge))))
        (funcall (update-kind-maker (find-update-kind container))
                 (if (member container '(:table :vtree))
                     (* 2 (floor variant 2))
                     variant)
                 rows))))

(defun row-of-number (holder number)
  (let ((zone (find number (zones-in 'noted-zone holder) :key #'noted-number)))
    (and zone (clim3-ext:parent zone))))

(defun row-part (class row)
  (first (zones-in class row)))

(defun update-operation-p (operation)
  (and (consp operation)
       (member (first operation) '(:show :scroll :note :focus :cursor :click))
       t))

(define-generator gen-update-operation () #'update-operation-p
  (frequency (6 (tuple :show (list (gen-integer-in 0 6) :max-length 6)
                       (gen-integer-in 0 5)))
             (2 (tuple :scroll (gen-integer-in 0 6) (gen-integer-in 1 250)))
             (2 (tuple :note (gen-integer-in 0 6) (gen-integer-in 1 9)))
             (2 (tuple :focus (gen-integer-in 0 6)))
             (2 (tuple :cursor (gen-integer-in 0 6) (gen-integer-in 1 2)))
             (2 (tuple :click (gen-integer-in 0 6)))))

(defstruct (updated-row (:conc-name updated-))
  zone (scroll 0) (note 0) (cursor 0))

(defun cursor-item (choice)
  (nth (clim3-gadgets::cursor choice) (clim3-gadgets:items choice)))

(defproperty update.state-stays-with-its-item
    ((container (gen-member :vbox :hbox :vtree :htree :flow :pile :bboard :table
                            :rows-with-keys :paragraph))
     (memo-p (gen-boolean))
     (operations (list (gen-update-operation) :max-length 20)))
    (:suite :clim3.properties.update :cost :stateful)
  (with-update-window (holder entry 900 700)
    (let ((model '()) (focused nil) (latest 0))
      (flet ((row (number) (cdr (assoc number model))))
        (dolist (operation (cons '(:show (0 1 2 3) 0) operations))
          (destructuring-bind (operator argument &optional value) operation
            (let ((row (and (integerp argument) (row argument))))
              (ecase operator
                (:show
                 (let ((numbers (remove-duplicates argument)))
                   (setf latest value)
                   (handler-bind ((clim3:missing-key #'error))
                     (clim3:update holder (update-rows container numbers value memo-p)))
                   (clim3-framebuffer:update-entry entry)
                   (check-update-hierarchy holder)
                   (setf model
                         (loop for number in numbers
                               for zone = (row-of-number holder number)
                               collect (cons number
                                             (or (row number)
                                                 (make-updated-row
                                                  :zone zone
                                                  :cursor (cursor-item
                                                           (row-part 'clim3-gadgets:radio-box
                                                                     zone)))))))
                   (unless (member focused numbers)
                     (setf focused nil))))
                (:scroll
                 (when row
                   (let ((child (clim3:children (row-part 'clim3:scroll
                                                          (updated-zone row)))))
                     (setf (clim3:vpos child) (- value)
                           (updated-scroll row) (- value)))))
                (:note
                 (when row
                   (setf (note (row-part 'noted-zone (updated-zone row))) value
                         (updated-note row) value)))
                (:focus
                 (when row
                   (clim3:focus (row-part 'noted-zone (updated-zone row)))
                   (setf focused argument)))
                (:cursor
                 (when row
                   (let ((choice (row-part 'clim3-gadgets:radio-box (updated-zone row))))
                     (setf (clim3-gadgets::cursor choice) value
                           (updated-cursor row) (cursor-item choice)))))
                (:click
                 (when row
                   (setf *update-told* '())
                   (let ((button (row-part 'clim3-gadgets:button (updated-zone row))))
                     (clim3-gadgets::clicked button :select))
                   (holds (equal *update-told* (list (list argument latest)))))))))
          (loop for (number . row) in model
                for zone = (row-of-number holder number)
                do (holds (eq zone (updated-zone row)) "the row ~D" number)
                   (holds (= (updated-note row) (note (row-part 'noted-zone zone))))
                   (holds (= (updated-scroll row)
                             (clim3:vpos (clim3:children (row-part 'clim3:scroll zone)))))
                   (holds (eql (updated-cursor row)
                               (cursor-item (row-part 'clim3-gadgets:radio-box zone)))))
          (let ((zone (clim3:focused-zone holder)))
            (holds (eql focused (and (typep zone 'noted-zone)
                                     (noted-number zone))))))))))

;;; An error leaves everything as it was, also what is remembered.

(define-condition update-failure (error) ())

(defproperty update.an-error-changes-nothing
    ((before (gen-update-zone 2)) (after (gen-update-zone 2))
     (kind (gen-member :form :duplicate-key :memo :warning)))
    (:suite :clim3.properties.update)
  ;; A memo with the same value does not make its zone again, so nothing fails.
  (when (and (eq kind :memo) (equal before after))
    (discard))
  (with-update-window (holder entry)
    (flet ((show (descriptor)
             (clim3:hbox* (clim3:memo-zone (:row descriptor) (build-update descriptor))
                          (make-instance 'noted-zone :number 1
                                                     :color (update-color 0)))))
      (clim3:update holder (show before))
      (clim3-framebuffer:update-entry entry)
      (setf (note (row-part 'noted-zone holder)) 7)
      (let ((zones (zones-in 'clim3:zone holder))
            (pixels (copy-pixels entry))
            (failed-p nil))
        (handler-case
            (clim3:update
             holder
             (ecase kind
               (:form (show after) (error 'update-failure))
               (:memo (clim3:hbox*
                       (clim3:memo-zone (:row after)
                         (clim3:memo-zone (:inner 1) (build-update after))
                         (error 'update-failure))))
               (:duplicate-key
                (clim3:hbox* (show before)
                             (clim3:vbox* (clim3:keyed 1 (clim3:brick 1 1))
                                          (clim3:keyed 1 (clim3:brick 1 1)))))
               (:warning
                (clim3:hbox*
                 (make-instance 'noted-zone :number 1 :color (update-color 0))
                 (clim3:memo-zone (:row before) (build-update before))
                 (progn (setf failed-p t) (clim3:brick 2 2))
                 (progn (error 'update-failure))))))
          (error () (setf failed-p t)))
        (holds failed-p)
        (holds (equal zones (zones-in 'clim3:zone holder)))
        (clim3-framebuffer:update-entry entry)
        (holds (null (first-difference pixels (copy-pixels entry))))
        (clim3:update holder (show before))
        (check-update-hierarchy holder)
        (holds (equal zones (zones-in 'clim3:zone holder)))
        (update-and-compare holder entry (lambda () (show after)))
        (holds (= 7 (note (row-part 'noted-zone holder))))))))

;;; MEMO-ZONE at two levels makes no visible difference, whether the values say
;;; that a zone has changed or not.

(defun build-memo-list (model)
  "MODEL is a list of elements of the form (NUMBER VARIANT . LEAVES), and each leaf
is a list of a number and a variant."
  (clim3:vbox
   (loop for (number variant . leaves) in model
         collect (let ((variant variant) (leaves leaves))
                   (clim3:memo-zone (number (list variant leaves))
                     (clim3:border variant
                                   (clim3:hbox
                                    (loop for (leaf variant) in leaves
                                          collect (let ((variant variant))
                                                    (clim3:memo-zone (leaf variant)
                                                      (update-text variant)))))))))))

(defun distinct-numbers (elements)
  (remove-duplicates elements :key #'first))

(define-generator gen-memo-list () #'listp
  (list (map (lambda (number variant leaves)
               (list* number variant (distinct-numbers leaves)))
             (gen-integer-in 0 4) (gen-integer-in 0 5)
             (list (tuple (gen-integer-in 0 4) (gen-integer-in 0 5)) :max-length 4))
        :max-length 5))

;;; The client keeps a zone that was made for an update that failed, and gives it
;;; to the next one.  TROUBLE says what is inside the kept zone: a zone from
;;; MEMO-ZONE that is on display, the same one while the next update also has it
;;; somewhere else, or two zones with the same key.
(defproperty update.a-failed-update-can-be-repeated
    ((trouble (gen-member :memo :memo-twice :duplicate-key))
     (container (gen-member :vbox :hbox :vtree :pile :flow :paragraph))
     (depth (gen-integer-in 0 2))
     (failures (gen-integer-in 1 3)))
    (:suite :clim3.properties.update)
  (let ((kept nil))
    (labels ((word (variant) (update-text variant))
             (memo () (clim3:memo-zone (:memo) (word 1)))
             (box (zones)
               (funcall (update-kind-maker (find-update-kind container)) 0 zones))
             (inside ()
               (let ((zone (box (if (eq trouble :duplicate-key)
                                    (list (clim3:keyed 1 (word 1))
                                          (clim3:keyed 1 (word 2)))
                                    (list (word 5) (memo))))))
                 (loop repeat depth do (setf zone (clim3:wrap zone)))
                 zone))
             (kept ()
               (when (null kept)
                 (setf kept (inside)))
               (clim3:memo-zone (:kept) kept))
             (fail ()
               (clim3:vbox* (clim3:keyed 1 (word 0)) (clim3:keyed 1 (word 0))))
             (signals-p (holder function)
               (handler-case (progn (clim3:update holder (funcall function)) nil)
                 (error () t))))
      (with-update-window (holder entry)
        (clim3:update holder (clim3:vbox* (memo)))
        (clim3-framebuffer:update-entry entry)
        (let ((pixels (copy-pixels entry))
              (memo (first (clim3:children (clim3:children holder)))))
          (flet ((check-unchanged ()
                   (clim3-framebuffer:update-entry entry)
                   (check-update-hierarchy holder)
                   (holds (null (first-difference (copy-pixels entry) pixels)))))
            (loop repeat failures
                  do (holds (signals-p holder
                                       (lambda ()
                                         (clim3:vbox* (kept) (fail)))))
                     (check-unchanged))
            (cond ((eq trouble :memo)
                   (loop repeat 2
                         do (clim3:update holder (clim3:vbox* (kept)))
                            (clim3-framebuffer:update-entry entry)
                            (check-update-hierarchy holder)
                            (holds (eq (clim3-ext:root-zone memo) holder)))
                   (holds (null (first-difference
                                 (copy-pixels entry)
                                 (fresh-pixels (lambda ()
                                                 (let ((zone (inside)))
                                                   (clim3:vbox* zone)))
                                               *update-width* *update-height*)))))
                  (t
                   (holds (signals-p holder
                                     (lambda ()
                                       (if (eq trouble :memo-twice)
                                           (clim3:vbox* (kept) (memo))
                                           (clim3:vbox* (kept))))))
                   (check-unchanged)))))))))

(defproperty update.memo-zones-are-like-new-ones
    ((models (list (gen-memo-list) :min-length 1 :max-length 6)))
    (:suite :clim3.properties.update)
  (with-update-window (holder entry)
    (dolist (model models)
      (update-and-compare holder entry
                          (lambda () (build-memo-list (distinct-numbers model)))))))

;;; Zones that the client keeps, such as the transcript of an application, are
;;; shown now and then, and are always themselves.

(defproperty update.kept-zones-stay-themselves
    ((steps (list (tuple (gen-member :vbox :hbox :vtree :pile :paragraph :nothing)
                         (gen-integer-in 0 5)
                         (list (gen-integer-in 0 2) :max-length 3))
                  :max-length 8)))
    (:suite :clim3.properties.update)
  (let ((kept (loop for number below 3
                    collect (make-instance 'noted-zone
                                           :number number :color (update-color number)
                                           :hsprawl (clim3-sprawl:sprawl 9 9 9)
                                           :vsprawl (clim3-sprawl:sprawl 9 9 9)))))
    (with-update-window (holder entry)
      (loop for (container variant numbers) in steps
            for shown = (if (eq container :nothing) '() (remove-duplicates numbers))
            do (clim3:update
                holder
                (if (eq container :nothing)
                    nil
                    (funcall (update-kind-maker (find-update-kind container)) variant
                             (loop for number in shown
                                   collect (let ((number number))
                                             (clim3:memo-zone (number variant)
                                               (nth number kept)))))))
               (clim3-framebuffer:update-entry entry)
               (check-update-hierarchy holder)
               (holds (equal (mapcar (lambda (number) (nth number kept)) shown)
                             (zones-in 'noted-zone holder)))))))

;;; During a capture, the slider belongs to the user.

(defproperty update.a-captured-zone-is-left-alone
    ((moves (list (tuple (gen-integer-in 0 159) (gen-integer-in 0 5)) :max-length 6))
     (last (gen-integer-in 0 5))
     (removed-p (gen-boolean)))
    (:suite :clim3.properties.update)
  (with-update-window (holder entry)
    (flet ((show (variant slider-p)
             (clim3:update
              holder
              (clim3:vbox*
               (clim3:brick 10 (1+ variant))
               (clim3:keyed :text (update-text variant))
               (if slider-p
                   (clim3:keyed :slider
                                (clim3-gadgets:slider :min 0 :max 100 :value variant
                                                      :on-change (teller :slider variant)))
                   (clim3:brick 1 1))))
             (clim3-framebuffer:update-entry entry)
             (check-update-hierarchy holder)))
      (show 0 t)
      (let ((slider (row-part 'clim3-gadgets:slider holder))
            (port (clim3-ext:parent holder)))
        (multiple-value-bind (hpos vpos) (zone-origin slider)
          (clim3-framebuffer:handle-pointer-position
           entry (+ hpos 30) (+ vpos (floor (clim3:height slider) 2)))
          (clim3-framebuffer:handle-button-press entry 1 0)
          (holds (eq slider (clim3:captured-zone port)))
          (loop for (position variant) in moves
                do (clim3-framebuffer:handle-pointer-position entry position (+ vpos 5))
                   (let ((value (clim3-gadgets:value slider)))
                     (show variant t)
                     (holds (eq slider (row-part 'clim3-gadgets:slider holder)))
                     (holds (eq slider (clim3:captured-zone port)))
                     (holds (eql value (clim3-gadgets:value slider)))
                     (holds (equal (update-word variant)
                                   (coerce (clim3-text:chars
                                            (row-part 'clim3-text:text holder))
                                           'string)))))
          (show last (not removed-p))
          (setf *update-told* '())
          (clim3-framebuffer:handle-button-release entry 1 0)
          (holds (null (clim3:captured-zone port)))
          (holds (subsetp *update-told* (list (list :slider last)) :test #'equal))
          (show last t)
          (holds (eql last (clim3-gadgets:value
                            (row-part 'clim3-gadgets:slider holder)))))))))

;;; A scaled zone, with another factor in each update.

(defun fail-for-missing-key (warning)
  "The harness traps errors, but not warnings."
  (error "~A" warning))

(defun scaled-origin (zone)
  "The exact position of ZONE in the window, in pixels."
  (loop with hpos = 0 with vpos = 0
        for parent = (clim3-ext:parent zone)
        while (clim3:zone-p parent)
        do (let ((scale (clim3-ext:child-scale parent)))
             (setf hpos (* scale (+ hpos (clim3:hpos zone)))
                   vpos (* scale (+ vpos (clim3:vpos zone)))
                   zone parent))
        finally (return (list hpos vpos))))

(defproperty update.scaled-zones-look-like-new-ones
    ((descriptor (gen-update-zone 2))
     (steps (list (tuple (gen-integer-in 0 5) (gen-update-edit)) :min-length 1 :max-length 5))
     (memo-p (gen-boolean)))
    (:suite :clim3.properties.update)
  (with-update-window (holder entry)
    (loop for (factor edit) in (cons '(0 (:nothing 0)) steps)
          do (setf descriptor (edit-update descriptor edit))
             (handler-bind ((clim3:missing-key #'fail-for-missing-key))
               (update-and-compare
                holder entry
                (lambda ()
                  (clim3:scaled (aref *update-factors* factor)
                                (if memo-p
                                    (clim3:memo-zone (:inside descriptor)
                                      (build-update descriptor))
                                    (build-update descriptor)))))))))

;;; They have the same pixels at scale 1, but not when they are enlarged.
(5am:test (update.a-hatch-is-not-a-tile :suite :clim3.properties.update)
  (let ((hatch (clim3:hatch :rising clim3:+black+)))
    (5am:is (clim3-ext:same-value-p hatch (clim3:hatch :rising clim3:+black+)))
    (5am:is (not (clim3-ext:same-value-p hatch (clim3:tile (clim3:pixels hatch)))))))

(defproperty update.another-factor-keeps-the-state
    ((factors (list (gen-integer-in 0 5) :min-length 1 :max-length 6))
     (scroll (gen-integer-in 1 250)) (noted (gen-integer-in 1 9))
     (cursor (gen-integer-in 1 2)) (memo-p (gen-boolean)))
    (:suite :clim3.properties.update)
  (with-update-window (holder entry 300 300)
    (let ((made 0))
      (flet ((show (factor)
               (handler-bind ((clim3:missing-key #'fail-for-missing-key))
                 (clim3:update
                  holder
                  (flet ((content () (incf made) (update-row 1 0)))
                    (clim3:scaled (aref *update-factors* factor)
                                  (if memo-p (clim3:memo-zone (:row) (content)) (content))))))
               (clim3-framebuffer:update-entry entry)
               (check-update-hierarchy holder)))
        (show 0)
        (let ((zones (zones-in 'clim3:zone holder))
              (note (row-part 'noted-zone holder))
              (scrolled (clim3:children (row-part 'clim3:scroll holder)))
              (choice (row-part 'clim3-gadgets:radio-box holder)))
          (setf (note note) noted
                (clim3:vpos scrolled) (- scroll)
                (clim3-gadgets::cursor choice) cursor)
          (clim3:focus note)
          (dolist (factor factors)
            (show factor)
            (holds (equal zones (zones-in 'clim3:zone holder)))
            (holds (= (aref *update-factors* factor) (clim3-ext:scale note)
                      (clim3-ext:scale scrolled)))
            (holds (= noted (note note)))
            (holds (= (- scroll) (clim3:vpos scrolled)))
            (holds (= cursor (clim3-gadgets::cursor choice)))
            (holds (eq note (clim3:focused-zone holder))))
          (holds (= made (if memo-p 1 (1+ (length factors))))))))))

(defproperty update.a-drag-goes-on-inside-a-scaled-zone
    ((moves (list (tuple (gen-integer-in 0 159) (gen-integer-in 0 5) (gen-integer-in 0 5))
                  :max-length 6))
     (first (gen-integer-in 0 5)) (last (gen-integer-in 0 5)))
    (:suite :clim3.properties.update)
  (with-update-window (holder entry)
    (flet ((make-zone (factor variant)
             (clim3:scaled
              (aref *update-factors* factor)
              (clim3:vbox*
               (clim3:brick 10 (1+ variant))
               (clim3:keyed :text (update-text variant))
               (clim3:keyed :slider
                            (clim3-gadgets:slider :min 0 :max 100 :value variant
                                                  :on-change (teller :slider variant)))))))
      (flet ((show (factor variant)
               (clim3:update holder (make-zone factor variant))
               (clim3-framebuffer:update-entry entry)
               (check-update-hierarchy holder)))
        (show first 0)
        (let* ((slider (row-part 'clim3-gadgets:slider holder))
               (port (clim3-ext:parent holder))
               (scale (clim3-ext:scale slider)))
          (multiple-value-bind (hpos vpos)
              (values-list (loop for size in (list 30 (floor (clim3:height slider) 2))
                                 for start in (scaled-origin slider)
                                 collect (floor (+ start (* scale size)))))
            (clim3-framebuffer:handle-pointer-position entry hpos vpos)
            (clim3-framebuffer:handle-button-press entry 1 0)
            (holds (eq slider (clim3:captured-zone port)))
            (loop for (position factor variant) in moves
                  do (clim3-framebuffer:handle-pointer-position entry position vpos)
                     (let ((value (clim3-gadgets:value slider)))
                       (show factor variant)
                       (holds (eq slider (row-part 'clim3-gadgets:slider holder)))
                       (holds (eq slider (clim3:captured-zone port)))
                       (holds (= (aref *update-factors* factor) (clim3-ext:scale slider)))
                       ;; The pointer rests where another value can be now.
                       (holds (<= 0 (clim3-gadgets:value slider) 100))
                       (when (= (aref *update-factors* factor) scale)
                         (holds (eql value (clim3-gadgets:value slider))))
                       (setf scale (aref *update-factors* factor))))
            (clim3-framebuffer:handle-button-release entry 1 0)
            (holds (null (clim3:captured-zone port)))
            (clim3-framebuffer:handle-pointer-leave entry)
            (clim3-framebuffer::set-focus entry nil)
            (update-and-compare holder entry (lambda () (make-zone last last)))
            (holds (eq slider (row-part 'clim3-gadgets:slider holder)))))))))

;;; The warning about keys: once for each zone whose children lose their state,
;;; and never when all have keys, when none has any state, or when none moves.

(defproperty update.missing-keys-are-reported-once
    ((numbers (list (gen-integer-in 0 6) :min-length 2 :max-length 6))
     (keys-p (gen-boolean))
     (noted (gen-integer-in 0 6))
     (seeds (list (gen-integer-in 0 200) :max-length 5)))
    (:suite :clim3.properties.update)
  (let ((numbers (remove-duplicates numbers))
        (expected-p nil)
        (warnings '()))
    (with-update-window (holder entry)
      (flet ((show (numbers)
               (handler-bind ((clim3:missing-key
                                (lambda (warning)
                                  (push warning warnings)
                                  (muffle-warning warning))))
                 (clim3:update
                  holder
                  (clim3:vbox
                   (loop for number in numbers
                         collect (let ((zone (make-instance 'noted-zone
                                                            :number number
                                                            :color (update-color 0))))
                                   (if keys-p (clim3:keyed number zone) zone))))))))
        (show numbers)
        (let ((state (find noted (zones-in 'noted-zone holder) :key #'noted-number))
              (shown numbers))
          (when state
            (setf (note state) 5))
          (dolist (seed seeds)
            (let ((new (permuted shown seed)))
              (when (and state (not keys-p)
                         (/= (position 5 (mapcar #'note (zones-in 'noted-zone holder)))
                             (position (noted-number state) new)))
                (setf expected-p t))
              (show new)
              (setf shown new))))
        (classify (if expected-p :warning :silence))
        (holds (= (length warnings) (if expected-p 1 0)))
        (when warnings
          (holds (eq (clim3:zone (first warnings)) (clim3:children holder))))))))

;;; What a zone has computed, and what only that zone can have, is no state that
;;; could end up in the wrong place.

(defproperty update.unused-zones-can-change-places
    ((descriptor (gen-update-zone 2)) (alike-p (gen-boolean)))
    (:suite :clim3.properties.update)
  (with-update-window (holder entry)
    (flet ((show (moved-p)
             (destructuring-bind (name variant key &rest children) descriptor
               (declare (ignore key))
               (flet ((make (variant)
                        (build-update (list* name variant nil children))))
                 (handler-bind ((clim3:missing-key #'fail-for-missing-key))
                   (clim3:update holder
                                 (cond ((and alike-p moved-p)
                                        (clim3:vbox* (make (mod (1+ variant) 6))
                                                     (make variant)))
                                       (alike-p
                                        (clim3:vbox* (make variant)))
                                       (moved-p
                                        (clim3:vbox* (clim3:brick 1 1) (make variant)))
                                       (t
                                        (clim3:vbox* (make variant)
                                                     (clim3:brick 1 1))))))))
             (clim3-framebuffer:update-entry entry)))
      (show nil)
      (show t))))

(5am:test (update.only-a-moved-view-has-state :suite :clim3.properties.update)
  (loop for (make position moved-p) in '((clim3:vscroll 0 nil)
                                         (clim3:vscroll 40 t)
                                         (clim3:following-vscroll :end nil)
                                         (clim3:following-vscroll 40 t)
                                         (clim3:following-vscroll 0 t))
        do (with-update-window (holder entry)
             (let ((warnings '()))
               (flet ((show (&rest children)
                        (handler-bind ((clim3:missing-key
                                         (lambda (warning)
                                           (push warning warnings)
                                           (muffle-warning warning))))
                          (clim3:update holder (clim3:vbox children)))
                        (clim3-framebuffer:update-entry entry))
                      (view () (funcall make (clim3:vbrick 2000 (clim3:brick 1 1)))))
                 (show (view) (clim3:brick 1 1))
                 (let* ((view (first (zones-in 'clim3:vscroll holder)))
                        (limit (clim3-ext:scroll-limit view :vertical)))
                   (5am:is (< 40 limit))
                   (clim3:scroll-to view nil (if (eq position :end) limit position)))
                 (clim3-framebuffer:update-entry entry)
                 (show (clim3:brick 1 1) (view))
                 (5am:is (eq moved-p (not (null warnings))) "~S at ~S" make position))))))

;;; The pointer rests somewhere. What it is on is highlighted in the same way as
;;; in a new window, and the highlight is gone when it leaves.

(defproperty update.highlights-follow-the-pointer
    ((descriptor (gen-update-zone 2))
     (hpos (gen-integer-in 0 159)) (vpos (gen-integer-in 0 119))
     (edits (list (gen-update-edit) :max-length 5)))
    (:suite :clim3.properties.update)
  (flet ((pointed-pixels (descriptor)
           (let ((zone (clim3:wrap (build-update descriptor))))
             (with-window (entry zone *update-width* *update-height*)
               (clim3-framebuffer:handle-pointer-position entry hpos vpos)
               (clim3-framebuffer:update-entry entry)
               (copy-pixels entry)))))
    (with-update-window (holder entry)
      (clim3-framebuffer:handle-pointer-position entry hpos vpos)
      (dolist (edit (cons '(:nothing 0) edits))
        (setf descriptor (edit-update descriptor edit))
        (clim3:update holder (build-update descriptor))
        (clim3-framebuffer:update-entry entry)
        ;; What has just come under the pointer can be highlighted now.
        (clim3-framebuffer:update-entry entry)
        (holds (null (first-difference (copy-pixels entry)
                                       (pointed-pixels descriptor)))))
      (clim3-framebuffer:handle-pointer-leave entry)
      (clim3-framebuffer:update-entry entry)
      (holds (null (first-difference
                    (copy-pixels entry)
                    (fresh-pixels (lambda () (build-update descriptor))
                                  *update-width* *update-height*)))))))

;;; The scroll zone of the live demos, with rows that come and go in updates.

(defun follow-edit-p (edit)
  (and (consp edit) (member (first edit) '(:add :remove :scroll)) t))

(define-generator gen-follow-edit () #'follow-edit-p
  (frequency (3 (tuple :add (gen-integer-in 1 4)))
             (2 (tuple :remove (gen-integer-in 1 3)))
             (2 (tuple :scroll (gen-integer-in 0 400)))))

(defproperty update.a-locked-view-does-not-move
    ((edits (list (gen-follow-edit) :max-length 12)))
    (:suite :clim3.properties.update)
  (let ((first 0) (last 12) (unseen 0))
    (flet ((show (holder)
             (clim3:update
              holder
              (let ((scroller (make-instance 'clim3-demo:follow-scroll)))
                (loop for number from first below last
                      do (clim3-demo::append-row
                          scroller
                          (clim3:keyed number
                                       (clim3:vbrick (+ 9 (mod (* 7 number) 11))
                                                     (make-instance 'noted-zone
                                                                    :number number
                                                                    :color (update-color 0))))))
                scroller)))
           (position-of (holder number)
             ;; A row that is not in the view does not have a position of its own.
             (let ((rows (clim3-demo::rows-of (clim3:children holder)))
                   (zone (find number (zones-in 'noted-zone holder)
                               :key #'noted-number)))
               (+ (clim3:vpos rows) (clim3:offset (clim3-ext:parent zone))))))
      (with-update-window (holder entry 80 60)
        (show holder)
        (clim3-framebuffer:update-entry entry)
        (let ((scroller (clim3:children holder)))
          (loop for (operator count) in edits
                do (let* ((following-p (clim3-demo::following-p scroller))
                          (old-first first)
                          (positions (loop for number from first below last
                                           collect (position-of holder number)))
                          (top (+ first (count-if #'minusp positions)))
                          (partial-p (and (> top first)
                                          (/= 0 (nth (- top first) positions))))
                          (top (if partial-p (1- top) top)))
                     (ecase operator
                       (:add (incf last count)
                        (unless following-p (incf unseen count)))
                       (:remove (setf first (min (1- last) (+ first count))))
                       (:scroll (setf (clim3:vpos (clim3-demo::rows-of scroller))
                                      (- count))
                        (when (clim3-demo::following-p scroller)
                          (setf unseen 0))))
                     (unless (eq operator :scroll)
                       (show holder)
                       (holds (eq scroller (clim3:children holder))))
                     (clim3-framebuffer:update-entry entry)
                     (cond ((clim3-demo::following-p scroller)
                            (setf unseen 0))
                           (t
                            (holds (= unseen (clim3-demo:unseen-count scroller)))))
                     (cond ((eq operator :scroll) nil)
                           (following-p
                            (holds (clim3-demo::following-p scroller)))
                           ((clim3-demo::following-p scroller)
                            (classify :reached-the-end))
                           (t
                            (classify :locked)
                            (holds (eql (position-of holder (max first top))
                                        (if (>= top first)
                                            (nth (- top old-first) positions)
                                            0))))))))))))

(defclass height-observer (clim3:wrap)
  ((notifications :initform 0 :accessor height-notifications)))

(defmethod clim3-ext:notify-child-vsprawl-changed :before
    (child (parent height-observer))
  (declare (ignore child))
  (incf (height-notifications parent)))

(defproperty update.a-change-of-both-sprawls-forgets-the-height-once
    ((width (gen-integer-in 51 75)))
    (:suite :clim3.properties.update)
  (let ((holder (make-instance 'height-observer)))
    (flet ((build (size spacing)
             (let ((flow (clim3:flow (list (clim3:brick 40 10) (clim3:brick 40 10))
                                     :vspacing spacing)))
               (setf (clim3:hsprawl flow) (clim3-sprawl:sprawl 0 size nil))
               flow)))
      (let ((old (clim3:update holder (build 50 1))))
        (holds (= 21 (clim3-sprawl:size (clim3-ext:vsprawl-for-width old 50))))
        (setf (height-notifications holder) 0)
        (holds (eq old (clim3:update holder (build width 2))))
        (holds (= 1 (height-notifications holder)))
        (holds (= 22 (clim3-sprawl:size (clim3-ext:vsprawl-for-width old 50))))))))

(defproperty update.a-flow-forgets-the-height-for-the-old-spacing
    ((width (gen-integer-in 40 79)) (gap (gen-integer-in 2 30)))
    (:suite :clim3.properties.update)
  (let ((holder (clim3:wrap)))
    (flet ((build (spacing)
             (let ((flow (clim3:flow (list (clim3:brick 40 10) (clim3:brick 40 10))
                                     :vspacing spacing)))
               (setf (clim3:hsprawl flow) (clim3-sprawl:sprawl 0 50 nil))
               flow))
           (height (zone)
             (clim3-sprawl:size (clim3-ext:vsprawl-for-width zone width))))
      (let ((old (clim3:update holder (build 1))))
        (holds (= 21 (height old)))
        (holds (= 21 (height holder)))
        (holds (eq old (clim3:update holder (build gap))))
        (holds (= (+ 20 gap) (height old) (height holder)))))))

(defclass described-wrap (clim3:wrap)
  ((data :initarg :data :reader wrap-data)))

(defproperty update.the-length-of-a-vector-is-part-of-the-description
    ((before (gen-integer-in 0 8)) (after (gen-integer-in 0 8)))
    (:suite :clim3.properties.update)
  (let ((holder (clim3:wrap)))
    (flet ((build (count)
             (make-instance 'described-wrap
                            :data (make-array 8 :initial-element 3 :fill-pointer count))))
      (let* ((old (clim3:update holder (build before)))
             (updated (clim3:update holder (build after))))
        (holds (eq old updated))
        (holds (= after (length (wrap-data updated))))))))

(defproperty update.a-description-can-be-circular
    ((prefix (gen-integer-in 0 8)) (period (gen-integer-in 1 8)))
    (:suite :clim3.properties.update)
  (let ((holder (clim3:wrap)))
    (flet ((build ()
             (let ((data (make-list (+ prefix period) :initial-element 1)))
               (setf (cdr (last data)) (nthcdr prefix data))
               (make-instance 'described-wrap :data data))))
      (let* ((old (clim3:update holder (build)))
             (updated (clim3:update holder (build)))
             (data (wrap-data updated)))
        (holds (eq old updated))
        (holds (eq (nthcdr prefix data) (nthcdr (+ prefix period) data)))))))

(defun successor-element (kind old new)
  (ecase kind
    (:zone new)
    (:old old)
    (:atom :plain)))

(defun expected-successor-element (kind old new)
  (declare (ignore new))
  (ecase kind
    (:zone old)
    (:old old)
    (:atom :plain)))

(defproperty update.successor-finds-the-last-zone-of-a-long-list
    ((prefix (gen-integer-in 990 1040)) (kind (gen-member :proper :dotted :circular)))
    (:suite :clim3.properties.update)
  (let* ((old (clim3:sponge))
         (new (clim3:sponge))
         (list (make-list prefix))
         (tail (ecase kind
                 (:proper (list new))
                 (:dotted new)
                 (:circular (cons new (nthcdr (floor prefix 2) list))))))
    (setf (clim3-update::partner new) old
          (cdr (last list)) tail)
    (let* ((result (clim3-ext:successor list))
           (end (nthcdr prefix result)))
      (holds (eq old (if (eq kind :dotted) end (car end))))
      (when (eq kind :circular)
        (holds (eq (cdr end) (nthcdr (floor prefix 2) result)))))))

(defproperty update.successor-replaces-zones-in-sequences
    ((vector-kind (gen-member :simple :adjustable :fill-pointer
                              :adjustable-fill-pointer :displaced))
     (items (list (gen-member :zone :atom) :min-length 1 :max-length 8))
     (tail-kind (gen-member :nil :atom :zone :cycle))
     (cycle-start (gen-integer-in 0 7)))
    (:suite :clim3.properties.update)
  (let* ((old (clim3:sponge))
         (new (clim3:sponge))
         (elements (loop for kind in items collect (successor-element kind old new)))
         (expected (loop for kind in items
                         collect (expected-successor-element kind old new)))
         (has-zone-p (member :zone items)))
    (setf (clim3-update::partner new) old)
    ;; Vectors of every kind.
    (let* ((backing (when (eq vector-kind :displaced)
                      (coerce (cons :before elements) 'vector)))
           (vector (ecase vector-kind
                     (:simple (coerce elements 'simple-vector))
                     (:adjustable (make-array (length elements)
                                              :adjustable t :initial-contents elements))
                     (:fill-pointer
                      (let ((v (make-array (+ (length elements) 3) :fill-pointer 0)))
                        (dolist (e elements v) (vector-push e v))))
                     (:adjustable-fill-pointer
                      (let ((v (make-array (+ (length elements) 2)
                                           :adjustable t :fill-pointer 0)))
                        (dolist (e elements v) (vector-push e v))))
                     (:displaced
                      (make-array (length elements)
                                  :displaced-to backing :displaced-index-offset 1))))
           (result (clim3-ext:successor vector)))
      (holds (= (length result) (length elements)))
      (holds (equal (coerce result 'list) expected))
      (if has-zone-p
          (ecase vector-kind
            (:simple (holds (typep result 'simple-vector)))
            (:adjustable
             (holds (adjustable-array-p result))
             (holds (not (array-has-fill-pointer-p result))))
            (:fill-pointer
             (holds (eq (adjustable-array-p result) (adjustable-array-p vector)))
             (holds (array-has-fill-pointer-p result))
             (holds (= (fill-pointer result) (length elements)))
             (holds (= (array-dimension result 0) (array-dimension vector 0))))
            (:adjustable-fill-pointer
             (holds (adjustable-array-p result))
             (holds (array-has-fill-pointer-p result))
             (holds (= (fill-pointer result) (length elements)))
             (holds (= (array-dimension result 0) (array-dimension vector 0))))
            (:displaced
             (holds (equal (coerce backing 'list) (cons :before elements)))))
          (holds (eq result vector))))
    ;; Specialized vectors stay untouched.
    (let ((text "plain")
          (bytes (make-array 3 :element-type '(unsigned-byte 8) :initial-element 7)))
      (holds (eq text (clim3-ext:successor text)))
      (holds (eq bytes (clim3-ext:successor bytes))))
    ;; Proper, dotted, and circular lists.
    (let* ((cells (loop for element in elements collect (cons element nil)))
           (entry (nth (mod cycle-start (length cells)) cells)))
      (loop for (a b) on cells while b do (setf (cdr a) b))
      (setf (cdr (car (last cells)))
            (ecase tail-kind
              (:nil nil)
              (:atom :end)
              (:zone new)
              (:cycle entry)))
      (let* ((list (first cells))
             (result (clim3-ext:successor list)))
        (ecase tail-kind
          ((:nil :atom :zone)
           (let ((expected-tail (ecase tail-kind
                                  (:nil nil)
                                  (:atom :end)
                                  (:zone old)))
                 (rest result))
             (dolist (want expected)
               (holds (consp rest))
               (holds (eq (car rest) want))
               (setf rest (cdr rest)))
             (holds (eq rest expected-tail))))
          (:cycle
           (if has-zone-p
               (let ((seen '())
                     (rest result))
                 (dolist (want expected)
                   (holds (consp rest))
                   (holds (eq (car rest) want))
                   (push rest seen)
                   (setf rest (cdr rest)))
                 (let ((copied (nreverse seen)))
                   (holds (eq rest (nth (mod cycle-start (length cells)) copied)))))
               (holds (eq result list)))))))))

(defproperty update.memo-stand-in-keeps-position-in-new-bboard
    ((initial-parent (gen-member :bboard :vbox))
     (h1 (gen-integer-in 0 30)) (v1 (gen-integer-in 0 30))
     (h2 (gen-integer-in 0 30)) (v2 (gen-integer-in 0 30))
     (depth (gen-integer-in -2 2))
     (new-bboard-p (gen-boolean)))
    (:suite :clim3.properties.update)
  (flet ((placed (zone hpos vpos d)
           (setf (clim3-ext:hpos zone) hpos
                 (clim3-ext:vpos zone) vpos
                 (clim3:depth zone) d)
           zone)
         (make-square ()
           (clim3:brick 12 12 (clim3:opaque (update-color 0)))))
    (with-update-window (holder entry 80 80)
      (clim3:update
       holder
       (ecase initial-parent
         (:bboard
          (clim3:bboard* (placed (clim3:memo-zone (:item 1) (make-square)) h1 v1 0)))
         (:vbox
          (clim3:vbox* (clim3:brick 10 20)
                       (clim3:memo-zone (:item 1) (make-square))))))
      (clim3-framebuffer:update-entry entry)
      (let ((original (first (last (clim3:children (clim3:child holder))))))
        (clim3:update
         holder
         (let ((board (clim3:bboard*
                       (placed (clim3:memo-zone (:item 1) (make-square)) h2 v2 depth)
                       (placed (clim3:brick 12 12 (clim3:opaque (update-color 1)))
                               h2 v2 0))))
           (if new-bboard-p (clim3:keyed :fresh board) board)))
        (clim3-framebuffer:update-entry entry)
        (let ((reused (first (clim3:children (clim3:child holder)))))
          (holds (eq reused original))
          (holds (= (clim3:hpos reused) h2))
          (holds (= (clim3:vpos reused) v2))
          (holds (= (clim3:depth reused) depth))
          (holds (null (first-difference
                        (copy-pixels entry)
                        (fresh-pixels
                         (lambda ()
                           (clim3:bboard*
                            (placed (make-square) h2 v2 depth)
                            (placed (clim3:brick 12 12 (clim3:opaque (update-color 1)))
                                    h2 v2 0)))
                         80 80)))))))))
