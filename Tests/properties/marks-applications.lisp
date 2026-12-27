(cl:in-package #:clim3-properties)

;;; Applications that declare nothing and make their classes as they like. Which
;;; functions there are to override is not listed here, but read from the code: every
;;; generic function that a method for the display calls, however indirectly.

(defun method-code (method)
  (let ((function (sb-mop:method-function method)))
    (or (and (typep function 'sb-pcl::%method-function)
             (sb-pcl::%method-function-fast-function function))
        function)))

(defun called-names (function)
  (let* ((code (sb-kernel:fun-code-header (sb-kernel:%fun-fun function)))
         (constants (loop for index from sb-vm:code-constants-offset
                            below (sb-kernel:code-header-words code)
                          collect (sb-kernel:code-header-ref code index)))
         (linked (loop for index in (sb-c:unpack-code-fixup-locs
                                     (sb-vm::%code-fixups code))
                       collect (sb-vm::linkage-addr->name index :index))))
    (loop for object in (append constants linked)
          for name = (if (sb-kernel:fdefn-p object) (sb-kernel:fdefn-name object) object)
          when (and (or (and name (symbolp name))
                        (typep name '(cons (eql setf) (cons symbol null))))
                    (fboundp name))
            collect name)))

(defun library-name-p (name)
  (let ((package (symbol-package (if (consp name) (second name) name))))
    (and package
         (not (eq package (find-package '#:clim3-properties)))
         (alexandria:starts-with-subseq "CLIM3" (package-name package)))))

(defparameter *not-for-applications*
  '(clim3-zone::marks clim3-zone::node clim3-zone::first-listed clim3-zone::next-listed
    clim3-zone::previous-listed clim3-ext:parent clim3-ext:client
    clim3-ext:note-changed clim3-ext:changes-noted-p
    clim3-text::line-spacing)
  "The marks themselves, what tells the port where a zone is, and what a paragraph
remembers together with the places of its lines.")

(defun find-overridable-functions ()
  "The names of all generic functions of the library that are called for the display."
  (let ((seen (make-hash-table :test #'equal)) (result '())
        (waiting (list 'clim3-ext:paint 'clim3-ext:appearance 'clim3-ext:child-scale)))
    (dolist (function (append clim3-zone::*display-functions*
                              clim3-zone::*child-functions*))
      (pushnew (sb-mop:generic-function-name function) waiting :test #'equal))
    (loop until (null waiting)
          do (let ((name (pop waiting)))
               (unless (or (gethash name seen) (not (library-name-p name))
                           (macro-function (if (consp name) (second name) name)))
                 (setf (gethash name seen) t)
                 (let ((function (fdefinition name)))
                   (cond ((typep function 'generic-function)
                          (unless (member (if (consp name) (second name) name)
                                          *not-for-applications*)
                            (push name result))
                          (dolist (method (sb-mop:generic-function-methods function))
                            (setf waiting (append (called-names (method-code method))
                                                  waiting))))
                         (t
                          (setf waiting (append (called-names function) waiting))))))))
    (sort result #'string< :key #'prin1-to-string)))

(defvar *overridable-functions* nil)

(defun overridable-functions ()
  (or *overridable-functions*
      (setf *overridable-functions* (find-overridable-functions))))

(defun overridable-places (class &key (names (overridable-functions)))
  "Elements (NAME . POSITION), for the arguments that have a method for CLASS."
  (loop with precedence-list = (remove (find-class 't)
                                       (sb-mop:class-precedence-list class))
        for name in names
        append (loop with function = (fdefinition name)
                     with count = (length (sb-mop:generic-function-argument-precedence-order
                                           function))
                     for position below count
                     when (some (lambda (method)
                                  (member (nth position
                                               (sb-mop:method-specializers method))
                                          precedence-list))
                                (sb-mop:generic-function-methods function))
                       collect (cons name position))))

;;; What an application answers instead

(defun outside-p () (oddp *outside*))

(defun other-value (value)
  "VALUE, or something else of the same type if the outside says so."
  (if (not (outside-p))
      value
      (typecase value
        (boolean (not value))
        ((real 0 1) (- 1 value))
        (integer (+ value 5))
        (clim3:color clim3:+blue+)
        ((cons clim3:zone) (rest value))
        ((array (unsigned-byte 32) (* *))
         (let ((copy (alexandria:copy-array value)))
           (dotimes (index (array-total-size copy) copy)
             (setf (row-major-aref copy index)
                   (logxor #xffffff (row-major-aref copy index))))))
        (clim3:text-style (clim3:make-text-style :sans :bold 20))
        (string (reverse value))
        (function (constantly (clim3:rectangle-path 0 0 5 5)))
        (t value))))

(defparameter *mapping-functions*
  '(clim3-ext:map-over-children clim3-ext:map-over-children-top-to-bottom
    clim3-ext:map-over-children-bottom-to-top)
  "They have the same children, so whoever overrides one overrides all.")

(defvar *application-classes* (make-hash-table :test #'equal))

(defvar *application-count* 0)

(defun parameter-names (function)
  (loop for index below (length (sb-mop:generic-function-argument-precedence-order
                                 function))
        collect (alexandria:format-symbol '#:clim3-properties "ARGUMENT-~D" index)))

(defun optional-parameters (function)
  (loop for parameter in (rest (member '&optional
                                       (sb-mop:generic-function-lambda-list function)))
        until (member parameter lambda-list-keywords)
        collect (gensym "OPTIONAL")))

(defun application-methods (specializer name position typed-p)
  "The forms of the methods of an application for the function NAME, which answer
something else. If TYPED-P is true, they are also specialized to the other arguments."
  (let* ((parameters (parameter-names (fdefinition name)))
         (zone (nth position parameters))
         (function-p (member name *mapping-functions*))
         (required
           (loop for parameter in parameters
                 for index from 0
                 collect (cond ((= index position) (list parameter specializer))
                               ((not typed-p) parameter)
                               (function-p (list parameter 'function))
                               ((and (consp name) (zerop index))
                                (list parameter 'real))
                               (t parameter)))))
    (loop for name in (if function-p *mapping-functions* (list name))
          for function = (fdefinition name)
          for optional = (optional-parameters function)
          for rest = (if (intersection '(&rest &key)
                                       (sb-mop:generic-function-lambda-list function))
                         '(others)
                         '())
          collect
            `(defmethod ,name :around (,@required
                                       ,@(when optional (cons '&optional optional))
                                       ,@(when rest (cons '&rest rest)))
               (declare (ignore ,@optional ,@rest))
               ,(cond (function-p
                       `(let ((skipped-p (not (outside-p))))
                          (call-next-method
                           (lambda (child)
                             (if skipped-p
                                 (funcall ,(first parameters) child)
                                 (setf skipped-p t)))
                           ,zone)))
                      ((member (alexandria:ensure-list name)
                               '((setf clim3-ext:hpos) (setf clim3-ext:vpos)
                                 (setf clim3:hpos) (setf clim3:vpos))
                               :test #'equal)
                       `(call-next-method (if (outside-p)
                                              (+ ,(first parameters) 4)
                                              ,(first parameters))
                                          ,zone))
                      ((consp name)
                       `(multiple-value-prog1 (call-next-method)
                          (when (and (outside-p) (typep ,zone 'clim3:standard-zone))
                            (setf (clim3-ext:hpos ,zone) 4))))
                      ;; To say yes when it is not so is an error.
                      ((member name '(clim3-ext:covers-p clim3-color:solid-ink-p))
                       `(and (call-next-method) (not (outside-p))))
                      (t
                       `(other-value (call-next-method))))))))

(defun define-now (form)
  ;; mallet:suppress no-eval -- an application can define things at any time
  (eval form))

(defun application-class (base name position typed-p)
  "A CONS of a subclass of BASE and of its methods on the function NAME, which are
there only during CALL-WITH-METHODS."
  (alexandria:ensure-gethash
   (list base name position typed-p) *application-classes*
   (let ((class-name (alexandria:format-symbol '#:clim3-properties "~A-WITH-~A-~D"
                                               (class-name base) name
                                               (incf *application-count*))))
     (define-now `(defclass ,class-name (,(class-name base)) ()))
     (cons (find-class class-name)
           (loop for form in (application-methods class-name name position typed-p)
                 for method = (define-now form)
                 do (remove-method (sb-mop:method-generic-function method) method)
                 collect (cons (fdefinition (second form)) method))))))

(defun call-with-methods (methods function)
  "Call FUNCTION while the generic functions in METHODS have the methods there."
  (unwind-protect
       (progn (loop for (generic-function . method) in methods
                    do (add-method generic-function method))
              (funcall function))
    (loop for (generic-function . method) in methods
          do (remove-method generic-function method))))

(defun call-with-methods-for-object (object name position typed-p function)
  "Call FUNCTION while OBJECT alone has methods of its own on the function NAME."
  (let ((methods '()))
    (unwind-protect
         (progn
           (dolist (form (application-methods `(eql ,object) name position typed-p))
             (push (define-now form) methods))
           (funcall function))
      (dolist (method methods)
        (remove-method (sb-mop:method-generic-function method) method)))))

;;; What an application makes its classes from

(defun two-tiles (&optional (color 1))
  (clim3:vbox* (color-tile color 20 9) (color-tile (+ color 1) 20 9)))

(defun pixel-square (size color)
  (make-array (list size size) :element-type '(unsigned-byte 32) :initial-element color))

(defparameter *application-specimens*
  (list
   (list :opaque (lambda () (clim3:opaque clim3:+red+)))
   (list :translucent (lambda () (clim3:translucent clim3:+red+ 1/2)))
   (list :solid-translucent (lambda () (clim3:translucent clim3:+red+ 1)))
   (list :text-field (lambda () (clim3-gadgets:text-field :value "Field"))
         (lambda (field) (clim3:brick 60 20 field)))
   (list :masked (lambda ()
                   (clim3:masked clim3:+red+
                                 (make-array '(9 9) :element-type 'double-float
                                                    :initial-element 0.5d0))))
   (list :image (lambda () (clim3:image (pixel-square 9 #xff205080))))
   (list :figure (lambda ()
                   (clim3:figure (lambda (width height)
                                   (clim3:rectangle-path 0 0 (/ width 2) height))
                                 :ink clim3:+red+)))
   (list :text (lambda () (clim3-gadgets:text "Text")))
   (list :paragraph (lambda () (clim3:paragraph "Some words")))
   (list :wrap (lambda () (clim3:wrap (two-tiles))))
   (list :pile (lambda () (clim3:pile* (color-tile 1 9 9) (color-tile 2 20 20))))
   (list :vbox #'two-tiles)
   (list :border (lambda () (clim3:border 2 (two-tiles))))
   (list :scaled (lambda () (clim3:scaled 1 (two-tiles))))
   (list :scroll (lambda () (clim3:brick 20 9 (clim3:vscroll (two-tiles)))))
   (list :outline (lambda () (clim3:brick 20 9 (clim3-gadgets:outline :thickness 2))))
   (list :button (lambda () (clim3-gadgets:button (color-tile 1) (constantly nil))))
   (list :color (lambda () (clim3:make-color 1 0 1/2))
         (lambda (color) (clim3:brick 20 9 (clim3:opaque color))))
   (list :tile (lambda () (clim3:tile (pixel-square 4 #xff00ff00)))
         (lambda (tile) (clim3:brick 20 9 (clim3:opaque tile))))
   (list :pixel (lambda () (clim3:make-pixel clim3:+red+ 1/2))
         (lambda (pixel) (clim3:brick 20 9 (clim3:opaque pixel))))
   (list :color-in-a-text (lambda () (clim3:make-color 1 0 1/2))
         (lambda (color)
           (clim3:paragraph "Word" :color color)))
   (list :text-style (lambda ()
                       (make-instance 'clim3:text-style :family :sans :face :roman
                                                        :size 11))
         (lambda (style) (clim3-text:text "Text" style clim3:+black+)))
   (list :theme (lambda ()
                  (setf clim3-gadgets:*theme*
                        (make-instance 'clim3-gadgets-default::theme)))
         (lambda (theme)
           (declare (ignore theme))
           (clim3:hbox* (clim3:brick 9 9 (clim3-gadgets:raise))
                        (clim3:brick 9 9 (clim3-gadgets:outline))
                        (clim3:brick 60 20 (clim3-gadgets:text-field :value "Field"))))))
  "A name, a function that makes something of the library, and one that shows it.")

(defun chosen-place (object choice &rest arguments)
  (let ((places (apply #'overridable-places (class-of object) arguments)))
    (nth (mod choice (length places)) places)))

(defun exported-name-p (name)
  (let ((symbol (if (consp name) (second name) name)))
    (eq (nth-value 1 (find-symbol (symbol-name symbol) (symbol-package symbol)))
        :external)))

(defun call-with-application-zone (name choice typed-p function)
  "Call FUNCTION with something of the library as an instance of a class that overrides
one function, in a zone, and with the name of the function overridden."
  (destructuring-bind (maker &optional (shower #'identity))
      (rest (assoc name *application-specimens*))
    (let* ((object (funcall maker))
           (place (chosen-place object choice)))
      (destructuring-bind (class . methods)
          (application-class (class-of object) (car place) (cdr place) typed-p)
        (call-with-methods
         methods
         (lambda ()
           (change-class object class)
           (funcall function (funcall shower object) (car place))))))))

(defparameter *application-places*
  (list (list :wrap #'clim3:wrap)
        (list :vbox (lambda (zone) (clim3:vbox* zone (color-tile 0))))
        (list :bboard #'clim3:bboard*)
        (list :before-another (lambda (zone) (clim3:pile* zone (color-tile 3 30 30))))
        (list :behind-another (lambda (zone) (clim3:pile* (color-tile 3 30 30) zone)))
        (list :hsnug #'clim3:hsnug)
        (list :scroll #'clim3:vscroll)
        (list :tree (lambda (zone)
                      (let ((tree (clim3:vtree)))
                        (clim3:insert-zone tree zone 0)
                        tree)))
        (list :on-a-baseline (lambda (zone)
                               (clim3:bboard* (clim3:at 0 25 zone :valign :baseline))))
        (list :on-a-baseline-in-a-tree
              (lambda (zone)
                (let ((tree (clim3:vtree)))
                  (clim3:insert-zone tree (clim3:at 0 25 zone :valign :baseline) 0)
                  tree)))
        (list :on-a-baseline-in-a-scroller
              (lambda (zone) (clim3:vscroll (clim3:at 0 0 zone :valign :baseline))))
        (list :outside-the-window
              (lambda (zone)
                (let ((place (clim3:brick 20 20 zone)))
                  (setf (clim3:hpos place) 1000)
                  (clim3:bboard* place))))))

(defun shown-and-complete (root changes)
  "What a window with ROOT shows after CHANGES, and after a complete update. If the
application makes an update impossible, return NIL."
  (handler-case
      (call-with-marks-window
       (clim3:wrap root)
       (lambda (entry)
         (dolist (change changes)
           (funcall change entry)
           (clim3-framebuffer:update-entry entry))
         (let ((shown (copy-pixels entry)))
           (list shown (complete-pixels entry)))))
    (error () nil)))

(defproperty marks.applications-can-override-anything
    ((specimen (apply #'gen-member (mapcar #'first *application-specimens*)))
     (choice (gen-integer-in 0 9999))
     (typed-p (gen-boolean))
     (place (apply #'gen-member (mapcar #'first *application-places*)))
     (outside (list (gen-integer-in 0 3) :min-length 1 :max-length 3)))
    (:suite :clim3.properties.marks)
  "An application need not know that there are marks."
  (let ((*outside* 0)
        (clim3-gadgets:*theme* clim3-gadgets:*theme*))
    (call-with-application-zone
     specimen choice typed-p
     (lambda (zone function)
       (let ((results (shown-and-complete
                       (funcall (second (assoc place *application-places*)) zone)
                       (mapcar #'set-outside outside))))
         (classify (if results :shown :impossible))
         (when results
           (holds (equalp (first results) (second results))
                  "~S overrides ~S" specimen function)))))))

(defun methods-for-the-display ()
  (loop for name in (overridable-functions)
        collect (length (sb-mop:generic-function-methods (fdefinition name)))))

(5am:def-test marks.applications-can-have-a-method-for-each-function
    (:suite :clim3.properties.marks)
  "Whichever function the property above chooses, its method can be defined."
  (let ((defined '()))
    (loop for (nil maker) in *application-specimens*
          for class = (class-of (funcall maker))
          do (loop for (name . position) in (overridable-places class)
                   do (unless (member name defined :test #'equal)
                        (application-class class name position t)
                        (push name defined))))
    (5am:is (member 'clim3-gadgets::reveal-caret defined))
    (5am:is (member '(setf clim3-ext:width) defined :test #'equal))))

(defproperty marks.applications-leave-no-methods
    ((specimen (apply #'gen-member (mapcar #'first *application-specimens*)))
     (choice (gen-integer-in 0 9999)) (typed-p (gen-boolean)))
    (:suite :clim3.properties.marks)
  "What runs later in this image is tested with the methods of the library alone."
  (let ((clim3-gadgets:*theme* clim3-gadgets:*theme*)
        (before (methods-for-the-display)))
    (call-with-application-zone specimen choice typed-p (constantly nil))
    (holds (equal (methods-for-the-display) before))
    (holds (clim3-framebuffer::glyphs-together-p (make-instance 'mask-port)))))

(defun holds-with-methods-for-object (object shower place typed-p outside)
  (let ((results (call-with-methods-for-object
                  object (car place) (cdr place) typed-p
                  (lambda ()
                    (shown-and-complete (clim3:wrap (funcall shower object))
                                        (mapcar #'set-outside outside))))))
    (classify (if results :shown :impossible))
    (when results
      (holds (equalp (first results) (second results))
             "~S overrides ~S" (class-of object) (car place)))))

(defproperty marks.applications-can-override-anything-for-one-object
    ((specimen (apply #'gen-member (mapcar #'first *application-specimens*)))
     (choice (gen-integer-in 0 9999))
     (typed-p (gen-boolean))
     (outside (list (gen-integer-in 0 3) :min-length 1 :max-length 3)))
    (:suite :clim3.properties.marks)
  "A method can also be for one object of a class of the library."
  (let ((*outside* 0)
        (clim3-gadgets:*theme* clim3-gadgets:*theme*))
    (destructuring-bind (maker &optional (shower #'identity))
        (rest (assoc specimen *application-specimens*))
      (let* ((object (funcall maker))
             (place (chosen-place object choice
                                  :names (remove-if-not #'exported-name-p
                                                        (overridable-functions)))))
        (holds-with-methods-for-object object shower place typed-p outside)))))

(defproperty marks.methods-for-one-object-are-noticed
    ((case (gen-member '(:opaque clim3:ink 0)
                       '(:color clim3:red 0)
                       '(:color-in-a-text clim3:red 0)
                       '(:text-style clim3:size 0)
                       '(:image clim3:pixels 0)
                       '(:tile clim3-color:tile-part 0)
                       '(:pile (setf clim3-ext:height) 1)
                       '(:opaque (setf clim3-ext:width) 1))))
    (:suite :clim3.properties.marks)
  (let ((*outside* 0))
    (destructuring-bind (specimen name position) case
      (destructuring-bind (maker &optional (shower #'identity))
          (rest (assoc specimen *application-specimens*))
        (holds-with-methods-for-object (funcall maker) shower (cons name position)
                                       nil '(1))))))

;;; Scales that an application chooses

(defclass scales-its-child (clim3:wrap) ())
(defmethod clim3-ext:child-scale ((zone scales-its-child)) *outside*)

(defclass chooses-any-factor (clim3:scaled) ())
(defmethod clim3:scale-factor ((zone chooses-any-factor)) *outside*)

(defproperty marks.scales-of-applications-are-noticed
    ((class (gen-member 'scales-its-child 'chooses-any-factor))
     (scales (list (gen-integer-in 1 6) :min-length 1 :max-length 3))
     (size (gen-integer-in 4 20)) (child-size (gen-integer-in 1 4)))
    (:suite :clim3.properties.marks)
  (let ((*outside* 1))
    (destructuring-bind (shown complete)
        (shown-and-complete
         (clim3:bboard*
          (clim3:brick size size
                       (make-instance class
                         :child (clim3:bboard*
                                 (clim3:brick child-size child-size
                                              (clim3:opaque clim3:+red+))))))
         (mapcar #'set-outside scales))
      (holds (equalp shown complete)))))

;;; Gadgets and canvases that an application updates and operates

(defclass canvas (clim3:wrap)
  ((%draw :initarg :draw :reader draw))
  (:default-initargs :hsprawl (clim3-sprawl:sprawl 20 20 20)
                     :vsprawl (clim3-sprawl:sprawl 9 9 9)))

(defmethod clim3-ext:paint ((zone canvas))
  (funcall (draw zone))
  (call-next-method))

(defclass lamp (clim3-gadgets::part) ())

(defmethod clim3-ext:paint ((zone lamp))
  (clim3:paint-opaque (if (clim3-gadgets:enabled-p (clim3-gadgets::gadget zone))
                          clim3:+green+
                          clim3:+red+)))

(defclass lamp-gadget (clim3:pile clim3-gadgets:gadget) ()
  (:default-initargs :hsprawl (clim3-sprawl:sprawl 20 20 20)
                     :vsprawl (clim3-sprawl:sprawl 9 9 9)))

(defun make-lamp ()
  (let ((gadget (make-instance 'lamp-gadget)))
    (setf (clim3:children gadget) (list (make-instance 'lamp :gadget gadget)))
    gadget))

(defclass attentive-box (clim3:wrap clim3:clickable) ())

(defun reaction (choice)
  "Two functions, and a command that is not available."
  (case choice
    (0 (lambda (&rest arguments) (declare (ignore arguments)) 0))
    (1 (lambda (&rest arguments) (declare (ignore arguments)) 1))
    (t 'no-such-command)))

(defun integer-context ()
  (list (make-instance 'clim3:input-context :type (clim3:ptype 'integer) :tag nil)))

(defun operated-box (action on-change color)
  (let ((box (make-instance 'attentive-box
               :child (clim3:vbox*
                       (clim3:brick 20 9 (clim3:opaque clim3:+white+))
                       (clim3-gadgets:button (color-tile 1) (reaction action))
                       (clim3-gadgets:toggle (color-tile 2)
                                             :on-change (reaction on-change))
                       (make-instance 'canvas
                         :draw (lambda ()
                                 (clim3:paint-opaque (aref *zone-colors* color))))
                       (make-lamp)))))
    (clim3:attention box)
    box))

(defun operation-p (operation)
  (and (consp operation)
       (member (first operation)
               '(:idle :press :release :update :enable :react))
       t))

(define-generator gen-gadget-operation () #'operation-p
  (frequency (2 (tuple :idle))
             (3 (tuple :press))
             (3 (tuple :release))
             (6 (tuple :update (gen-integer-in 0 2) (gen-integer-in 0 2)
                       (gen-integer-in 0 2)))
             (2 (tuple :enable (gen-boolean)))
             (2 (tuple :react (gen-integer-in 0 2)))))

(defun operate (operation holder entry)
  (flet ((zone (class) (first (zones-in class holder))))
    (ecase (first operation)
      (:idle)
      (:press (clim3-framebuffer:handle-pointer-position entry 5 5)
       (clim3-framebuffer:handle-button-press entry 1 0))
      (:release (clim3-framebuffer:handle-button-release entry 1 0))
      (:update (clim3:update holder (apply #'operated-box (rest operation))))
      (:enable (dolist (class '(lamp-gadget clim3-gadgets:button))
                 (setf (clim3-gadgets:enabled-p (zone class)) (second operation))))
      (:react (setf (clim3-gadgets:on-change (zone 'clim3-gadgets:toggle))
                    (reaction (second operation)))))))

(defproperty marks.gadgets-show-what-they-are-told
    ((operations (list (gen-gadget-operation) :max-length 6)))
    (:suite :clim3.properties.marks)
  (let* ((clim3-ext:*input-context* (integer-context))
         (holder (clim3:wrap (operated-box 0 0 0))))
    (call-with-marks-window
     holder
     (lambda (entry)
       (dolist (operation operations)
         (operate operation holder entry)
         (clim3-framebuffer:update-entry entry))
       (holds-complete entry)))))

;;; What a layout calls for its children

(defparameter *known-without-asking*
  `((clim3-ext:baseline "whoever aligns something on a baseline is always asked")
    (clim3-ext:compute-hsprawl "the answer is remembered until the zone is marked")
    (clim3-ext:compute-vsprawl "the answer is remembered until the zone is marked")
    (clim3-ext:compute-vsprawl-for-width
     "the answer is remembered until the zone is marked")
    (clim3-ext:compute-height-depends-on-width-p
     "the answer is remembered until the zone is marked")
    ,@(loop for name in '((setf clim3-ext:hsprawl) (setf clim3-ext:vsprawl)
                          clim3-zone::height-dependence clim3-zone::answer
                          clim3-zone::answered-width
                          (setf clim3-zone::height-dependence)
                          (setf clim3-zone::answer) (setf clim3-zone::answered-width)
                          (setf clim3-zone::hsprawl-computed-p)
                          (setf clim3-zone::vsprawl-computed-p))
            collect (list name "this is where those answers are remembered"))
    (clim3-ext:parent "it only changes when the zone is marked")
    (clim3-ext:client "it only changes when the zone is marked"))
  "The functions that a layout calls and that *CHILD-FUNCTIONS* lacks, and why.")

(defun functions-called-by-layouts ()
  "The generic functions that methods on IMPOSE-CHILD-LAYOUTS in the library call, also
through ordinary functions, and that have a method for every standard zone. A call by
means of FUNCALL, APPLY, or a slot that contains a function can not be seen, nor what a
method combination or an application adds."
  (let ((seen (make-hash-table :test #'equal)) (result '())
        (plain-class (find-class 'clim3:standard-zone))
        (waiting (loop for method in (sb-mop:generic-function-methods
                                      #'clim3-ext:impose-child-layouts)
                       append (called-names (method-code method)))))
    (loop until (null waiting)
          do (let ((name (pop waiting)))
               (unless (or (gethash name seen) (not (library-name-p name))
                           (macro-function (if (consp name) (second name) name)))
                 (setf (gethash name seen) t)
                 (let ((function (fdefinition name)))
                   (if (typep function 'generic-function)
                       (when (some (lambda (method)
                                     (not (eq (first (last (sb-mop:method-specializers
                                                            method)))
                                              (find-class 't))))
                                   (clim3-zone::methods-for-class function plain-class))
                         (push name result))
                       (setf waiting (append (called-names function) waiting)))))))
    result))

(5am:def-test marks.layouts-call-functions-that-are-known
    (:suite :clim3.properties.marks)
  (let ((known (append (mapcar #'sb-mop:generic-function-name
                               (append clim3-zone::*child-functions*
                                       clim3-zone::*display-functions*))
                       (mapcar #'first *known-without-asking*)))
        (called (functions-called-by-layouts)))
    ;; Something is wrong with the reading if it does not find these.
    (5am:is (subsetp '((setf clim3-ext:hpos) (setf clim3-ext:width) clim3:hsprawl)
                     called :test #'equal))
    (5am:is (null (set-difference called known :test #'equal)))))

(5am:def-test marks.applications-override-what-covers-p-calls
    (:suite :clim3.properties.marks)
  (let ((names (overridable-functions)))
    (dolist (name '(clim3-ext:covers-p clim3-color:solid-ink-p clim3:ink clim3:opacity
                    clim3-gadgets::field-color clim3-gadgets::read-only-color))
      (5am:is (member name names :test #'equal) "~S is never overridden" name))))

;;; Programs that once showed something old. Each function returns a zone and a list of
;;; changes, which are functions of the zone entry.

(defvar *reviewed-programs* '())

(defmacro define-reviewed-program (name &body body)
  `(progn (setf *reviewed-programs* (remove ,name *reviewed-programs* :key #'first))
          (push (list ,name (lambda () ,@body)) *reviewed-programs*)
          ,name))

(defmacro change (&body body)
  `(lambda (entry) (declare (ignorable entry)) ,@body))

(defun set-outside (value)
  (change (setf *outside* value)))

(defclass computes-its-place (clim3:opaque) ())
(defmethod clim3:hpos ((zone computes-its-place)) *outside*)

(define-reviewed-program :place-outside-the-window
  (setf *outside* 1000)
  (values (clim3:bboard* (make-instance 'computes-its-place
                                        :color clim3:+red+
                                        :hsprawl (clim3-sprawl:sprawl 20 20 20)
                                        :vsprawl (clim3-sprawl:sprawl 20 20 20)))
          (list (set-outside 0))))

(defclass hears-of-integers (clim3:wrap) ())
(defmethod (setf clim3-ext:width) :after ((width integer) (zone hears-of-integers))
  (setf (clim3-ext:hpos zone) *outside*))

(define-reviewed-program :method-for-integers
  (values (clim3:bboard* (make-instance 'hears-of-integers :child (color-tile 1 10 10)))
          (list (set-outside 15))))

(defclass maps-functions (clim3:pile) ())
(defmethod clim3-ext:map-over-children ((function function) (zone maps-functions))
  (funcall function (nth *outside* (clim3:children zone))))
(defmethod clim3-ext:map-over-children-top-to-bottom
    ((function function) (zone maps-functions))
  (clim3-ext:map-over-children function zone))
(defmethod clim3-ext:map-over-children-bottom-to-top
    ((function function) (zone maps-functions))
  (clim3-ext:map-over-children function zone))

(define-reviewed-program :method-for-functions
  (values (clim3:brick 20 20 (make-instance 'maps-functions
                                            :children (list (clim3:opaque clim3:+red+)
                                                            (clim3:opaque clim3:+blue+))))
          (list (set-outside 1))))

(defclass chooses-its-ink (clim3:opaque) ())
(defmethod clim3:ink ((zone chooses-its-ink))
  (if (zerop *outside*) clim3:+red+ clim3:+blue+))

(define-reviewed-program :ink
  (values (clim3:brick 20 20 (make-instance 'chooses-its-ink :color clim3:+red+))
          (list (set-outside 1))))

(defclass chooses-its-factor (clim3:scaled) ())
(defmethod clim3:scale-factor ((zone chooses-its-factor))
  (if (zerop *outside*) 1 2))

(define-reviewed-program :scale-factor
  (values (clim3:brick 40 20
                       (make-instance 'chooses-its-factor
                                      :scale-factor 1
                                      :child (clim3:hbox* (color-tile 0 10 10)
                                                          (color-tile 1 10 10))))
          (list (set-outside 1))))

(defclass changing-color (clim3:color) ())
(defmethod clim3:red ((color changing-color)) (if (zerop *outside*) 1 0))

(define-reviewed-program :color
  (values (clim3:brick 20 20 (clim3:opaque (make-instance 'changing-color
                                                          :red 1 :green 0 :blue 0)))
          (list (set-outside 1))))

(defclass chooses-its-pixels (clim3:image) ())
(defmethod clim3:pixels ((zone chooses-its-pixels))
  (if (zerop *outside*) (load-time-value (pixel-square 10 #xffff0000))
      (load-time-value (pixel-square 10 #xff0000ff))))

(define-reviewed-program :pixels
  (values (make-instance 'chooses-its-pixels :pixels (pixel-square 10 #xffff0000))
          (list (set-outside 1))))

(defclass chooses-its-baseline (clim3:wrap) ())
(defmethod clim3-ext:baseline ((zone chooses-its-baseline)) *outside*)

(defun box-on-a-baseline (vpos)
  (clim3:at 0 vpos (make-instance 'chooses-its-baseline
                                  :child (clim3:vbox* (color-tile 1 20 30)
                                                      (color-tile 2 20 30)))
            :valign :baseline))

(define-reviewed-program :baseline-in-a-tree
  (setf *outside* 5)
  (let ((tree (clim3:vtree)))
    (clim3:insert-zone tree (box-on-a-baseline 25) 0)
    (values tree (list (set-outside 15)))))

(define-reviewed-program :baseline-in-a-scroller
  (setf *outside* 5)
  (values (clim3:vscroll (box-on-a-baseline 0)) (list (set-outside 25))))

(defclass bare-zone (clim3:zone clim3-ext:parent-mixin clim3-ext:position-mixin
                     clim3-ext:size-mixin clim3-ext:depth-mixin clim3-ext:sprawls-mixin
                     clim3-ext:client-mixin)
  ())

(defclass bare-root (bare-zone clim3-ext:at-most-one-child-mixin
                     clim3-ext:child-depth-insignificant-mixin)
  ()
  (:default-initargs :hsprawl (clim3-sprawl:sprawl 50 50 50)
                     :vsprawl (clim3-sprawl:sprawl 50 50 50)))

(defmethod clim3-ext:impose-child-layouts ((zone bare-root))
  (let ((child (clim3:child zone)))
    (setf (clim3-ext:hpos child) 0
          (clim3-ext:vpos child) 0)
    (clim3-ext:impose-size child (clim3:width zone) (clim3:height zone))))

(define-reviewed-program :root-without-marks
  (let ((child (clim3:opaque clim3:+red+)))
    (values (make-instance 'bare-root :child child)
            (list (change (setf (clim3:color child) clim3:+blue+)))
            :root)))

(defvar *trigger* nil)

(defun change-the-theme ()
  (when *trigger*
    (setf *trigger* nil)
    (setf (clim3-gadgets:outline-color clim3-gadgets:*theme*) clim3:+red+)))

(defclass changes-theme-in-layout (clim3:wrap) ())
(defmethod clim3-ext:impose-child-layouts :after ((zone changes-theme-in-layout))
  (change-the-theme))

(defun thick-outline ()
  (clim3:brick 20 20 (clim3-gadgets:outline :thickness 3)))

(define-reviewed-program :theme-changed-by-a-layout
  (values (clim3:hbox* (make-instance 'changes-theme-in-layout :child (clim3:brick 10 10))
                       (thick-outline))
          (list (change (setf *trigger* t)))))

(defclass changes-theme-in-paint (clim3:opaque) ())
(defmethod clim3-ext:paint :after ((zone changes-theme-in-paint))
  (change-the-theme))

(define-reviewed-program :theme-changed-by-painting
  (let ((zone (make-instance 'changes-theme-in-paint :color clim3:+blue+)))
    (values (clim3:hbox* (thick-outline) (clim3:brick 20 20 zone))
            (list (change (setf *trigger* t)
                          (setf (clim3:color zone) clim3:+green+))))))

(define-reviewed-program :theme-reinitialized
  (values (thick-outline)
          (list (change (reinitialize-instance clim3-gadgets:*theme*
                                               :outline-color clim3:+red+)))))

(defclass other-theme (clim3-gadgets-default::theme) ())
(defmethod update-instance-for-different-class :after
    (previous (current other-theme) &key)
  (declare (ignore previous))
  (setf (slot-value current 'clim3-gadgets::%outline-color) clim3:+red+))

(define-reviewed-program :theme-of-another-class
  (values (thick-outline)
          (list (change (change-class clim3-gadgets:*theme* 'other-theme)))))

(defclass calls-a-function (clim3:wrap)
  ((%chooser :initarg :chooser :reader chooser)))
(defmethod clim3-ext:appearance ((zone calls-a-function)) (funcall (chooser zone)))
(defmethod clim3-ext:paint ((zone calls-a-function))
  (clim3:paint-opaque (funcall (chooser zone))))
(clim3-ext:declare-changes-noted '(calls-a-function))

(define-reviewed-program :another-function
  (let ((holder (clim3:wrap (make-instance 'calls-a-function
                                           :chooser (constantly clim3:+red+)))))
    (values (clim3:brick 20 20 holder)
            (list (change (clim3:update holder
                                        (make-instance 'calls-a-function
                                                       :chooser (constantly clim3:+blue+))))))))

(defclass bare-leaf (bare-zone clim3-ext:atomic-mixin) ()
  (:default-initargs :hsprawl (clim3-sprawl:sprawl 10 10 10)
                     :vsprawl (clim3-sprawl:sprawl 10 10 10)))
(defmethod clim3-ext:paint ((zone bare-leaf)) (clim3:paint-opaque clim3:+blue+))

(define-reviewed-program :class-without-marks
  (let ((leaf (clim3:opaque clim3:+red+)))
    (values (clim3:brick 20 20 leaf)
            (list (change (setf (clim3:color leaf) clim3:+green+)
                          (change-class leaf 'bare-leaf))))))

(define-reviewed-program :layers-in-another-order
  (let ((window (clim3:window (clim3:opaque clim3:+white+)))
        (layers (loop repeat 2 collect (make-instance 'clim3-ext:layer))))
    (loop for layer in layers
          for color in (list clim3:+red+ clim3:+blue+)
          do (clim3-ext:float-zone layer (clim3:brick 20 20 (clim3:opaque color))))
    (values window
            (list (change (dolist (layer layers) (clim3-ext:add-layer window layer)))
                  (change (setf (clim3-ext:layers window)
                                (reverse (clim3-ext:layers window)))))
            :root)))

(macrolet ((define-style-programs (&rest specifications)
             `(progn
                ,@(loop for (name form) in specifications
                        collect `(define-reviewed-program ,name
                                   (values ,form
                                           (list (change
                                                  (setf clim3:*default-text-style*
                                                        (clim3:make-text-style
                                                         :sans :bold 24))))))))))
  (define-style-programs
    (:default-style-of-a-text (clim3-gadgets:text "Hi"))
    (:default-style-of-a-paragraph (clim3:paragraph "Hi you"))
    (:default-style-in-a-box
     (clim3:hbox* (clim3-gadgets:text "Hi") (color-tile 1)))))

;;; Arrays belong to the application. It says when it has modified one.

(define-reviewed-program :opacities
  (let* ((opacities (make-array '(10 10) :element-type 'double-float
                                         :initial-element 0d0))
         (zone (clim3:masked clim3:+red+ opacities)))
    (values (clim3:wrap zone)
            (list (change (setf (aref opacities 3 4) 1d0)
                          (clim3-ext:note-changed zone))))))

(define-reviewed-program :pixels-of-an-image
  (let ((zone (clim3:image (pixel-square 10 #xffff0000))))
    (values (clim3:wrap zone)
            (list (change (setf (aref (clim3:pixels zone) 3 4) #xff0000ff)
                          (clim3-ext:note-changed zone))))))

(define-reviewed-program :pixels-of-a-tile
  (let* ((tile (clim3:tile (pixel-square 4 #xffff0000)))
         (zone (clim3:opaque tile)))
    (values (clim3:brick 20 20 zone)
            (list (change (setf (aref (clim3:pixels tile) 1 2) #xff0000ff)
                          (clim3-ext:note-changed zone))))))

(define-reviewed-program :path-of-a-figure
  (let ((zone (clim3:figure (lambda (width height)
                              (declare (ignore width height))
                              (if (zerop *outside*)
                                  (clim3:rectangle-path 0 0 10 10)
                                  (clim3:rectangle-path 20 20 40 40)))
                            :ink clim3:+red+)))
    (values (clim3:brick 40 40 zone)
            (list (change (setf *outside* 1)
                          (clim3-ext:note-changed zone))))))

;;; A class that is believed, until somebody adds a method that says the same at first.

(defclass gets-a-method-later (clim3:opaque) ())
(clim3-ext:declare-changes-noted '(gets-a-method-later))

(defun remove-later-methods ()
  (dolist (function (list #'clim3-ext:appearance #'clim3-ext:paint))
    (dolist (method (sb-mop:generic-function-methods function))
      (when (member (find-class 'gets-a-method-later) (sb-mop:method-specializers method))
        (remove-method function method)))))

(defun add-later-methods ()
  (define-now
   '(progn
     (defmethod clim3-ext:appearance ((zone gets-a-method-later))
       (if (zerop *outside*) (call-next-method) *outside*))
     (defmethod clim3-ext:paint ((zone gets-a-method-later))
       (if (zerop *outside*) (call-next-method) (clim3:paint-opaque clim3:+blue+))))))

(define-reviewed-program :method-that-says-the-same-at-first
  (remove-later-methods)
  (values (clim3:brick 20 20 (make-instance 'gets-a-method-later :color clim3:+red+))
          (list (change)
                (change (add-later-methods))
                (change)
                (set-outside 1))))

;;; The same with a method that has nothing to do with the look of the zone itself.

(defclass gets-a-position-later (clim3:opaque) ())
(clim3-ext:declare-changes-noted '(gets-a-position-later))

(define-reviewed-program :position-that-is-the-same-at-first
  (dolist (method (sb-mop:generic-function-methods #'clim3:hpos))
    (when (member (find-class 'gets-a-position-later) (sb-mop:method-specializers method))
      (remove-method #'clim3:hpos method)))
  (values (clim3:brick 20 20 (clim3:wrap (make-instance 'gets-a-position-later
                                                        :color clim3:+red+)))
          (list (change)
                (change (define-now '(defmethod clim3:hpos ((zone gets-a-position-later))
                                      (+ (call-next-method) (* 5 *outside*)))))
                (change)
                (set-outside 1))))

(defclass chooses-its-path (clim3:figure) ())
(defmethod clim3-graphics::path ((zone chooses-its-path))
  (if (zerop *outside*)
      (call-next-method)
      (constantly (clim3:rectangle-path 0 0 5 5))))

(define-reviewed-program :internal-function
  (let ((figure (clim3:figure (constantly (clim3:rectangle-path 0 0 15 15))
                              :ink clim3:+red+)))
    (change-class figure 'chooses-its-path)
    (values (clim3:brick 20 20 figure) (list (set-outside 1)))))

;;; Zones that paint something without a method on APPEARANCE

(defclass paints-its-state (clim3:standard-zone clim3-ext:atomic-mixin)
  ((%state :initarg :state :initform (constantly nil) :reader state))
  (:default-initargs :hsprawl (clim3-sprawl:sprawl 10 10 10)
                     :vsprawl (clim3-sprawl:sprawl 10 10 10)))
(defmethod clim3-ext:paint ((zone paints-its-state))
  (clim3:paint-opaque (if (funcall (state zone)) clim3:+green+ clim3:+red+)))

(defclass paints-another-color (paints-its-state) ())
(defmethod clim3-ext:paint ((zone paints-another-color))
  (clim3:paint-opaque clim3:+blue+))

(define-reviewed-program :another-class-with-an-unknown-look
  (let ((zone (make-instance 'paints-its-state)))
    (values (clim3:wrap zone)
            (list (change (change-class zone 'paints-another-color))))))

(defclass slider-with-a-lamp (clim3-gadgets:slider) ())
(defmethod clim3-gadgets::slider-parts ((slider slider-with-a-lamp))
  (values (make-instance 'paints-its-state
            :state (lambda () (plusp (clim3-gadgets:value slider))))
          (clim3:opaque clim3:+white+)
          10))

(define-reviewed-program :slider-that-does-not-move
  (let ((slider (make-instance 'slider-with-a-lamp
                  :min 0 :max 1000 :step nil :value 0 :orientation :horizontal)))
    (values (clim3:brick 60 20 slider)
            (list (change (setf (clim3-gadgets:value slider) 1))))))

(defclass gets-a-size-later (clim3:wrap) ())
(clim3-ext:declare-changes-noted '(gets-a-size-later))

(defun remove-later-sizes ()
  (dolist (function (list #'clim3-ext:compute-hsprawl #'clim3-ext:impose-child-layouts))
    (dolist (method (sb-mop:generic-function-methods function))
      (when (equal (sb-mop:method-specializers method)
                   (list (find-class 'gets-a-size-later)))
        (remove-method function method)))))

(defun define-later-size (size)
  (define-now `(defmethod clim3-ext:compute-hsprawl ((zone gets-a-size-later))
                 (setf (clim3-ext:hsprawl zone)
                       (clim3-sprawl:sprawl ,size ,size ,size)))))

(define-reviewed-program :layout-that-is-defined-later
  (remove-later-sizes)
  (values (clim3:hbox* (make-instance 'gets-a-size-later :child (color-tile 1))
                       (color-tile 2))
          (list (change (define-now
                         '(defmethod clim3-ext:impose-child-layouts :after
                           ((zone gets-a-size-later))
                           (setf (clim3-ext:hpos (clim3:child zone)) 4))))
                (change (remove-later-sizes)))))

;;; A complete update of the same zones would keep a sprawl that is wrong, so
;;; this looks at the sprawls.
(defproperty marks.sizes-are-computed-again-after-a-definition
    ((new-size (gen-integer-in 13 30)))
    (:suite :clim3.properties.marks)
  (remove-later-sizes)
  (flet ((size (zone)
           (clim3-sprawl:size (clim3:hsprawl zone))))
    (let* ((shown (make-instance 'gets-a-size-later :child (color-tile 1)))
           (detached (make-instance 'gets-a-size-later :child (color-tile 2)))
           (given (make-instance 'gets-a-size-later :child (color-tile 3)))
           (holder (clim3:wrap detached)))
      (setf (clim3:hsprawl given) (clim3-sprawl:sprawl 15 15 15))
      (unwind-protect
           (call-with-marks-window
            (clim3:wrap (clim3:hbox* shown given holder))
            (lambda (entry)
              (setf (clim3:child holder) nil)
              (clim3-framebuffer:update-entry entry)
              (holds (equal '(12 12 15) (mapcar #'size (list shown detached given))))
              (define-later-size new-size)
              (clim3-framebuffer:update-entry entry)
              (holds (= new-size (size shown)))
              ;; A size that the application has set is not computed.
              (holds (= 15 (size given)))
              (setf (clim3:child holder) detached)
              (clim3-framebuffer:update-entry entry)
              (holds (= new-size (size detached)))
              (holds-complete entry)))
        (remove-later-sizes)))))

(define-reviewed-program :slider-with-another-range
  (let ((slider (clim3-gadgets:slider :min 0 :max 10 :value 5)))
    (values slider
            (list (change (reinitialize-instance slider :max 100))
                  (change (reinitialize-instance slider :min 4 :max 6))))))

(defclass slider-outside (slider-with-a-lamp) ())
(defmethod clim3-gadgets:value ((slider slider-outside))
  (mod *outside* 10))

(define-reviewed-program :slider-that-decides-about-its-value
  (let ((slider (make-instance 'slider-outside
                  :min 0 :max 10 :step nil :value 0 :orientation :horizontal)))
    (values (clim3:brick 60 20 slider)
            (list (change (setf *outside* 7))
                  (change (setf *outside* 2))))))

(5am:def-test marks.the-track-of-a-slider-is-only-asked-if-necessary
    (:suite :clim3.properties.marks)
  (flet ((noted-p (slider)
           (clim3-ext:changes-noted-p (clim3-gadgets::track slider))))
    (5am:is (noted-p (clim3-gadgets:slider :min 0 :max 10 :value 5)))
    (5am:is (not (noted-p (make-instance 'slider-outside
                            :min 0 :max 10 :step nil :value 0
                            :orientation :horizontal))))))

(defclass looks-at-the-scale (paints-its-state) ())
(defmethod clim3-ext:appearance ((zone looks-at-the-scale))
  (+ *outside* clim3-ext:*scale*))
(defmethod clim3-ext:paint ((zone looks-at-the-scale))
  (clim3:paint-opaque (if (zerop *outside*) clim3:+green+ clim3:+red+)))

(define-reviewed-program :appearance-with-the-scale
  (values (clim3:scaled 2 (make-instance 'looks-at-the-scale))
          (list (change) (set-outside 1))))

(define-reviewed-program :command-while-the-pointer-is-captured
  (let ((holder (clim3:wrap (operated-box 0 0 0))))
    (values holder
            (loop for operation in '((:press) (:update 2 0 0) (:release))
                  collect (let ((operation operation))
                            (lambda (entry) (operate operation holder entry)))))))

;;; What texts are measured with

(defun large-style () (clim3:make-text-style :sans :bold 28))

(defclass changes-style-in-layout (clim3:wrap) ())
(defmethod clim3-ext:impose-child-layouts :after ((zone changes-style-in-layout))
  (when *trigger*
    (setf *trigger* nil
          clim3:*default-text-style* (large-style))))

(define-reviewed-program :default-style-changed-by-a-layout
  (values (clim3:hbox* (make-instance 'changes-style-in-layout :child (clim3:brick 5 5))
                       (clim3-gadgets:text "Hi")
                       (color-tile 0 10 10))
          (list (change (setf *trigger* t)))))

(defun detached-while (function &key (attach #'identity))
  "A page that is not in its window while FUNCTION is called."
  (let* ((page (clim3:hbox* (clim3-gadgets:text "Hello") (color-tile 0 10 10)))
         (holder (clim3:wrap page)))
    (values holder
            (list (change (setf (clim3:child holder) nil))
                  (change (funcall function))
                  (change (setf (clim3:child holder) (funcall attach page)))))))

(define-reviewed-program :default-style-while-detached
  (detached-while (lambda () (setf clim3:*default-text-style* (large-style)))))

(define-reviewed-program :default-style-while-detached-in-a-new-box
  (detached-while (lambda () (setf clim3:*default-text-style* (large-style)))
                  :attach #'clim3:hbox*))

;;; Boxes with a text each, some with a pane, are taken apart and put together in any
;;; order, inside and outside of two windows. Boxes 4 and 5 are in the windows. At first
;;; box 2 is in box 0 in box 4, and box 3 in box 1 in box 5.

(define-generator gen-detaching-operation () #'consp
  (frequency (4 (tuple :take (gen-integer-in 0 3)))
             (4 (tuple :put (gen-integer-in 0 3) (gen-integer-in 0 5)))
             (2 (tuple :style (gen-integer-in 0 2)))
             (1 (tuple :list-panes (gen-integer-in 0 1)))
             (3 (tuple :update))))

(defun text-box (index)
  (clim3:vbox (list* (clim3-gadgets:text (format nil "Box ~D" index))
                     (if (oddp index)
                         (list (clim3:pointer-documentation-pane :default "pane"))
                         '()))))

(defun around-p (zone other)
  "True if OTHER is ZONE or inside of it."
  (loop while (clim3:zone-p other)
          thereis (eq zone other)
        do (setf other (clim3-ext:parent other))))

(defun hold-new-measures (entry)
  (dolist (text (zones-in 'clim3-text:text (clim3-framebuffer:zone entry)))
    ;; The layout has not come across a text that is not visible.
    (clim3-ext:ensure-hsprawl-valid text)
    (multiple-value-bind (left right)
        (clim3-text::horizontal-extents (clim3-framebuffer:port entry)
                                        (clim3-text::style text)
                                        (clim3-text::chars text))
      (holds (= (clim3:natural-size text) (- right left))
             "~S" (clim3-text::chars text))))
  (holds-complete entry))

(defproperty marks.texts-of-detached-zones-are-measured-again
    ((operations (list (gen-detaching-operation) :max-length 16)))
    (:suite :clim3.properties.marks)
  (let* ((clim3:*default-text-style* clim3:*default-text-style*)
         (styles (vector clim3:*default-text-style* (large-style)
                         (clim3:make-text-style :sans :roman 18)))
         (boxes (coerce (loop for index below 6 collect (text-box index)) 'vector))
         (ports (list (make-instance 'damage-port) (make-instance 'damage-port)))
         (windows (loop for index from 4 to 5
                        collect (clim3:window (clim3:bboard* (aref boxes index)))))
         (entries (loop for port in ports
                        for window in windows
                        do (let ((clim3:*port* port))
                             (clim3:connect window port))
                        collect (clim3-framebuffer:find-zone-entry port window))))
    (flet ((update ()
             (dolist (entry entries)
               (let ((clim3:*port* (clim3-framebuffer:port entry)))
                 (clim3-framebuffer:update-entry entry)
                 (hold-new-measures entry)))))
      (dolist (entry entries)
        (set-test-entry-size entry 200 150))
      (loop for (kind index other)
              in (append '((:put 2 0) (:put 3 1) (:put 0 4) (:put 1 5) (:update))
                         operations '((:update)))
            do (ecase kind
                 (:take
                  (let* ((box (aref boxes index)) (parent (clim3-ext:parent box)))
                    (unless (null parent)
                      (setf (clim3:children parent)
                            (remove box (clim3:children parent))))))
                 (:put
                  (let ((box (aref boxes index)) (parent (aref boxes other)))
                    (unless (or (clim3-ext:parent box) (around-p box parent))
                      (setf (clim3:children parent)
                            (append (clim3:children parent) (list box))))))
                 (:style
                  (setf clim3:*default-text-style* (aref styles index)))
                 (:list-panes
                  (clim3-application::listed-panes (elt ports index)))
                 (:update (update))))
      (loop for window in windows
            for port in ports
            do (clim3:disconnect window port)))))

;;; A zone gets another class, or its class gets or loses a method, so that it paints
;;; something from now on, or nothing any more.

(defclass wrap-with-a-look (clim3:wrap) ())

(defmethod clim3-ext:paint :before ((zone wrap-with-a-look))
  (clim3:paint-opaque clim3:+red+))

(defmethod clim3-ext:appearance ((zone wrap-with-a-look))
  nil)

(defclass wrap-of-unknown-look (clim3:wrap) ())

(defmethod clim3-ext:paint :before ((zone wrap-of-unknown-look))
  (clim3:paint-opaque clim3:+green+))

;;; Neither of these two has marks, so nothing but the kind tells them apart.
(defclass bare-root-with-a-look (bare-root) ())

(defmethod clim3-ext:paint :before ((zone bare-root-with-a-look))
  (clim3:paint-opaque clim3:+yellow+))

(defmethod clim3-ext:appearance ((zone bare-root-with-a-look))
  nil)

(defclass wrap-with-late-methods (clim3:wrap) ())

(defparameter *late-methods*
  (list :paint (defmethod clim3-ext:paint :before ((zone wrap-with-late-methods))
                 (clim3:paint-opaque clim3:+blue+))
        :appearance (defmethod clim3-ext:appearance ((zone wrap-with-late-methods))
                      nil)))

(defun set-late-method (kind present-p)
  (let ((method (getf *late-methods* kind))
        (function (ecase kind
                    (:paint #'clim3-ext:paint)
                    (:appearance #'clim3-ext:appearance))))
    (if present-p
        (unless (sb-mop:method-generic-function method)
          (add-method function method))
        (when (sb-mop:method-generic-function method)
          (remove-method function method)))))

(defun set-late-methods (&rest kinds)
  (dolist (kind '(:paint :appearance))
    (set-late-method kind (member kind kinds))))

(set-late-methods)

(define-generator gen-kind-operation () #'consp
  (frequency (5 (tuple :class (gen-integer-in 0 3)
                       (gen-member 'clim3:wrap 'wrap-with-a-look 'wrap-of-unknown-look
                                   'wrap-with-late-methods 'bare-root
                                   'bare-root-with-a-look)))
             ;; Each of these makes the zones of the class another kind of zone.
             (3 (gen-member '(:methods) '(:methods :paint) '(:methods :paint :appearance)))
             (1 (tuple :color (gen-integer-in 0 5)))))

(defproperty marks.zones-that-begin-or-cease-to-paint-are-shown
    ((updates (list (list (gen-kind-operation) :min-length 1 :max-length 3)
                    :min-length 1 :max-length 10)))
    (:suite :clim3.properties.marks)
  (let* ((color (clim3:opaque clim3:+black+))
         (inner (clim3:wrap (clim3:bboard* (clim3:brick 5 5 color))))
         (empty (clim3:wrap))
         (outer (clim3:wrap (clim3:bboard* (clim3:brick 12 12 inner))))
         (beside (clim3:wrap (clim3:brick 8 8 (clim3:wrap))))
         (zones (vector outer inner empty beside)))
    (unwind-protect
         (call-with-marks-window
          (clim3:wrap (clim3:hbox* (clim3:brick 30 20 outer) (clim3:brick 20 20 empty) beside))
          (lambda (entry)
            (dolist (operations updates)
              (loop for (kind first second) in operations
                    do (ecase kind
                         (:class
                          ;; A zone of the class BARE-ROOT can not be empty.
                          (unless (and (subtypep second 'bare-root) (= first 2))
                            (change-class (aref zones first) second)))
                         (:methods (set-late-methods first second))
                         (:color (setf (clim3:color color) (aref *zone-colors* first)))))
              (holds-linked (clim3-framebuffer:zone entry))
              (clim3-framebuffer:update-entry entry)
              (holds-nodes entry)
              (holds-complete entry))))
      (set-late-methods))))

;;; Whoever develops an application defines methods again while the window is open. The
;;; appearance of the zones says the same as before.

(defclass wrap-in-development (clim3:wrap) ())

(defmethod clim3-ext:appearance ((zone wrap-in-development))
  nil)

(defclass ink-in-development (clim3:color) ())

(defclass line-style-in-development (clim3:line-style) ())

(defparameter *methods-in-development* (make-hash-table :test #'equal))

(defun call-with-development (function)
  (unwind-protect (funcall function)
    (loop for (generic-function . method) being the hash-values of *methods-in-development*
          do (remove-method generic-function method))
    (clrhash *methods-in-development*)))

(defun remove-method-in-development (key)
  (let ((entry (gethash key *methods-in-development*)))
    (unless (null entry)
      (remove-method (car entry) (cdr entry))
      (remhash key *methods-in-development*))))

(defun define-in-development (generic-function qualifiers class function
                              &rest other-classes)
  "FUNCTION is called with the first argument, which is of the class CLASS, and with a
function that calls the next method."
  (let ((method (make-instance 'standard-method
                               :qualifiers qualifiers
                               :specializers (mapcar #'find-class (cons class other-classes))
                               :lambda-list (cons 'object (loop for nil in other-classes
                                                                collect (gensym)))
                               :function (lambda (arguments next-methods)
                                           (funcall function (first arguments)
                                                    (lambda ()
                                                      (funcall (sb-mop:method-function
                                                                (first next-methods))
                                                               arguments (rest next-methods))))))))
    ;; This replaces a method with the same specializers, as DEFMETHOD does.
    (add-method generic-function method)
    (setf (gethash (list generic-function qualifiers class) *methods-in-development*)
          (cons generic-function method))))

(define-generator gen-development-step () #'consp
  (frequency (6 (tuple :paint (gen-member '() '(:before) '(:after) '(:around)) (gen-integer-in 0 5)))
             (3 (tuple :no-paint (gen-member '() '(:before) '(:after) '(:around))))
             (2 (tuple :red (gen-member 0 1/2 1)))
             (2 (tuple :thickness (gen-member 1 2 4)))
             (2 (tuple :painted-ink (gen-integer-in 0 5)))
             (1 (tuple :nothing))))

(defun develop (kind argument color)
  (ecase kind
    (:paint
     (define-in-development #'clim3-ext:paint argument 'wrap-in-development
       (lambda (zone call-next)
         (declare (ignore zone))
         (when (equal argument '(:around))
           (funcall call-next))
         (clim3:with-area (0 0 9 (+ 3 color))
           (clim3:paint-opaque (aref *zone-colors* color))))))
    (:no-paint
     (remove-method-in-development (list #'clim3-ext:paint argument 'wrap-in-development)))
    (:red
     (define-in-development #'clim3:red '() 'ink-in-development (constantly argument)))
    (:thickness
     (define-in-development #'clim3:thickness '() 'line-style-in-development
       (constantly argument)))
    ;; What a zone looks like says which ink it has, and not how that is painted, so only
    ;; what counts the definitions can notice this.
    (:painted-ink
     (define-in-development #'clim3-ext:paint-rectangle '() 'clim3-framebuffer:framebuffer-port
       (lambda (port call-next)
         (declare (ignore call-next))
         (clim3-ext:paint-rectangle port (aref *zone-colors* argument)))
       'ink-in-development))
    (:nothing
     nil)))

(defun class-and-subclasses (class)
  (unless (sb-mop:class-finalized-p class)
    (sb-mop:finalize-inheritance class))
  (remove-duplicates
   (cons class (loop for subclass in (sb-mop:class-direct-subclasses class)
                     append (class-and-subclasses subclass)))))

(defun look-watched-p (name)
  (let ((watched-p nil))
    (sb-mop:map-dependents (fdefinition name)
                           (lambda (dependent)
                             (when (typep dependent 'clim3-paint::look-watcher)
                               (setf watched-p t))))
    watched-p))

(5am:def-test marks.definitions-for-inks-and-line-styles-are-noticed
    (:suite :clim3.properties.marks)
  (let ((names (remove-duplicates
                (loop for class in (append (class-and-subclasses (find-class 'clim3:ink))
                                           (class-and-subclasses (find-class 'clim3:line-style)))
                      append (mapcar #'first (overridable-places class)))
                :test #'equal)))
    ;; Something is wrong with the reading if it does not find these.
    (5am:is (subsetp '(clim3:red clim3:opacity clim3:pixels clim3:thickness) names))
    ;; The first one says whether a zone has to be asked, and not what it looks like. The
    ;; other one is only called by an update, which nothing performs for the display. The
    ;; search finds a way to it because it takes the quoted name of a command, with which
    ;; a demo compares, for a call. It can not tell that from the argument of a FUNCALL.
    (5am:is (null (remove-if #'look-watched-p
                             (set-difference names '(clim3-ext:object-noted-p
                                                     clim3-ext:same-value-p)))))))

(5am:def-test marks.a-window-is-shown-without-comparing-values
    (:suite :clim3.properties.marks)
  (let ((count 0))
    (call-with-replaced
     'clim3-ext:same-value-p
     (lambda (original value1 value2)
       (incf count)
       (funcall original value1 value2))
     (lambda ()
       (with-zones-of-the-library ()
         (dolist (content (zones-of-the-library))
           (call-with-marks-window (clim3:wrap content) #'complete-pixels)))
       (let* ((demo (make-instance 'clim3-demo-colors:colors))
              (clim3-demo::*demo-in-preparation* demo))
         (call-with-marks-window (clim3:wrap (clim3-demo:make-zone demo)) #'complete-pixels
                                 :width 1100 :height 800))
       (5am:is (= 0 count))
       (let ((holder (clim3:wrap (clim3:opaque clim3:+red+))))
         (clim3:update holder (clim3:opaque clim3:+blue+))
         (clim3:update holder (clim3:opaque clim3:+green+)))
       (5am:is (plusp count))))))

(defproperty marks.methods-defined-again-are-shown
    ((marks-believed-p (gen-boolean))
     (steps (list (gen-development-step) :min-length 1 :max-length 10)))
    (:suite :clim3.properties.marks)
  (let ((clim3-framebuffer::*marks-believed-p* marks-believed-p)
        (zone (make-instance 'wrap-in-development
                             :children (clim3:bboard* (color-tile 1 5 5))))
        (ink (make-instance 'ink-in-development :red 1/4 :green 1/2 :blue 1/2))
        (line-style (make-instance 'line-style-in-development
                                   :thickness 1 :dashes '() :dash-phase 0
                                   :joint :miter :cap :butt)))
    (call-with-development
     (lambda ()
       (call-with-marks-window
        (clim3:wrap (clim3:vbox* (clim3:brick 30 20 zone)
                                 (clim3:brick 12 6 (clim3:opaque ink))
                                 (clim3:brick 30 10 (clim3:line 2 5 28 5
                                                                :line-style line-style))))
        (lambda (entry)
          (loop for (kind argument color) in steps
                do (develop kind argument color)
                   (clim3-framebuffer:update-entry entry)
                   (holds-complete entry))))))))

;;; No event arrives, so the event loop has to look at the windows by itself.
(defproperty ports.definitions-of-another-thread-are-shown
    ((qualifiers (gen-member '() '(:before) '(:after) '(:around)))
     (color (gen-integer-in 0 5)))
    (:suite :clim3.properties.ports :cost :window)
  (let* ((zone (make-instance 'wrap-in-development))
         (port (make-instance 'test-port))
         (window (clim3:window (clim3:wrap zone)))
         (thread nil))
    (call-with-development
     (lambda ()
       (let ((clim3:*port* port))
         (clim3:connect window port))
       (let ((entry (clim3-framebuffer:find-zone-entry port window)))
         (set-test-entry-size entry 12 12)
         (flet ((shows-p (ink)
                  (let ((pixels (clim3-framebuffer:pixel-array entry)))
                    (and (= 144 (array-total-size pixels))
                         (= (logand #xffffff (aref pixels 1 1))
                            (logand #xffffff (clim3:ink-argb ink)))))))
           (unwind-protect
                (progn
                  (setf thread (bt:make-thread (lambda () (clim3:event-loop port))))
                  (holds (wait-until (lambda () (shows-p clim3:+white+)) 5))
                  (develop :paint qualifiers color)
                  (holds (wait-until (lambda () (shows-p (aref *zone-colors* color))) 3)))
             (clim3:call-in-event-loop port (lambda () (clim3:destroy-port port)))
             (if (null thread)
                 (clim3:destroy-port port)
                 (bt:join-thread thread)))))))))

(define-reviewed-program :text-style-of-the-theme
  (values (clim3:hbox* (clim3:hsnug (clim3-gadgets:text-field :value "Hello" :columns 6))
                       (color-tile 0 10 10))
          (list (change (setf (clim3-gadgets:gadget-text-style clim3-gadgets:*theme*)
                              (large-style))))))

;;; A zone that is painted changes another one, and that one the next.

(defclass passes-it-on (clim3:opaque)
  ((%next :initarg :next :reader next-zone)
   (%armed-p :initform nil :accessor armed-p)))
(defmethod clim3-ext:appearance ((zone passes-it-on)) (call-next-method))
(defmethod clim3-ext:paint :after ((zone passes-it-on))
  (when (armed-p zone)
    (setf (armed-p zone) nil)
    (let ((next (next-zone zone)))
      (when (typep next 'passes-it-on)
        (setf (armed-p next) t))
      (setf (clim3:color next) clim3:+blue+))))

(define-reviewed-program :changes-passed-on-by-painting
  (let* ((third (clim3:opaque clim3:+red+))
         (second (make-instance 'passes-it-on :color clim3:+red+ :next third))
         (first (make-instance 'passes-it-on :color clim3:+red+ :next second)))
    (values (clim3:hbox* (clim3:brick 10 10 first) (clim3:brick 10 10 second)
                         (clim3:brick 10 10 third))
            (list (change (setf (armed-p first) t
                                (clim3:color first) clim3:+green+))))))

;;; An application may modify the list that it has given to a zone.
(define-reviewed-program :same-list-of-children
  (let* ((children (list (color-tile 0 10 10) (color-tile 1 10 10)))
         (box (clim3:hbox children)))
    (values (clim3:wrap box)
            (list (change (rotatef (first children) (second children))
                          (setf (clim3:children box) children))))))

(define-reviewed-program :equal-copy-of-a-modified-list-of-children
  (let* ((children (list (color-tile 0 10 10) (color-tile 1 10 10)))
         (box (clim3:hbox children)))
    (values (clim3:wrap box)
            (list (change (rotatef (first children) (second children))
                          (setf (clim3:children box) (copy-list children)))))))

(defproperty marks.the-same-child-is-no-change
    ((count (gen-integer-in 0 4)) (single-p (gen-boolean)))
    (:suite :clim3.properties.marks)
  (let* ((tiles (loop for i below count collect (color-tile i 10 10)))
         (zone (if single-p
                   (clim3:bboard tiles)
                   (clim3:vbox tiles)))
         (holder (clim3:wrap zone)))
    (call-with-marks-window
     (clim3:wrap holder)
     (lambda (entry)
       (clim3-framebuffer:update-entry entry)
       (setf (clim3:child holder) zone)
       (holds (= 0 (clim3-zone::marks holder)))
       (holds-complete entry)))))

;;; A layout of an application can mark its zone each time.
(defclass marks-itself-in-its-layout (clim3:vbox) ())

(defmethod clim3-ext:impose-child-layouts :after ((zone marks-itself-in-its-layout))
  ;; The same list can have been modified, so this marks the zone.
  (setf (clim3:children zone) (clim3:children zone)))

(defproperty marks.zones-that-always-mark-themselves-paint-nothing
    ((count (gen-integer-in 0 20)) (depth (gen-integer-in 0 3)) (believed-p (gen-boolean)))
    (:suite :clim3.properties.marks)
  "They are looked at in each round, but the rounds come to an end."
  (let ((root (make-instance 'marks-itself-in-its-layout
                             :children (loop for i below count
                                             collect (color-tile i 10 3)))))
    (loop repeat depth do (setf root (clim3:border 1 root)))
    (call-with-marks-window
     (clim3:wrap (if believed-p
                     (clim3:bboard* root)
                     (clim3:bboard* root (markless-page))))
     (lambda (entry)
       (loop repeat 2 do (clim3-framebuffer:update-entry entry))
       (let ((work (work-of-an-update entry)))
         (holds (zerop (getf work :nodes-built)) "~S" work)
         (holds (zerop (getf work :zones-painted)) "~S" work)
         (holds (<= (getf work :nodes-compared)
                    (* clim3-framebuffer::*maximum-update-rounds*
                       (length (all-zones (clim3-framebuffer:zone entry)))))
                "~S" work))
       (holds-complete entry)))))

;;; Nobody tells the parent about what happens to a zone that is detached.
(defproperty marks.children-that-come-back-are-laid-out
    ((count (gen-integer-in 1 4)) (index (gen-integer-in 0 3))
     (width (gen-integer-in 1 40)) (height (gen-integer-in 1 40))
     (single-p (gen-boolean)))
    (:suite :clim3.properties.marks)
  (let* ((tiles (loop for i below count collect (color-tile i 10 10)))
         (tile (elt tiles (mod index count)))
         (box (if single-p (clim3:wrap tile) (clim3:vbox tiles))))
    (call-with-marks-window
     (clim3:wrap (clim3:bboard* box))
     (lambda (entry)
       (clim3-framebuffer:update-entry entry)
       (setf (clim3-ext:parent tile) nil)
       (setf (clim3:hsprawl tile) (clim3-sprawl:sprawl width width width)
             (clim3:vsprawl tile) (clim3-sprawl:sprawl height height height))
       (setf (clim3:children box) (if single-p tile (copy-list tiles)))
       (clim3-framebuffer:update-entry entry)
       (holds (= height (clim3:height tile)))
       (holds-complete entry)))))

(defproperty marks.a-registered-font-is-shown ((size (gen-integer-in 9 24)))
    (:suite :clim3.properties.marks)
  (let ((clim3-fonts::*font-families* (copy-list clim3-fonts::*font-families*))
        (file (merge-pathnames "FreeMonoBold.ttf"
                               (uiop:ensure-directory-pathname
                                (uiop:getenv "CLIM3_FONT_PATH")))))
    (unwind-protect
         (call-with-marks-window
          (clim3:wrap (clim3-text:text "Hello" (clim3:make-text-style "Camfer" :roman size)
                                       clim3:+black+))
          (lambda (entry)
            (clim3-framebuffer:update-entry entry)
            (clim3-fonts:register-font-family "Camfer" :generic :sans
                                                       :files `((:roman ,file)))
            (clim3-framebuffer:update-entry entry)
            (let ((shown (copy-pixels entry)))
              (clrhash (clim3-port:known-font-metrics (clim3-framebuffer:port entry)))
              (clim3-ext:text-dimensions-changed (clim3-framebuffer:zone entry))
              (holds (equalp shown (complete-pixels entry))))))
      (clim3-fonts::forget-fonts)
      (incf clim3-fonts::*font-generation*))))

;;; Two updates in a row for which some zone is marked, so that nobody has looked for the
;;; zones to ask in between. LABEL-CHANGE marks a zone that has nothing to do with the rest.

(defun label-change (tile n)
  (setf (clim3:child tile) (clim3:opaque (aref *zone-colors* (mod n 6)))))

(define-reviewed-program :toggle-while-something-else-changes
  (let ((toggle (clim3-gadgets:toggle "On")) (label (color-tile 0)))
    (values (clim3:bboard* (clim3:vbox* label toggle))
            (list (change (label-change label 1))
                  (change (label-change label 2)
                          (setf (clim3-gadgets:value toggle) t))))))

(define-reviewed-program :check-box-while-something-else-changes
  (let ((box (clim3-gadgets:check-box '(1 2))) (label (color-tile 0)))
    (values (clim3:bboard* (clim3:vbox* label box))
            (list (change (label-change label 1) (setf (clim3-gadgets:value box) '(1)))
                  (change (label-change label 2)
                          (setf (clim3-gadgets:value box) '(2)))))))

(define-reviewed-program :toggle-updated-twice
  (let ((holder (clim3:wrap)))
    (flet ((show (value)
             (clim3:update holder (clim3-gadgets:toggle "On" :value value))))
      (show nil)
      (values (clim3:bboard* holder)
              (list (change (show t)) (change (show nil)) (change (show t)))))))

(define-reviewed-program :text-field-while-a-label-changes
  (let* ((label (color-tile 0))
         (n 0)
         (field (clim3-gadgets:text-field
                 :columns 4 :on-change (lambda (&rest arguments)
                                         (declare (ignore arguments))
                                         (label-change label (incf n))))))
    (values (clim3:bboard* (clim3:vbox* label field))
            (list (change (clim3:focus field))
                  (change (clim3-framebuffer:handle-text-input entry "iiii"))
                  (change (clim3-framebuffer:handle-text-input entry "iWWW"))
                  (change (clim3-framebuffer:handle-text-input entry "W"))))))

(define-reviewed-program :outside-while-something-else-changes
  (let ((label (color-tile 0)))
    (values (clim3:bboard*
             (clim3:vbox* label (clim3:border 1 (make-instance 'looks-outside))))
            (list (change (label-change label 1) (setf *outside* 1))
                  (change (label-change label 2) (setf *outside* 2))))))

;;; What a parent is marked for although none of its children is.

(define-reviewed-program :depths-that-change-places
  (let ((tiles (list (color-tile 0 10 10) (color-tile 1 10 10))))
    (values (clim3:bboard* (clim3:pile tiles))
            (list (change (setf (clim3:depth (second tiles)) -1))
                  (change (setf (clim3:depth (first tiles)) -2))))))

(define-reviewed-program :child-that-is-removed
  (let* ((tiles (list (color-tile 0 10 10) (color-tile 1 10 10) (color-tile 2 10 10)))
         (board (clim3:bboard tiles)))
    (loop for tile in tiles for i from 0 do (setf (clim3:hpos tile) (* 6 i)))
    (values board
            (list (change (setf (clim3:children board)
                                (list (first tiles) (third tiles))))
                  (change (setf (clim3:children board) (list (first tiles))))))))

;;; The scale is 1 in both places, but in the second one there are edges between pixels
;;; further up, so the child just below BOX is visible.
(define-reviewed-program :box-between-edges-of-pixels
  (let* ((below (color-tile 1 10 10))
         (box (clim3:brick 20 20 (clim3:bboard* below)))
         (wrap (clim3:wrap box))
         (scaled (clim3:scaled 1/2 (clim3:brick 40 60 (clim3:scaled 2 (clim3:wrap)))))
         (inner (clim3:child (clim3:child (clim3:child scaled)))))
    (setf (clim3:vpos below) 20)
    (values (clim3:bboard* (clim3:vbox* wrap scaled))
            (list (change (setf (clim3:child wrap) nil) (setf (clim3:child inner) box))
                  (change (setf (clim3:vpos below) 5))))))

(define-reviewed-program :child-that-gets-a-baseline
  (let ((holder (clim3:wrap)) (style (clim3:make-text-style :sans :roman 10)))
    (flet ((show (valign size)
             (clim3:update holder
                           (clim3:bboard*
                            (clim3:at 5 30
                                      (clim3-text:text "Hq" (clim3:make-text-style
                                                             :sans :roman size)
                                                       clim3:+black+)
                                      :valign valign)
                            (clim3:at 40 5 (clim3-text:text "x" style clim3:+black+))))))
      (show :top 10)
      (values holder (list (change (show :baseline 10)) (change (show :baseline 20)))))))

(define-reviewed-program :row-zones-that-change-places
  (let ((holder (clim3:wrap)))
    (flet ((show (colors)
             (clim3:update holder
                           (clim3:table
                            (loop for key in '(a b)
                                  for cell = (clim3:brick 12 9)
                                  do (setf (clim3:key cell) key)
                                  collect (list cell))
                            :row-zone (lambda (index)
                                        (let ((color (nth index colors)))
                                          (if (null color)
                                              nil
                                              (let ((zone (color-tile color)))
                                                (setf (clim3:key zone) color)
                                                zone))))))))
      (show '(1 2))
      (values (clim3:bboard* holder)
              (list (change (show '(2 1)))
                    (change (show '(nil 2)))
                    (change (show '(2 nil))))))))

;;; What only some zone further up can know.

;;; It paints itself in the color of the tile that is somewhere inside it.
(defclass looks-like-its-contents (clim3:wrap) ())
(defun inner-color (zone)
  (clim3:color (find-if (lambda (zone) (typep zone 'clim3:opaque)) (all-zones zone))))
(defmethod clim3-ext:appearance ((zone looks-like-its-contents))
  :depends-on-its-contents)
(defmethod clim3-ext:paint :before ((zone looks-like-its-contents))
  (clim3:paint-opaque (inner-color zone)))
(defmethod clim3-ext:paint ((zone looks-like-its-contents))
  (call-next-method))
(clim3-ext:declare-changes-noted '(looks-like-its-contents))

(define-reviewed-program :zone-that-looks-like-its-contents
  (let* ((tile (color-tile 0 8 8))
         (zone (make-instance 'looks-like-its-contents
                              :child (clim3:wrap (clim3:bboard* tile)))))
    (values (clim3:bboard* (clim3:brick 30 30 zone))
            (list (change (label-change tile 1)) (change (label-change tile 2))))))

;;; Nobody knows that it looks different, so it is painted with any other difference.
(defclass declared-without-appearance (clim3:standard-zone clim3-ext:atomic-mixin) ()
  (:default-initargs :hsprawl (clim3-sprawl:sprawl 10 10 10)
                     :vsprawl (clim3-sprawl:sprawl 10 10 10)))
(defmethod clim3-ext:paint ((zone declared-without-appearance))
  (clim3:paint-opaque (aref *zone-colors* (mod *outside* 6))))
(clim3-ext:declare-changes-noted '(declared-without-appearance))

(define-reviewed-program :declared-zone-with-an-unknown-look
  (let ((label (color-tile 0)))
    (values (clim3:bboard*
             (clim3:vbox* label
                          (clim3:wrap (make-instance 'declared-without-appearance))))
            (list (change (label-change label 1) (setf *outside* 1))
                  (change (label-change label 2) (setf *outside* 2))))))

;;; Layouts of applications use these setters, which only mark the zone itself.
(define-reviewed-program :zone-moved-without-its-parent
  (let ((tiles (list (color-tile 0) (color-tile 1))))
    (setf (clim3:hpos (first tiles)) 500)
    (values (clim3:bboard tiles)
            (list (change (setf (clim3-ext:hpos (first tiles)) 20))
                  (change (setf (clim3-ext:hpos (second tiles)) 500))
                  (change (setf (clim3-ext:hpos (second tiles)) 40))))))

;;; A node that is shared by the old and the new node of its parent must still be found.

(define-reviewed-program :zones-in-a-paragraph-one-after-the-other
  (let ((tiles (list (color-tile 0) (color-tile 1))))
    (values (clim3:paragraph (list "a " (first tiles) " b " (second tiles)))
            (loop for tile in (append tiles tiles)
                  for n from 2
                  collect (let ((tile tile) (n n)) (change (label-change tile n)))))))

(define-reviewed-program :unmarked-zone-that-moves-to-another-parent
  (let* ((tile (color-tile 0)) (inner (clim3:wrap (clim3:wrap tile)))
         (places (list (clim3:wrap inner) (clim3:wrap))))
    (values (clim3:bboard* (clim3:pile places))
            (list (change (setf (clim3:child (first places)) nil)
                          (setf (clim3:child (second places)) inner))
                  (change (label-change tile 3))))))

(define-reviewed-program :scrollbar-that-comes-into-view
  (let* ((rows (clim3:vbox (loop for i below 30 collect (color-tile i 20 6))))
         (scroller (clim3:vscroll rows))
         (bar (clim3:brick 6 40 (clim3:vscrollbar scroller (clim3:opaque clim3:+blue+))))
         (board (clim3:bboard* (clim3:brick 20 40 scroller) bar)))
    (setf (clim3:hpos bar) 500)
    (values board
            (list (change (clim3:scroll-to scroller 0 60))
                  (change (setf (clim3:hpos bar) 30))))))

(defclass wide-button (clim3-gadgets:button) ())
(defmethod clim3-gadgets:active-p ((button wide-button))
  (evenp *outside*))

(define-reviewed-program :button-that-becomes-another-class
  (let ((button (clim3-gadgets:button (color-tile 3) (constantly nil)))
        (label (color-tile 0)))
    (values (clim3:bboard* (clim3:vbox* label button))
            (list (change (change-class button 'wide-button))
                  (change (label-change label 1) (setf *outside* 1))))))

(defproperty marks.reviewed-programs-show-what-is-new
    ((name (apply #'gen-member (mapcar #'first *reviewed-programs*))))
    (:suite :clim3.properties.marks)
  (let ((*outside* 0)
        (*trigger* nil)
        (clim3:*default-text-style* clim3:*default-text-style*)
        (clim3-gadgets:*theme* (make-instance 'clim3-gadgets-default::theme))
        (clim3-ext:*input-context* (integer-context)))
    (multiple-value-bind (zone changes root-p)
        (funcall (second (assoc name *reviewed-programs*)))
      (call-with-marks-window
       (if root-p zone (clim3:wrap zone))
       (lambda (entry)
         (dolist (change changes)
           (funcall change entry)
           (clim3-framebuffer:update-entry entry)
           (holds-nodes entry))
         (holds-complete entry)
         ;; The reference has the same measures of texts unless it takes them again.
         (let ((shown (copy-pixels entry)))
           (clim3-ext:text-dimensions-changed (clim3-framebuffer:zone entry))
           (holds (equalp shown (complete-pixels entry)))))))))

;;; What a zone can do to others when it is asked for its appearance

(defvar *calls-until-it-acts* nil)
(defvar *act* nil)

(defclass acts-when-asked (clim3:standard-zone clim3-ext:atomic-mixin) ()
  (:default-initargs :hsprawl (clim3-sprawl:sprawl 10 10 10)
                     :vsprawl (clim3-sprawl:sprawl 10 10 10)))
(defmethod clim3-ext:paint ((zone acts-when-asked)))
(defmethod clim3-ext:appearance ((zone acts-when-asked))
  (when (and *calls-until-it-acts* (minusp (decf *calls-until-it-acts*)))
    (setf *calls-until-it-acts* nil)
    (funcall *act*))
  :always-the-same)

(defun page-for-acting (action first-p)
  "Return a page, what ACTION does, a label that can be marked, and a zone that moves the
zones below it out of the window. The one that acts is asked before the others if FIRST-P is true."
  (let* ((tile (color-tile 0 10 10))
         (from (clim3:bboard* tile))
         (spacer (clim3:brick 10 0))
         ;; As large as the tile, which has the same place in TO as in FROM.
         (asked (clim3:brick 10 10 (make-instance 'looks-outside)))
         (to (clim3:vbox* spacer asked))
         (label (color-tile 1 8 4))
         (piled (list (color-tile 2 14 9) (color-tile 3 14 9)))
         (row (color-tile 4 12 8))
         (hidden (color-tile 5 9 7))
         (board (clim3:bboard* row hidden)))
    (setf (clim3:hpos hidden) 700)
    (values
     (let ((others (list (clim3:hbox* label (clim3:pile piled) board (clim3:brick 5 5))
                         (clim3:bboard* to) from))
           (acting (make-instance 'acts-when-asked)))
       (clim3:pile (if first-p (cons acting others) (append others (list acting)))))
     (ecase action
       (:reparent (lambda ()
                    (setf (clim3:children from) '())
                    (setf (clim3:children to) (list spacer tile asked))))
       (:swap-depths (lambda () (setf (clim3:depth (second piled)) -1)))
       (:attach (lambda () (setf (clim3:children board) (list row hidden (color-tile 0 6 6)))))
       (:detach (lambda () (setf (clim3:children board) (list hidden))))
       (:change-a-hidden-one (lambda ()
                               (setf (clim3:child hidden) (clim3:opaque clim3:+black+))
                               (setf (clim3-ext:hpos hidden) 20)))
       (:move (lambda () (setf (clim3-ext:hpos row) 15)))
       (:resize (lambda () (setf (clim3:hsprawl row) (clim3-sprawl:sprawl 25 25 25))))
       (:look (lambda () (setf (clim3:child row) (clim3:opaque clim3:+black+)))))
     label spacer)))

(defproperty marks.a-zone-can-change-others-when-asked
    ((action (gen-member :reparent :swap-depths :attach :detach :change-a-hidden-one :move
                         :resize :look))
     (calls (gen-integer-in 0 14)) (first-p (gen-boolean)) (checked-p (gen-boolean)))
    (:suite :clim3.properties.marks)
  "Whenever that is, the window shows it in the end, and the check has no complaint."
  (let ((*outside* 0)
        (*calls-until-it-acts* nil)
        (clim3-ext:*check-noted-changes-p*
          (or checked-p clim3-ext:*check-noted-changes-p*)))
    (multiple-value-bind (page act label spacer) (page-for-acting action first-p)
      (let ((*act* act))
        (call-with-marks-window
         (clim3:wrap page)
         (lambda (entry)
           (clim3-framebuffer:update-entry entry)
           (label-change label 3)
           (setf *calls-until-it-acts* calls)
           (loop repeat 4 do (clim3-framebuffer:update-entry entry))
           (holds-nodes entry)
           (loop for size in '(500 0 3)
                 do (setf (clim3:vsprawl spacer) (clim3-sprawl:sprawl size size size))
                    (clim3-framebuffer:update-entry entry)
                    (holds-nodes entry))
           (setf *calls-until-it-acts* nil)
           (holds-complete entry)))))))

;;; A zone is in another window for some time, where a part of it is not visible.

(defproperty marks.a-zone-comes-back-from-another-window
    ((place (gen-member 0 25 30 31)) (seen-p (gen-boolean)) (same-parent-p (gen-boolean)))
    (:suite :clim3.properties.marks)
  (let* ((tile (clim3:brick 10 10 (clim3:opaque clim3:+red+)))
         (box (clim3:brick 50 50 (clim3:wrap (clim3:bboard* tile))))
         (places (list (clim3:wrap box) (clim3:wrap)))
         (other (clim3:bboard '())))
    (setf (clim3:vpos tile) 30)
    (call-with-marks-window
     (clim3:wrap (clim3:bboard* (clim3:pile places)))
     (lambda (entry)
       (call-with-marks-window
        (clim3:wrap other)
        (lambda (other-entry)
          (setf (clim3:child (first places)) nil)
          (setf (clim3:children other) (list box))
          (clim3-framebuffer:update-entry other-entry)
          (holds-nodes other-entry)
          (when seen-p
            (clim3-framebuffer:update-entry entry)
            (holds-nodes entry))
          (setf (clim3:children other) '())
          (setf (clim3:vpos tile) 500)
          (setf (clim3:child (if same-parent-p (first places) (second places))) box)
          (clim3-framebuffer:update-entry entry)
          (holds-nodes entry)
          (setf (clim3:vpos tile) place)
          (clim3-framebuffer:update-entry entry)
          (holds-nodes entry)
          (holds-complete entry)
          (clim3-framebuffer:update-entry other-entry)
          (holds-complete other-entry))
        :width 100 :height 20))
     :width 100 :height 100)))

;;; What is called during an update opens the window again, or updates it.

(defvar *disturb* nil)
(defclass disturbs (clim3:wrap clim3:visit) ())
(defun disturb (when)
  (when (and *disturb* (eq when (first *disturb*)))
    (funcall (second (shiftf *disturb* nil)))))
(defmethod clim3-ext:paint :before ((zone disturbs)) (disturb :paint))
(defmethod clim3-ext:appearance :before ((zone disturbs)) (disturb :appearance))
(defmethod clim3-ext:impose-child-layouts :before ((zone disturbs)) (disturb :layout))
(defmethod clim3:enter progn ((zone disturbs)) (disturb :enter))

(defproperty marks.a-window-can-be-disturbed-during-an-update
    ((when (gen-member :paint :appearance :layout :enter))
     (what (gen-member :reconnect :update :disconnect)))
    (:suite :clim3.properties.marks)
  (let* ((spacer (clim3:brick 10 5))
         (tile (color-tile 0 10 10))
         (label (color-tile 1 8 4))
         (disturbing (make-instance 'disturbs :child (color-tile 2 20 10)))
         (root (clim3:wrap (clim3:bboard* (clim3:vbox* label disturbing spacer tile))))
         (*disturb* nil))
    (call-with-marks-window
     root
     (lambda (entry)
       (let* ((port (clim3-framebuffer:port entry))
              (*disturb*
                (list when
                      (lambda ()
                        (ecase what
                          (:update (clim3-framebuffer:update-entry entry))
                          (:disconnect (clim3:disconnect root port))
                          (:reconnect (clim3:disconnect root port)
                                      (clim3:connect root port)))))))
         (label-change label 3)
         (clim3-ext:note-changed disturbing)
         (setf (clim3:child disturbing) (color-tile 4 20 10))
         (when (eq when :enter)
           (clim3-framebuffer:handle-pointer-position entry 3 7))
         (clim3-framebuffer:update-entry entry)
         (holds (null *disturb*))
         (let ((live (clim3-framebuffer:find-zone-entry port root)))
           (cond ((null live)
                  (holds (every #'null (mapcar #'clim3-zone::node (all-zones root)))))
                 (t
                  (loop for size in '(500 3 8)
                        do (setf (clim3:vsprawl spacer) (clim3-sprawl:sprawl size size size))
                           (clim3-framebuffer:update-entry live)
                           (holds-nodes live)
                           (holds-complete live))
                  (unless (eq live entry)
                    (clim3:disconnect root port))))))))))

;;; While everything moves, every node is made again without looking at the old ones.

(defun page-with-a-scroller (pane-width)
  "Return a page, a scroller that is PANE-WIDTH units wide, its rows, a caret, and a flow."
  (let* ((rows (clim3:vbox (loop for i below 60 collect (color-tile i (- pane-width 2) 5))))
         (scroller (clim3:vscroll rows))
         (caret (clim3:brick 2 6))
         (outside (make-instance 'looks-outside)))
    (values (clim3:hbox* (clim3:brick pane-width 60 scroller) caret outside)
            scroller rows caret)))

(defproperty marks.the-way-of-updating-changes
    ((steps (list (gen-member :scroll :scroll :scroll :caret :outside :nothing :row :reverse
                              :detach :interrupt)
                  :min-length 1 :max-length 14))
     (pane-width (gen-member 28 70)))
    (:suite :clim3.properties.marks)
  "Scrolling, small changes, and interruptions in any order show the right pixels."
  (let ((clim3-framebuffer::*many-nodes* 6)
        (*outside* 0))
    (multiple-value-bind (page scroller rows caret) (page-with-a-scroller pane-width)
      (let ((place (clim3:wrap page))
            (stop (make-instance 'stops-the-update :child (color-tile 3 3 3))))
        (call-with-marks-window
         (clim3:wrap (clim3:vbox* place stop))
         (lambda (entry)
           (loop for step in steps
                 for n from 1
                 do (ecase step
                      (:scroll (clim3:scroll-to scroller 0 (mod (* 7 n) 200)))
                      (:caret (setf (clim3:child caret) (clim3:opaque (aref *zone-colors*
                                                                            (mod n 6)))))
                      (:outside (setf *outside* n))
                      (:nothing nil)
                      (:row (label-change (elt (coerce (clim3:children rows) 'list) 20) n))
                      (:reverse (setf (clim3:children rows)
                                      (reverse (coerce (clim3:children rows) 'list))))
                      (:detach (setf (clim3:child place)
                                     (if (null (clim3:child place)) page nil)))
                      (:interrupt
                       (clim3-ext:note-changed stop)
                       (catch 'stopped
                         (let ((*stop-p* t))
                           (clim3-framebuffer:update-entry entry)))))
                    (clim3-framebuffer:update-entry entry)
                    (holds-nodes entry))
           (holds-complete entry)))))))

(defproperty marks.scrolling-is-noticed
    ((pane-width (gen-member 28 70)) (count (gen-integer-in 3 9)))
    (:suite :clim3.properties.marks)
  "Two updates that move everything are enough, and one small change ends it."
  (let ((clim3-framebuffer::*many-nodes* 6))
    (multiple-value-bind (page scroller rows caret) (page-with-a-scroller pane-width)
      (declare (ignore rows))
      (call-with-marks-window
       (clim3:wrap page)
       (lambda (entry)
         (flet ((change-caret (n)
                  (setf (clim3:child caret) (clim3:opaque (aref *zone-colors* (mod n 6))))
                  (work-of-an-update entry)))
           (change-caret 0)
           (loop for n from 1 to count
                 do (clim3:scroll-to scroller 0 (* 7 n))
                    (let ((work (work-of-an-update entry)))
                      (holds (eq (>= n 2) (clim3-framebuffer::everything-changes-p entry)))
                      ;; Nobody looks for zones to ask, and nothing leads to a node.
                      (when (> n 2)
                        (holds (zerop (getf work :zones-examined)) "~S" work))
                      (holds (eq (> n 2) (null (clim3-zone::node scroller))))))
           ;; Nothing changes meanwhile.
           (clim3-framebuffer:update-entry entry)
           (holds (clim3-framebuffer::everything-changes-p entry))
           (change-caret 1)
           (holds (not (clim3-framebuffer::everything-changes-p entry)))
           ;; This one makes every node once more and gives the zones their nodes.
           (change-caret 2)
           (holds (not (null (clim3-zone::node scroller))))
           (let ((work (change-caret 3)))
             (holds (<= (getf work :nodes-built) 2) "~S" work))
           ;; In turns, everything never changes twice in a row.
           (loop for n from 1 to 4
                 do (clim3:scroll-to scroller 0 (* 9 n))
                    (clim3-framebuffer:update-entry entry)
                    (holds (<= (getf (change-caret n) :nodes-built) 2)))
           (holds-complete entry)))))))

;;; The pointer stays where it is while the rows below it are scrolled.

(defclass lights-up (clim3:wrap clim3:visit)
  ((%tile-height :initarg :tile-height :initform 5 :reader tile-height)))
(defmethod clim3:enter progn ((zone lights-up))
  (setf (clim3:child zone) (color-tile 1 26 (tile-height zone))))
(defmethod clim3:leave progn ((zone lights-up))
  (setf (clim3:child zone) (color-tile 2 26 (tile-height zone))))

;;; What has to be laid out, wherever it is

(defclass stops-the-layout (clim3:wrap) ())

(defmethod clim3-ext:impose-child-layouts :after ((zone stops-the-layout))
  (when *stop-p*
    (throw 'stopped nil)))

(defun page-with-a-panel ()
  "Return a page of a panel beside a scroller, the panel, a zone that stops the layout, the
scroller, and the zones that hold the contents of the rows.  Every fifth row must be asked."
  (let* ((holders (loop for i below 40
                        collect (clim3:wrap (color-tile i 20 5))))
         (rows (loop for holder in holders
                     for i from 0
                     collect (if (zerop (mod i 5))
                                 (make-instance 'lays-out-outside :child holder)
                                 (clim3:border 1 holder))))
         (scroller (clim3:vscroll (clim3:vbox rows)))
         (panel (clim3:wrap (color-tile 1 8 20)))
         (stop (make-instance 'stops-the-layout :child (clim3:brick 40 60 scroller))))
    (values (clim3:hbox* panel stop) panel stop scroller holders)))

;;; A class that nobody has declared can read what the layout of an earlier zone has set

(defclass follows-another (clim3:wrap)
  ((followed :initarg :followed :reader followed)))

(defmethod clim3-ext:impose-child-layouts :after ((zone follows-another))
  (setf (clim3-ext:hpos (clim3:child zone)) (clim3:width (followed zone))))

(defun deep-brick (zone depth)
  "A zone that contains ZONE and has the same size whatever that contains."
  (loop repeat depth
        do (setf zone (clim3:brick 40 8 (clim3:bboard* zone))))
  (clim3:brick 40 8 zone))

(defproperty marks.an-undeclared-layout-comes-after-the-zones-before-it
    ((sizes (list (gen-integer-in 1 20) :min-length 1 :max-length 5))
     (depth (gen-integer-in 0 2)) (followed-depth (gen-integer-in 0 2))
     (between (gen-integer-in 0 3)) (container (gen-member :vbox :pile :window)))
    (:suite :clim3.properties.marks)
  "Nothing marks the zone that reads, so it has to be laid out in the right order."
  (let* ((followed (clim3:wrap (color-tile 1 5 4)))
         (follower (make-instance 'follows-another
                                  :followed followed :child (color-tile 2 6 4)))
         (first (deep-brick (clim3:bboard* followed) followed-depth))
         (last (deep-brick follower depth))
         (tiles (loop for i below between collect (color-tile i 40 4)))
         (window (clim3:window
                  (ecase container
                    (:vbox (clim3:vbox (append (list first) tiles (list last))))
                    (:pile (clim3:pile (append (list first) tiles (list last))))
                    (:window (clim3:vbox (cons first tiles)))))))
    (when (eq container :pile)
      (setf (clim3:depth last) -1))
    (call-with-marks-window
     window
     (lambda (entry)
       (when (eq container :window)
         (let ((layer (make-instance 'clim3-ext:layer)))
           (clim3-ext:float-zone layer last)
           (clim3-ext:add-layer window layer))
         (clim3-framebuffer:update-entry entry))
       (dolist (size sizes)
         (setf (clim3:child followed) (color-tile size size 4))
         (clim3-framebuffer:update-entry entry)
         (holds (= size (clim3:width followed)))
         (holds (= size (clim3:hpos (clim3:child follower))))
         (holds-current entry))
       (holds-complete entry)))))

;;; An image of a zone in a window lays it out, so its layout is not due any more

(defproperty marks.an-image-does-not-hide-who-must-be-asked
    ((kind (gen-member :zone :slider :child))
     (steps (list (tuple (gen-boolean) (gen-integer-in 0 9)) :min-length 1 :max-length 4)))
    (:suite :clim3.properties.marks)
  "A zone gets a class that nobody has declared, and an image is made before the update."
  (let* ((*outside* 0)
         (changing (ecase kind
                     ((:zone :child) (clim3:wrap (color-tile 1 5 4)))
                     (:slider (clim3-gadgets:slider :min 0 :max 10 :value 0))))
         (root (clim3:wrap
                (clim3:brick 60 20 (if (eq kind :slider)
                                       changing
                                       (clim3:hbox* changing (color-tile 2 6 4)
                                                    (clim3:sponge)))))))
    (call-with-marks-window
     root
     (lambda (entry)
       (clim3-framebuffer:update-entry entry)
       (change-class changing (ecase kind
                                (:zone 'lays-out-outside)
                                (:slider 'slider-outside)
                                (:child 'wants-outside)))
       (loop for (image-p value) in steps
             do (when image-p
                  (clim3:zone-pixels root))
                (setf *outside* value)
                (clim3-framebuffer:update-entry entry)
                (holds-current entry)
                (holds-complete entry))))))

(defun update-in-one-round (entry)
  (let ((clim3-framebuffer::*maximum-update-rounds* 1))
    (clim3-framebuffer:update-entry entry))
  (holds (not (clim3-zone::changed-p (clim3-framebuffer:zone entry)))))

(defproperty marks.whatever-comes-into-view-is-laid-out
    ((steps (list (tuple (gen-member :row :row :scroll :scroll :panel :outside :interrupt)
                         (gen-integer-in 0 39) (gen-integer-in 1 12) (gen-boolean))
                  :min-length 1 :max-length 12)))
    (:suite :clim3.properties.marks)
  "A row can change while nobody sees it, and several things can change before an update.
One round is enough: if the layout overlooks a zone, then the walk finds that out, and the
next round repairs it."
  (let ((*outside* 0))
    (multiple-value-bind (page panel stop scroller holders) (page-with-a-panel)
      (call-with-marks-window
       (clim3:wrap page)
       (lambda (entry)
         (loop for (kind n size update-p) in steps
               do (ecase kind
                    (:row (setf (clim3:child (elt holders n))
                                (color-tile size (+ 10 size) (+ 3 (mod size 5)))))
                    (:scroll (clim3:scroll-to scroller 0 (* 5 n)))
                    (:panel (setf (clim3:child panel) (color-tile n size 20)))
                    (:outside (setf *outside* n))
                    (:interrupt
                     (clim3-ext:note-changed stop)
                     (catch 'stopped
                       (let ((*stop-p* t))
                         (clim3-framebuffer:update-entry entry)))))
                  (when update-p
                    (update-in-one-round entry)
                    (holds-current entry)))
         (update-in-one-round entry)
         (holds-current entry)
         (holds-complete entry))))))

(defproperty marks.new-contents-are-noticed
    ((kind (gen-member :changed :replaced :all-new)) (count (gen-integer-in 2 6)))
    (:suite :clim3.properties.marks)
  "Zones that are new count as well, but those that are shown for the first time only once."
  (let ((clim3-framebuffer::*many-nodes* 6)
        (cells '())
        (flow (clim3:flow '()))
        (holder (clim3:wrap)))
    (flet ((new-cells (n)
             (setf cells (loop for i below 12 collect (clim3:wrap (color-tile (+ i n)))))))
      (setf (clim3:children flow) (new-cells 0)
            (clim3:child holder) flow)
      (call-with-marks-window
       (clim3:wrap holder)
       (lambda (entry)
         (flet ((change-everything (n)
                  (ecase kind
                    (:changed (loop for cell in cells
                                    for i from n
                                    do (setf (clim3:child cell) (color-tile i))))
                    (:replaced (setf (clim3:children flow) (new-cells n)))
                    (:all-new (setf flow (clim3:flow (new-cells n))
                                    (clim3:child holder) flow)))
                  (clim3-framebuffer:update-entry entry)
                  (clim3-framebuffer::everything-changes-p entry))
                (change-one (n)
                  (setf (clim3:child (third cells)) (color-tile n))
                  (work-of-an-update entry)))
           (change-one 1)
           ;; In turns with small changes, the small ones stay cheap.
           (loop for n from 1 to 3
                 do (holds (not (change-everything n)))
                    (holds (< (getf (change-one n) :nodes-built) 12)))
           (loop for n from 1 to count
                 do (holds (eq (>= n 2) (change-everything n))))
           (change-one 4)
           (holds (not (clim3-framebuffer::everything-changes-p entry)))
           (change-one 5)
           (let ((work (change-one 0)))
             (holds (< (getf work :nodes-built) 12) "~S" work))
           (holds-nodes entry)
           (holds-complete entry)))))))

(defproperty marks.scrolling-below-the-pointer-is-noticed-once
    ((step (gen-integer-in 5 9)) (chat-p (gen-boolean)))
    (:suite :clim3.properties.marks)
  "The small second round of each update does not end the way that the large one asks for."
  (let* ((clim3-framebuffer::*many-nodes* 6)
         (clim3-framebuffer::*updates-between-trials* 1000)
         (rows (loop for i below 250
                     collect (let ((height (if chat-p (+ 3 (mod (* 7 i) 11)) 5)))
                               (make-instance 'lights-up :child (color-tile 2 26 height)
                                                         :tile-height height))))
         ;; The entries of a chat have different heights, with gaps between them, so that each
         ;; step paints another area.
         (scroller (clim3:vscroll (clim3:vbox (if chat-p
                                                  (loop for row in rows
                                                        collect row
                                                        collect (clim3:brick 26 4))
                                                  rows)))))
    (call-with-marks-window
     (clim3:wrap (clim3:brick 28 60 scroller))
     (lambda (entry)
       (clim3-framebuffer:handle-pointer-position entry 10 20)
       (clim3-framebuffer:update-entry entry)
       (let ((changes 0) (before nil) (lit '()))
         (loop for n from 1 to 100
               do (clim3:scroll-to scroller 0 (* step n))
                  (clim3-framebuffer:update-entry entry)
                  (pushnew (position-if (lambda (row)
                                          (eq (clim3:color (clim3:child (clim3:child row)))
                                              (aref *zone-colors* 1)))
                                        rows)
                           lit)
                  (let ((now (clim3-framebuffer::everything-changes-p entry)))
                    (unless (eq before now) (incf changes))
                    (setf before now)))
         ;; Another row is below the pointer again and again.
         (holds (> (length lit) (if chat-p 20 50)))
         (holds before)
         (holds (= changes 1) "~D" changes)
         (holds-complete entry))))))

;;; An interruption in a window whose marks can not be believed is not hidden.

(defproperty marks.an-interruption-without-marks-is-not-hidden
    ((bare-p (gen-boolean)) (scrolls (gen-integer-in 0 3)))
    (:suite :clim3.properties.marks)
  (let ((clim3-framebuffer::*many-nodes* 6)
        (stop (make-instance 'stops-the-update :child (color-tile 3 3 3))))
    (multiple-value-bind (page scroller) (page-with-a-scroller 28)
      (call-with-marks-window
       (clim3:wrap (clim3:vbox* page
                                (if bare-p
                                    (clim3:brick 5 5 (make-instance 'bare-leaf))
                                    (clim3:brick 5 5))
                                stop))
       (lambda (entry)
         (loop for n from 1 to scrolls
               do (clim3:scroll-to scroller 0 (* 7 n))
                  (clim3-framebuffer:update-entry entry))
         (clim3-ext:note-changed stop)
         (holds (null (catch 'stopped
                        (let ((*stop-p* t))
                          (clim3-framebuffer:update-entry entry))
                        :not-stopped)))
         (holds (null (clim3-zone::node scroller)))
         (clim3-framebuffer:update-entry entry)
         (holds-nodes entry)
         (holds-complete entry))))))

;;; A node that has been given up can be in an old generation of the garbage collector.
;;; If it led to the node that replaced it, then none of them would ever be given back.

(defun nodes-in (skeleton)
  (cons skeleton (mapcan #'nodes-in
                         (copy-list (clim3-framebuffer::skeleton-children skeleton)))))

(defproperty marks.given-up-nodes-lead-to-nothing
    ((steps (list (gen-member :scroll :caret :row :reverse) :min-length 1 :max-length 10))
     (many-nodes (gen-member 6 1000)))
    (:suite :clim3.properties.marks)
  (let ((clim3-framebuffer::*many-nodes* many-nodes))
    (multiple-value-bind (page scroller rows caret) (page-with-a-scroller 28)
      (call-with-marks-window
       (clim3:wrap page)
       (lambda (entry)
         (loop for step in steps
               for n from 1
               for before = (nodes-in (clim3-framebuffer::hierarchy entry))
               do (ecase step
                    (:scroll (clim3:scroll-to scroller 0 (mod (* 7 n) 200)))
                    (:caret (setf (clim3:child caret)
                                  (clim3:opaque (aref *zone-colors* (mod n 6)))))
                    (:row (label-change (elt (coerce (clim3:children rows) 'list) 5) n))
                    (:reverse (setf (clim3:children rows)
                                    (reverse (coerce (clim3:children rows) 'list)))))
                  (clim3-framebuffer:update-entry entry)
                  (let ((after (nodes-in (clim3-framebuffer::hierarchy entry))))
                    (holds (every (lambda (node)
                                    (let ((parent (clim3-framebuffer::skeleton-parent node)))
                                      (or (null parent)
                                          (not (member parent after :test #'eq)))))
                                  (set-difference before after :test #'eq))))))))))

;;; A zone that is asked for its look moves other zones that are visible.

(defvar *move* nil)

(defclass moves-others (looks-outside) ())

(defmethod clim3-ext:appearance :before ((zone moves-others))
  (when *move*
    (funcall (shiftf *move* nil))))

(defun red-tile ()
  (clim3:brick 10 10 (clim3:opaque clim3:+red+)))

(defun set-height (spacer height)
  (setf (clim3:vsprawl spacer) (clim3-sprawl:sprawl height height height)))

(defproperty marks.a-zone-moves-after-its-node-was-made
    ((same-place-p (gen-boolean)) (then (gen-member 500 5 0)))
    (:suite :clim3.properties.marks)
  (let* ((box (clim3:bboard* (red-tile)))
         (from (clim3:bboard* box))
         (spacer (clim3:brick 10 0))
         (to (clim3:vbox* spacer))
         (trigger (make-instance 'moves-others))
         (*move* nil))
    (setf (clim3:width box) 50 (clim3:height box) 50)
    (call-with-marks-window
     (clim3:wrap (funcall (if same-place-p #'clim3:pile* #'clim3:hbox*)
                          (clim3:brick 50 50 from) trigger (clim3:brick 50 50 to)))
     (lambda (entry)
       (clim3-framebuffer:update-entry entry)
       (setf (clim3:width box) 40)
       (setf (clim3:depth trigger) 0)
       (setf *move* (lambda ()
                      (setf (clim3:children from) '())
                      (setf (clim3:children to) (list spacer box))))
       (clim3-framebuffer:update-entry entry)
       (holds (null *move*))
       (holds-nodes entry)
       (holds-complete entry)
       (set-height spacer then)
       (clim3-framebuffer:update-entry entry)
       (holds-nodes entry)
       (holds-complete entry))
     :width 120 :height 60)))

(defproperty marks.a-zone-leaves-a-parent-that-loses-its-marks
    ((attached-p (gen-boolean)) (then (gen-member 0 5)))
    (:suite :clim3.properties.marks)
  (let* ((tile (red-tile))
         (holder (clim3:bboard '()))
         (outer (clim3:wrap tile))
         (pile (clim3:pile* holder outer)))
    (call-with-marks-window
     (clim3:wrap pile)
     (lambda (entry)
       (clim3-framebuffer:update-entry entry)
       (change-class outer 'bare-root)
       (cond (attached-p
              (setf (clim3:child outer) (color-tile 3 5 5)))
             (t
              (setf (clim3:children pile) (list holder))
              (setf (clim3:child outer) nil)))
       (setf (clim3:children holder) (list tile))
       ;; Out of the window, so that no node is made for it.
       (setf (clim3:vpos tile) 500)
       (clim3-framebuffer:update-entry entry)
       (holds-nodes entry)
       (setf (clim3:vpos tile) then)
       (clim3-framebuffer:update-entry entry)
       (holds-nodes entry)
       (holds-complete entry)))))

(defproperty marks.a-zone-moves-to-another-window-while-it-is-built
    ((how (gen-member :update :wrap)) (then (gen-member 500 5)))
    (:suite :clim3.properties.marks)
  (let* ((trigger (make-instance 'moves-others))
         (sub (clim3:hbox* trigger (red-tile)))
         (holder (clim3:wrap sub))
         (root (clim3:wrap holder))
         (spacer (clim3:brick 10 0))
         (box (clim3:vbox* spacer))
         (*move* nil))
    (call-with-marks-window
     root
     (lambda (entry)
       (call-with-marks-window
        (clim3:wrap box)
        (lambda (other)
          (let ((port (clim3-framebuffer:port entry)))
            (dolist (window (list entry other))
              (clim3-framebuffer:update-entry window))
            (setf (clim3:depth trigger) 0)
            (setf *move*
                  (ecase how
                    (:update (lambda ()
                               (setf (clim3:child holder) nil)
                               (setf (clim3:children box) (list spacer sub))
                               (clim3-framebuffer:update-entry other)))
                    (:wrap (lambda ()
                             (clim3:disconnect root port)
                             (setf (clim3:children box) (list spacer root))
                             (clim3-framebuffer:update-entry other)))))
            (clim3-framebuffer:update-entry entry)
            (holds (null *move*))
            (clim3-framebuffer:update-entry other)
            (holds-nodes other)
            (holds-complete other)
            (set-height spacer then)
            (clim3-framebuffer:update-entry other)
            (holds-nodes other)
            (holds-complete other)
            (when (eq how :update)
              (clim3-framebuffer:update-entry entry)
              (holds-nodes entry)
              (holds-complete entry)))))))))

;;; Something is interrupted between two children of a zone that is kept, and a zone
;;; further up goes on.

(defvar *questions-left* nil)

(defclass goes-on (clim3:wrap) ())
(defmethod clim3-ext:map-over-children-top-to-bottom :around (function (zone goes-on))
  (declare (ignore function))
  (catch 'interrupted (call-next-method)))

(defclass stops-at-its-place (clim3:wrap) ())
(defmethod clim3:hpos :before ((zone stops-at-its-place))
  (when (and *questions-left* (minusp (decf *questions-left*)))
    (setf *questions-left* nil)
    (throw 'interrupted nil)))

(defproperty marks.somebody-goes-on-after-an-interruption
    ((questions (gen-integer-in 0 60)))
    (:suite :clim3.properties.marks)
  (let ((places (loop repeat 2
                      collect (make-instance 'stops-at-its-place :child (clim3:brick 10 10))))
        (tiles (loop repeat 2 collect (red-tile)))
        (*questions-left* nil))
    (call-with-marks-window
     (clim3:wrap (make-instance 'goes-on :child (clim3:hbox places)))
     (lambda (entry)
       (clim3-framebuffer:update-entry entry)
       (mapc (lambda (place tile) (setf (clim3:child place) tile)) places tiles)
       (setf *questions-left* questions)
       ;; An interruption of the check itself would look like a difference.
       (let ((clim3-ext:*check-noted-changes-p* nil))
         (catch 'interrupted
           (clim3-framebuffer:update-entry entry)))
       (setf *questions-left* nil)
       (holds-nodes entry)
       (clim3-ext:note-changed (first places))
       (clim3-framebuffer:update-entry entry)
       (holds-nodes entry)
       (holds-complete entry)))))

;;; The way of updating does not stay the same for ever, and does not swing.

(defproperty marks.nothing-is-painted-for-many-nodes
    ((count (gen-integer-in 10 20)) (large-p (gen-boolean)))
    (:suite :clim3.properties.marks)
  (let* ((clim3-framebuffer::*many-nodes* 6)
         (caret (color-tile 0 2 6))
         (cells (loop repeat count collect (clim3:bboard* (red-tile))))
         (page (clim3:bboard (cons caret cells))))
    (call-with-marks-window
     (clim3:wrap page)
     (lambda (entry)
       (flet ((widen (width move)
                (dolist (cell cells)
                  (setf (clim3:width cell) width)
                  (incf (clim3:hpos cell) move))
                (clim3-framebuffer:update-entry entry)))
         (widen 20 (if large-p 1 0))
         (widen 25 0)
         (widen 30 0)
         (loop for color from 1 to 3
               do (setf (clim3:child caret) (clim3:opaque (aref *zone-colors* color)))
                  (clim3-framebuffer:update-entry entry))
         (holds (not (clim3-framebuffer::everything-changes-p entry)))
         (holds-complete entry))))))

;;; Even an application that changes everything each time gets another trial.

(defproperty marks.the-other-way-is-tried-again ((updates (gen-integer-in 3 9)))
    (:suite :clim3.properties.marks)
  (let ((clim3-framebuffer::*many-nodes* 6)
        (clim3-framebuffer::*updates-between-trials* updates))
    (multiple-value-bind (page scroller) (page-with-a-scroller 28)
      (call-with-marks-window
       (clim3:wrap page)
       (lambda (entry)
         (let ((ways (loop for n from 1 to 30
                           do (clim3:scroll-to scroller 0 (* 7 n))
                              (clim3-framebuffer:update-entry entry)
                              (holds-nodes entry)
                           collect (clim3-framebuffer::everything-changes-p entry))))
           (holds (> (count nil ways) 3) "~S" ways)
           (holds (find t ways :from-end t :end 5) "~S" ways)
           (holds (<= (loop for rest on ways
                            maximize (or (position nil rest) (length rest)))
                      updates)
                  "~S" ways)
           (holds-complete entry)))))))

;;; What the check must find.

(defclass forgets-to-note (clim3:wrap) ())
(defmethod clim3-ext:appearance ((zone forgets-to-note))
  (clim3-ext:note-changed (clim3:child zone))
  *outside*)
(clim3-ext:declare-changes-noted '(forgets-to-note))

(defproperty marks.the-check-is-not-deceived ((marks-p (gen-boolean)))
    (:suite :clim3.properties.marks)
  "Neither by a zone that marks something when it is asked, nor by a stale list."
  (let ((*outside* 0)
        (clim3-ext:*check-noted-changes-p* nil)
        (zone (if marks-p
                  (make-instance 'forgets-to-note :child (color-tile 1))
                  (make-instance 'looks-outside))))
    (call-with-marks-window
     (clim3:wrap (clim3:hbox* zone (color-tile 2)))
     (lambda (entry)
       (clim3-framebuffer:update-entry entry)
       (if marks-p
           (incf *outside*)
           (let* ((hierarchy (clim3-framebuffer::hierarchy entry))
                  (stale (copy-structure
                          (find zone (nodes-in hierarchy)
                                :key #'clim3-framebuffer::skeleton-zone))))
             (incf (clim3-framebuffer::skeleton-hpos stale) 3)
             (push stale (clim3-framebuffer::skeleton-asked-children hierarchy))))
       (let ((clim3-ext:*check-noted-changes-p* t))
         (holds (typep (nth-value 1 (ignore-errors
                                     (clim3-framebuffer::check-display entry)))
                       'error)))))))

;;; Whatever applications do in the middle of a round.  Two windows show containers, and
;;; zones move between these.  Some of the zones carry out operations when they are asked
;;; or painted or laid out.

(defvar *acts* nil
  "NIL, or a moment, the number of calls to let pass before it, and a function.")

(defun act-at (moment)
  (when (and *acts* (eq moment (first *acts*)) (minusp (decf (second *acts*))))
    (funcall (third (shiftf *acts* nil)))))

(defclass acts (clim3:wrap clim3:visit) ())
(defmethod clim3-ext:appearance :before ((zone acts)) (act-at :appearance))
(defmethod clim3-ext:paint :before ((zone acts)) (act-at :paint))
(defmethod clim3-ext:impose-child-layouts :after ((zone acts)) (act-at :layout))
(defmethod clim3:enter progn ((zone acts)) (act-at :enter))

(defclass acts-and-goes-on (acts goes-on) ())

(defclass bare-wrap (bare-root) ())
(defmethod clim3-ext:compute-hsprawl ((zone bare-wrap))
  (setf (clim3:hsprawl zone) (clim3:hsprawl (clim3:child zone))))
(defmethod clim3-ext:compute-vsprawl ((zone bare-wrap))
  (setf (clim3:vsprawl zone) (clim3:vsprawl (clim3:child zone))))

(defun sum-of-places (zone)
  "Depends on where ZONE and everything in it is."
  (let ((sum (+ (or (clim3:hpos zone) 0) (or (clim3:width zone) 0))))
    (when (typep zone 'clim3-ext:compound-mixin)
      (clim3-ext:map-over-children (lambda (child) (incf sum (sum-of-places child))) zone))
    sum))

(defun sum-of-places-before (zone)
  "The same for all zones in the window that are laid out before those that contain ZONE."
  (loop for child = zone then parent
        for parent = (clim3-ext:parent child)
        while (clim3:zone-p parent)
        sum (let ((sum 0))
              (block nil
                (clim3-ext:map-over-children
                 (lambda (sibling)
                   (when (eq sibling child)
                     (return))
                   (incf sum (sum-of-places sibling)))
                 parent))
              sum)))

(defclass reads-what-is-before (clim3:wrap) ())
(defmethod clim3-ext:impose-child-layouts :after ((zone reads-what-is-before))
  (setf (clim3-ext:hpos (clim3:child zone)) (mod (sum-of-places-before zone) 7)))

(define-generator gen-stirring () #'consp
  (frequency (6 (tuple :move (gen-integer-in 0 7) (gen-integer-in 0 7)))
             (2 (tuple :detach (gen-integer-in 0 7)))
             (2 (tuple :place (gen-integer-in 0 7) (gen-member 0 3 500)))
             (2 (tuple :space (gen-integer-in 0 7) (gen-member 0 5 500)))
             (2 (tuple :color (gen-integer-in 0 7) (gen-integer-in 0 5)))
             (1 (tuple :width (gen-integer-in 0 7) (gen-integer-in 3 12)))
             (1 (tuple :reverse (gen-integer-in 0 7)))
             (1 (tuple :note (gen-integer-in 0 7)))
             (2 (tuple :class (gen-integer-in 2 5)
                       (gen-member 'clim3:wrap 'bare-wrap 'wrap-of-unknown-look 'acts
                                   'acts-and-goes-on 'reads-what-is-before
                                   'reads-what-is-before)))
             (2 (tuple :update (gen-integer-in 0 1)))
             (1 (tuple :reconnect (gen-integer-in 0 1)))
             (1 (tuple :image (gen-integer-in 0 1)))
             (1 (gen-member '(:throw)))))

(defstruct (stirred (:copier nil))
  "Two roots and their first windows, the containers, and the zones that move.  The last
two containers are also the last two zones, and only the first six ever contain them."
  roots entries containers zones spacers colors)

(defun make-stirred-zones (kinds)
  (let* ((colors (loop for i below 8 collect (clim3:opaque (aref *zone-colors* (mod i 6)))))
         (tiles (loop for color in colors collect (clim3:brick 9 7 color)))
         (spacers (loop repeat 8 collect (clim3:brick 4 0)))
         (containers (loop for kind in kinds
                           for spacer in spacers
                           collect (funcall kind (list spacer))))
         (zones (loop for tile in tiles
                      for i from 0
                      collect (case i
                                ((0 1) tile)
                                ((2 3) (clim3:wrap tile))
                                (4 (make-instance 'acts :child tile))
                                (5 (make-instance 'acts-and-goes-on :child tile))
                                (t (elt containers i))))))
    (loop for i from 6 to 7
          do (setf (clim3:children (elt containers i))
                   (list (elt spacers i) (elt tiles i))))
    (make-stirred
     :containers containers :zones zones :spacers spacers :colors colors
     :roots (loop for start in '(0 3)
                  collect (clim3:wrap
                           (clim3:hbox (loop for i from start repeat 3
                                             collect (clim3:brick 40 40
                                                                  (elt containers i)))))))))

(defun children-list (zone)
  (coerce (clim3:children zone) 'list))

(defun take-out (zone containers)
  (let ((container (find-if (lambda (container)
                              (member zone (children-list container) :test #'eq))
                            containers)))
    (unless (null container)
      (setf (clim3:children container)
            (remove zone (children-list container) :test #'eq)))))

(defun live-entry (stirred i)
  (let ((root (elt (stirred-roots stirred) i))
        (port (clim3-framebuffer:port (elt (stirred-entries stirred) i))))
    (clim3-framebuffer:find-zone-entry port root)))

(defun stir (stirred operation)
  (destructuring-bind (kind &optional i what) operation
    (let ((containers (stirred-containers stirred))
          (zone (and i (elt (stirred-zones stirred) i))))
      (ecase kind
        (:move (let ((container (elt containers (if (> i 5) (mod what 6) what))))
                 (take-out zone containers)
                 (setf (clim3:children container)
                       (append (children-list container) (list zone)))))
        (:detach (take-out zone containers))
        ;; Any other container decides about this itself.
        (:place (when (typep (clim3-ext:parent zone) '(or null clim3:bboard))
                  (setf (clim3:vpos zone) what)))
        (:space (set-height (elt (stirred-spacers stirred) i) what))
        (:color (setf (clim3:color (elt (stirred-colors stirred) i)) (aref *zone-colors* what)))
        (:width (when (typep (clim3-ext:parent zone) '(or null clim3:bboard))
                  (setf (clim3:width zone) what)))
        (:reverse (setf (clim3:children (elt containers i))
                        (reverse (children-list (elt containers i)))))
        (:note (when (typep zone 'clim3-ext:update-mixin)
                 (clim3-ext:note-changed zone)))
        (:class (change-class zone what))
        (:update (let ((entry (live-entry stirred i)))
                   (unless (null entry)
                     (clim3-framebuffer:update-entry entry))))
        (:reconnect (let ((root (elt (stirred-roots stirred) i))
                          (port (clim3-framebuffer:port (elt (stirred-entries stirred) i))))
                      (when (clim3-framebuffer:find-zone-entry port root)
                        (clim3:disconnect root port)
                        (clim3:connect root port))))
        (:image (let ((root (elt (stirred-roots stirred) i)))
                  (when (live-entry stirred i)
                    (clim3:zone-pixels root))))
        (:throw (throw 'interrupted nil))))))

(defun call-with-stirred-windows (kinds function)
  (let ((stirred (make-stirred-zones kinds)))
    (destructuring-bind (first second) (stirred-roots stirred)
      (call-with-marks-window
       first
       (lambda (first-entry)
         (call-with-marks-window
          second
          (lambda (second-entry)
            (setf (stirred-entries stirred) (list first-entry second-entry))
            (unwind-protect (funcall function stirred)
              (loop for i from 0
                    for entry in (stirred-entries stirred)
                    for live = (live-entry stirred i)
                    do (unless (or (null live) (eq live entry))
                         (clim3:disconnect (clim3-framebuffer:zone live)
                                           (clim3-framebuffer:port live))))))
          :width 100 :height 50))
       :width 100 :height 50))))

(define-generator gen-container-kind () #'symbolp
  (gen-member 'clim3:bboard 'clim3:hbox 'clim3:vbox 'clim3:pile))

(defun stir-two-windows (kinds many-nodes steps)
  (let ((clim3-framebuffer::*many-nodes* many-nodes)
        (*acts* nil))
    (call-with-stirred-windows
     kinds
     (lambda (stirred)
       (loop for i from 0 to 7
             do (stir stirred (list :move i (mod i 6))))
       (loop for (before moment calls during window) in steps
             do (catch 'interrupted
                  (mapc (lambda (operation) (stir stirred operation)) before))
                (setf *acts* (list moment calls
                                   (lambda ()
                                     (mapc (lambda (operation) (stir stirred operation))
                                           during))))
                ;; An interruption of the check would look like a difference.
                (let ((clim3-ext:*check-noted-changes-p*
                        (and clim3-ext:*check-noted-changes-p*
                             (not (find :throw during :key #'first)))))
                  (catch 'interrupted
                    (when (eq moment :enter)
                      (clim3-framebuffer:handle-pointer-position
                       (live-entry stirred window) (+ 3 (* 9 calls)) 4))
                    (stir stirred (list :update window))))
                (setf *acts* nil)
                (loop for i from 0 to 1
                      for entry = (live-entry stirred i)
                      do (clim3-framebuffer:update-entry entry)
                         (holds-nodes entry))
                (loop for i from 0 to 1
                      do (holds-complete (live-entry stirred i))))))))

(define-generator gen-steps () #'listp
  (list (tuple (list (gen-stirring) :min-length 0 :max-length 3)
               (gen-member :appearance :paint :layout :enter)
               (gen-integer-in 0 4)
               (list (gen-stirring) :min-length 0 :max-length 4)
               (gen-integer-in 0 1))
        :min-length 1 :max-length 8))

(define-generator gen-container-kinds () #'consp
  (tuple (gen-container-kind) (gen-container-kind) (gen-container-kind) (gen-container-kind)
         (gen-container-kind) (gen-container-kind) (gen-container-kind) (gen-container-kind)))

(defproperty marks.anything-can-happen-in-the-middle-of-a-round
    ((kinds (gen-container-kinds)) (many-nodes (gen-member 4 1000)) (steps (gen-steps)))
    (:suite :clim3.properties.marks)
  (stir-two-windows kinds many-nodes steps))

(defproperty marks.anything-can-happen-in-the-middle-of-a-check
    ((kinds (gen-container-kinds)) (many-nodes (gen-member 4 1000)) (steps (gen-steps)))
    (:suite :clim3.properties.marks)
  (let ((clim3-ext:*check-noted-changes-p* t))
    (stir-two-windows kinds many-nodes steps)))

(defproperty marks.the-walk-goes-on-when-a-zone-becomes-visible
    ((count (gen-integer-in 1 6)) (appears-p (gen-boolean)))
    (:suite :clim3.properties.marks)
  (let ((tiles (loop for i below count collect (color-tile i)))
        (tile (red-tile))
        (here 20)
        (away 500))
    (loop for other in tiles
          for i from 0
          do (setf (clim3:hpos other) (* 13 i)))
    (setf (clim3:vpos tile) (if appears-p away here))
    (call-with-marks-window
     (clim3:wrap (clim3:bboard (cons tile tiles)))
     (lambda (entry)
       (flet ((life ()
                (clim3-framebuffer::skeleton-life (clim3-framebuffer::hierarchy entry))))
         (let ((life (life)))
           ;; What a layout calls, which only marks the zone itself.
           (setf (clim3-ext:vpos tile) (if appears-p here away))
           (clim3-framebuffer:update-entry entry)
           (holds (eq (life) life))
           (holds-complete entry)))))))

(defproperty marks.a-width-changes-while-it-is-painted
    ((width (gen-integer-in 1 60)))
    (:suite :clim3.properties.marks)
  (stir-two-windows (loop repeat 8 collect 'clim3:bboard) 1000
                    `((((:color 4 1)) :paint 0 ((:width 0 ,width) (:width 4 ,width)) 1))))

(defproperty marks.a-mark-in-another-window-paints-nothing-again
    ((count (gen-integer-in 1 5)))
    (:suite :clim3.properties.marks)
  (let ((other (red-tile))
        (page (make-instance 'acts :child (color-tile 1)))
        (*acts* nil))
    (call-with-damage-window
     (clim3:wrap other) 40 30 1
     (lambda (other-entry)
       (clim3-framebuffer:update-entry other-entry)
       (call-with-damage-window
        (clim3:wrap page) 40 30 1
        (lambda (entry)
          (clim3-framebuffer:update-entry entry)
          (dotimes (i count)
            (setf *acts* (list :paint 0 (lambda () (clim3-ext:note-changed other))))
            (setf (clim3:child page) (color-tile (+ 2 i)))
            (clim3-framebuffer:update-entry entry))
          (holds (zerop (areas-painted-again entry)))))))))
