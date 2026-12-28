(cl:in-package #:clim3-properties)

;;; Lisp forms as typed input. A form is a list of pieces of text, and what is made of them.

(defparameter *form-atoms*
  '("12" "-1.5" "foo" ":key" "cl:car" "|a b|" "x\\ y" "\"a (b\"" "\"q\\\"r\"" "#\\(" "#\\Space"
    "#\\a" "#:new" "#'car" "#xff" "#*101" "()" "nil" "#(1 2)" "#p\"a\"" "|(|" "a|;|b"))

(defparameter *form-spaces* '(" " "  " " #| ) \" #| x |# |# " " ; ) \"
"))

(defun form-text-of (operations)
  "OPERATIONS work on a stack of texts. Return the text of a list of what is left."
  (let ((stack '()))
    (loop for (operation number) in operations
          do (ecase operation
               (:atom (push (elt *form-atoms* (mod number (length *form-atoms*))) stack))
               (:list
                (let* ((count (min (mod number 4) (length stack)))
                       (parts (reverse (subseq stack 0 count))))
                  (setf stack (cons (joined-forms parts number) (nthcdr count stack)))))
               (:quote (unless (null stack)
                         (push (format nil "'~A" (pop stack)) stack)))
               (:backquote (unless (null stack)
                             (push (format nil "`(a ,~A ,@~A)" (first stack) (pop stack))
                                   stack)))))
    (joined-forms (reverse stack) 0)))

(defun joined-forms (texts number)
  (let ((space (elt *form-spaces* (mod number (length *form-spaces*)))))
    (with-output-to-string (stream)
      (write-string "(" stream)
      (loop for (text . rest) on texts
            do (write-string text stream)
               (unless (null rest)
                 (write-string space stream)))
      (write-string ")" stream))))

(defun gen-form-operations ()
  (generator (list (tuple (gen-member :atom :list :quote :backquote) (gen-integer-in 0 87))
                   :max-length 10)))

(defun scan-form (elements)
  "Return the form text, or the condition, and the buffer."
  (let ((buffer (clim3:make-input-buffer elements)))
    (values (handler-case (nth-value 0 (clim3:parse (clim3:ptype 'clim3:form) buffer nil))
              (clim3:parse-error* (condition) condition))
            buffer)))

(defun same-form-p (form1 form2)
  "Uninterned symbols are the same if their names are."
  (cond ((and (consp form1) (consp form2))
         (and (same-form-p (car form1) (car form2)) (same-form-p (cdr form1) (cdr form2))))
        ((and (symbolp form1) (symbolp form2))
         (and (string= form1 form2) (eq (symbol-package form1) (symbol-package form2))))
        ((and (typep form1 'sb-impl::comma) (typep form2 'sb-impl::comma))
         (and (= (sb-impl::comma-kind form1) (sb-impl::comma-kind form2))
              (same-form-p (sb-impl::comma-expr form1) (sb-impl::comma-expr form2))))
        (t
         (equalp form1 form2))))

(defproperty forms.a-form-is-read-as-the-reader-reads-it
    ((operations (gen-form-operations)) (after (gen-member "" " " " x" ")" "\"")))
    (:suite :clim3.properties.forms)
  (let ((text (form-text-of operations))
        (*package* (find-package '#:clim3-properties)))
    (multiple-value-bind (form-text buffer) (scan-form (concatenate 'string text after))
      (holds (typep form-text 'clim3:form-text))
      (holds (= (length text) (clim3:buffer-position buffer)))
      (holds (string= text (clim3:form-text-string form-text)))
      (holds (same-form-p (let ((*readtable* (copy-readtable nil)))
                            (read-from-string text))
                          (clim3:read-form-text form-text))))))

(defproperty forms.the-beginning-of-a-form-is-incomplete
    ((operations (gen-form-operations)) (cut (gen-integer-in 0 200)))
    (:suite :clim3.properties.forms)
  (let* ((text (form-text-of operations))
         (beginning (subseq text 0 (mod cut (length text)))))
    (holds (typep (scan-form beginning) 'clim3:input-incomplete))))

(defproperty forms.symbols-are-made-once-and-at-the-end
    ((names (list (gen-member "a" "b" "c" "|D e|") :max-length 5)))
    (:suite :clim3.properties.forms)
  (let ((package (make-package (symbol-name (gensym "FORMS")) :use '())))
    (unwind-protect
         (flet ((symbol-count ()
                  (length (loop for symbol being the symbols of package
                                collect symbol))))
           (let ((*package* package)
                 (text (format nil "(~{~A~^ ~})" names)))
             (loop for end from 0 to (length text)
                   do (scan-form (subseq text 0 end))
                      (holds (= 0 (symbol-count))))
             (clim3:accept-from-string 'clim3:form text)
             (holds (= (length (remove-duplicates names :test #'string=)) (symbol-count)))))
      (delete-package package))))

(defun value-of-form (form)
  (funcall (compile nil `(lambda () ,form))))

(defproperty forms.an-object-in-a-form-is-its-value
    ((seed (gen-integer-in 0 4)) (before (gen-member "" "'x " "#|a|# ")))
    (:suite :clim3.properties.forms)
  (let* ((object (elt (list 7 "text" 'red '(1 2) (make-condition 'error)) seed))
         (elements (concatenate 'vector "(list " before
                                (list (clim3:buffer-object object (clim3:ptype t))) ")"))
         (form-text (scan-form elements)))
    (holds (equal (list object) (clim3:form-text-objects form-text)))
    (holds (eql object (first (last (value-of-form (clim3:read-form-text form-text))))))))

(defparameter *wrong-forms*
  '((")" 0) ("(a . )" 0) ("(a ,b)" 3) ("(a no-package:b c)" 3) ("(a #.(b))" 3) ("  (a cl:no-such c)" 5)
    ("(a #<b>)" 3))
  "A text, and where it is wrong.")

(5am:test (forms.a-mistake-has-a-place :suite :clim3.properties.forms)
  (loop for (text position) in *wrong-forms*
        do (let ((condition (handler-case (clim3:accept-from-string 'clim3:form text)
                              (clim3:parse-error* (condition) condition))))
             (5am:is (typep condition 'clim3:parse-error*) "~S is accepted." text)
             (when (typep condition 'clim3:parse-error*)
               (5am:is (not (typep condition 'clim3:input-incomplete)))
               (5am:is (stringp (clim3:parse-error-message condition)))
               (5am:is (= position (clim3:parse-error-position condition))
                       "~S is wrong at ~D, not at ~D." text position
                       (clim3:parse-error-position condition))))))

(5am:test (forms.parts-of-other-types-are-finished :suite :clim3.properties.forms)
  (loop for (type text value) in '(((sequence :element clim3:form) "((+ 1 2), x)" ((+ 1 2) x))
                                   ((or :types (integer clim3:form)) "(+ 1 2)" (+ 1 2))
                                   ((or :types (integer clim3:form)) "12" 12)
                                   ((and :types (clim3:form t)) "(+ 1 2)" (+ 1 2)))
        do (let ((*package* (find-package '#:clim3-properties)))
             (5am:is (equal value (nth-value 0 (clim3:accept-from-string type text)))))))

;;; A line for a command can be a form if the command table has EVALUATE-FORM.

(defvar *evaluated* '())

(defun evaluated (value)
  (push value *evaluated*)
  value)

(clim3:define-command forms-name ((name string)) name)

(clim3:define-command forms-keep ((form clim3:form) &key (other clim3:form))
  (push (list form other) *evaluated*))

(defparameter *form-table*
  (clim3:make-command-table :commands '(forms-name forms-keep clim3:evaluate-form)))

(defparameter *command-or-form*
  '(("(evaluated 1)" (evaluated 1)) ("12" 12) ("\"text\"" "text") ("'x" 'x)
    (", forms-name" forms-name) (",*package*" *package*) ("*package*" *package*)
    ("forms-name x" forms-name "x") (":forms-name x" forms-name "x")
    (": forms-name 12" forms-name "12")
    ("forms-keep (a b)" forms-keep (a b))
    ("forms-keep (a b) :other 'c" forms-keep (a b) :other 'c))
  "A line, and a form, or the name of a command and its arguments.")

(5am:test (forms.a-line-is-a-command-or-a-form :suite :clim3.properties.forms)
  (let ((*package* (find-package '#:clim3-properties)) (clim3-ext:*command-table* *form-table*))
    ;; The name of the command is a variable as well.
    (progv '(forms-name) '(5)
      (loop for (line . expected) in *command-or-form*
            do (let ((action (nth-value 0 (clim3:accept-from-string 'clim3:command line))))
                 (5am:is (equal (if (null (rest expected))
                                    (list 'clim3:evaluate-form (first expected))
                                    expected)
                                action)
                         "~S is ~S." line action))))))

(5am:test (forms.without-the-command-there-are-no-forms :suite :clim3.properties.forms)
  (let ((clim3-ext:*command-table* (clim3:make-command-table :commands '(forms-name))))
    (dolist (line '("(evaluated 1)" "12" ",12" ":forms-name x"))
      (5am:signals clim3:parse-error* (clim3:accept-from-string 'clim3:command line)))))

(defun form-lines (script)
  "What the transcript shows after the command loop has run once, and what was evaluated."
  (let ((*typing-pane-options* '(:transcript-lines 4))
        (*package* (find-package '#:clim3-properties))
        (*evaluated* '())
        (lines '()))
    (call-with-typing
     (lambda ()
       (let ((transcript (clim3-application::transcript *typing-pane*)))
         (clim3:command-loop-iteration clim3:*application* clim3:*application*)
         (setf lines (shown-answers transcript))))
     script :command-table *form-table*)
    (values lines *evaluated*)))

(defproperty forms.a-form-is-evaluated-once-after-return
    ((number (gen-integer-in 0 99)))
    (:suite :clim3.properties.forms)
  (let ((text (format nil "(evaluated ~D)" number)))
    (multiple-value-bind (lines evaluated)
        (form-lines
         (list (lambda ()
                 (clim3:focus (typing-field))
                 (loop for character across text
                       do (clim3-framebuffer:handle-text-input (typing-entry)
                                                               (string character)))
                 (holds (null *evaluated*))
                 (type-keystroke (typing-entry) '(#\Return)))))
      (holds (equal (list number) evaluated))
      (holds (equal (list (list (format nil "Command: ~A" text)
                                (list text (list 'evaluated number)))
                          (list (princ-to-string number)
                                (list (princ-to-string number) number)))
                    lines)))))

(5am:test (forms.a-form-that-can-not-be-read-stays :suite :clim3.properties.forms)
  (multiple-value-bind (lines evaluated)
      (form-lines
       (list (lambda () (give-answer 'clim3:command :type "(evaluated no-package:x)"))
             (lambda ()
               (5am:is (string= "(evaluated no-package:x)"
                                (clim3-gadgets:value (typing-field))))
               (5am:is (equal '(11 . 23) (clim3-gadgets:wrong-range (typing-field))))
               (5am:is (eq :error (first (clim3-application::status *typing-pane*))))
               (clim3-application::erase-input (typing-field))
               (give-answer 'clim3:command :type "(evaluated 3)"))))
    (5am:is (equal '(3) evaluated))
    (5am:is (= 2 (length lines)))))

;;; A command with a typing error is no form that the user wants to evaluate.
(defproperty forms.an-unknown-name-is-wrong-input
    ((before (gen-member "" ", " " ")) (name (gen-member "form-name" "no-such-variable")))
    (:suite :clim3.properties.forms)
  (let ((text (concatenate 'string before name)) (checked-p nil))
    (multiple-value-bind (lines evaluated)
        (form-lines
         (list (lambda () (give-answer 'clim3:command :type text))
               (lambda ()
                 (holds (string= text (clim3-gadgets:value (typing-field))))
                 (holds (equal (cons (length before) (length text))
                               (clim3-gadgets:wrong-range (typing-field))))
                 (holds (eq :error (first (clim3-application::status *typing-pane*))))
                 (setf checked-p t)
                 (clim3-application::erase-input (typing-field))
                 (give-answer 'clim3:command :type "(evaluated 3)"))))
      (holds checked-p)
      (holds (equal '(3) evaluated))
      (holds (= 2 (length lines))))))

(define-symbol-macro a-symbol-macro 5)

(5am:test (forms.other-mistakes-are-errors-of-the-form :suite :clim3.properties.forms)
  (let ((*package* (find-package '#:clim3-properties)) (clim3-ext:*command-table* *form-table*))
    (dolist (line '("(no-such-function 1)" "(list no-such-variable)" "'no-such-variable" "nil" ":key"
                    "a-symbol-macro" "*form-table*"))
      (5am:is (eq 'clim3:evaluate-form
                  (first (clim3:accept-from-string 'clim3:command
                                                   (if (string= line ":key") ",:key" line))))
              "~S is not accepted." line))))

;;; #. runs a form when the reader sees it. That must not happen, whatever *READ-EVAL* is.
(defproperty forms.nothing-runs-by-reading
    ((before (gen-member "" "(list " "'" "forms-keep ")) (return-p (gen-boolean)))
    (:suite :clim3.properties.forms)
  (let* ((*read-eval* t)
         (text (format nil "~A#.(evaluated 1)~A" before (if (string= before "(list ") ")" "")))
         (checked-p nil))
    (multiple-value-bind (lines evaluated)
        (form-lines
         (append
          (list (lambda ()
                  (clim3:focus (typing-field))
                  (loop for character across text
                        do (clim3-framebuffer:handle-text-input (typing-entry)
                                                                (string character))
                           (clim3-framebuffer:update-entry (typing-entry)))
                  (holds (null *evaluated*))
                  (when return-p
                    (type-keystroke (typing-entry) '(#\Return)))))
          (list (lambda ()
                  (holds (string= text (clim3-gadgets:value (typing-field))))
                  (holds (eq return-p
                             (not (null (clim3-gadgets:wrong-range (typing-field))))))
                  (setf checked-p t)))))
      (holds checked-p)
      (holds (null lines))
      (holds (null evaluated)))))

;;; The editor commands for expressions.

(defparameter *expressions*
  (append *form-atoms* '("(a (b) \"c)\" #\\))" "'(a b)" "`(a ,b ,@c)" "#'(lambda (x) x)" ";" "a b")))

(defun expression-buffer (indices space inside-p)
  "Return a buffer with some expressions, and a list of the start and the end of each. The last
two of *EXPRESSIONS* are the texts of objects."
  (let ((buffer (clim3-edit:make-buffer "")) (bounds '()))
    (flet ((add (text)
             (clim3-edit:insert buffer (clim3-edit::end-position buffer) text)
             (buffer-index buffer (clim3-edit::end-position buffer))))
      (add (if inside-p "x (" ""))
      (loop for index in indices
            for text = (elt *expressions* index)
            do (let ((start (add space)))
                 (push (list start
                             (add (if (< index (- (length *expressions*) 2))
                                      text
                                      (clim3-edit:make-fragment
                                       text (list (list 0 (length text) :object))))))
                       bounds)))
      (add (if inside-p " ) y" " ")))
    (values buffer (nreverse bounds))))

(defun point-index (buffer)
  (buffer-index buffer (clim3-edit:point buffer)))

(defun put-point (buffer index)
  (let ((position (index-position (clim3-edit:buffer-string buffer) index)))
    (clim3-edit:move-mark buffer (clim3-edit:point buffer) position)))

(defun gen-expression-indices ()
  (generator (list (gen-integer-in 0 (1- (length *expressions*))) :min-length 2 :max-length 5)))

(defproperty forms.motion-visits-every-expression
    ((indices (gen-expression-indices)) (space (gen-integer-in 0 (1- (length *form-spaces*))))
     (inside-p (gen-boolean)))
    (:suite :clim3.properties.forms)
  (multiple-value-bind (buffer bounds)
      (expression-buffer indices (elt *form-spaces* space) inside-p)
    (put-point buffer (if inside-p 3 0))
    (loop for (nil end) in bounds
          do (clim3-edit:forward-expression buffer)
             (holds (= end (point-index buffer))))
    (clim3-edit:forward-expression buffer)
    (holds (= (second (first (last bounds))) (point-index buffer)))
    (loop for (start) in (reverse bounds)
          do (clim3-edit:backward-expression buffer)
             (holds (= start (point-index buffer))))
    (clim3-edit:backward-expression buffer)
    (holds (= (first (first bounds)) (point-index buffer)))))

(defproperty forms.syntax-stops-at-an-object
    ((prefix (gen-member "a\\" "#\\" "|abc" "\"abc" "#" "#123"))
     (label (gen-member "X Y" "\\a b" "\" b" "| b" ") (" "a; b")))
    (:suite :clim3.properties.forms)
  (let* ((clim3-edit:*kill-ring* '())
         (start (length prefix))
         (end (+ start (length label)))
         (text (concatenate 'string prefix label " z"))
         (buffer (clim3-edit:make-buffer)))
    (clim3-edit:insert buffer '(0 . 0)
                       (clim3-edit:make-fragment text (list (list start end :object))))
    (let ((objects (clim3-edit:buffer-extents buffer)))
      (put-point buffer 0)
      (clim3-edit:kill-expression buffer)
      (holds (equal (list prefix) clim3-edit:*kill-ring*))
      (holds (string= (subseq text start) (clim3-edit:buffer-string buffer)))
      (holds (equal (list (list '(0 . 0) (cons 0 (length label)) :object))
                    (clim3-edit:buffer-extents buffer)))
      (clim3-edit:undo buffer)
      (holds (equal objects (clim3-edit:buffer-extents buffer)))
      (clim3-edit:redo buffer)
      (clim3-edit:yank buffer)
      (holds (string= text (clim3-edit:buffer-string buffer)))
      (holds (equal objects (clim3-edit:buffer-extents buffer))))))

(defproperty forms.comments-and-signs-do-not-read-an-object
    ((prefix (gen-member ";" "#|" "'" ",")) (label (gen-member ") a" "|# x" "@ a")))
    (:suite :clim3.properties.forms)
  (let* ((start (length prefix))
         (end (+ start (length label)))
         (buffer (clim3-edit:make-buffer)))
    (clim3-edit:insert buffer '(0 . 0)
                       (clim3-edit:make-fragment (concatenate 'string prefix label " z")
                                                 (list (list start end :object))))
    (put-point buffer 0)
    (clim3-edit:forward-expression buffer)
    (holds (= end (point-index buffer)))))

(defproperty forms.killing-and-transposing-keep-objects
    ((indices (gen-expression-indices)) (which (gen-integer-in 0 3)) (inside-p (gen-boolean)))
    (:suite :clim3.properties.forms)
  (let ((clim3-edit:*kill-ring* '())
        (which (mod which (1- (length indices)))))
    (multiple-value-bind (buffer bounds) (expression-buffer indices " " inside-p)
      (flet ((contents ()
               (list (clim3-edit:buffer-string buffer)
                     (mapcar #'third (clim3-edit:buffer-extents buffer)))))
        (let ((before (contents)))
          (put-point buffer (first (elt bounds which)))
          (clim3-edit:kill-expression buffer)
          (holds (string= (elt *expressions* (elt indices which))
                          (clim3-edit:text-string (first clim3-edit:*kill-ring*))))
          (clim3-edit:yank buffer)
          (holds (equal before (contents)))
          (clim3-edit:transpose-expressions buffer)
          (holds (= (second (elt bounds (1+ which))) (point-index buffer)))
          (let ((exchanged (copy-list indices)))
            (rotatef (elt exchanged which) (elt exchanged (1+ which)))
            (holds (string= (clim3-edit:buffer-string
                             (expression-buffer exchanged " " inside-p))
                            (first (contents))))
            (holds (= (length (second before)) (length (second (contents)))))))))))

(5am:test (forms.expressions-in-a-wrong-text :suite :clim3.properties.forms)
  (loop for (text start command end) in '(("(a (b c" 0 clim3-edit:forward-expression 7)
                                          ("(a \"b c" 3 clim3-edit:forward-expression 7)
                                          (") a" 0 clim3-edit:forward-expression 3)
                                          ("a )" 3 clim3-edit:backward-expression 0)
                                          ("abc" 1 clim3-edit:forward-expression 3)
                                          ("abc" 1 clim3-edit:backward-expression 0)
                                          ("()" 1 clim3-edit:forward-expression 1)
                                          ("" 0 clim3-edit:forward-expression 0)
                                          ("'" 0 clim3-edit:forward-expression 1)
                                          ("#\\" 0 clim3-edit:forward-expression 2)
                                          ("#\\| abc" 0 clim3-edit:forward-expression 3)
                                          ("#\\\\ abc" 0 clim3-edit:forward-expression 3)
                                          ("a\\" 0 clim3-edit:forward-expression 2)
                                          ("#|" 0 clim3-edit:forward-expression 0))
        do (let ((buffer (clim3-edit:make-buffer text)))
             (put-point buffer start)
             (clim3-edit:execute-command command buffer)
             (5am:is (= end (point-index buffer)) "~A in ~S goes from ~D to ~D." command text start
                     (point-index buffer)))))

;;; The operator around the caret.

(defun forms-helped (first &key (second (error "This is not evaluated.")) ((:other x) 'y))
  "Signal an error, always.
This is the second line."
  (error "This is not called: ~S." (list first second x)))

(defmacro forms-helped-too ((stream &rest options) &optional (count 1) &body body)
  (list 'list stream options count body))

(5am:test (forms.the-line-with-the-parameters :suite :clim3.properties.forms)
  (5am:is (equal "(forms-helped-too (stream &rest options) &optional count &body body)"
                 (clim3-application::operator-line 'forms-helped-too)))
  (5am:is (equal "(forms-helped-too (stream &rest options) &optional (count 1) &body body)"
                 (clim3-application::operator-line 'forms-helped-too :defaults-p t))))

(defun operator-around-caret (text)
  "The operator for the caret, which is where TEXT has a ^."
  (let ((caret (position #\^ text)))
    (clim3-presentation::operator-at
     (clim3-presentation::read-contents (clim3:ptype 'clim3:form) (remove #\^ text)) caret)))

(defparameter *operators-around-carets*
  '(("^(car x)") ("(car x)^") ("(^car x)" car) ("(car^ x)" car) ("(car x^)" car) ("( car ^" car)
    ("(car (cdr x)^)" car) ("(car (cdr x^" cdr) ("(car (no-such-operator ^" car)
    ("(let ((x ^" let) ("(car \"(cdr ^" car) ("(car #\\( ^" car) ("(car #|(cdr|# ^" car)
    ("(car '(cdr ^" car) ("'(cdr ^") ("`(car ,(cdr ^" cdr) ("#'(lambda (x) ^" lambda)
    ("(cl:car ^" car) ("(cl::car ^" car) ("(no-such-package:car ^") ("(:car ^") ("(|car| ^")
    ("(clim3-properties::forms-helped ^" forms-helped)
    ("(clim3-properties:forms-helped ^") ("(^") ("(12 ^") ("(\"car\" ^") ("car ^"))
  "A text with a caret, and the operator, if there is one.")

(5am:test (forms.the-operator-around-the-caret :suite :clim3.properties.forms)
  (let ((*package* (find-package '#:clim3-properties)))
    (loop for (text operator) in *operators-around-carets*
          do (5am:is (eq operator (operator-around-caret text)) "~A gives ~S." text
                     (operator-around-caret text)))
    (5am:is (null (find-symbol "NO-SUCH-OPERATOR")))))

(defproperty forms.the-innermost-known-operator-counts
    ((lists (list (gen-member "(car " "(let ((x " "(no-such-operator " "'(cdr " "`(list " "(cons 1 "
                              "(cdr (car y) ")
                  :min-length 1 :max-length 5)))
    (:suite :clim3.properties.forms)
  (let ((quoted-p nil) (expected nil))
    (dolist (list lists)
      (when (char= (char list 0) #\') (setf quoted-p t))
      (let ((operator (cdr (assoc list '(("(car " . car) ("(let ((x " . let) ("`(list " . list)
                                         ("(cons 1 " . cons) ("(cdr (car y) " . cdr))
                                  :test #'string=))))
        (when (and operator (not quoted-p)) (setf expected operator))))
    (classify expected)
    (holds (eq expected (operator-around-caret (format nil "~{~A~}^" lists))))))

(defproperty forms.the-parameters-are-shown-while-a-form-is-typed
    ((inside-p (gen-boolean)))
    (:suite :clim3.properties.forms)
  (let ((checked-p nil))
    (form-lines
     (list (lambda ()
             (clim3:focus (typing-field))
             (clim3-framebuffer:handle-text-input
              (typing-entry) (if inside-p "(forms-helped 1 " "(evaluated 3)")))
           (lambda ()
             (let ((help (clim3-application::help-for
                          (clim3-application::session *typing-pane*)))
                   (full "(forms-helped first &key (second (error \"This is not evaluated.\")) ((:other x) 'y))"))
               (holds (equal (if inside-p
                                 '(:hint "(forms-helped first &key second :other)")
                                 '(:hint "Return enters this."))
                             (clim3-application::status *typing-pane*)))
               (holds (eq inside-p (not (null (member full help :test #'string=)))))
               (holds (eq inside-p
                          (not (null (member "Signal an error, always." help :test #'string=)))))
               (holds (not (member "This is the second line." help :test #'string=))))
             (setf checked-p t)
             (clim3-application::erase-input (typing-field))
             (give-answer 'clim3:command :type "(evaluated 3)"))))
    (holds checked-p)))
