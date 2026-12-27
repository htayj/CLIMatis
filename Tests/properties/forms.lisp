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
  (let* ((text (form-text-of operations))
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
                  (let ((count 0))
                    (do-symbols (symbol package count)
                      (incf count)))))
           (let ((*package* package)
                 (text (format nil "(~{~A~^ ~})" names)))
             (loop for end from 0 to (length text)
                   do (scan-form (subseq text 0 end))
                      (holds (= 0 (symbol-count))))
             (clim3:accept-from-string 'clim3:form text)
             (holds (= (length (remove-duplicates names :test #'string=)) (symbol-count)))))
      (delete-package package))))

(defproperty forms.an-object-in-a-form-is-its-value
    ((seed (gen-integer-in 0 4)) (before (gen-member "" "'x " "#|a|# ")))
    (:suite :clim3.properties.forms)
  (let* ((object (elt (list 7 "text" 'red '(1 2) (make-condition 'error)) seed))
         (elements (concatenate 'vector "(list " before
                                (list (clim3:buffer-object object (clim3:ptype t))) ")"))
         (form-text (scan-form elements)))
    (holds (equal (list object) (clim3:form-text-objects form-text)))
    (holds (eql object (first (last (eval (clim3:read-form-text form-text))))))))

(defparameter *wrong-forms*
  '((")" 0) ("(a . )" 3) ("(a ,b)" 3) ("(a no-package:b c)" 3) ("(a #.(b))" 3) ("  (a cl:no-such c)" 5)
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
