(cl:in-package #:clim3-properties)

;;; The text of an object: UNPARSE, PARSE and COMPLETIONS. An object is made from
;;; a type and a number.

(defparameter *probe-strings*
  '("" "a" "a b" "say \"x\"" "back\\slash" "42" "1.5" "," "(x)" "|" "red" "yes" "none"
    "#\\a" ":red" "é"))

(defparameter *probe-symbols*
  '(red nil t :red |a b| |Mixed| |12| |a,b| || |a:b| clim3:ptype cl:car |x\|y| |"|))

(defun object-of-type (designator seed)
  "Return a member of the type, and true if there is one."
  (destructuring-bind (name &key (low -20) (high 20) choices element types)
      (if (consp designator) designator (list designator))
    (flet ((pick (sequence)
             (values (elt sequence (mod seed (length sequence))) t)))
      (ecase name
        (integer (values (+ low (mod seed (1+ (- high low)))) t))
        (real (let ((integer (+ low (mod seed (1+ (- high low))))))
                (values (case (if (< integer high) (mod seed 4) 0)
                          (0 integer)
                          (1 (+ integer 1/3))
                          (2 (+ integer 0.25))
                          (3 (+ integer 0.1d0)))
                        t)))
        (float (pick '(0.0 1.5 -2.25 1d0 1.0e20 1.0d-30 -3.0d200)))
        (string (pick *probe-strings*))
        (symbol (pick *probe-symbols*))
        (keyword (pick '(:red :green :|a b|)))
        (boolean (pick '(nil t)))
        (character (pick '(#\a #\Space #\( #\) #\, #\" #\| #\\ #\Newline #\é #\# #\Nul)))
        (null (values nil t))
        (member (pick choices))
        (clim3:subset (values (loop for choice in choices
                              for index from 0
                              when (logbitp index seed) collect choice)
                        t))
        (sequence (let ((members (loop for index below (mod seed 4)
                                       collect (multiple-value-list
                                                (object-of-type element (+ seed index))))))
                    (if (every #'second members)
                        (values (mapcar #'first members) t)
                        (values nil nil))))
        (or (object-of-type (elt types (mod seed (length types))) (floor seed 2)))
        (and (multiple-value-bind (object found-p)
                 (object-of-type (first types) seed)
               (if (and found-p (reference-member-p object designator))
                   (values object t)
                   (values nil nil))))))))

(defun syntax-of (designator)
  "The kinds of texts that members can have, to tell alternatives apart."
  (destructuring-bind (name &key choices element types)
      (if (consp designator)
          (list* (first designator) :allow-other-keys t (rest designator))
          (list designator))
    (declare (ignore choices))
    (case name
      ((integer real float) '(:number))
      ((symbol keyword member boolean null) '(:name))
      (string '(:string))
      (character '(:character))
      ((sequence clim3:subset) (cons :list (syntax-of element)))
      (or (alexandria:mappend #'syntax-of types))
      (and (syntax-of (first types))))))

(defun ambiguous-p (designator)
  "True if a member of one alternative can look like one of another."
  (and (consp designator)
       (destructuring-bind (name &key types element &allow-other-keys) designator
         (case name
           (or (or (some #'ambiguous-p types)
                   (loop for (type . rest) on types
                           thereis (loop for other in rest
                                           thereis (intersection (syntax-of type)
                                                                 (syntax-of other))))
                   ;; The name of a choice can look like anything.
                   (and (rest types)
                        (member :choice (alexandria:mappend #'choice-syntax types)))))
           (and (some #'ambiguous-p types))
           (sequence (ambiguous-p element))))))

(defun choice-syntax (designator)
  (and (consp designator)
       (destructuring-bind (name &key types element &allow-other-keys) designator
         (case name
           ((member clim3:subset) '(:choice))
           ((or and) (alexandria:mappend #'choice-syntax types))
           (sequence (choice-syntax element))))))

(defun ambiguous-choices-p (designator)
  "True if there are two choices with the same name."
  (and (consp designator)
       (destructuring-bind (name &key types element choices &allow-other-keys) designator
         (case name
           ((member clim3:subset) (and (member :red choices) (member 'red choices) t))
           ((or and) (some #'ambiguous-choices-p types))
           (sequence (ambiguous-choices-p element))))))

(defmacro with-type-and-text ((object text) (type seed) &body body)
  (alexandria:with-gensyms (found-p)
    `(multiple-value-bind (,object ,found-p) (object-of-type ,type ,seed)
       (when (or (not ,found-p) (ambiguous-p ,type) (ambiguous-choices-p ,type))
         (discard))
       (let ((,text (clim3:present-to-string ,object ,type nil)))
         ,@body))))

(defproperty syntax.objects-can-be-read-back
    ((type (gen-type))
     (seed (gen-integer-in 0 200)))
    (:suite :clim3.properties.syntax)
  (with-type-and-text (object text) (type seed)
    (classify (if (consp type) (first type) type))
    (holds (equal (multiple-value-list (clim3:accept-from-string type text :view nil))
                  (list object (length text)))
           "The text is ~S." text)
    ;; What comes before and after does not matter.
    (holds (equal (multiple-value-list
                   (clim3:accept-from-string type (format nil " ~A , 1" text) :view nil))
                  (list object (1+ (length text)))))))

;;; An object that has the text of another type is still told apart from it.
(defproperty syntax.quotes-make-a-string
    ((other (gen-member 'boolean 'null 'integer 'symbol 'character))
     (string-first-p (gen-member nil t))
     (string (gen-member "yes" "no" "none" "42" "red" "#\\a" "a b" "")))
    (:suite :clim3.properties.syntax)
  (let ((type (list 'or :types (if string-first-p
                                   (list 'string other)
                                   (list other 'string)))))
    (holds (equal string
                  (clim3:accept-from-string
                   type (clim3:present-to-string string type nil) :view nil)))))

(defun parse-outcome (type text)
  "Return :MEMBER, :INCOMPLETE or :ERROR. The object, if any, is a member, and the
position of an error is in the text."
  (handler-case
      (let ((object (clim3:accept-from-string type text :view nil)))
        (holds (clim3:ptypep object type))
        :member)
    (clim3:parse-error* (condition)
      (holds (<= 0 (clim3:parse-error-position condition) (length text)))
      (holds (plusp (length (princ-to-string condition))))
      (if (typep condition 'clim3:input-incomplete) :incomplete :error))))

(defproperty syntax.a-prefix-is-incomplete
    ((type (gen-type))
     (seed (gen-integer-in 0 200)))
    (:suite :clim3.properties.syntax)
  (with-type-and-text (object text) (type seed)
    (loop for end from 0 below (length text)
          do (holds (member (classify (parse-outcome type (subseq text 0 end)))
                            '(:member :incomplete))
                    "The text is ~S." (subseq text 0 end)))))

(define-generator gen-text-piece () #'stringp
  (gen-member "1" "-" "." "/" "e" "a" "red" "#\\" "\"" "\\" "|" ":" "(" ")" "," " " "yes"
              "42" "0"))

(defproperty syntax.any-text-is-handled
    ((type (gen-type))
     (pieces (list (gen-text-piece) :max-length 8)))
    (:suite :clim3.properties.syntax)
  (classify (parse-outcome type (apply #'concatenate 'string pieces))))

(defproperty syntax.completions-extend-the-token
    ((type (gen-type))
     (seed (gen-integer-in 0 200)))
    (:suite :clim3.properties.syntax)
  (with-type-and-text (object text) (type seed)
    (loop for end from 0 to (length text)
          for prefix = (subseq text 0 end)
          do (multiple-value-bind (completions start)
                 (clim3:completions (clim3:ptype type)
                                    (clim3:make-input-buffer prefix) nil)
               (when completions (classify :completions))
               (loop for (string) in completions
                     for whole = (concatenate 'string (subseq prefix 0 start) string)
                     do (holds (member (parse-outcome type whole) '(:member :incomplete))
                               "The text is ~S." whole))))
    ;; The beginning of a choice can be completed to that choice.
    (when (typep type '(cons (eql member)))
      (loop for end from 0 below (length text)
            do (holds (member (cons text object)
                              (clim3:completions
                               (clim3:ptype type)
                               (clim3:make-input-buffer (subseq text 0 end)) nil)
                              :test #'equal))))))

;;; Every beginning of a name, with quotes or without them where they are not needed.

(defparameter *probe-names*
  '("Al" "Alba" "alban" "Al Lee" "Al Long" "Al\\x" "Al\\\\y" "Al\"q" "a|b" "a,b" "" "Bo"))

(defun open-text (name quoted-p)
  "The text of the beginning NAME of a name."
  (if quoted-p
      (with-output-to-string (stream)
        (write-char #\" stream)
        (loop for char across name
              do (when (find char "\"\\") (write-char #\\ stream))
                 (write-char char stream)))
      name))

(defun complete-text (choices text)
  (clim3:completions (clim3:ptype 'member :choices choices)
                     (clim3:make-input-buffer text) nil))

(defproperty syntax.each-beginning-has-its-completions
    ((indices (list (gen-integer-in 0 (1- (length *probe-names*))) :min-length 1 :max-length 6))
     (index (gen-natural)) (size (gen-natural)) (quoted-p (gen-boolean)))
    (:suite :clim3.properties.syntax)
  (when indices
    (let* ((choices (remove-duplicates (loop for index in indices
                                             collect (nth index *probe-names*))))
           (name (nth (mod index (length choices)) choices))
           (typed (subseq name 0 (mod size (1+ (length name))))))
      (when (and (not quoted-p) (find-if (lambda (char) (find char " ,\"\\|")) typed))
        (discard))
      (holds (equal (mapcar #'cdr (complete-text choices (open-text typed quoted-p)))
                    (remove-if-not (lambda (choice)
                                     (let ((mismatch (mismatch typed choice :test #'char-equal)))
                                       (or (null mismatch) (= mismatch (length typed)))))
                                   choices))))))

;;; An object that was pointed at takes the place of a text.
(5am:test (syntax.objects-in-the-buffer :suite :clim3.properties.syntax)
  (let ((dog (make-instance 'dog)))
    (flet ((parse (type &rest elements)
             (clim3:parse (clim3:ptype type)
                          (clim3:make-input-buffer
                           (apply #'concatenate 'vector elements))
                          nil)))
      (5am:is (eq dog (parse 'animal (list (clim3:buffer-object dog)))))
      (5am:is (equal (list dog dog)
                     (parse '(sequence :element dog)
                            "(" (list (clim3:buffer-object dog)) ", "
                            (list (clim3:buffer-object dog)) ")")))
      (5am:signals clim3:parse-error*
        (parse 'integer (list (clim3:buffer-object dog))))
      (5am:signals clim3:parse-error*
        (parse 'integer (list (clim3:buffer-object 5 'salary)))))))

(5am:test (syntax.completions-inside-a-list :suite :clim3.properties.syntax)
  (5am:is (equal '(("red" . :red) ("reddish" . :reddish))
                 (clim3:completions
                  (clim3:ptype 'clim3:subset :choices '(:red :green :reddish))
                  (clim3:make-input-buffer "(green, re") nil))))

;;; Actions. The commands are those of the module `command`.

(defproperty syntax.actions-can-be-read-back
    ((name (gen-probe-name))
     (optional (list (integer) :max-length 2)))
    (:suite :clim3.properties.syntax)
  (let* ((clim3-ext:*command-table* (probe-table))
         (arguments (append (loop for type in (rest (assoc name *probe-types*))
                                  collect (if (eq type 'integer) 7 'red))
                            optional))
         (action (if arguments (cons name arguments) name))
         (text (clim3:present-to-string action 'clim3:command nil)))
    (holds (equal action (clim3:accept-from-string 'clim3:command text :view nil)))
    (loop for end from 0 below (length text)
          do (holds (member (parse-outcome 'clim3:command (subseq text 0 end))
                            '(:member :incomplete))))
    (holds (member (cons (string-downcase name) name)
                   (clim3:completions (clim3:ptype 'clim3:command)
                                      (clim3:make-input-buffer "PROBE-") nil)
                   :test #'equal))))
