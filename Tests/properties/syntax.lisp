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
                        (values (map (if (logbitp 2 seed) 'vector 'list) #'first members) t)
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

(defun object-read-back (object designator)
  "What the text of OBJECT stands for. The first alternative that has the object
writes it, and a sequence of any kind is read as a list."
  (destructuring-bind (name &key element types &allow-other-keys)
      (if (consp designator) designator (list designator))
    (case name
      (sequence (map 'list (lambda (part) (object-read-back part element)) object))
      (or (object-read-back object (find-if (lambda (type) (reference-member-p object type))
                                            types)))
      (and (object-read-back object (first types)))
      (t object))))

(defproperty syntax.objects-can-be-read-back
    ((type (gen-type))
     (seed (gen-integer-in 0 200)))
    (:suite :clim3.properties.syntax)
  (with-type-and-text (object text) (type seed)
    (classify (if (consp type) (first type) type))
    (let ((expected (object-read-back object type)))
      ;; A type can have the string, but not the list of its characters.
      (unless (reference-member-p expected type)
        (discard))
      (holds (equal (multiple-value-list (clim3:accept-from-string type text :view nil))
                    (list expected (length text)))
             "The text is ~S." text)
      ;; What comes before and after does not matter.
      (holds (equal (multiple-value-list
                     (clim3:accept-from-string type (format nil " ~A , 1" text) :view nil))
                    (list expected (1+ (length text))))))))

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

(defun token-text (name)
  (with-output-to-string (stream) (clim3:write-token name stream)))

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
               (loop for (name) in completions
                     for whole = (concatenate 'string (subseq prefix 0 start)
                                              (token-text name))
                     do (holds (member (parse-outcome type whole) '(:member :incomplete))
                               "The text is ~S." whole))))
    ;; The beginning of a choice can be completed to that choice.
    (when (typep type '(cons (eql member)))
      (loop for end from 0 below (length text)
            do (holds (member (cons (clim3-presentation::choice-name (clim3:ptype type) object)
                                    object)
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

;;; What several names have in common takes the place of what was typed. Nothing
;;; else is possible then, and one more character would exclude a name.
(defproperty syntax.the-common-beginning-is-the-longest
    ((indices (list (gen-integer-in 0 (1- (length *probe-names*))) :min-length 1 :max-length 6))
     (index (gen-natural)) (size (gen-natural)))
    (:suite :clim3.properties.syntax)
  (when indices
    (let* ((choices (remove-duplicates (loop for index in indices
                                             collect (nth index *probe-names*))))
           (name (nth (mod index (length choices)) choices))
           (typed (subseq name 0 (mod size (1+ (length name)))))
           (completions (complete-text choices (open-text typed t)))
           (names (mapcar #'car completions)))
      (multiple-value-bind (text only-p) (clim3:common-completion completions)
        (classify (if only-p :one :several))
        (holds (eq only-p (null (rest names))))
        (if only-p
            (holds (string= (first names)
                            (clim3:accept-from-string
                             (list 'member :choices choices) text :view nil)))
            (let ((shared (loop for size from 0
                                while (loop for name in names
                                            always (and (< size (length name))
                                                        (char-equal (char name size)
                                                                    (char (first names) size))))
                                finally (return size))))
              (holds (<= (length typed) shared))
              (holds (string= (or (clim3-presentation::partial-token
                                   (clim3:make-input-buffer text))
                                  "")
                              (subseq (first names) 0 shared)))
              (holds (equal completions (complete-text choices text)))))))))

(5am:test (syntax.nothing-in-common :suite :clim3.properties.syntax)
  (5am:is (equal '(nil nil) (multiple-value-list (clim3:common-completion '())))))

;;; A type of an application, with errors of its own.

(clim3:define-presentation-type probe-pair () ())

(defmethod clim3:ptypep (object (type probe-pair))
  (consp object))

(defmethod clim3:parse ((type probe-pair) buffer view)
  ;; mallet:suppress needless-let* -- the order matters
  (let* ((start (clim3:buffer-position buffer))
         (low (clim3:parse (clim3:ptype 'integer) buffer view))
         (word (clim3:read-text-token buffer)))
    (unless (string= word "to")
      (clim3:signal-parse-error buffer :extendable-p (string= word "t")))
    (let ((high (clim3:parse (clim3:ptype 'integer) buffer view)))
      (when (< high low)
        (clim3:signal-parse-error buffer :position start :extendable-p nil
                                         :message "The order is wrong."))
      (cons low high))))

(defproperty syntax.an-application-can-signal-errors
    ((low (gen-integer-in -20 20)) (high (gen-integer-in -20 20))
     (word (gen-member "to" "t" "x" "toto")) (space (gen-integer-in 0 3))
     (cut-p (gen-boolean)))
    (:suite :clim3.properties.syntax)
  (let* ((first-word (format nil "~A~D " (make-string space :initial-element #\Space) low))
         (text (format nil "~A~A~@[ ~D~]" first-word word (if cut-p nil high))))
    (flet ((failure (type)
             (handler-case (progn (clim3:accept-from-string type text :view nil) nil)
               (clim3:parse-error* (condition)
                 (list (clim3:parse-error-position condition)
                       (clim3:parse-error-message condition)
                       (if (typep condition 'clim3:input-incomplete) :incomplete :wrong))))))
      ;; An alternative that fails earlier does not hide the message.
      (dolist (type '(probe-pair (or :types (probe-pair boolean))))
        (holds (equal (failure type)
                      (cond ((string/= word "to")
                             (list (length first-word) "A probe pair was expected."
                                   (if (and cut-p (string= word "t")) :incomplete :wrong)))
                            (cut-p
                             (list (length text) "An integer was expected." :incomplete))
                            ((< high low) (list space "The order is wrong." :wrong))
                            (t nil)))
               "The text is ~S." text)))))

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

;;; A type can say its own words for a wrong name. What is wrong, and where, stays the same.

(clim3:define-presentation-type worded-name (clim3:member-type) ())

(defmethod clim3:describe-wrong-name ((type worded-name) token)
  (if (find #\z token) nil (format nil "There is no ~A." token)))

(defun name-failure (type text)
  "The class, the position and the message of the error, or NIL."
  (handler-case (progn (clim3:accept-from-string type text :view nil) nil)
    (clim3:parse-error* (condition)
      (list (type-of condition) (clim3:parse-error-position condition)
            (clim3:parse-error-message condition)))))

(defproperty syntax.a-type-has-words-for-a-wrong-name
    ((names (list (list (gen-member #\a #\b) :min-length 1 :max-length 4)
                  :min-length 1 :max-length 4))
     (typed (list (gen-member #\a #\b #\z) :min-length 1 :max-length 4))
     (quoted-p (gen-boolean)) (inside-p (gen-boolean)))
    (:suite :clim3.properties.syntax)
  (let* ((names (loop for name in names collect (coerce name 'string)))
         (typed (coerce typed 'string))
         (text (format nil "~:[~A~;(~A)~]" inside-p
                       (if quoted-p (format nil "~S" typed) typed))))
    (flet ((failure (name)
             (let ((type (clim3:ptype name :choices names)))
               (name-failure (if inside-p (clim3:ptype 'sequence :element type) type)
                             text))))
      (let ((plain (failure 'member)) (worded (failure 'worded-name)))
        (classify (first plain))
        (holds (eq (null plain) (not (null (member typed names :test #'string=)))))
        (holds (equal (butlast plain) (butlast worded)))
        (when plain
          (if (find #\z typed)
              (holds (search "was expected" (third worded)))
              (holds (string= (format nil "There is no ~A." typed) (third worded)))))))))

(5am:test (syntax.a-disabled-command-is-named :suite :clim3.properties.syntax)
  (let ((clim3-ext:*command-table* (probe-table '(probe-none probe-one)))
        (clim3:*application* (make-instance 'probe-application
                                            :command-table
                                            (probe-table '(probe-none probe-one)))))
    (setf (clim3:command-enabled 'probe-one clim3:*application*) nil)
    (5am:is (equal "Probe One can not be used now."
                   (third (name-failure 'clim3:command "probe-one 5"))))
    (5am:is (search "was expected" (third (name-failure 'clim3:command "probe-two"))))))
