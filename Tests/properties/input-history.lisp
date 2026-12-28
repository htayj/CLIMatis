(cl:in-package #:clim3-properties)

;;; What an application remembers of the answers, and how the user gets it back. The
;;; fields are those of typed-input.lisp.

(defun entry-texts (key)
  (mapcar #'clim3-edit:text-string (clim3:input-history clim3:*application* key)))

(defun entry-descriptions (key)
  "A list of the text and the objects in it for each entry."
  (loop for entry in (clim3:input-history clim3:*application* key)
        collect (cons (clim3-edit:text-string entry)
                      (loop for (nil nil object) in (clim3-edit:text-extents entry)
                            collect (clim3-presentation::buffered-object object)))))

;;; Against lists of texts and objects. Two entries next to each other differ, but the
;;; name of an object that was typed is not the same as that object.
(defproperty input-history.answers-are-remembered
    ((answers (list (tuple (gen-member :typed :clicked :command)
                           (gen-integer-in 0 2)
                           (gen-member t nil 'other))
                    :max-length 10)))
    (:suite :clim3.properties.input-history :cost :stateful)
  (let ((clim3:*input-history-length* 3)
        (persons (list (second *typed-persons*) (fourth *typed-persons*)
                       (seventh *typed-persons*)))
        (texts '("Alba" "\"Bo Li\"" "Zed"))
        (expected '()))
    (labels ((expect (key text &rest objects)
               (let ((entries (getf expected key)) (entry (cons text objects)))
                 (unless (equal entry (first entries))
                   (let ((entries (cons entry entries)))
                     (setf (getf expected key)
                           (subseq entries 0 (min 3 (length entries))))))))
             (expect-name (history &rest entry)
               (unless (null history)
                 (apply #'expect (if (eq history t) 'typed-name history) entry)))
             (answer (way index history)
               (let ((text (elt texts index)))
                 (ecase way
                   (:typed
                    (expect-name history text)
                    (text-and-return (format nil " ~A " text)))
                   (:clicked
                    (expect-name history text (elt persons index))
                    (clim3:supply (elt persons index)))
                   (:command
                    (expect 'clim3:command-name "typed-pay")
                    (expect 'integer "5")
                    (expect 'typed-name text)
                    (expect 'clim3:command (format nil "typed-pay 5 ~A" text))
                    (clim3:focus (typing-field))
                    (text-and-return (format nil "typed-pay 5 ~A" text)))))))
      (call-with-typing
       (lambda ()
         (clim3:clear-input-history clim3:*application*)
         (loop for (way nil history) in answers
               do (if (eq way :command)
                      (clim3:acquire-action clim3:*application*)
                      (clim3:accept 'typed-name :history history)))
         (loop for key in '(typed-name integer clim3:command other clim3:command-name)
               do (holds (equal (entry-descriptions key) (getf expected key)) "~S" key)))
       (loop for arguments in answers
             collect (let ((arguments arguments))
                       (lambda () (apply #'answer arguments))))))))

;;; Control-Meta-Y replaces the word at the caret by an entry of its kind, and Meta-Y
;;; goes on to the one before. Each can be undone.
(defproperty input-history.a-yank-is-for-the-part-at-the-caret
    ((word (gen-integer-in 0 1)) (offset (gen-natural)) (count (gen-integer-in 0 4))
     (blank-p (gen-boolean)))
    (:suite :clim3.properties.input-history)
  (let* ((words '("12" "Alb"))
         (text (if blank-p "" "typed-pay 12 Alb"))
         (start (if blank-p 0 (elt '(10 13) word)))
         (end (if blank-p 0 (+ start (length (elt words word)))))
         (key (if blank-p 'clim3:command (elt '(integer typed-name) word)))
         (caret (+ start (mod offset (1+ (- end start))))))
    (accept-typed
     'clim3:command
     (list
      (lambda ()
        (clim3:focus (typing-field))
        (set-typing-contents (list text '() caret))
        (let ((before (list text)) (entries (entry-texts key)))
          (flet ((check (index)
                   (holds (string= (string-right-trim " " (field-value))
                                   (concatenate 'string (subseq text 0 start)
                                                (elt entries (mod index (length entries)))
                                                (subseq text end))))))
            (type-keystroke (typing-entry) '(#\y :control :meta))
            (check 0)
            (dotimes (index count)
              (push (field-value) before)
              (type-keystroke (typing-entry) '(#\y :meta))
              (check (1+ index)))
            (dolist (value before)
              (type-keystroke (typing-entry) '(#\z :control))
              (holds (string= value (field-value))))
            ;; What was undone was not yanked.
            (type-keystroke (typing-entry) '(#\y :meta))
            (holds (string= text (field-value))))))))))

;;; Up and Down, against an index.
(defproperty input-history.earlier-lines-are-recalled
    ((steps (list (frequency (4 (gen-member :up)) (3 (gen-member :down))
                             (2 (gen-member "7" "x")) (1 (gen-member :left)))
                  :max-length 15))
     (entries (list (gen-member "7" "8" "x y") :max-length 4)))
    (:suite :clim3.properties.input-history)
  (accept-typed
   'integer
   (list
    (lambda ()
      (setf (clim3:input-history clim3:*application* 'integer) entries)
      (let ((index -1) (typed "") (shown "") (caret 0))
        (dolist (step steps)
          (cond ((stringp step)
                 (clim3-framebuffer:handle-text-input (typing-entry) step)
                 (setf shown (concatenate 'string (subseq shown 0 caret) step
                                          (subseq shown caret))
                       index -1)
                 (incf caret))
                (t
                 (type-keystroke (typing-entry) (list step))
                 (if (eq step :left)
                     (setf caret (max 0 (1- caret)))
                     (let ((new (max -1 (min (+ index (if (eq step :up) 1 -1))
                                             (1- (length entries))))))
                       (when (= index -1) (setf typed shown))
                       (unless (= new index)
                         (setf index new
                               shown (if (= new -1) typed (elt entries new))
                               caret (length shown)))))))
          (holds (string= shown (field-value)) "After ~S." step)
          (holds (= caret (clim3-gadgets:caret-index (typing-field))))))))))

;;; A type without a key: neither its text nor anything around it is remembered, but the
;;; other parts are.
(defparameter *secret-answers*
  '((typed-secret t "xyzzy" "xyzzy")
    (typed-secret other "xyzzy" "xyzzy")
    ((clim3:satisfying :type typed-secret :predicate stringp) t "xyzzy" "xyzzy")
    ((or :types (integer typed-secret)) t "xyzzy" "xyzzy")
    ((sequence :element typed-secret) t "plugh, xyzzy" ("plugh" "xyzzy"))
    (clim3:command t "typed-login Zed xyzzy" (typed-login :zed "xyzzy"))
    (clim3:command t "typed-secrets (plugh, xyzzy) 5" (typed-secrets ("plugh" "xyzzy") 5)))
  "A type, a history, a text and the object that it stands for.")

(defproperty input-history.secrets-are-not-remembered
    ((answer (gen-integer-in 0 (1- (length *secret-answers*)))) (typed-p (gen-boolean)))
    (:suite :clim3.properties.input-history)
  (destructuring-bind (type history text object) (elt *secret-answers* answer)
    (let ((object (subst (seventh *typed-persons*) :zed object)))
      (call-with-typing
       (lambda ()
         (let ((application clim3:*application*))
           (clim3:clear-input-history application)
           (holds (equal object
                         (if (eq type 'clim3:command)
                             (clim3:acquire-action application)
                             (nth-value 0 (clim3:accept type :history history)))))
           (loop for key being the hash-keys
                   of (clim3-application::histories application)
                 do (dolist (entry (entry-texts key))
                      (holds (not (search "xyzzy" entry)) "~S has ~S." key entry)
                      (holds (not (search "plugh" entry)) "~S has ~S." key entry)))
           (when (and typed-p (eq type 'clim3:command))
             (holds (equal (entry-texts 'clim3:command-name)
                           (list (string-downcase (first object)))))
             (holds (or (entry-texts 'typed-name) (entry-texts 'integer))))))
       (list (lambda ()
               (clim3:focus (typing-field))
               (if typed-p
                   (text-and-return text)
                   (clim3:supply object
                                 (if (eq type 'clim3:command) type nil)))))
       :command-table *secret-table*))))

;;; Follow a secret that the user did not type. Check the text as well as the objects
;;; one can get back by clicking, even if the text looks harmless.
(defvar *secret-canary*)
(defvar *canary-places*)

(defun look-for-canary (place value)
  (cond ((stringp value)
         (when (search *secret-canary* value) (pushnew place *canary-places*)))
        ((consp value)
         (look-for-canary place (car value))
         (look-for-canary place (cdr value)))))

(defun check-canary-window ()
  (let ((window (clim3-framebuffer:zone (typing-entry))))
    (look-for-canary :prompt (clim3:current-prompt))
    (look-for-canary :pointer (clim3:pointer-documentation))
    (look-for-canary :window (shown-text window))
    (look-for-canary :copy (clim3-ext:zone-copy-text window))
    (look-for-canary :hint (clim3-application::status *typing-pane*))
    (dolist (field (zones-in 'clim3:typed-field window))
      (look-for-canary :placeholder (clim3-gadgets::prompt field))
      (look-for-canary :field (clim3-gadgets:value field))
      (look-for-canary :annotations (clim3-gadgets:annotations field)))
    (dolist (zone (zones-in 'clim3:presentation window))
      (look-for-canary :label (shown-text zone)))
    (dolist (zone (clim3-application::shown-typeouts clim3:*port*))
      (look-for-canary :typeout (shown-text zone)))))

(defun check-canary-lists ()
  (open-possibilities)
  (check-canary-window)
  (dolist (entry (shown-possibilities))
    (look-for-canary :completion (clim3-presentation::candidate-name (car entry))))
  (type-keystroke (typing-entry) '(#\/ :control))
  (look-for-canary :help (shown-help))
  (check-canary-window)
  (type-keystroke (typing-entry) '(#\Escape :meta))
  (settle-list)
  (look-for-canary :history-list
                   (shown-text (clim3-application::typeout (typing-possibilities))))
  (check-canary-window)
  (type-keystroke (typing-entry) '(#\Escape)))

(defun check-canary-records ()
  (let* ((transcript (clim3-application::transcript *typing-pane*))
         (surface (transcript-surface))
         (lines (shown-answers transcript)))
    (holds (consp lines))
    (look-for-canary :transcript (mapcar #'first lines))
    (look-for-canary :click (mapcar #'rest lines))
    (setf (clim3-gadgets::output-anchor surface) (clim3-text::output-start transcript)
          (clim3-gadgets::output-point surface) (clim3-text::output-end transcript))
    (holds (clim3:copy-output-selection surface))
    (look-for-canary :clipboard (clim3:clipboard-text clim3:*port*))
    (loop for key being the hash-keys of (clim3-application::histories clim3:*application*)
          do (look-for-canary :history (entry-descriptions key)))))

(defun check-canary-dialog ()
  (holds (not (null clim3-application::*dialog*)))
  (check-canary-window)
  (dolist (entry (clim3-application::shown-entries clim3-application::*dialog*))
    (when (clim3-application::text-entry-p entry)
      (look-for-canary :dialog (clim3-edit:text-string (clim3-application::entry-text entry)))))
  (clim3:finish-dialog))

(defun check-canary-next-line ()
  (check-canary-lists)
  (text-and-return "no-such-command")
  (let ((status (clim3-application::status *typing-pane*)))
    (holds (eq :error (first status)))
    (look-for-canary :error status))
  (check-canary-window)
  (clim3:supply 'typed-none 'clim3:command))

(clim3:define-command typed-access ((person typed-name) &key (tokens (sequence :element typed-secret)))
  (record-call 'typed-access person tokens))

(clim3:define-presentation-type private-action (clim3:command-type) ())

(defmethod clim3:history-key ((type private-action)) nil)

(clim3:define-presentation-type abbreviated-action (clim3:command-type) ())

(defmethod clim3:unparse ((type abbreviated-action) object stream view)
  (declare (ignore object view))
  (write-string "short" stream))

(defproperty input-history.a-command-label-can-hide-the-whole-action
    ((label-p (gen-boolean)) (number (gen-natural)))
    (:suite :clim3.properties.input-history)
  (let* ((secret (clim3:ptype 'private-action))
         (public (clim3:ptype 'clim3:command))
         (action (list 'typed-login (first *typed-persons*) (format nil "Canary~D" number)))
         (label (if label-p secret public))
         (type (if label-p public secret)))
    (holds (equal "***" (clim3-presentation::document-result (list 'typed-none) secret)))
    (holds (equal "***" (clim3-edit:text-string
                         (clim3-application::object-fragment action label type))))
    (holds (equal "***" (with-output-to-string (stream)
                          (clim3-application::write-object stream type action label))))
    (holds (equal "short" (clim3-presentation:display-text (clim3:ptype 'abbreviated-action)
                                                          '(typed-none) nil)))))

(defproperty input-history.a-supplied-secret-stays-private
    ((kind (gen-member :missing :ambiguous :named :ordinary :repeated :skipped)) (number (gen-natural)))
    (:suite :clim3.properties.input-history :cost :heavy)
  (let* ((*secret-canary* (format nil "Canary~D" number)) (*canary-places* '())
         (*typing-pane-options* '(:transcript-lines 4)) (clim3-port::*selections* nil)
         (person (first *typed-persons*))
         (action (case kind
                   (:named (list 'typed-access 'clim3:? :tokens (list *secret-canary*)))
                   ((:repeated :skipped)
                    (list 'typed-access person :tokens (when (eq kind :skipped) 'clim3:?)
                          :tokens (list *secret-canary*)))
                   (t (list 'typed-login (if (eq kind :missing) 'clim3:? person) *secret-canary*))))
         (table (clim3:make-command-table
                 :commands (append (when (eq kind :ambiguous) (list (make-symbol "TYPED-LOGIN")))
                                   '(typed-login typed-access typed-secrets typed-none)))))
    (holds (equal '(typed-none)
                  (call-with-typing
                   (lambda ()
                     (let ((type (clim3:ptype 'clim3:command)))
                       (look-for-canary :default (clim3-presentation:default-text type (list action)))
                       (look-for-canary :label (shown-text (clim3:present action :type type)))
                       (look-for-canary :pointer (clim3-presentation::document-result action type)))
                     (holds (equal action (clim3:acquire-action clim3:*application*)))
                     (check-canary-records)
                     (flet ((given (name value type)
                              (cons name (vector (clim3:buffer-object value type)))))
                       (if (member kind '(:repeated :skipped))
                           (let ((keys (list *secret-canary*)))
                             (holds (equal (list 'typed-secrets keys 5)
                                           (clim3-ext:accept-command
                                            'typed-secrets :given
                                            (list (given 'secrets keys '(sequence :element string))
                                                  (given 'amount 5 'integer))))))
                           (holds (equal (list 'typed-login person *secret-canary*)
                                         (clim3-ext:accept-command
                                          'typed-login :given
                                          (list (given 'person person 'typed-name)
                                                (given 'secret *secret-canary* 'typed-secret)))))))
                     (prog1 (clim3:acquire-action clim3:*application*)
                       (clim3:with-typeout (stream :window *typing-pane*)
                         (clim3:present action :type 'clim3:command :stream stream)
                         (terpri stream))
                       (let ((zone (first (clim3-application::shown-typeouts clim3:*port*))))
                         (holds zone)
                         (look-for-canary :typeout
                                          (shown-answers (clim3-application::transcript zone))))))
                   (list (supply-action action) #'check-canary-dialog #'check-canary-next-line)
                   :command-table table)))
    (holds (null *canary-places*) "Leaks: ~S" *canary-places*)))

(defun check-canary-error (function)
  (let ((message (handler-case (progn (funcall function) nil)
                   (error (condition) (princ-to-string condition)))))
    (holds (stringp message))
    (look-for-canary :error message)))

(defproperty input-history.a-secret-default-stays-private
    ((replace-p (gen-boolean)) (number (gen-natural)))
    (:suite :clim3.properties.input-history :cost :heavy)
  (let ((*secret-canary* (format nil "Canary~D" number)) (*canary-places* '())
        (*typing-pane-options* '(:transcript-lines 4)) (clim3-port::*selections* nil))
    (holds (equal '(typed-none)
                  (call-with-typing
                   (lambda ()
                     (holds (equal (if replace-p "new" *secret-canary*)
                                   (clim3:accept 'typed-secret :default *secret-canary*)))
                     (check-canary-records)
                     (check-canary-error
                      (lambda () (clim3:typed-field 'typed-secret :value (list *secret-canary*))))
                     (check-canary-error
                      (lambda ()
                        (clim3:accepting-values ()
                          (clim3:field :key 'typed-secret :default (list *secret-canary*)))))
                     (let ((values (clim3:accepting-values ()
                                     (clim3:field :key 'typed-secret :default *secret-canary*))))
                       (holds (equal (getf values :key) *secret-canary*)))
                     (clim3:acquire-action clim3:*application*))
                   (list (lambda ()
                           (check-canary-lists)
                           (text-and-return (if replace-p "new" "")))
                         (lambda ()
                           (check-canary-error (lambda ()
                                                 (setf (clim3:field-value :key) (list *secret-canary*))))
                           (check-canary-dialog))
                         #'check-canary-next-line))))
    (holds (null *canary-places*) "Leaks: ~S" *canary-places*)))

(clim3:define-command typed-offer
    ((n integer) &optional (keys (sequence :element typed-secret) :default (list *secret-canary*)))
  (record-call 'typed-offer n keys))

(defproperty input-history.a-secret-inside-an-object-stays-private
    ((kind (gen-member :label :sequence :default :annotation)) (number (gen-natural)))
    (:suite :clim3.properties.input-history :cost :heavy)
  (let* ((*secret-canary* (format nil "Canary~D" number)) (*canary-places* '())
         (*typing-pane-options* '(:transcript-lines 4)) (clim3-port::*selections* nil)
         (type '(sequence :element typed-secret)) (keys (list *secret-canary*))
         (table (clim3:make-command-table :commands '(typed-secrets typed-offer typed-none))))
    (flet ((answer ()
             (clim3:focus (typing-field))
             (ecase kind
               (:label (clim3:supply *secret-canary* 'typed-secret))
               (:sequence
                (clim3-framebuffer:handle-text-input (typing-entry) "typed-secrets ")
                (clim3:supply keys type)
                (check-canary-window)
                (text-and-return " 5"))
               (:default (check-canary-lists) (type-keystroke (typing-entry) '(#\Return)))
               (:annotation
                (clim3-framebuffer:handle-text-input (typing-entry) "typed-offer 3 ")
                (check-canary-lists)
                (type-keystroke (typing-entry) '(#\Return))))))
      (holds (equal '(typed-none)
                    (call-with-typing
                     (lambda ()
                       (clim3:clear-input-history clim3:*application*)
                       (ecase kind
                         (:label (holds (equal *secret-canary* (clim3:accept 'string))))
                         (:sequence
                          (holds (equal (list 'typed-secrets keys 5)
                                        (clim3:acquire-action clim3:*application*)))
                          (holds (equal '("5") (entry-texts 'integer))))
                         (:default (holds (equal keys (clim3:accept type :prompt "Keys" :default keys))))
                         (:annotation (holds (equal '(typed-offer 3)
                                                    (clim3:acquire-action clim3:*application*)))))
                       (check-canary-records)
                       (clim3:acquire-action clim3:*application*))
                     (list #'answer #'check-canary-next-line) :command-table table))))
    (holds (null *canary-places*) "Leaks: ~S" *canary-places*)))

(defproperty input-history.a-foreign-default-has-its-own-text
    ((value (gen-member :auto 7 nil)))
    (:suite :clim3.properties.input-history :cost :heavy)
  (let ((text (clim3:present-to-string value)))
    (holds (eql value
                (first (accept-typed
                        'string
                        (list (lambda ()
                                (clim3:focus (typing-field))
                                (holds (search text (clim3:current-prompt)))
                                (holds (equal text (clim3-gadgets::prompt (typing-field))))
                                (type-keystroke (typing-entry) '(#\/ :control))
                                (holds (member (format nil "The default is ~A." text)
                                               (shown-help) :test #'equal))
                                (type-keystroke (typing-entry) '(#\Return))))
                        :default value))))))

;;; A click on a line of the list does what yanking the same entry does. An entry that is not
;;; there any more is refused.
(defproperty input-history.a-line-of-the-list-is-yanked
    ((text (gen-member "" "typed-pay " "typed-pay 5 " "typed-pay 5 A")) (index (gen-integer-in 0 2))
     (cleared-p (gen-boolean)))
    (:suite :clim3.properties.input-history)
  (let ((count 0))
    (flet ((contents-after (function)
             (let ((contents nil))
               (call-with-typing
                (lambda () (clim3:acquire-action clim3:*application*))
                (list (lambda ()
                        (set-test-entry-size (typing-entry) 500 400)
                        (clim3:focus (typing-field))
                        (clim3-framebuffer:handle-text-input (typing-entry) text)
                        (funcall function)
                        ;; The objects themselves count, not what they are wrapped in.
                        (destructuring-bind (value extents caret) (typing-contents)
                          (setf contents
                                (list value caret
                                      (loop for (start end object) in extents
                                            collect (list start end
                                                          (clim3-presentation::buffered-object
                                                           object)))))))))
               contents)))
      (let ((clicked
              (contents-after
               (lambda ()
                 (type-keystroke (typing-entry) '(#\Escape :meta))
                 (clim3-framebuffer:update-entries clim3:*port*)
                 (let ((lines (zones-in 'clim3-application::history-line
                                        (clim3-application::typeout (typing-possibilities)))))
                   (setf count (length lines))
                   (setf index (mod index count))
                   (when cleared-p
                     (clim3:clear-input-history clim3:*application*))
                   (click-zone (typing-entry) (elt lines index))
                   (cond (cleared-p
                          (holds (eq :error (first (clim3-application::status *typing-pane*))))
                          (holds (string= text (clim3-gadgets:value (typing-field)))))
                         (t
                          (holds (null (typing-possibilities))))))))))
        (classify (if cleared-p :cleared count))
        (unless cleared-p
          (holds (equal clicked
                         (contents-after
                          (lambda ()
                            (type-keystroke (typing-entry) '(#\y :control :meta))
                            (loop repeat index
                                  do (type-keystroke (typing-entry) '(#\y :meta))))))))))))
