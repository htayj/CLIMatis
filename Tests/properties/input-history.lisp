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
