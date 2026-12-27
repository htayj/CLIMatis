(cl:in-package #:clim3-properties)

;;; Command tables. A description is a list of tables of the form
;;; (KIND COMMANDS PARENTS KEYSTROKES MENU UNTYPABLE). A table can only inherit from the
;;; tables before it: PARENTS are numbers that are taken modulo how many there
;;; are. Keystrokes and menu items that would be refused are left out.

(defparameter *table-commands* '(save-file open-file close undo redo quit))

(defparameter *table-keystrokes* '((#\x :control) (#\s :control) (#\s) (#\Esc)))

(define-generator gen-table-command () #'symbolp
  (apply #'gen-member *table-commands*))

(define-generator gen-table-action () (lambda (value) (or (symbolp value) (consp value)))
  (frequency (2 (gen-table-command))
             (1 (tuple (gen-table-command) (integer)))))

(define-generator gen-keystroke-sequence () #'listp
  (list (apply #'gen-member *table-keystrokes*) :min-length 1 :max-length 3))

(define-generator gen-table-binding () #'consp
  (tuple (gen-keystroke-sequence) (gen-table-action)))

(define-generator gen-menu-item () (lambda (value) (or (eq value :divider) (consp value)))
  (frequency (1 (gen-member :divider))
             (4 (tuple (gen-member "One" "Two") (gen-table-action)))
             (1 (tuple (gen-member "More") (gen-member :divider)
                       (tuple (gen-member "Three") (gen-table-action))))))

(define-generator gen-table () #'consp
  (tuple (gen-member :standard :standard :standard :list :hashed)
         (list (gen-table-command) :max-length 3)
         (list (gen-natural) :max-length 3)
         (list (gen-table-binding) :max-length 5)
         (list (gen-menu-item) :max-length 3)
         (list (gen-table-command) :max-length 3)))

(define-generator gen-tables () #'listp
  (list (gen-table) :min-length 1 :max-length 5))

(defstruct table-model
  kind commands parents keystrokes menu untypable)

(defun table-model-paths (model)
  "The paths from MODEL to each table it inherits from, as lists of the position
in the list of parents, each followed by the table."
  (loop for parent in (table-model-parents model)
        for position from 0
        collect (list (list position) parent)
        append (loop for (path table) in (table-model-paths parent)
                     collect (list (cons position path) table))))

(defun path-before-p (path1 path2)
  (or (< (length path1) (length path2))
      (and (= (length path1) (length path2))
           (loop for position1 in path1
                 for position2 in path2
                 when (/= position1 position2)
                   return (< position1 position2)))))

(defun table-model-lineage (model)
  (cons model
        (remove-duplicates
         (mapcar #'second (sort (table-model-paths model) #'path-before-p :key #'first))
         :test #'eq :from-end t)))

(defun table-model-names (model)
  (remove-duplicates (alexandria:mappend #'table-model-commands (table-model-lineage model))))

(defun name-of-action (action)
  (if (consp action) (first action) action))

(defun sequences-conflict-p (sequence1 sequence2)
  (let ((length (min (length sequence1) (length sequence2))))
    (equal (subseq sequence1 0 length) (subseq sequence2 0 length))))

(defun without-conflicts (bindings)
  "Drop each of BINDINGS that is in conflict with one before it."
  (let ((result '()))
    (dolist (binding bindings (nreverse result))
      (unless (find (first binding) result :key #'first :test #'sequences-conflict-p)
        (push binding result)))))

(defun table-model-bindings (model)
  (without-conflicts (alexandria:mappend #'table-model-keystrokes (table-model-lineage model))))

(defun table-model-lookup (bindings sequence)
  (let ((entry (find sequence bindings :key #'first :test #'sequences-conflict-p)))
    (cond ((null entry) nil)
          ((equal (first entry) sequence) (second entry))
          ((> (length (first entry)) (length sequence)) :prefix)
          (t nil))))

(defun known-items (items names)
  (loop for item in items
        unless (and (consp item)
                    (not (member (name-of-action (alexandria:lastcar
                                                  (if (eq (second item) :divider)
                                                      (third item)
                                                      item)))
                                 names)))
          collect item))

(defun make-table-models (tables)
  (let ((models '()))
    (loop for (kind commands parents keystrokes menu untypable) in tables
          for model = (make-table-model :kind kind :commands commands)
          do (when (eq kind :standard)
               (setf (table-model-untypable model) (set-difference untypable commands)
                     (table-model-commands model) (append commands untypable))
               (when models
                 (setf (table-model-parents model)
                       (loop for index in parents
                             collect (nth (mod index (length models)) models))))
               (let ((names (table-model-names model)))
                 (setf (table-model-keystrokes model)
                       (without-conflicts
                        (remove-if-not (lambda (binding)
                                         (member (name-of-action (second binding)) names))
                                       keystrokes))
                       (table-model-menu model) (known-items menu names))))
             (push model models))
    (nreverse models)))

(defun spoil (tree)
  "Overwrite the conses of TREE."
  (when (consp tree)
    (spoil (car tree))
    (spoil (cdr tree))
    (setf (car tree) :spoiled)))

(defun make-real-table (model tables)
  "TABLES is a hash table from the models that are done to their tables."
  (setf (gethash model tables)
        (ecase (table-model-kind model)
          (:list (make-instance 'clim3:list-command-table
                                :command-names (table-model-commands model)))
          (:hashed (let ((names (make-hash-table)))
                     (dolist (name (table-model-commands model))
                       (setf (gethash name names) t))
                     (make-instance 'clim3:hashed-command-table :command-names names)))
          (:standard
           (let ((commands (loop for name in (table-model-commands model)
                                 unless (member name (table-model-untypable model))
                                   collect name))
                 (untypable (copy-list (table-model-untypable model)))
                 (parents (loop for parent in (table-model-parents model)
                                collect (gethash parent tables)))
                 (keystrokes (copy-tree (table-model-keystrokes model)))
                 (menu (copy-tree (table-model-menu model))))
             (prog1 (clim3:make-command-table :commands commands :untypable-commands untypable
                                              :inherit-from parents :keystrokes keystrokes :menu menu)
               (mapc #'spoil (list commands untypable parents keystrokes menu))))))))

(defun realize-tables (tables)
  "Return a list of the models of TABLES and a list of the command tables."
  (let ((models (make-table-models tables))
        (real (make-hash-table)))
    (values models (loop for model in models collect (make-real-table model real)))))

(defproperty command-table.names-match-model
    ((tables (gen-tables)))
    (:suite :clim3.properties.command-table)
  (multiple-value-bind (models tables) (realize-tables tables)
    (loop for model in models
          for table in tables
          for names = (table-model-names model)
          for visited = '()
          do (dolist (name *table-commands*)
               (holds (eq (and (clim3:command-name-in-table-p name table) t)
                          (and (member name names) t))))
             (clim3:map-over-command-names (lambda (name) (push name visited)) table)
             (holds (= (length visited) (length names)))
             (holds (alexandria:set-equal visited names)))))

(defun model-typable-p (name model)
  (loop for table in (table-model-lineage model)
        when (member name (table-model-commands table))
          return (not (member name (table-model-untypable table)))))

(defproperty command-table.only-typable-names-are-read
    ((tables (gen-tables)) (disabled (list (gen-table-command) :max-length 2)))
    (:suite :clim3.properties.command-table)
  (multiple-value-bind (models tables) (realize-tables tables)
    (loop for model in models
          for table in tables
          for names = (table-model-names model)
          do (let ((clim3-ext:*command-table* table)
                   (clim3:*application* (make-instance 'probe-application :command-table table))
                   (expected '()))
               (dolist (name disabled)
                 (setf (clim3:command-enabled name clim3:*application*) nil))
               (dolist (name *table-commands*)
                 (let ((typable (model-typable-p name model))
                       (active (and (member name names) (not (member name disabled))))
                       (text (string-downcase name)))
                   (holds (eq typable (and (clim3:command-typable-p name table) t)))
                   (when (and active typable) (push name expected))
                   (dolist (type '(clim3:command-name clim3:command))
                     (holds (eq active (and (clim3:ptypep name (clim3:ptype type)) t)))
                     (if (and active typable)
                         (holds (eq name (clim3:accept-from-string type text)))
                         (let ((message (third (name-failure type text))))
                           (holds (search (if typable "can not be used" "was expected") message)))))
                   (when (and active (not typable))
                     (classify :untypable)
                     (holds (null (clim3-application::command-lines text)))
                     (holds (null (clim3-command::split-abbreviated-command-line text))))))
               (dolist (type '(clim3:command-name clim3:command))
                 (let ((completions (clim3:completions (clim3:ptype type)
                                                       (clim3:make-input-buffer "") nil)))
                   (holds (alexandria:set-equal expected (mapcar #'cdr completions)))))))))

(defproperty command-table.an-untypable-action-can-be-supplied
    ((argument (integer)))
    (:suite :clim3.properties.command-table)
  (let* ((action (list 'probe-one argument))
         (parent (clim3:make-command-table :commands '(probe-one)
                                           :keystrokes (list (list '((#\p)) action))
                                           :menu (list (list "One" action))))
         (clim3-ext:*command-table*
           (clim3:make-command-table :untypable-commands '(probe-one clim3:evaluate-form)
                                     :inherit-from (list parent)))
         (application (make-instance 'probe-application :command-table clim3-ext:*command-table*))
         (processor (make-instance 'clim3:standard-key-processor))
         (text (clim3:present-to-string action 'clim3:command)))
    (holds (equal text (format nil "probe-one ~D" argument)))
    (dolist (line (list text "PROBE-ONE 1" "10" ",10"))
      (holds (name-failure 'clim3:command line)))
    (holds (null (clim3-command::split-abbreviated-command-line "probe-o")))
    (holds (equal (clim3:action-keystrokes clim3-ext:*command-table* action) '((#\p))))
    (holds (equal (run-command-loop
                   application
                   (list (lambda () (clim3:submit-keystroke processor '(#\p)))
                         (supply-action (second (first (clim3:command-table-menu
                                                        clim3-ext:*command-table*))))
                         (supply-action 'probe-one) (supply argument)))
                  (list action action action)))))

;;; As in the typed-input module, even the parts of an argument can be secret.
(defproperty command-table.an-untypable-action-keeps-its-secrets
    ((number (integer)))
    (:suite :clim3.properties.command-table)
  (let* ((clim3-ext:*command-table*
           (clim3:make-command-table :untypable-commands '(typed-secrets)))
         (type (clim3:ptype 'clim3:command))
         (text (clim3:present-to-string (list 'typed-secrets '("abc" "xyz") number) type)))
    (holds (name-failure type text))
    (holds (clim3-application::secret-text-p type text))
    (holds (equal (with-output-to-string (stream)
                    (clim3-application::write-secret-text stream type text))
                  (format nil "typed-secrets (***, ***) ~D" number)))))

(defproperty command-table.keystrokes-match-model
    ((tables (gen-tables))
     (sequence (gen-keystroke-sequence)))
    (:suite :clim3.properties.command-table)
  (multiple-value-bind (models tables) (realize-tables tables)
    (loop for model in models
          for table in tables
          for bindings = (table-model-bindings model)
          do (dolist (sequence (cons sequence
                                     (alexandria:mappend
                                      (lambda (model) (mapcar #'first (table-model-keystrokes model)))
                                      (table-model-lineage model))))
               (let ((expected (table-model-lookup bindings sequence)))
                 (classify (cond ((member expected '(nil :prefix)) expected)
                                 ((equal expected (table-model-lookup (table-model-keystrokes model)
                                                                sequence))
                                  :own)
                                 (t :inherited)))
                 (holds (equal (clim3:lookup-keystrokes table sequence) expected)))))))

(defproperty command-table.menu-matches-model
    ((tables (gen-tables)))
    (:suite :clim3.properties.command-table)
  (multiple-value-bind (models tables) (realize-tables tables)
    (loop for model in models
          for table in tables
          do (holds (equal (clim3:command-table-menu table)
                           (alexandria:mappend #'table-model-menu (table-model-lineage model)))))))

(defun table-refused-p (&rest arguments)
  (handler-case (progn (apply #'clim3:make-command-table arguments) nil)
    (error () t)))

(defproperty command-table.mistakes-are-refused
    ((tables (gen-tables))
     (sequence (gen-keystroke-sequence))
     (more (list (apply #'gen-member *table-keystrokes*) :max-length 2))
     (action (gen-table-action)))
    (:suite :clim3.properties.command-table)
  (let ((inherited (last (nth-value 1 (realize-tables tables))))
        (name (name-of-action action))
        (unknown (if (consp action) (list 'unknown 1) 'unknown)))
    (flet ((refused-p (&rest arguments)
             (apply #'table-refused-p :commands (list name)
                                      :inherit-from inherited arguments)))
      (holds (refused-p :untypable-commands (list name)))
      (holds (refused-p :untypable-commands '(:not-a-command)))
      (holds (not (refused-p :keystrokes (list (list sequence action))
                             :menu (list (list "A" (list "B" action))))))
      (holds (refused-p :keystrokes (list (list sequence unknown))))
      (holds (refused-p :menu (list (list "A" unknown))))
      (holds (refused-p :menu (list (list "A" :divider (list "B" unknown)))))
      (holds (refused-p :keystrokes (list (list sequence action)
                                          (list (append sequence more) action))))
      (holds (refused-p :keystrokes (list (list (append sequence more) action)
                                          (list sequence action))))
      (holds (refused-p :keystrokes (list (list '() action)))))))

(5am:def-test command-table.labels (:suite :clim3.properties.command-table)
  (5am:is (equal "Save File" (clim3:command-label 'save-file)))
  (5am:is (equal "Undo" (clim3:command-label 'undo))))
