(cl:in-package #:clim3-properties)

;;; Command tables. A description is a list of tables of the form
;;; (KIND COMMANDS PARENTS KEYSTROKES MENU). A table can only inherit from the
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
         (list (gen-menu-item) :max-length 3)))

(define-generator gen-tables () #'listp
  (list (gen-table) :min-length 1 :max-length 5))

(defstruct table-model
  kind commands parents keystrokes menu)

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
    (loop for (kind commands parents keystrokes menu) in tables
          for model = (make-table-model :kind kind :commands commands)
          do (when (eq kind :standard)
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
           (let* ((commands (copy-list (table-model-commands model)))
                  (parents (loop for parent in (table-model-parents model)
                                 collect (gethash parent tables)))
                  (keystrokes (copy-tree (table-model-keystrokes model)))
                  (menu (copy-tree (table-model-menu model))))
             (prog1 (clim3:make-command-table :commands commands :inherit-from parents
                                              :keystrokes keystrokes :menu menu)
               (mapc #'spoil (list commands parents keystrokes menu))))))))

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
  (let* ((inherited (last (nth-value 1 (realize-tables tables))))
         (name (name-of-action action))
         (unknown (if (consp action) (list 'unknown 1) 'unknown)))
    (flet ((refused-p (&rest arguments)
             (apply #'table-refused-p :commands (list name)
                                      :inherit-from inherited arguments)))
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
