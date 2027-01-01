(cl:in-package #:clim3)

;;; A mark belongs to the rendition, not to the font.  NIL ink follows
;;; the glyphs, including when inverse video exchanges the two inks.
(defstruct (decoration (:copier nil))
  (ink nil :type (or null ink) :read-only t)
  (thickness 1 :type (integer 1 *) :read-only t)
  (style :solid :type (member :solid :double :dotted :wavy) :read-only t))

;;; A cleared background or mark must survive merging with a parent.  Keep
;;; the distinction between NIL and absence private to the merge protocol.
(deftype rendition-mark () '(or boolean decoration (eql :unspecified)))

(defstruct (rendition (:copier nil) (:constructor %make-rendition))
  (text-style nil :type (or null text-style) :read-only t)
  ;; Earlier relative sizes, in application order.  Only needed when
  ;; composing two relative specifications before there is a base size.
  (relative-sizes nil :type list :read-only t)
  (foreground-ink nil :type (or null ink) :read-only t)
  (background :unspecified :type (or null ink (eql :unspecified)) :read-only t)
  (under :unspecified :type rendition-mark :read-only t)
  (over :unspecified :type rendition-mark :read-only t)
  (strike :unspecified :type rendition-mark :read-only t)
  (box :unspecified :type rendition-mark :read-only t)
  (inverse :unspecified :type (member t nil :unspecified) :read-only t)
  (offset nil :type (or null integer) :read-only t))

(defun make-rendition (&key text-style foreground-ink (background-ink :unspecified)
                            (underline :unspecified) (overline :unspecified)
                            (strike-through :unspecified) (outline :unspecified)
                            (inverse-video :unspecified) baseline-offset)
  (%make-rendition :text-style text-style :foreground-ink foreground-ink
                   :background background-ink :under underline :over overline
                   :strike strike-through :box outline :inverse inverse-video
                   :offset baseline-offset))

(defun specified-value (value)
  (unless (eq value :unspecified) value))

(defun rendition-background-ink (r) (specified-value (rendition-background r)))
(defun rendition-underline (r) (specified-value (rendition-under r)))
(defun rendition-overline (r) (specified-value (rendition-over r)))
(defun rendition-strike-through (r) (specified-value (rendition-strike r)))
(defun rendition-outline (r) (specified-value (rendition-box r)))
(defun rendition-inverse-video (r) (specified-value (rendition-inverse r)))
(defun rendition-baseline-offset (r) (or (rendition-offset r) 0))

(defun clim3-ext:rendition-specified-p (r key)
  (ecase key
    (:text-style (not (null (rendition-text-style r))))
    (:foreground-ink (not (null (rendition-foreground-ink r))))
    (:background-ink (not (eq (rendition-background r) :unspecified)))
    (:underline (not (eq (rendition-under r) :unspecified)))
    (:overline (not (eq (rendition-over r) :unspecified)))
    (:strike-through (not (eq (rendition-strike r) :unspecified)))
    (:outline (not (eq (rendition-box r) :unspecified)))
    (:inverse-video (not (eq (rendition-inverse r) :unspecified)))
    (:baseline-offset (not (null (rendition-offset r))))))

(defparameter *empty-rendition* (make-rendition))

(defun merge-rendition-styles (specific base)
  (let ((new (rendition-text-style specific))
        (old (rendition-text-style base)))
    (cond ((null new) (values old (rendition-relative-sizes base)))
          ((null old) (values new (rendition-relative-sizes specific)))
          ((realp (size new)) (values (merge-text-styles new old) nil))
          ((null (size new))
           (values (merge-text-styles new old) (rendition-relative-sizes base)))
          ((realp (size old))
           (dolist (step (rendition-relative-sizes specific))
             (setf old (merge-text-styles (make-text-style nil nil step) old)))
           (values (merge-text-styles new old) nil))
          (t
           (values (merge-text-styles new old)
                   (if (size old)
                       (append (rendition-relative-sizes base)
                               (cons (size old) (rendition-relative-sizes specific)))
                       (rendition-relative-sizes specific)))))))

(defun merge-renditions (specific base)
  (cond ((or (null specific) (eq specific *empty-rendition*))
         (or base *empty-rendition*))
        ((or (null base) (eq base *empty-rendition*)) specific)
        (t
         (multiple-value-bind (style sizes) (merge-rendition-styles specific base)
           (flet ((attribute (reader)
                    (let ((value (funcall reader specific)))
                      (if (eq value :unspecified) (funcall reader base) value))))
             (%make-rendition
              :text-style style :relative-sizes sizes
              :foreground-ink (or (rendition-foreground-ink specific)
                                  (rendition-foreground-ink base))
              :background (attribute #'rendition-background)
              :under (attribute #'rendition-under) :over (attribute #'rendition-over)
              :strike (attribute #'rendition-strike) :box (attribute #'rendition-box)
              :inverse (attribute #'rendition-inverse)
              :offset (or (rendition-offset specific) (rendition-offset base))))))))

;;; The text system has no dependency on gadgets.  A theme can provide
;;; defaults from its own protocol; explicit overrides always come last.
(defclass clim3-ext:rendition-theme ()
  ((%renditions :initform (clim3-runtime:make-shared-table #'eq)
                :reader rendition-overrides)
   (%revision :initform (clim3-zone::make-counter) :reader rendition-revision)
   (%metrics :initform (clim3-zone::make-counter) :reader rendition-metrics)))

(defgeneric clim3-ext:current-theme () (:method () nil))
(defgeneric clim3-ext:theme-rendition (role theme) (:method (role theme) nil))
(defgeneric clim3-ext:refresh-rendition (zone) (:method (zone) nil))
(defgeneric renditions-changed (theme) (:method (theme) nil))

;;; A definition affects all themes.  An override belongs to just one.
;;; An ink-only override should not invalidate every line's measurements.
(defvar *role-revision* (clim3-zone::make-counter))
(defvar *rendition-metrics-changed-p* t)

(defmethod renditions-changed :before ((theme null))
  (clim3-zone::count-up *role-revision*))

(defmethod renditions-changed :before ((theme clim3-ext:rendition-theme))
  (clim3-zone::count-up (rendition-revision theme))
  (when *rendition-metrics-changed-p*
    (clim3-zone::count-up (rendition-metrics theme))))

;;; Runs ask for this on every access, often many times while breaking a
;;; line.  Reuse the last immutable snapshot.  Another thread replacing it
;;; between calls can cost a cache miss but cannot change an old snapshot.
(defvar *last-rendition-environment* nil)

(defun rendition-environment ()
  (let* ((theme (clim3-ext:current-theme))
         (revision (when theme (clim3-zone::counter-value (rendition-revision theme))))
         (roles (clim3-zone::counter-value *role-revision*))
         (last *last-rendition-environment*))
    (if (and (eq theme (first last)) (eql revision (second last))
             (eql roles (third last)) (eq *default-text-style* (fourth last)))
        last
        (setf *last-rendition-environment*
              (list theme revision roles *default-text-style*)))))

(defun rendition-measures ()
  (let ((theme (clim3-ext:current-theme)))
    (list (clim3-zone::counter-value *role-revision*) theme
          (when theme (clim3-zone::counter-value (rendition-metrics theme))))))

(defun affects-metrics-p (r)
  (and r (or (rendition-text-style r) (rendition-offset r)
             (not (eq (rendition-under r) :unspecified))
             (not (eq (rendition-over r) :unspecified))
             (not (eq (rendition-strike r) :unspecified))
             (not (eq (rendition-box r) :unspecified)))))

(define-condition unknown-rendition (error)
  ((name :initarg :name :reader unknown-rendition-name))
  (:report (lambda (c stream)
             (format stream "No rendition named ~s is defined."
                     (unknown-rendition-name c)))))

(define-condition rendition-cycle (error)
  ((roles :initarg :roles :reader cyclic-roles))
  (:report (lambda (c stream)
             (format stream "Cyclic rendition inheritance: ~{~s~^ -> ~}."
                     (cyclic-roles c)))))

;;; A definition is a pair (parent . defaults).  Check the entire chain
;;; before installing a replacement so a refused definition cannot leave
;;; an unusable graph.  Hold no lock across calls to application code.
(defvar *rendition-roles* (clim3-runtime:make-shared-table #'eq))

(defun role-definition (name)
  (or (gethash name *rendition-roles*) (error 'unknown-rendition :name name)))

(defun register-rendition (name parent defaults)
  (check-type name (and symbol (not null)))
  (check-type parent symbol)
  (clim3-runtime:with-locked-table (*rendition-roles*)
    (loop with path = (list name)
          for role = parent then (car (role-definition role))
          while role
          do (push role path)
             (when (eq role name)
               (error 'rendition-cycle :roles (nreverse path))))
    (setf (gethash name *rendition-roles*) (cons parent defaults)))
  (renditions-changed nil)
  name)

(defmacro define-rendition (name (&key inherit) &rest attributes)
  `(register-rendition ',name ',inherit
                       ,(if attributes `(make-rendition ,@attributes)
                            '*empty-rendition*)))

(defun find-rendition (name &optional (theme (clim3-ext:current-theme)))
  (labels ((resolve (role)
             (destructuring-bind (parent . defaults) (role-definition role)
               (let ((value (if parent (merge-renditions defaults (resolve parent))
                                defaults)))
                 (if theme
                     (merge-renditions
                      (gethash role (rendition-overrides theme))
                      (merge-renditions (clim3-ext:theme-rendition role theme) value))
                     value)))))
    (resolve name)))

;;; NIL removes the override, restoring inheritance from the theme.
(defun (setf find-rendition) (value name &optional (theme (clim3-ext:current-theme)))
  (role-definition name)
  (check-type theme clim3-ext:rendition-theme)
  (check-type value (or null rendition))
  (let* ((table (rendition-overrides theme))
         (old (gethash name table)))
    (unless (eq old value)
      (if value (setf (gethash name table) value) (remhash name table))
      (let ((*rendition-metrics-changed-p*
              (or (affects-metrics-p old) (affects-metrics-p value))))
        (renditions-changed theme))))
  value)

(define-rendition ordinary-text ())
(define-rendition emphasis () :text-style (make-text-style nil :italic nil))
(define-rendition strong-emphasis () :text-style (make-text-style nil :bold nil))
(define-rendition heading () :text-style (make-text-style nil :bold :larger))
(define-rendition subheading () :text-style (make-text-style nil :bold nil))
(define-rendition fixed-pitch () :text-style (make-text-style :fixed nil nil))
(define-rendition command-prompt ())
(define-rendition error-message ())
(define-rendition warning-message ())
(define-rendition informational-message ())
(define-rendition presentation-highlight ())
(define-rendition presentation-selection ())
(define-rendition application-background ())
(define-rendition gadget-label ())
(define-rendition button-label (:inherit gadget-label))
(define-rendition menu-item (:inherit gadget-label))
(define-rendition menu-heading (:inherit gadget-label))
(define-rendition editable-field (:inherit gadget-label))
(define-rendition read-only-field (:inherit gadget-label))
(define-rendition pane-label (:inherit gadget-label))
(define-rendition mode-line (:inherit gadget-label))
(define-rendition pointer-documentation-label (:inherit gadget-label))

(defun clim3-ext:effective-rendition (designator &optional style ink background)
  (let* ((theme (clim3-ext:current-theme))
         (base (make-rendition :text-style *default-text-style* :foreground-ink +black+))
         (result (merge-renditions (find-rendition 'ordinary-text theme) base)))
    (when (or style ink background)
      (setf result (merge-renditions
                    (make-rendition :text-style style :foreground-ink ink
                                    :background-ink (or background :unspecified))
                    result)))
    (flet ((apply-one (layer)
             (unless (or (null layer) (eq layer 'ordinary-text))
               (setf result (merge-renditions
                             (etypecase layer
                               (symbol (find-rendition layer theme))
                               (rendition layer))
                             result)))))
      (if (listp designator) (mapc #'apply-one designator) (apply-one designator)))
    (if (rendition-inverse-video result)
        (merge-renditions
         (make-rendition :foreground-ink
                         (or (rendition-background-ink result) background
                             (rendition-background-ink (find-rendition 'application-background theme))
                             +white+)
                         :background-ink (rendition-foreground-ink result)
                         :inverse-video nil)
         result)
        result)))
