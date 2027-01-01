(cl:in-package #:clim3-gadgets)

(defclass theme (clim3-ext:rendition-theme)
  ((%profile :initarg :profile :initform :default :reader theme-profile)
   (%metrics :initarg :metrics :initform nil :reader metrics)
   (%treatments :initarg :treatments :initform nil :reader treatments)
   (%background-color
    :initarg :background-color
    :accessor background-color)
   (%foreground-color
    :initarg :foreground-color
    :accessor foreground-color)
   (%highlight-opacity
    :initarg :highlight-opacity
    :accessor highlight-opacity)
   (%highlight-color
    :initarg :highlight-color
    :accessor highlight-color)
   (%raise-border-thickness
    :initarg :raise-border-thickness
    :accessor raise-border-thickness)
   (%raise-border-opacity
    :initarg :raise-border-opacity
    :accessor raise-border-opacity)
   (%sink-border-thickness
    :initarg :sink-border-thickness
    :accessor sink-border-thickness)
   (%sink-border-opacity
    :initarg :sink-border-opacity
    :accessor sink-border-opacity)
   (%gadget-text-style
    :initarg :gadget-text-style
    :accessor gadget-text-style)
   (%gadget-text-color
    :initarg :gadget-text-color
    :accessor gadget-text-color)
   (%icon-border-thickness
    :initarg :icon-border-thickness
    :accessor icon-border-thickness)
   (%outline-color
    :initarg :outline-color
    :accessor outline-color)
   (%outline-thickness
    :initarg :outline-thickness
    :accessor outline-thickness)
   ;; The band along the edges of the gadget that has the focus.
   (%focus-color
    :initarg :focus-color
    :accessor focus-color)
   (%focus-thickness
    :initarg :focus-thickness
    :accessor focus-thickness)
   (%vscrollbar-class
    :initarg :vscrollbar-class
    :accessor vscrollbar-class)
   (%hscrollbar-class
    :initarg :hscrollbar-class
    :accessor hscrollbar-class)
   (%slider-class
    :initarg :slider-class
    :accessor slider-class)
   ;; The marks of a check box and of a radio box.
   (%check-mark-class
    :initarg :check-mark-class
    :accessor check-mark-class)
   (%radio-mark-class
    :initarg :radio-mark-class
    :accessor radio-mark-class)
   ;; How much of a gadget that is not active is covered with the
   ;; background color.
   (%disabled-opacity
    :initarg :disabled-opacity
    :accessor disabled-opacity)
   (%selection-color
    :initarg :selection-color
    :accessor selection-color)
   ;; What is behind the text that the user can edit.
   (%field-color
    :initarg :field-color
    :accessor field-color)
   ;; The same for text that the user can only read and copy.
   (%read-only-color
    :initarg :read-only-color
    :accessor read-only-color)
   (%prompt-color
    :initarg :prompt-color
    :accessor prompt-color)
   ;; This color marks something that the user has to correct.
   (%error-color
    :initarg :error-color
    :accessor error-color)
   ;; The background of a part of a text that stands for an object.
   (%object-color
    :initarg :object-color
    :accessor object-color)))

(defvar *theme*)

(defmethod clim3-ext:current-theme :around ()
  (if (boundp '*theme*) *theme* (call-next-method)))

;;; The original theme slots are defaults, not copies of the role table.
;;; In particular, changing a slot still affects descendants unless a more
;;; specific rendition supplies the attribute.
(defmethod clim3-ext:theme-rendition (role (theme theme))
  (flet ((ink (reader)
           (handler-case (funcall reader theme) (unbound-slot () nil))))
    (case role
      (clim3:gadget-label
       (clim3:make-rendition :text-style (ink #'gadget-text-style)
                             :foreground-ink (ink #'gadget-text-color)))
      (clim3:application-background
       (clim3:make-rendition :background-ink (ink #'background-color)))
      (clim3:editable-field
       (clim3:make-rendition :background-ink (ink #'field-color)))
      (clim3:read-only-field
       (clim3:make-rendition :background-ink (ink #'read-only-color)))
      (clim3:command-prompt
       (clim3:make-rendition :foreground-ink (ink #'prompt-color)))
      (clim3:error-message
       (clim3:make-rendition :foreground-ink (ink #'error-color)))
      (clim3:presentation-selection
       (clim3:make-rendition :background-ink (ink #'selection-color))))))

(defun role-ink (role)
  (clim3:rendition-foreground-ink (clim3-ext:effective-rendition role)))

(defun role-paper (role &optional fallback)
  (or (clim3:rendition-background-ink
       (clim3-ext:effective-rendition role nil nil fallback))
      fallback))

(defun selection-ink ()
  (role-paper 'clim3:presentation-selection (selection-color *theme*)))

;;; The legacy opacity is a multiplier, not a replacement for the alpha
;;; of a rendition ink. A tile has no single color or alpha of its own.
(defun faded-ink (ink opacity)
  (cond ((= opacity 1) ink)
        ((typep ink 'clim3:tile)
         (let* ((source (clim3:pixels ink))
                (copy (make-array (array-dimensions source) :element-type '(unsigned-byte 32))))
           (dotimes (i (array-total-size copy))
             (let ((argb (row-major-aref source i)))
               (setf (row-major-aref copy i)
                     (dpb (round (* opacity (ldb (byte 8 24) argb))) (byte 8 24) argb))))
           (clim3:tile copy :hpos (clim3-color::tile-hpos ink)
                           :vpos (clim3-color::tile-vpos ink))))
        (t (clim3:make-pixel (clim3:color ink) (* opacity (clim3:opacity ink))))))

;;; Theme subclasses can specialize either protocol, including on an EQL
;;; part name. Plists allow a single instance to override just one detail.
(defgeneric theme-treatment (theme part))
(defgeneric theme-metric (theme name))

;;; Keep the requested name for THEME-PROFILE, but share layout and
;;; treatments between the two polarities of each workstation.
(defun profile-parameters (name)
  (case name
    (:cadr-dark (values :cadr t))
    (:genera-dark (values :genera t))
    (:medley-dark (values :medley t))
    (t (values name nil))))

(defmethod theme-treatment ((theme theme) part)
  (let ((profile (profile-parameters (theme-profile theme))))
    (getf (treatments theme) part
          (case part
            (:menu (case profile (:medley :inverse) (:cadr :outline)
                         (:genera :boxed-label) (t :wash)))
            (:scrollbar (if (eq profile :genera) :left-hatched :standard))
            (:command-line (if (eq profile :genera) :inline :stacked))
            (:caption (if (eq profile :genera) :below :above))
            (:workspace (if (eq profile :genera) :tombstone :plain))
            (:title (case profile (:medley :striped) (:genera :banner) (t :plain)))
            (:surround (if (eq profile :medley) :stipple :plain))
            (:focus (if (eq profile :default) :solid :dotted))
            (:button (if (eq profile :default) :bevel :rule))
            (:field (if (eq profile :default) :band :rules))
            (:feedback (if (eq profile :default) :wash :outline))
            (:controls (if (eq profile :default) :shaded :mono))
            (otherwise (error "Unknown treatment ~S." part))))))

(defmethod theme-metric ((theme theme) name)
  (let ((profile (profile-parameters (theme-profile theme))))
    (getf (metrics theme) name
          (or (getf (case profile
                      (:cadr '(:menu-padding 1 :menu-edge 2 :menu-gap 6
                               :menu-arrow 0 :divider-padding 1 :title-padding 1
                               :line-padding 0 :caret-width 1 :strip-height 9
                               :scrollbar-thickness 10 :mode-border 1 :doc-border 1))
                      (:genera '(:menu-padding 0 :menu-edge 2 :menu-gap 12
                                 :divider-padding 1 :title-padding 0 :shadow 4
                                 :popup-border 2 :bar-edge 3 :icon 1
                                 :pane-border 2 :mode-padding 1 :doc-padding 1
                                 :doc-height 31 :caption-inset 34
                                 :line-padding 0 :caret-width 8 :caret-height 12
                                 :scrollbar-thickness 10 :scrollbar-gutter 25
                                 :scrollbar-bottom-gap 2))
                      (:medley '(:menu-padding 2 :menu-edge 3 :menu-gap 8
                                 :divider-padding 1 :surround 6 :pane-border 2
                                 :mode-border 1 :doc-border 1 :title-padding 3
                                 :scrollbar-thickness 11 :caret-width 1))) name)
              (case name
                (:menu-empty-gap (if (eq profile :cadr) 0 (theme-metric theme :menu-gap)))
                (:raise (raise-border-thickness theme))
                (:icon (icon-border-thickness theme))
                (:outline (outline-thickness theme))
                (:popup-border (theme-metric theme :outline))
                (:caret-height nil)
                (otherwise
                 (or (getf '(:menu-padding 4 :menu-edge 6 :menu-gap 20 :menu-arrow 8
                             :divider-padding 3 :title-padding 5 :bar-edge 5
                             :bar-gap 12 :choice-padding 3 :choice-gap 6
                             :option-padding 4 :option-gap 10 :item-padding 2
                             :slider-length 120 :scrollbar-thickness 13
                             :scrollbar-gutter 0 :scrollbar-bottom-gap 0
                             :mode-padding 0 :doc-padding 0 :doc-height 0 :caption-inset 0
                             :divider-thickness 7 :strip-height 12 :shadow 0
                             :pane-border 0 :mode-border 0 :doc-border 0 :surround 0
                             :text-frame-size 3 :text-margin 2 :line-padding 1
                             :caret-width 2 :underline-thickness 1 :error-thickness 2
                             :output-caret-width 1 :selection-opacity 0.6
                             :idle-selection-opacity 0.3 :mark-opacity 0.35
                             :idle-mark-opacity 0.18) name)
                     (error "Unknown theme metric ~S." name))))))))

(defun metric (name) (theme-metric *theme* name))
(defun treatment (part) (theme-treatment *theme* part))
(defun monochrome-p () (eq (treatment :controls) :mono))

;;; A two-by-two tile, rather than a diagonal stroke whose edge pixels
;;; would be antialiased. A missing background leaves alternate dots clear.
(defun stipple (ink &optional (paper 0))
  (clim3:tile (make-array '(2 2) :initial-contents
                          (list (list ink paper) (list paper ink)))))

;;; The slots contain keys, not measurements taken during construction.
;;; A switch invalidates computed sprawls; fixed-axis frames have an
;;; explicitly supplied sprawl and must install the new one instead.
(defclass metric-border (clim3:border)
  ((%metric :initarg :metric :reader metric-name)))

(defmethod clim3-layout::thickness ((zone metric-border))
  (metric (metric-name zone)))

(defun metric-border (name child)
  (make-instance 'metric-border :metric name :thickness nil :children child))

(defmethod clim3-ext:refresh-rendition ((zone metric-border))
  (setf (clim3:hsprawl zone) nil (clim3:vsprawl zone) nil))

(defclass metric-frame ()
  ((%metric :initarg :metric :reader metric-name)
   (%sizing :initarg :sizing :reader sizing)))
(defclass metric-hframe (metric-frame clim3:hframe) ())
(defclass metric-vframe (metric-frame clim3:vframe) ())

(defun metric-sprawl (name sizing)
  (let ((size (metric name)))
    (ecase sizing
      (:fixed (clim3-sprawl:sprawl size size size))
      (:minimum (clim3-sprawl:sprawl size size nil))
      (:natural (clim3-sprawl:sprawl 0 size nil)))))

(defun metric-hframe (name &optional child (sizing :fixed))
  (make-instance 'metric-hframe :metric name :sizing sizing :children child
                 :hsprawl (metric-sprawl name sizing)))
(defun metric-vframe (name &optional child (sizing :fixed))
  (make-instance 'metric-vframe :metric name :sizing sizing :children child
                 :vsprawl (metric-sprawl name sizing)))

(defmethod clim3-ext:refresh-rendition ((zone metric-hframe))
  (setf (clim3:hsprawl zone) (metric-sprawl (metric-name zone) (sizing zone))))
(defmethod clim3-ext:refresh-rendition ((zone metric-vframe))
  (setf (clim3:vsprawl zone) (metric-sprawl (metric-name zone) (sizing zone))))

(defclass theme-fill (clim3:opaque)
  ((%source :initarg :source :reader fill-source)))

(defun theme-fill (source)
  (make-instance 'theme-fill :ink nil :source source))

(defmethod clim3:ink ((zone theme-fill))
  (let ((source (fill-source zone)))
    (case source
      (:foreground (foreground-color *theme*))
      (:outline (outline-color *theme*))
      (:stripes (clim3:hatch :horizontal (outline-color *theme*) :spacing 2))
      (:surround
       (let ((paper (role-paper 'clim3:application-background (background-color *theme*))))
         (if (eq (treatment :surround) :stipple)
             ;; Interlisp-D desktop: stagger alternate rows, mask #x8822.
             (clim3:tile (make-array '(4 4) :initial-contents
                                     (loop for bit downfrom 15 to 0 by 4
                                           collect (loop for i downfrom bit repeat 4
                                                         collect (if (logbitp i #x8822)
                                                                     (outline-color *theme*)
                                                                     paper)))))
             paper)))
      (otherwise (role-paper source (background-color *theme*))))))

;;; A generated tile has a fresh pixel array on each lookup. Compare the
;;; recipe instead of the array identity when validating retained output.
(defmethod clim3-ext:appearance ((zone theme-fill))
  (cond ((eq (fill-source zone) :stripes)
         (list :stripes (clim3-color:ink-appearance (outline-color *theme*))))
        ((and (eq (fill-source zone) :surround) (eq (treatment :surround) :stipple))
         (list :stipple (clim3-color:ink-appearance (outline-color *theme*))
               (clim3-color:ink-appearance
                (role-paper 'clim3:application-background (background-color *theme*)))))
        (t (call-next-method))))

(defmacro with-theme ((theme) &body body)
  "WITH-THEME is for the whole run of an application.
Bind *THEME* to the value of THEME while evaluating BODY.  For example:
  (clim3-gadgets:with-theme (dark)
    (clim3:run-application (make-instance 'editor)))
RUN-APPLICATION carries the theme into a new process as well. Use
CLIM3:SET-APPLICATION-THEME to change an already running application."
  `(let ((*theme* ,theme))
     ,@body))

