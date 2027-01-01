(cl:in-package #:clim3-gadgets-default)

;;; The strokes are redistributable bitmap substitutes, not the resident
;;; fonts of any of the three workstations.  One strike at native size is
;;; preferable to a fractional enlargement of a screen font.
(defun workstation-theme (name profile dark-p)
  (let* ((dynamic-p (eq profile :genera))
         (fixed (if dynamic-p "CLIM3 Screen" "CLIM3 Fixed"))
         (labels (if (eq profile :medley) "CLIM3 Sans" fixed))
         (ink (if dark-p clim3:+white+ clim3:+black+))
         (paper (if dark-p clim3:+black+ clim3:+white+))
         (theme (make-instance 'theme
                  :profile name :background-color paper :foreground-color paper
                  :gadget-text-style (clim3:make-text-style labels :roman 12)
                  :gadget-text-color ink :outline-color ink :focus-color ink
                  :prompt-color ink :error-color ink :highlight-color ink
                  :selection-color ink :field-color paper :read-only-color paper
                  :object-color paper :raise-border-thickness 1 :sink-border-thickness 1
                  :raise-border-opacity 1 :sink-border-opacity 1 :outline-thickness 1
                  :focus-thickness 1 :icon-border-thickness 3)))
    (flet ((put (role &rest attributes)
             (setf (clim3:find-rendition role theme)
                   (apply #'clim3:make-rendition attributes)))
           (font (family &optional (face :roman))
             (clim3:make-text-style family face 12)))
      (put 'clim3:ordinary-text :text-style (font fixed) :foreground-ink ink)
      (put 'clim3:fixed-pitch :text-style (font fixed))
      (put 'clim3:heading :text-style (font labels :bold)
           :underline (eq profile :cadr))
      (put 'clim3:subheading :text-style (font labels :bold))
      (put 'clim3:command-prompt :text-style (font fixed (if dynamic-p :roman :bold)))
      (put 'clim3:error-message :text-style (font fixed :bold) :underline t)
      (put 'clim3:warning-message :text-style (font fixed :italic))
      (put 'clim3:menu-item :text-style (font labels))
      (put 'clim3:menu-heading :text-style (font labels (if dynamic-p '(:bold :italic) :bold)))
      (put 'clim3:pane-label :text-style (font labels (if dynamic-p :italic :bold)))
      (put 'clim3:editable-field :text-style (font fixed))
      (put 'clim3:read-only-field :text-style (font fixed))
      ;; The reverse-video band is the mouse documentation, not the who line.
      (if dynamic-p
          (progn
            (put 'clim3:pointer-documentation-label :text-style (font labels :bold)
                 :foreground-ink paper :background-ink ink)
            (put 'clim3:mode-line :text-style (font fixed)
                 :foreground-ink ink :background-ink paper))
          (progn
            (put 'clim3:pointer-documentation-label :text-style (font labels))
            (put 'clim3:mode-line :text-style (font labels :bold)
                 :foreground-ink paper :background-ink ink)))
      (put 'clim3:presentation-highlight :outline t)
      (put 'clim3:presentation-selection :background-ink ink :foreground-ink paper))
    theme))

(defun clim3-gadgets:make-theme (profile)
  "Make a fresh :DEFAULT, :CADR, :GENERA, :MEDLEY, :CADR-DARK,
:GENERA-DARK or :MEDLEY-DARK theme."
  (multiple-value-bind (base dark-p) (clim3-gadgets::profile-parameters profile)
    (ecase base
      (:default (make-instance 'theme))
      ((:cadr :genera :medley) (workstation-theme profile base dark-p)))))
