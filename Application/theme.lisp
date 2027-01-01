(cl:in-package #:clim3-application)

;;; A treatment can replace its visual parts.  Visit the children it has
;;; after refreshing it, not a saved list of the parts it used to have.
(defun refresh-tree (zone)
  (clim3-ext:with-scale-of (zone)
    (clim3-ext:refresh-rendition zone)
    (clim3-ext:map-over-children #'refresh-tree zone)))

;;; Inactive panes and layouts can be used again without reconstruction.
(defun refresh-retained-layouts (application &optional visible)
  (loop for (nil . layout) in (layouts application)
        unless (eq layout visible) do (refresh-tree (layout-root layout)))
  (loop for (nil . pane) in (panes application)
        unless (clim3-ext:parent pane) do (refresh-tree pane)))

(defun refresh-application (application)
  (mapc #'refresh-tree (windows application))
  (when (typep application 'clim3:paned-application)
    (refresh-retained-layouts application (shown-layout application))))

;;; Never change a live tree in the thread of an editor of the theme.
;;; CALL-IN-APPLICATION discards a request if its run has already ended.
(defun on-application-thread (application function)
  (cond ((and (eq application (current-application))
              (member application *active-applications*))
         (funcall function)
         t)
        (t (clim3:call-in-application application function))))

(defun clim3:set-application-theme (application theme)
  "Switch a running APPLICATION to THEME.  In another thread, post the
switch and return true if it was queued.  Return NIL for a stopped run."
  (check-type application clim3:standard-application)
  (check-type theme clim3-gadgets:theme)
  (on-application-thread
   application
   (lambda ()
     (unless (eq theme (clim3:application-theme application))
       (set-theme theme application)
       (setf clim3-gadgets:*theme* theme)
       (refresh-application application)))))

;;; A stopped application can retain its layouts across runs.  Their
;;; measures and even the treatment of a frame can have changed meanwhile.
(defmethod clim3:make-application-window :before ((app clim3:paned-application))
  (refresh-retained-layouts app))

(defmethod clim3::renditions-changed :after (theme)
  (let ((metrics-p clim3::*rendition-metrics-changed-p*))
    (clim3:map-over-applications
     (lambda (app)
       (when (or (null theme) (eq (clim3:application-theme app) theme))
         (on-application-thread
          app (lambda ()
                (when (or (null theme) (eq (clim3:application-theme app) theme))
                  (let ((clim3::*rendition-metrics-changed-p* metrics-p))
                    (refresh-application app))))))))))
