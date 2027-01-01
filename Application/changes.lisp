;;; These zones only look at what they are told and at the theme.  See
;;; DECLARE-CHANGES-NOTED.

(cl:in-package #:clim3-application)

(clim3-ext:declare-changes-noted
 '(column clim3:pointer-documentation-pane
   clim3:interactor-pane interactor-line typein-pane clim3:typed-field interactor-field
   clim3:field dialog-field dialog-frame
   typein typeout typeout-output picker-zone picker-button
   possibility line-button more-names
   history-line edge-column)
 :any-function-p t)

;;; Nobody tells the column when its anchor has moved.
(defmethod clim3-ext:changes-noted-p ((zone edge-column))
  (and (not (anchored-p zone))
       (call-next-method)))
