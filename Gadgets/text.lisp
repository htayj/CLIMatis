(cl:in-package #:clim3-gadgets)

;;; The same label can move between a button, an item, and an ordinary
;;; box. Resolve its implicit role from the *current* parent chain. An
;;; explicit role belongs to the label and wins over that convention.
(defclass gadget-text (clim3-text:text) ())

(defgeneric label-rendition (parent role)
  (:method (parent role) (declare (ignore parent role)) nil)
  (:method ((parent button) role) (or role 'clim3:button-label))
  (:method ((parent butcon) role) (or role 'clim3:button-label)))

(defmethod clim3-ext:text-rendition :around ((zone gadget-text))
  (let ((role (call-next-method)))
    (or (loop for parent = (clim3-ext:parent zone) then (clim3-ext:parent parent)
              while (clim3:zone-p parent)
              thereis (label-rendition parent role))
        role 'clim3:gadget-label)))

(defun text (string &key (base-direction :left-to-right) rendition)
  (when rendition (clim3-ext:effective-rendition rendition))
  (make-instance 'gadget-text :chars (copy-seq string) :color nil
                 :rendition rendition :base-direction base-direction))
