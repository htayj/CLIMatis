(cl:in-package #:clim3-gadgets)

;;; There is a line between what is good for one request and what is good for
;;; the next outer one.
(defmethod clim3-ext:choose-from-presentation-menu (title entries)
  (values
   (clim3:menu-choose
    (loop for entry in entries
	  for (string enabled-p nil . context) = entry
	  for previous = nil then before
	  for before = context
	  unless (or (null previous) (eq previous context))
	    collect :divider
	  collect (list string :value entry :enabled-p enabled-p))
    :label title :anchor clim3-ext:*menu-anchor*)))
