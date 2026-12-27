(cl:in-package #:clim3-presentation)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The menu of a presentation.
;;;
;;; A menu translator is a translator that shows what can be done with the
;;; object of a presentation, and that does what the user chooses.  The
;;; items are the other translators that are applicable, no matter for which
;;; gesture, unless their option MENU is false.

(defclass clim3:menu-translator (clim3:translator)
  ()
  (:default-initargs
   :to-type t :gesture :menu :priority -1 :menu nil :action t
   :documentation "Menu" :function #'identity))

;;; Have a gesture on a presentation of FROM-TYPE show its menu.  The options
;;; are COMMAND-TABLE, GESTURE, PRIORITY, TESTER, and DOCUMENTATION, as for
;;; DEFINE-TRANSLATOR.  The priority is lower than the usual one, so that a
;;; translator for the same gesture comes first.
(defmacro clim3:define-presentation-menu (name (from-type) &rest options)
  (require-translator-table name options)
  `(register-translator 'clim3:menu-translator ',name
     :from-type ',from-type ,@options))

;;; There is no menu if nothing in it could be chosen.
(defmethod translate ((translator clim3:menu-translator) gem label context)
  (if (and (clim3-ext:type-matches-p (from-type translator) gem label)
	   (funcall (tester translator) gem)
	   (some (lambda (other)
		   (and (clim3:translator-menu-p other)
			(translate other gem label context)))
		 (effective-translators)))
      (list gem label)
      nil))

(defun entries-for-menu (presentation contexts)
  (remove-duplicates
   (remove-if-not #'clim3:translator-menu-p
		  (clim3:applicable-translators presentation contexts)
		  :key #'car)
   :key #'car :test #'eq :from-end t))

;;; Return a list of elements (STRING ENABLED-P TRANSLATOR . CONTEXT) for
;;; the menu of PRESENTATION.  They are in the order of
;;; APPLICABLE-TRANSLATORS.  A translator that is good for several requests
;;; is there once, for the innermost one.  A translator to a command of the
;;; command table that is not enabled is there, too, but ENABLED-P is false.
(defun clim3-ext:presentation-menu-entries
    (presentation &optional (contexts (requests-for-zone presentation)))
  (let ((enabled (entries-for-menu presentation contexts)))
    (loop for entry
	    in (let ((clim3-ext:*disabled-commands-count-p* t))
		 (loop for (translator . context)
			 in (entries-for-menu presentation contexts)
		       collect (list* (document-translator
				       translator presentation context)
				      translator context)))
	  for (string translator . context) = entry
	  for usable = (find translator enabled :key #'car :test #'eq)
	  collect (list* string (not (null usable)) translator
			 (if (null usable) context (cdr usable))))))

;;; Show ENTRIES, which are as above, and wait until the user has chosen one
;;; of them.  Return that entry, or NIL.  TITLE is a string that says what the
;;; menu is for, or NIL.
(defgeneric clim3-ext:choose-from-presentation-menu (title entries))

(defun menu-title (presentation)
  (let ((label (clim3:presentation-label presentation)))
    (if (typep label 'clim3:blank-area-type)
	nil
	(with-output-to-string (stream)
	  (document-object (clim3:gem presentation) label stream)))))

;;; The object, or what can be done with it, can have changed while the menu
;;; was open.
(defmethod clim3-ext:perform-translator
    ((translator clim3:menu-translator) presentation)
  (let ((entry (clim3-ext:choose-from-presentation-menu
		(menu-title presentation)
		(clim3-ext:presentation-menu-entries presentation))))
    (unless (null entry)
      (destructuring-bind (string enabled-p chosen . context) entry
	(declare (ignore string enabled-p))
	(when (and (eq chosen (clim3:find-translator
			       (clim3:translator-name chosen)))
		   (translate chosen (clim3:gem presentation)
			      (clim3:presentation-label presentation) context))
	  (let ((clim3-ext:*menu-anchor* nil))
	    (clim3:call-translator chosen presentation context)))))))
