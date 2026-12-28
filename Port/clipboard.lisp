(cl:in-package #:clim3-port)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The clipboard.
;;;
;;; A selection is :CLIPBOARD, which is what an application copies to and
;;; pastes from, or :PRIMARY, which is by convention the text that is
;;; selected with the pointer.
;;;
;;; Any object can be copied.  Other programs see its text, which is what
;;; PRINC prints for it.  All ports of a Lisp image share the objects.

(defclass selection-contents ()
  ((%object :initarg :object :reader contents-object)
   (%text :initarg :text :reader contents-text)))

;;; Maps the name of each selection to what this image last copied to it.
(defvar *selections* '())

(defvar *selections-lock* (bt:make-lock "CLIM3 selections"))

(defun selection-contents (selection)
  (bt:with-lock-held (*selections-lock*)
    (getf *selections* selection)))

(defun (setf selection-contents) (contents selection)
  (bt:with-lock-held (*selections-lock*)
    (setf (getf *selections* selection) contents)))

;;; Forget CONTENTS, unless something else has been copied since.
(defun forget-contents (contents selection)
  (bt:with-lock-held (*selections-lock*)
    (when (eq (getf *selections* selection) contents)
      (setf (getf *selections* selection) nil))))

;;; Return the text for other programs.  Not every Lisp character can be
;;; given to them.
(defun transferable-text (object)
  (substitute-if (code-char #xfffd)
		 (lambda (char) (<= #xd800 (char-code char) #xdfff))
		 (remove (code-char 0) (princ-to-string object))))

;;; Return the text that the display server has for SELECTION, or NIL if it
;;; has none.  These functions are for backends.  The default methods are
;;; for a display server without a clipboard.
(defgeneric clim3-ext:system-clipboard-text (port selection))

(defmethod clim3-ext:system-clipboard-text (port selection)
  (declare (ignore port))
  (let ((contents (selection-contents selection)))
    (if (null contents) nil (contents-text contents))))

;;; A port that cannot offer the text can decline the write.  Do not
;;; confuse this with a lost connection or a failure of the driver.
(define-condition clim3:clipboard-refused (error) ())

(defgeneric (setf clim3-ext:system-clipboard-text) (text port selection))

(defmethod (setf clim3-ext:system-clipboard-text) (text port selection)
  (declare (ignore port selection))
  text)

;;; Return the contents of SELECTION, and as a second value :OBJECT, or
;;; :TEXT if the contents are a string.  Return NIL and NIL if there are
;;; none.  What this image has copied is returned as long as the display
;;; server still has the same text.
(defgeneric clim3:clipboard (port &key selection))

(defmethod clim3:clipboard (port &key (selection :clipboard))
  (check-type selection (member :clipboard :primary))
  (let ((contents (selection-contents selection))
	(text (or (clim3-ext:system-clipboard-text port selection) "")))
    (cond ((and (not (null contents))
		(string= text (contents-text contents)))
	   (let ((object (contents-object contents)))
	     (values object (if (stringp object) :text :object))))
	  (t
	   (forget-contents contents selection)
	   (if (string= text "")
	       (values nil nil)
	       (values text :text))))))

;;; Make OBJECT the contents of SELECTION.  If it is NIL, there are no
;;; contents afterwards.
(defgeneric (setf clim3:clipboard) (object port &key selection))

(defmethod (setf clim3:clipboard) (object port &key (selection :clipboard))
  (check-type selection (member :clipboard :primary))
  (let ((text (if (null object) nil (transferable-text object))))
    ;; In this order, another thread that asks for the contents in the
    ;; meantime does not take the new ones for outdated.
    (setf (clim3-ext:system-clipboard-text port selection) text)
    (setf (selection-contents selection)
	  (if (null object)
	      nil
	      (make-instance 'selection-contents :object object :text text))))
  object)

;;; Return the string for the two values of CLIM3:CLIPBOARD, or NIL if there
;;; are no contents.
(defun clim3-ext:text-of-contents (object kind)
  (ecase kind
    ((nil) nil)
    (:text object)
    (:object (transferable-text object))))

;;; Return the contents of SELECTION as a string, or NIL if there are none.
(defun clim3:clipboard-text (port &key (selection :clipboard))
  (multiple-value-call #'clim3-ext:text-of-contents
    (clim3:clipboard port :selection selection)))
