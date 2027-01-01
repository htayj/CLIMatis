(in-package #:clim3-text-style)

(defgeneric clim3:family (text-style))
(defgeneric clim3:face (text-style))
(defgeneric clim3:size (text-style))

;;; A component that is NIL is not specified.  There is only one text
;;; style with some given components, so text styles can be compared
;;; using EQ.
(defclass clim3:text-style ()
  ((%family :initarg :family :reader clim3:family)
   (%face :initarg :face :reader clim3:face)
   (%size :initarg :size :reader clim3:size)))

(defmethod print-object ((object clim3:text-style) stream)
  (print-unreadable-object (object stream :type t)
    (format stream "~s ~s ~s"
	    (clim3:family object) (clim3:face object) (clim3:size object))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Components.

(deftype family ()
  '(or null string (member :fixed :sans :serif)))

(defparameter *faces*
  '(:roman :bold :oblique :italic (:bold :oblique) (:bold :italic)))

;;; Return the element of *FACES* that has the same elements as FACE.
(defun canonical-face (face)
  (if (null face)
      nil
      (flet ((elements (face)
	       (if (listp face) face (list face))))
	(or (find-if (lambda (candidate)
		       (null (set-exclusive-or (elements candidate)
					       (elements face))))
		     *faces*)
	    (error "~s is not the face of a text style.  The faces are ~
		    ~{~s~^, ~}."
		   face *faces*)))))

;;; Sizes are rational, so that making a size smaller and then larger
;;; gives the same size again.
(defun canonical-size (size)
  (check-type size (or null (member :smaller :larger) (real (0))))
  (if (realp size) (rationalize size) size))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Function MAKE-TEXT-STYLE.
;;;
;;; FAMILY is a generic family, which is one of :FIXED, :SANS, and
;;; :SERIF, or a string that is the name of a font family.  SIZE is a
;;; number of points, or :SMALLER or :LARGER.  Any component can be
;;; NIL.

(defvar *text-styles* (clim3-runtime:make-shared-table #'equal :weakness :value))

(defun clim3:make-text-style (family face size)
  (check-type family family)
  (let* ((face (canonical-face face))
	 (size (canonical-size size))
	 (key (list family face size)))
    (or (gethash key *text-styles*)
	(clim3-runtime:with-locked-table (*text-styles*)
	  (or (gethash key *text-styles*)
	      (setf (gethash key *text-styles*)
		    (make-instance 'clim3:text-style
				   :family family
				   :face face
				   :size size)))))))

(defun clim3:text-style-equal (style1 style2)
  (and (equal (clim3:family style1) (clim3:family style2))
       (equal (clim3:face style1) (clim3:face style2))
       (equal (clim3:size style1) (clim3:size style2))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Function TEXT-STYLE.
;;;
;;; Make a text style from a foundry and a generic family.  They stand
;;; for the name of a font family.

(defparameter *foundry-families*
  '((:free (:fixed "FreeMono") (:sans "FreeSans") (:serif "FreeSerif"))
    (:ubuntu (:fixed "Ubuntu Mono") (:sans "Ubuntu"))
    (:camfer (:sans "Camfer"))
    (:bitmap (:fixed "CLIM3 Fixed") (:sans "CLIM3 Sans") (:serif "CLIM3 Serif"))))

(defun clim3:text-style (foundry family face size)
  (clim3:make-text-style
   (if (null foundry)
       family
       (or (second (assoc family (rest (assoc foundry *foundry-families*))))
	   (error "The foundry ~s has no family ~s." foundry family)))
   face
   size))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Merging.

(defparameter *minimum-size* 5)

(defparameter *maximum-size* 200)

(defparameter *size-factor* 6/5)

;;; A size that is already outside the limits is not changed.
(defun smaller-size (size)
  (min size (max *minimum-size* (/ size *size-factor*))))

(defun larger-size (size)
  (max size (min *maximum-size* (* size *size-factor*))))

(defun merge-sizes (size default)
  (cond ((null size) default)
	((not (realp default)) size)
	(t (case size
	     (:smaller (smaller-size default))
	     (:larger (larger-size default))
	     (t size)))))

(defvar clim3:*default-text-style* (clim3:make-text-style :sans :roman 12))

;;; Return a text style that has the components of STYLE, and those of
;;; DEFAULT where STYLE has none.  A size of :SMALLER or :LARGER is
;;; relative to the size of DEFAULT.
(defun clim3:merge-text-styles
    (style &optional (default clim3:*default-text-style*))
  (if (and (clim3:family style) (clim3:face style) (realp (clim3:size style)))
      style
      (clim3:make-text-style
       (or (clim3:family style) (clim3:family default))
       (or (clim3:face style) (clim3:face default))
       (merge-sizes (clim3:size style) (clim3:size default)))))
