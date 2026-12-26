(cl:in-package #:clim3-zone)

;;; What the slot %MARKS of a zone contains.
(defconstant +hsprawl-described+ 1)
(defconstant +vsprawl-described+ 2)
;;; The zone has been part of what was given to an update.
(defconstant +visited+ 4)
(defconstant +highlighted+ 8)
;;; There was a warning about the children of the zone.
(defconstant +warned+ 16)
;;; An update has made the zone part of the hierarchy at least once.
(defconstant +known+ 32)
;;; The zone must lay out its children again.
(defconstant +layout-needed+ 64)
;;; The zone itself, its place, or the order or the number of its children
;;; can be different from what is on display.
(defconstant +look-changed+ 128)
;;; The zone is in the list of its parent, because it or some zone below it
;;; has changed.
(defconstant +listed+ 256)
(defconstant +new-zone+ 192)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class UPDATE-MIXIN.
;;;
;;; This class supplies what the function UPDATE has to know about each
;;; zone.  See the directory Update.  It is a superclass of
;;; STANDARD-ZONE.

(defclass clim3-ext:update-mixin ()
  (;; An object that tells this zone from its siblings, or NIL.  Two keys
   ;; are the same if they are EQUAL.
   (%key :initform nil :initarg :key :accessor clim3:key)
   ;; For a new zone, the old zone that takes its place, or NIL.
   (%partner :initform nil :accessor partner)
   ;; The most recent update that gave the zone a place in the new
   ;; hierarchy because of MEMO-ZONE.  It is a list, and only its identity
   ;; matters.
   (%claim :initform nil :accessor claim)
   ;; Bits with the names defined above.
   (%marks :initform +new-zone+ :type fixnum :accessor marks)
   ;; The number of times that the look of the zone was changed by an
   ;; update.
   (%revision :initform 0 :type fixnum :accessor revision)
   ;; The children that are +LISTED+ are linked to each other, in no
   ;; particular order.  See the file marks.lisp.
   (%first-listed :initform nil :accessor first-listed)
   (%next-listed :initform nil :accessor next-listed)
   (%previous-listed :initform nil :accessor previous-listed)
   ;; What the port remembers about the zone while it is visible, or NIL.
   (%node :initform nil :accessor node)))

(declaim (inline marked-p))
(defun marked-p (zone mark)
  (logtest mark (the fixnum (marks zone))))

(defun (setf marked-p) (value zone mark)
  (setf (marks zone)
	(if value
	    (logior (the fixnum (marks zone)) mark)
	    (logandc2 (the fixnum (marks zone)) mark)))
  value)
