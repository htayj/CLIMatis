(cl:in-package #:clim3-update)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Keys.

;;; The key of a zone that comes from MEMO-ZONE is a list of this symbol,
;;; the key of the MEMO-ZONE form, and the key that KEYED has given to the
;;; zone.  So such a zone is never mistaken for another one.
(defconstant +memo+ '+memo+)

(defun memo-key-p (key)
  (and (consp key) (eq (first key) +memo+)))

;;; Give ZONE the key KEY, which tells it from its siblings, and return
;;; ZONE.  Keys are compared using EQUAL.
(defun clim3:keyed (key zone)
  (let ((old-key (clim3:key zone)))
    (setf (clim3:key zone)
	  (if (memo-key-p old-key)
	      (list +memo+ (second old-key) key)
	      key)))
  zone)

;;; Return the key for a zone that has the key OLD-KEY and that comes from
;;; a MEMO-ZONE form with the key KEY.
(defun make-memo-key (key old-key)
  (cond ((and (memo-key-p old-key) (equal (second old-key) key))
	 old-key)
	(t
	 (list +memo+ key old-key))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Macro MEMO-ZONE.

(defstruct (entry (:copier nil))
  value
  ;; The zone, and what the client wants it to have as a child.
  zone key
  (hpos 0) (vpos 0) (depth 0)
  ;; The scope of the MEMO-ZONE forms inside the body.
  (scope nil)
  ;; The new zone that was returned, during an update.
  (new nil))

;;; OLD and NEW are the tables of the previous update and of this one, or
;;; NIL.  They map a key to an ENTRY.
(defstruct (scope (:copier nil) (:constructor make-scope (holder old)))
  holder (old nil :type (or null hash-table)) (new nil))

(defvar *scope* nil)

;;; The entries that this update uses.
(defvar *entries*)

(defun scope-table (scope)
  (or (scope-new scope)
      (setf (scope-new scope)
	    (make-hash-table :test #'equal
			     :size (if (null (scope-old scope))
				       7
				       (max 7 (hash-table-count
					       (scope-old scope))))))))

(defun find-entry (scope key)
  (if (null (scope-old scope))
      nil
      (values (gethash key (scope-old scope)))))

(defun add-entry (scope key entry)
  (push entry *entries*)
  (setf (gethash key (scope-table scope)) entry))

(defun make-stand-in (zone &key key hpos vpos depth)
  (let ((new (make-instance 'stand-in
	       :key key :hpos hpos :vpos vpos :depth depth)))
    (setf (partner new) zone)
    (setf (claim zone) *claim*)
    (setf (claim new) *claim*)
    new))

(defun reuse-entry (entry)
  (setf (entry-new entry)
	(make-stand-in (entry-zone entry)
		       :key (entry-key entry) :depth (entry-depth entry)
		       :hpos (entry-hpos entry) :vpos (entry-vpos entry))))

;;; The body can return a zone that the client keeps, and that has been on
;;; display before.  If it still is, then it stays, and otherwise it leaves
;;; the hierarchy that it was in.
(defun admit-zone (zone scope)
  (cond ((null (clim3-ext:parent zone))
	 (setf (marked-p zone +visited+) nil)
	 zone)
	((stand-in-p zone)
	 (error "The zone ~s already has a parent." (partner zone)))
	((claimed-p zone)
	 (error "The zone ~s has been returned twice." zone))
	((eq (clim3-ext:root-zone zone)
	     (clim3-ext:root-zone (scope-holder scope)))
	 (make-stand-in zone
			:key (clim3:key zone) :depth (clim3:depth zone)
			:hpos (clim3:hpos zone) :vpos (clim3:vpos zone)))
	((null (clim3-ext:parent (clim3-ext:root-zone zone)))
	 (setf (clim3-ext:parent zone) nil)
	 (setf (marked-p zone +visited+) nil)
	 zone)
	(t
	 (error "The zone ~s is in another window." zone))))

(defun call-memo-zone (key value function)
  (if (null *scope*)
      (funcall function)
      (let* ((scope *scope*)
	     (old (find-entry scope key)))
	(unless (null (gethash key (scope-table scope)))
	  (error "The key ~s of a MEMO-ZONE form is used twice." key))
	(cond ((and (not (null old))
		    (equal value (entry-value old))
		    (not (claimed-p (entry-zone old))))
	       (add-entry scope key old)
	       (reuse-entry old))
	      (t
	       (let* ((inner (make-scope (scope-holder scope)
					 (if (null old)
					     nil
					     (scope-new (entry-scope old)))))
		      (zone (let ((*scope* inner)) (funcall function))))
		 (check-type zone clim3:standard-zone)
		 (let ((new (admit-zone zone scope)))
		   (setf (clim3:key new) (make-memo-key key (clim3:key new)))
		   (add-entry scope key
			      (make-entry :value value :scope inner :new new))
		   new)))))))

;;; Return the zone that BODY returned the last time that this form was
;;; evaluated with the same key, if VALUE is what it was then, and evaluate
;;; BODY otherwise.  Values are compared using EQUAL.  This macro is for the
;;; zones that are generated for an UPDATE, and it saves the time to do that
;;; again.  Elsewhere, it just evaluates BODY.
(defmacro clim3:memo-zone ((key &optional value) &body body)
  `(call-memo-zone ,key ,value (lambda () ,@body)))

;;; The update is done.  Remember the zones that are on display.  Return
;;; true if the zone of some entry is not.
(defun finish-entries (entries)
  (loop with lost-p = nil
	for entry in entries
	for new = (entry-new entry)
	do (cond ((marked-p new +visited+)
		  (setf (entry-zone entry) (zone-successor new)
			(entry-key entry) (clim3:key new)
			(entry-hpos entry) (clim3:hpos new)
			(entry-vpos entry) (clim3:vpos new)
			(entry-depth entry) (clim3:depth new)))
		 (t
		  (setf lost-p t)
		  (setf (entry-zone entry) nil)))
	   (setf (entry-new entry) nil)
	finally (return lost-p)))

(defun forget-lost-entries (table)
  (unless (null table)
    (loop for key being the hash-keys of table using (hash-value entry)
	  do (if (null (entry-zone entry))
		 (remhash key table)
		 (forget-lost-entries (scope-new (entry-scope entry)))))))
