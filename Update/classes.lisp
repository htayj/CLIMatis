(cl:in-package #:clim3-update)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function SLOT-ROLES.
;;;
;;; Return a list of elements of the form (NAME ROLE) for the slots of
;;; ZONE that do not have the usual role.  Usually, a slot with an initarg
;;; is a DESCRIPTION: it says what the client wants, and an update takes
;;; its value from the new zone.  Any other slot is STATE: only the zone
;;; knows it, and it survives.  ROLE is one of the following:
;;;
;;;   :DERIVED      The slot is left alone, and it is not a state that
;;;                 belongs to the data.  This is for what the zone can
;;;                 compute again, and for what follows the pointer.
;;;   :INVISIBLE    A description that has no influence on the look, the
;;;                 size, or the children of the zone.
;;;   :OBJECT       A description for which it matters which one of two
;;;                 values that look the same the slot has.
;;;
;;; The answer must be the same for all instances of a class.

(defgeneric clim3-ext:slot-roles (zone)
  (:method-combination append))

(defmethod clim3-ext:slot-roles append (zone)
  (declare (ignore zone))
  '())

;;; The slots of a standard zone.  The position, the depth, the sprawls,
;;; the children, and the key are dealt with separately.
(defmethod clim3-ext:slot-roles append ((zone clim3-ext:update-mixin))
  '((clim3-zone::%key :derived) (clim3-zone::%partner :derived)
    (clim3-zone::%claim :derived) (clim3-zone::%marks :derived)
    (clim3-zone::%revision :derived)
    (clim3-zone::%first-listed :derived)
    (clim3-zone::%next-listed :derived)
    (clim3-zone::%previous-listed :derived)
    (clim3-zone::%parent :derived) (clim3-zone::%client :derived)
    (clim3-zone::%scale :derived) (clim3-zone::%measured-with :derived)
    (clim3-zone::%tell-again-p :derived)
    (clim3-zone::%hpos :derived) (clim3-zone::%vpos :derived)
    (clim3-zone::%width :derived) (clim3-zone::%height :derived)
    (clim3-zone::%depth :derived)
    (clim3-zone::%hsprawl :derived) (clim3-zone::%vsprawl :derived)
    (clim3-zone::%hsprawl-computed-p :derived)
    (clim3-zone::%vsprawl-computed-p :derived)
    (clim3-zone::%height-dependence :derived)
    (clim3-zone::%answered-width :derived) (clim3-zone::%answer :derived)
    (clim3-zone::%children :derived) (clim3-zone::%memo :derived)
    (clim3-zone::%depth-ordered-children :derived)))

(defmethod clim3-ext:slot-roles append ((zone clim3:visit))
  '((clim3-input::%inside-p :invisible)))

(defmethod clim3-ext:slot-roles append ((zone clim3:motion))
  '((clim3-input::%handler :invisible) (clim3-input::%listing :derived)))

(defmethod clim3-ext:slot-roles append ((zone clim3:clickable))
  '((clim3-input::%attentive-p :derived)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; What the class of a zone means for an update.  An answer is the same
;;; for all instances of a class.

;;; Return true if ZONE makes its children itself, from its own state.  An
;;; update then leaves them alone.
(defgeneric clim3-ext:own-children-p (zone))

(defmethod clim3-ext:own-children-p (zone)
  (declare (ignore zone))
  nil)

;;; Return true if the client, and neither the layout nor the user,
;;; determines the positions of the children of ZONE.
(defgeneric clim3-ext:positions-described-p (zone))

(defmethod clim3-ext:positions-described-p (zone)
  (not (typep zone 'clim3-ext:changing-child-position-not-allowed-mixin)))

;;; Return true if ZONE determines its own position.
(defgeneric clim3-ext:places-itself-p (zone))

(defmethod clim3-ext:places-itself-p (zone)
  (declare (ignore zone))
  nil)

;;; Return a list of the children that the client has given to ZONE.
(defgeneric clim3-ext:described-children (zone))

(defmethod clim3-ext:described-children (zone)
  (let ((children '()))
    (clim3-ext:map-over-children (lambda (child) (push child children)) zone)
    (nreverse children)))

(defmethod clim3-ext:described-children
    ((zone clim3-ext:at-most-one-child-mixin))
  (let ((child (clim3:children zone)))
    (if (null child) '() (list child))))

(defmethod clim3-ext:described-children ((zone clim3-ext:list-children-mixin))
  (clim3:children zone))

;;; Return a list of lists of the children of ZONE.  A key tells a child
;;; from the others in the same list.
(defgeneric clim3-ext:sibling-groups (zone))

(defmethod clim3-ext:sibling-groups (zone)
  (list (clim3-ext:described-children zone)))

;;; Make the SUCCESSOR of each child of NEW a child of ZONE, in the same
;;; places.  ZONE is NEW, or an old zone of the same class.  A class of
;;; compound zones without a method on this function is never kept by an
;;; update, but replaced.
(defgeneric clim3-ext:install-children (zone new))

;;; OLD has just become what NEW was.  A class for which that takes more
;;; than what the function UPDATE does by itself has a method.  For such a
;;; class, this function is called by every update.
(defgeneric clim3-ext:take-over (old new))

(defmethod clim3-ext:take-over (old new)
  (declare (ignore old new))
  nil)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The answers of the functions above are remembered for each class, until
;;; one of the functions gets another method.

(defstruct (info (:copier nil))
  ;; What CLASS-SLOTS returned.
  (class-slots '() :type list)
  ;; The locations and the roles of the slots that are descriptions.
  (locations #() :type simple-vector)
  (roles #() :type simple-vector)
  ;; The locations of the slots that are state.
  (state #() :type simple-vector)
  ;; The locations of the slots that can refer to other zones.
  (references #() :type simple-vector)
  atomic-p
  updatable-p
  own-children-p
  positions-described-p
  places-itself-p
  special-p)

(defun make-class-info (zone)
  (let ((roles (clim3-ext:slot-roles zone))
	(slots (closer-mop:class-slots (class-of zone)))
	(described '()) (state '()) (references '())
	(atomic-p (not (typep zone 'clim3-ext:compound-mixin))))
    (loop for slot in slots
	  for name = (closer-mop:slot-definition-name slot)
	  for location = (closer-mop:slot-definition-location slot)
	  for role = (or (second (assoc name roles))
			 (if (null (closer-mop:slot-definition-initargs slot))
			     :state
			     :description))
	  ;; The location of a slot that the class has is a CONS.
	  do (when (integerp location)
	       (unless (eq (symbol-package name)
			   (load-time-value (find-package '#:clim3-zone)))
		 (push location references))
	       (ecase role
		 (:derived nil)
		 (:state (push location state))
		 ((:description :invisible :object)
		  (push (cons location role) described)))))
    (make-info
     :class-slots slots
     :locations (map 'simple-vector #'car described)
     :roles (map 'simple-vector #'cdr described)
     :state (coerce state 'simple-vector)
     :references (coerce references 'simple-vector)
     :atomic-p atomic-p
     :updatable-p (or atomic-p
		      (not (null (compute-applicable-methods
				  #'clim3-ext:install-children
				  (list zone zone)))))
     :own-children-p (clim3-ext:own-children-p zone)
     :positions-described-p (and (not atomic-p)
				 (clim3-ext:positions-described-p zone))
     :places-itself-p (clim3-ext:places-itself-p zone)
     :special-p (not (null (rest (compute-applicable-methods
				  #'clim3-ext:take-over (list zone zone))))))))

(defvar *infos* (make-hash-table :test #'eq :synchronized t))

(defvar *known-methods* '())

(defun forget-old-infos ()
  (let ((methods (loop for function in (load-time-value
					(list #'clim3-ext:slot-roles
					      #'clim3-ext:install-children
					      #'clim3-ext:take-over
					      #'clim3-ext:own-children-p
					      #'clim3-ext:positions-described-p
					      #'clim3-ext:places-itself-p))
		       collect (closer-mop:generic-function-methods function))))
    (unless (and (= (length methods) (length *known-methods*))
		 (every #'eq methods *known-methods*))
      (forget-infos)
      (setf *known-methods* methods))))

(defun forget-infos ()
  (clrhash *infos*))

(pushnew 'forget-infos clim3-zone::*forgetting-functions*)

(defun find-info (class zone)
  (let ((info (gethash class *infos*)))
    (if (and (not (null info))
	     (eq (info-class-slots info) (closer-mop:class-slots class)))
	info
	(setf (gethash class *infos*) (make-class-info zone)))))

;;; The answers for the classes that the update in progress has met so far.
(defvar *current-infos*)

(defun zone-info (zone)
  (let ((class (class-of zone))
	(infos *current-infos*))
    (or (gethash class infos)
	(setf (gethash class infos) (find-info class zone)))))
