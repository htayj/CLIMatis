(cl:in-package #:clim3-gadgets)

;;; A pointer mark need not have the keyboard focus.  Remember its
;;; document, not a string or a path into the document.  Neither a
;;; detached document nor a closed window is kept alive by this index.
(defvar *marked-output* (make-hash-table :test #'eq :weakness :key-and-value :synchronized t))

(defun remember-output (surface)
  (setf (gethash (clim3-ext:root-zone surface) *marked-output*) surface))

(defun in-scope-p (surface scope)
  (loop for zone = surface then (clim3-ext:parent zone)
	while (clim3:zone-p zone) thereis (eq zone scope)))

(defun output-in-scope (root scope)
  (let ((surface (gethash root *marked-output*)))
    (when (and surface (eq root (clim3-ext:root-zone surface))
	       (in-scope-p surface scope))
      surface)))

(defun initial-output-point (surface)
  (let ((output (document-of surface)))
    (clim3-ext:ensure-layout-valid output)
    (multiple-value-bind (left top) (output-view surface)
      (clim3-text::output-hit output left top))))

(defun reveal-output-point (surface)
  (let ((point (output-point surface)))
    (when point
      (multiple-value-bind (x y height)
	  (clim3-text::output-place-position (document-of surface) point)
	(clim3-ext:scroll-area-into-view surface (floor x) y 1 height)))))

(defmethod clim3:focus-gained progn ((surface output-surface))
  (remember-output surface)
  (setf (focused-p surface) t)
  (unless (output-tracking surface)
    (unless (output-point surface)
      (setf (output-point surface) (initial-output-point surface)))
    (reveal-output-point surface))
  (output-changed surface))

(defmethod clim3:focus-lost progn ((surface output-surface))
  (setf (focused-p surface) nil (select-next-p surface) nil)
  (output-changed surface))

(defun output-vertical-target (surface key point)
  (let ((output (document-of surface)))
    (multiple-value-bind (x y height) (clim3-text::output-place-position output point)
      (unless (output-goal-x surface) (setf (output-goal-x surface) x))
      (multiple-value-bind (left top right bottom) (output-view surface)
	(declare (ignore left right))
	(let ((page (max height (- bottom top height))))
	  (clim3-text::output-hit output (output-goal-x surface)
				  (ecase key
				    (:up (1- y)) (:down (+ y height))
				    (:page-up (- y page)) (:page-down (+ y page)))))))))

(defun output-target (surface key control-p extend-p point)
  (let ((output (document-of surface)) (anchor (output-anchor surface)))
    (unless (member key '(:up :down :page-up :page-down))
      (setf (output-goal-x surface) nil))
    (ecase key
      ((:left :right)
       (if (and anchor (not extend-p) (not control-p))
	   (if (eq (eq key :left) (clim3-text::output-place< anchor point)) anchor point)
	   (clim3-text::move-output-place output point (if (eq key :left) -1 1) control-p)))
      ((:home :end)
       (if control-p
	   (if (eq key :home) (clim3-text::output-start output) (clim3-text::output-end output))
	   (clim3-text::output-hit
	    output (if (eq key :home) -1 (clim3:width output))
	    (nth-value 1 (clim3-text::output-place-position output point)))))
      ((:up :down :page-up :page-down) (output-vertical-target surface key point)))))

(defun move-output-point (surface key control-p extend-p)
  (let ((point (or (output-point surface) (initial-output-point surface)))
	(extend-p (or extend-p (output-marking-p surface))))
    (when point
      (let ((target (output-target surface key control-p extend-p point)))
	(setf (output-anchor surface) (and extend-p (or (output-anchor surface) point))
	      (output-point surface) target)
	(reveal-output-point surface)
	(output-changed surface)))
    t))

(defun handle-output-key (surface event)
  (let* ((key (remove :lock (clim3:event-keystroke event)))
	 (code (first key)) (shift (member :shift key))
	 (modifiers (remove :shift (rest key)))
	 (control (equal modifiers '(:control)))
	 (output (document-of surface)))
    (cond ((equal key '(:f7))
	   (setf (select-next-p surface) t)
	   (output-changed surface) t)
	  ((and (select-next-p surface) (clim3:event-matches-p event :abort))
	   (setf (select-next-p surface) nil)
	   (output-changed surface) t)
	  ((clim3:event-matches-p event :copy) (copy-marked-output surface))
	  ((and (clim3:event-matches-p event :abort) (output-anchor surface))
	   (setf (output-anchor surface) nil (output-marking-p surface) nil)
	   (output-changed surface) t)
	  ((equal key '(#\w :meta))
	   (let ((text (output-selection-string surface)))
	     (when text (clim3-edit::add-kill text)))
	   t)
	  ((equal key '(#\a :meta))
	   (setf (output-anchor surface) (clim3-text::output-start output)
		 (output-point surface) (clim3-text::output-end output)
		 (output-goal-x surface) nil (output-marking-p surface) nil)
	   (output-changed surface) t)
	  ((equal key '(#\Space :control))
	   (setf (output-anchor surface) (output-point surface)
		 (output-marking-p surface) t)
	   (output-changed surface) t)
	  ((and control (member code '(#\a #\e)))
	   (move-output-point surface (if (char= code #\a) :home :end) nil shift))
	  ((or (and (null modifiers) (member code '(:up :down :page-up :page-down)))
	       (and (or (null modifiers) control) (member code '(:home :end :left :right))))
	   (move-output-point surface code control shift)))))

(defmethod clim3:handle-event ((surface output-surface) (event clim3:key-press-event))
  (or (and (focused-p surface) (handle-output-key surface event)) (call-next-method)))

;;; Return true if the key for Copy takes what is marked in SURFACE.  This says
;;; what HANDLE-EVENT and OFFER-UNCLAIMED-KEY do, as far as the library knows
;;; what has the focus.
(defun copy-takes-output-p (surface)
  (let* ((root (clim3-ext:root-zone surface))
	 (focused (clim3:focused-zone root))
	 (scope (or (first (clim3-ext:layers (clim3-ext:client surface))) root)))
    (if (eq surface focused)
	(in-scope-p surface scope)
	(and (eq surface (output-in-scope root scope))
	     (not (typecase focused
		    (text-control (selection focused))
		    (output-surface (output-marked-p focused))))))))

;;; Only after the field and other clients on the focus path have declined.
;;; A modal layer restricts both the remembered mark and the search for F7.
(defmethod clim3-ext:offer-unclaimed-key ((scope clim3:zone) (event clim3:key-press-event))
  (let ((root (clim3:event-window event)))
    (cond ((clim3:event-matches-p event :copy)
	   (let ((surface (output-in-scope root scope)))
	     (and surface (not (eq surface (clim3:focused-zone root)))
		  (copy-marked-output surface))))
	  ((equal (clim3:event-keystroke event) '(:f7))
	   (let ((surface (find-if (lambda (zone)
				     (and (typep zone 'output-surface)
					  (clim3:accepts-focus-p zone)))
				   (cons (output-in-scope root scope)
					 (clim3-input::focusable-zones scope)))))
	     (and surface (clim3:focus surface) (handle-output-key surface event))))
	  (t (call-next-method)))))
