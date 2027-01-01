(cl:in-package #:clim3-gadgets)

(defstruct output-drag
  button unit start end previous-anchor previous-point event timer tag last-tick
  (horizontal-remainder 0) (vertical-remainder 0))

(defun stop-output-timer (drag)
  (let ((timer (shiftf (output-drag-timer drag) nil)))
    (setf (output-drag-tag drag) nil (output-drag-last-tick drag) nil
	  (output-drag-horizontal-remainder drag) 0 (output-drag-vertical-remainder drag) 0)
    (when timer (clim3:cancel timer))))

(defun map-drag-places (function surface)
  (let ((drag (output-tracking surface)))
    (when (output-drag-p drag)
      (setf (output-drag-start drag) (funcall function (output-drag-start drag))
	    (output-drag-end drag) (funcall function (output-drag-end drag))
	    (output-drag-previous-anchor drag) (funcall function (output-drag-previous-anchor drag))
	    (output-drag-previous-point drag) (funcall function (output-drag-previous-point drag))))))

;;; One focus stop for a whole document.  The second child does not take
;;; space and does not participate in pointer dispatch.
(defclass output-surface (clim3:pile clim3:focusable)
  ((%point :initform nil :accessor output-point)
   (%anchor :initform nil :accessor output-anchor)
   (%marking-p :initform nil :accessor output-marking-p)
   (%select-next-p :initform nil :accessor select-next-p)
   (%tracking :initform nil :accessor output-tracking)
   (%notice :initform nil :accessor output-notice)
   (%focused-p :initform nil :accessor focused-p)
   (%goal-x :initform nil :accessor output-goal-x)
   (%edges :initform (make-hash-table :test #'eq) :reader output-edge-cache)))

(defmethod (setf output-tracking) :before (new (surface output-surface))
  (let ((old (output-tracking surface)))
    (when (and (output-drag-p old) (not (eq old new)))
      (stop-output-timer old))))

(defclass output-wash
    (clim3:standard-zone clim3-ext:list-children-mixin
     clim3-ext:changing-child-hsprawl-changes-nothing-mixin
     clim3-ext:changing-child-vsprawl-changes-nothing-mixin
     clim3-ext:changing-children-changes-nothing-mixin
     clim3-ext:changing-child-position-changes-nothing-mixin
     clim3-ext:child-depth-insignificant-mixin)
  ()
  (:default-initargs :depth -10 :hsprawl (clim3-sprawl:sprawl 0 0 nil)
		     :vsprawl (clim3-sprawl:sprawl 0 0 nil)))

(defclass output-strip (part)
  ((%opacity :initarg :opacity :reader strip-opacity)))

(defmethod clim3-ext:slot-roles append ((zone output-surface))
  '((%point :derived) (%anchor :derived) (%marking-p :derived)
    (%focused-p :derived) (%goal-x :derived) (%edges :derived)
    (%select-next-p :derived) (%tracking :derived) (%notice :derived)))

(defmethod clim3-ext:slot-roles append ((zone output-strip))
  '((%opacity :derived)))

(defun make-output-surface (output class)
  (make-instance class :children (list output (make-instance 'output-wash))))

(defun selectable-output (output)
  (check-type output (or clim3:transcript clim3-text::row))
  (make-output-surface output 'output-surface))

(defun document-of (surface)
  (first (clim3:children surface)))

;;; What stays at the top of a view is never in the wash.
(defmethod clim3-layout::part-at ((surface output-surface) vpos)
  (declare (ignore vpos))
  (document-of surface))

(defmethod clim3-ext:baseline ((surface output-surface))
  (clim3-ext:baseline (document-of surface)))

(defmethod clim3-ext:press-gives-focus-p ((surface output-surface) event)
  (declare (ignore event))
  nil)

(defun output-marked-p (surface)
  (let ((anchor (output-anchor surface)) (point (output-point surface)))
    (and anchor point
	 (or (clim3-text::output-place< anchor point)
	     (clim3-text::output-place< point anchor)))))

(defun output-changed (surface)
  (let ((wash (second (clim3:children surface))))
    (when wash (clim3-zone::mark-changed wash))))

(defmethod clim3-ext:refresh-rendition ((surface output-surface))
  (clrhash (output-edge-cache surface))
  (setf (output-goal-x surface) nil)
  (output-changed surface))

(defmethod (setf output-anchor) :before (new (surface output-surface))
  (declare (ignore new))
  (setf (output-notice surface) nil))

(defun clear-output-selection (surface)
  (let ((port (clim3-ext:client surface)))
    (when (and (shiftf (output-tracking surface) nil) port
	       (eq surface (clim3:captured-zone port)))
      (clim3:release-capture port)))
  (setf (select-next-p surface) nil)
  (clrhash (output-edge-cache surface))
  (setf (output-point surface) nil (output-anchor surface) nil
	(output-marking-p surface) nil (output-goal-x surface) nil)
  (output-changed surface))

;;; On a transcript with one presentation per 100 characters, 25 pairs
;;; of extraction and image-local handoff took 3.96 ms median, 4.19 ms
;;; at p90 for 100000 characters.  One GC took the pair to 14.83 ms.
;;; At 174200 p90 was 8.06 ms.  This is a work limit, not a deadline.
(defparameter clim3:*output-primary-limit* 100000)

(defun output-snapshot (surface limit)
  (let ((a (output-anchor surface)) (b (output-point surface)))
    (when (and a b)
      (multiple-value-bind (string reason)
	  (clim3-text::output-string (document-of surface) a b limit)
	(values (when (plusp (length string)) string) reason)))))

(defun output-selection-string (surface)
  (values (output-snapshot surface nil)))

(defun output-message (surface message)
  (setf (output-notice surface)
	(when message
	  (let* ((base (themed-background))
                 (label (metric-border :choice-padding (coerce-to-label message)))
		 (notice (clim3:pile* label base)))
	    (setf (clim3:depth base) 100 (clim3:depth notice) -1)
	    notice)))
  (output-changed surface)
  nil)

;;; The second value says whether Copy had a range to act on.  A refused
;;; write is still a handled key and must not also invoke a command.
(defun transfer-output (surface selection limit)
  (multiple-value-bind (text reason) (output-snapshot surface limit)
    (cond ((eq reason :too-large) (output-message surface "Too large for middle-click; Copy takes all"))
	  (text
	   (handler-case
	       (setf (clim3:clipboard (clim3-ext:client surface) :selection selection) text)
	     (clim3:clipboard-refused ()
	       (when (eq selection :clipboard)
		 (output-message surface "Copy failed: try again"))
	       (return-from transfer-output (values nil t))))
	   (when (output-notice surface) (output-message surface nil))
	   (values t t)))))

(defun copy-output-selection (surface)
  (values (transfer-output surface :clipboard nil)))

(defun copy-marked-output (surface)
  (nth-value 1 (transfer-output surface :clipboard nil)))

(defun publish-output-selection (surface)
  (transfer-output surface :primary clim3:*output-primary-limit*))

;;; The edges of the visible rectangle in units of the surface.
(defun output-view (surface)
  (let ((left 0) (top 0) (right (clim3:width surface)) (bottom (clim3:height surface))
	(x 0) (y 0) (scale 1))
    (loop for child = surface then parent for parent = (clim3-ext:parent child)
	  while (clim3:zone-p parent)
	  do (decf x (* scale (clim3:hpos child)))
	     (decf y (* scale (clim3:vpos child)))
	     (setf scale (/ scale (clim3-ext:child-scale parent))
		   left (max left x) top (max top y)
		   right (min right (+ x (* scale (clim3:width parent))))
		   bottom (min bottom (+ y (* scale (clim3:height parent))))))
    (values left top right bottom)))

(defmethod clim3-ext:appearance ((strip output-strip))
  (list (strip-opacity strip) (treatment :feedback)
        (clim3-color:ink-appearance (selection-ink))))

(defmethod clim3-ext:looks-the-same-anywhere-p ((strip output-strip)) :clipped)

(defmethod clim3-ext:paint ((strip output-strip))
  (let ((ink (selection-ink)) (opacity (strip-opacity strip)))
    (cond ((= opacity 1) (clim3:paint-opaque ink))
          ((eq (treatment :feedback) :outline)
           ;; A wash is in front of the output. Never obliterate its
           ;; letters with an opaque black rectangle on a one-bit port.
           (paint-band 1 (if (= opacity (metric :idle-mark-opacity)) (stipple ink) ink)
                       (clim3:width strip) (clim3:height strip)))
          (t (clim3:paint-rectangle (faded-ink ink opacity))))))

(defun place-output-strip (strip x y width height)
  (setf (clim3-ext:hpos strip) x (clim3-ext:vpos strip) y)
  (clim3-ext:impose-size strip width height))

;;; The text of a mark is pale while the key for Copy does not take it.
(define-symbol-macro *mark-opacity* (metric :mark-opacity))
(define-symbol-macro *idle-mark-opacity* (metric :idle-mark-opacity))

(defun map-surface-bands (function surface)
  (multiple-value-bind (left top right bottom) (output-view surface)
    (let ((output (document-of surface)) (anchor (output-anchor surface))
	  (point (output-point surface)) (focused (focused-p surface))
	  (mark-opacity (if (copy-takes-output-p surface)
			    *mark-opacity*
			    *idle-mark-opacity*)))
      (when (and (< left right) (< top bottom))
	(flet ((add (x y width height opacity)
		 (let ((l (floor (max x left))) (u (floor (max y top)))
		       (r (ceiling (min right (+ x width))))
		       (b (ceiling (min bottom (+ y height)))))
		   (when (and (< l r) (< u b))
		     (funcall function l u (- r l) (- b u) opacity)))))
	  (when (and anchor point)
	    (clim3-text::map-output-bands
	     (lambda (x y w h) (add x y w h mark-opacity))
	     output anchor point top bottom (output-edge-cache surface)))
	  (when focused
	    (when point
	      (multiple-value-bind (x y height)
		  (clim3-text::output-place-position output point (output-edge-cache surface))
                (let ((width (metric :output-caret-width)))
                  (add (min x (- (clim3:width output) width)) y width height 1))))
	    (when (select-next-p surface) (add left top (- right left) 4 1))
	    (add left top (- right left) 1 1)
	    (add left (1- bottom) (- right left) 1 1)
	    (add left top 1 (- bottom top) 1)
	    (add (1- right) top 1 (- bottom top) 1)))))))

;;; While active this layout depends on the clip of the ancestors.  Reuse
;;; strip zones; unchanged strips need no damage or new parents.  A strip
;;; keeps its opacity, so that the layout never has to mark one.
(defmethod clim3-ext:impose-child-layouts ((wash output-wash))
  (let* ((surface (clim3-ext:parent wash)) (remaining (clim3:children wash))
	 (used '()) (notice (and (typep surface 'output-surface) (output-notice surface))))
    (when (and remaining (not (typep (first remaining) 'output-strip))) (pop remaining))
    (when (and (typep surface 'output-surface)
	       (or (output-anchor surface) (focused-p surface)))
      (map-surface-bands
       (lambda (x y width height opacity)
	 (let ((strip (pop remaining)))
	   (when (or (null strip) (/= opacity (strip-opacity strip)))
	     (setf strip (make-instance 'output-strip :opacity opacity)))
	   (place-output-strip strip x y width height)
	   (push strip used)))
       surface))
    (setf used (nreverse used))
    (when notice (push notice used))
    (unless (equal used (clim3:children wash))
      (setf (clim3:children wash) used))
    (when notice
      (multiple-value-bind (left top right bottom) (output-view surface)
	(declare (ignore bottom))
	(clim3-ext:ensure-hsprawl-valid notice)
	(clim3-ext:ensure-vsprawl-valid notice)
	(setf (clim3-ext:hpos notice) (ceiling left) (clim3-ext:vpos notice) (ceiling top))
	(clim3-ext:impose-size notice
			       (max 0 (min (floor (- right left)) (clim3-sprawl:size (clim3:hsprawl notice))))
			       (clim3-sprawl:size (clim3:vsprawl notice)))))))

(defmethod clim3-ext:changes-noted-p ((wash output-wash))
  (let ((surface (clim3-ext:parent wash)))
    (and (call-next-method)
	 (or (not (typep surface 'output-surface))
	     (not (or (output-anchor surface) (focused-p surface)))))))

(defmethod clim3-ext:changes-noted-p ((strip output-strip))
  (and (call-next-method) (clim3-ext:object-noted-p (selection-ink))))
