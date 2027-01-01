(cl:in-package #:clim3-text)

(defparameter *default-color* (clim3:make-color 0 0 0))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function BASELINE.
;;;
;;; Return the distance from the top of ZONE to its baseline, when
;;; ZONE has its natural size.  A zone that does not contain any text
;;; stands on the baseline.  ZONE must have a client.

(defgeneric clim3-ext:baseline (zone))

(defmethod clim3-ext:baseline ((zone clim3:zone))
  (clim3-ext:ensure-vsprawl-valid zone)
  (clim3-sprawl:size (clim3:vsprawl zone)))

(defmethod clim3-ext:baseline ((zone text))
  (values (run-dimensions (clim3-ext:client zone) (text-value zone))))

(defmethod clim3-ext:baseline ((zone clim3:wrap))
  (if (null (clim3:children zone))
      0
      (clim3-ext:baseline (clim3:children zone))))

(defmethod clim3-ext:baseline ((zone clim3:scaled))
  (let ((child (clim3:child zone)))
    (if (null child)
	0
	(values (ceiling (* (clim3:scale-factor zone)
			    (clim3-ext:with-scale-of (child)
			      (clim3-ext:baseline child))))))))

(defmethod clim3-ext:baseline ((zone clim3:pile))
  (reduce #'max (clim3:children zone)
	  :key #'clim3-ext:baseline :initial-value 0))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class ROW.
;;;
;;; A row is a zone that contains runs of characters, other zones, and tab
;;; stops.  A stop is an integer.  What follows it is at least that many
;;; units to the right of the left margin.  A row can only grow at its end.
;;; The subclasses decide where the contents are.

;;; Characters that have the same text style and the same color.
(defclass run ()
  ((%chars :initarg :chars :initform (make-array 8 :element-type 'character
				   :adjustable t :fill-pointer 0)
	   :reader chars)
   (%layers :initarg :layers :reader layers)
   (%outside :initarg :outside :initform nil :accessor outside)
   (%default-style :initform clim3:*default-text-style* :accessor run-default-style)
   (%environment :initform (clim3::rendition-environment) :accessor environment)
   (%value :initarg :value :accessor run-value)))

(defun update-run (item outside environment)
  (setf (outside item) outside
        (run-default-style item) clim3:*default-text-style*
        (environment item) environment
        (run-value item) (resolve-layers (append outside (layers item)))))

;;; Also used for detached runs and the visual fragments of bidi text.
(defmethod run-value :around ((item run))
  (let ((environment (clim3::rendition-environment)))
    (if (and (eq (run-default-style item) clim3:*default-text-style*)
             (equal environment (environment item)))
        (call-next-method)
        (update-run item (outside item) environment))))

(defmethod style ((run run)) (clim3:rendition-text-style (run-value run)))
(defmethod color ((run run)) (clim3:rendition-foreground-ink (run-value run)))

;;; Preserve the sink protocol (including third-party forwarding sinks).
;;; APPEND-TEXT still receives concrete style and ink. Our sinks also retain
;;; the stream's unresolved layers, bound only during the append operation.
(defvar *writing-layers* :unsupplied)

(defclass row (clim3:standard-zone
	       clim3-ext:compound-mixin
	       clim3-ext:changing-child-hsprawl-changes-hsprawl-mixin
	       clim3-ext:changing-child-vsprawl-changes-vsprawl-mixin
	       clim3-ext:changing-child-position-not-allowed-mixin
	       clim3-ext:child-depth-insignificant-mixin)
  (;; The runs, the zones, and the stops.
   (%items :initform (make-array 1 :adjustable t :fill-pointer 0)
	   :reader items)
   ;; A transcript makes its own rows, but it can also be given a row as a block.
   (%transcript-line-p :initarg :transcript-line-p :initform nil
		       :accessor transcript-line-p)
   ;; The number of characters, where a zone counts as COLUMNS-OF says.
   (%column :initform 0 :accessor column)
   ;; A row that contains nothing is as high as this text style.
   (%style :initarg :style :reader row-style)
   (%layers :initarg :layers :initform :unsupplied :reader layers)
   ;; This does not change once the row contains something.
   (%line-format :initarg :line-format :initform nil :accessor line-format)
   ;; The number of times that the row has been modified.
   (%version :initform 0 :accessor version)
   ;; The text of several runs for keyboard motion, or :MIXED for a
   ;; row with stops or zones.  NIL until needed.
   (%motion-text :initform nil :accessor cached-motion-text)
   ;; What the subclass has found out about the dimensions of the
   ;; contents, or NIL if it is not known.
   (%arrangement :initform nil :accessor cached-arrangement)))

(defun row-value (row)
  (resolve-layers (if (eq (layers row) :unsupplied)
                      (local-layers nil (row-style row) nil)
                      (layers row)) row))

(defmethod style ((row row)) (clim3:rendition-text-style (row-value row)))

;;; Return an object that says where the contents of ROW are.  It is the
;;; same one until some dimension of the contents changes.
(defgeneric arrangement (row))

;;; The text moves when a zone in the row gets another size, also if that
;;; zone is not visible itself.  Without a port, nothing can be measured.
;;; The arrangement is remembered, so it must be the one for the scale of
;;; the row, no matter who asks.
;;; Return what the inks of the runs look like that can look different each
;;; time.
(defun changing-inks (row)
  (loop for item across (items row)
        when (typep item 'run)
          append (loop for ink in (rendition-inks (run-value item))
                       unless (clim3-ext:object-noted-p ink)
                         collect (clim3-color:ink-appearance ink))))

(defmethod clim3-ext:appearance ((zone row))
  (list (version zone) (clim3::rendition-environment)
        (feedback-ink zone) (changing-inks zone)
	(if (null (clim3-ext:client zone))
	    nil
	    (clim3-ext:with-scale-of (zone)
	      (arrangement zone)))))

(defmethod clim3-ext:map-over-children (function (zone row))
  (loop for item across (items zone)
	do (when (clim3:zone-p item)
	     (funcall function item))))

(defmethod clim3:children ((zone row))
  (coerce (remove-if-not #'clim3:zone-p (items zone)) 'list))

(defmethod (setf clim3:hsprawl) :before ((new-sprawl null) (zone row))
  (setf (cached-arrangement zone) nil))

(defmethod (setf clim3:vsprawl) :before ((new-sprawl null) (zone row))
  (setf (cached-arrangement zone) nil))

(defun invalidate-row (row)
  (setf (clim3:hsprawl row) nil)
  (setf (clim3:vsprawl row) nil))

;;; The text of ROW can have other dimensions from now on.  A sprawl that
;;; client code has set stays.
(defun forget-dimensions (row)
  (setf (cached-arrangement row) nil)
  (when (clim3-zone::hsprawl-computed-p row)
    (setf (clim3:hsprawl row) nil))
  (when (clim3-zone::vsprawl-computed-p row)
    (setf (clim3:vsprawl row) nil)))

(defun resolve-runs (row)
  (let ((outside (enclosing-layers row)) (environment (clim3::rendition-environment)))
    (loop for item across (items row) when (typep item 'run)
          do (update-run item outside environment))))

(defmethod clim3-ext:refresh-rendition ((zone row))
  ;; Recolouring uses the lazy value check, also on already broken and
  ;; reordered fragments. Keep line, hit-test and selection caches intact.
  (when clim3::*rendition-metrics-changed-p*
    (resolve-runs zone)
    (forget-dimensions zone)))

(defmethod (setf clim3-ext:client) :after (new-client (zone row))
  (when new-client (resolve-runs zone)))

(defmethod (setf clim3-ext:client) :before (new-client (zone row))
  (unless (eq new-client (clim3-ext:client zone))
    (forget-dimensions zone)))

(defmethod (setf clim3-ext:scale) :before (new-scale (zone row))
  (declare (ignore new-scale))
  (forget-dimensions zone))

(defun note-row-changed (row)
  (setf (cached-motion-text row) nil)
  (incf (version row))
  (invalidate-row row))

;;; Add the characters to the last one of ITEMS if it is a run of the same kind.
(defun add-to-runs (items string start end layers &key source row)
  (when (< start end)
    (let* ((count (length items))
	   (last (if (zerop count) nil (aref items (1- count)))))
      (unless (and (typep last 'run) (equal layers (layers last)))
        (setf last (make-instance 'run :layers layers
                                 :outside (if source (outside source) (enclosing-layers row))
                                 :value (if source (run-value source) (resolve-layers layers row))))
	(vector-push-extend last items))
      (let* ((chars (chars last))
	     (old-length (length chars))
	     (new-length (+ old-length (- end start))))
	(when (> new-length (array-dimension chars 0))
	  (adjust-array chars (max new-length
				   (* 2 (array-dimension chars 0)))))
	(setf (fill-pointer chars) new-length)
	(replace chars string :start1 old-length :start2 start :end2 end)))))

(defun append-chars (row string start end style color &optional (layers *writing-layers*))
  (when (< start end)
    (add-to-runs (items row) string start end
                 (if (eq layers :unsupplied)
                     (extend-layers (unless (eq (layers row) :unsupplied) (layers row))
                                    (local-layers nil style color))
                     layers)
                 :row row)
    (incf (column row) (- end start))
    (note-row-changed row)))

;;; Return the number of characters that ZONE counts as when it is in a row.
(defgeneric columns-of (zone))

(defmethod columns-of (zone)
  (declare (ignore zone))
  1)

(defun append-child (row zone)
  (vector-push-extend zone (items row))
  (setf (clim3-ext:parent zone) row)
  (when (enclosing-layers row) (refresh-enclosed-text zone))
  (incf (column row) (columns-of zone))
  (note-row-changed row))

(defun append-stop (row stop)
  (vector-push-extend stop (items row))
  (note-row-changed row))

;;; Remove the contents of ROW.  The zones can be used again.
(defun clear-row (row)
  (clim3-ext:map-over-children
   (lambda (zone) (setf (clim3-ext:parent zone) nil))
   row)
  (setf (fill-pointer (items row)) 0)
  (setf (column row) 0)
  (note-row-changed row))

;;; Move the contents of the row FROM to the end of the row TO.
(defun move-items (from to)
  (let ((items (copy-seq (items from))))
    (clear-row from)
    (loop for item across items
	  do (etypecase item
	       (run (append-chars to (chars item) 0 (length (chars item))
                                  (style item) (color item) (layers item)))
	       (integer (append-stop to item))
	       (clim3:zone (append-child to item))))))

(defun string-of-runs (items)
  (with-output-to-string (stream)
    (loop for item across items
	  do (when (typep item 'run)
	       (write-string (chars item) stream)))))

;;; Return the characters of ROW.  Zones and stops are left out.
(defun line-string (row)
  (string-of-runs (items row)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class LINE.
;;;
;;; A line is a row that shows its contents from left to right on a
;;; common baseline.

(defclass line (row) ())

(defclass arrangement ()
  (;; The horizontal position of each item.
   (%positions :initarg :positions :reader positions)
   (%width :initarg :width :reader width)
   (%ascent :initarg :ascent :reader ascent)
   ;; The number of pixels from the baseline to the bottom.
   (%depth :initarg :depth :reader depth)))

;;; An item starts where the preceding one ends, and the first one starts
;;; at the left margin.  The line is wide enough for the ink that sticks out
;;; at either end.  In the middle, ink can stick out over the neighboring
;;; items.
(defun compute-arrangement (line)
  (let ((port (clim3-ext:client line))
	(items (items line))
	(positions '())
	(pen 0) (left 0) (right 0) (ascent 0) (depth 0))
    (labels ((note-style (value)
               (multiple-value-bind (above below) (run-dimensions port value)
                 (setf ascent (max ascent above) depth (max depth below))))
	     ;; Move everything to the right so that all ink is in the line.
	     (move-ink-inside ()
	       (unless (zerop left)
		 (setf positions (loop for position in positions
				       collect (- position left)))
		 (decf pen left)
		 (decf right left)
		 (setf left 0)))
	     (add-stop (stop)
	       (move-ink-inside)
	       (setf pen (max pen stop))
	       (push pen positions))
	     (add-zone (zone)
	       (push pen positions)
	       (let ((baseline (clim3-ext:baseline zone)))
		 (clim3-ext:ensure-hsprawl-valid zone)
		 (clim3-ext:ensure-vsprawl-valid zone)
		 (multiple-value-bind (width height) (clim3:natural-size zone)
		   (incf pen width)
		   (setf ascent (max ascent baseline)
			 depth (max depth (- height baseline))))))
             (add-run (style chars value)
	       (push pen positions)
	       (multiple-value-bind (ink-left ink-right)
		   (clim3:text-ink-extents port style chars)
		 (setf left (min left (+ pen ink-left))
		       right (max right (+ pen ink-right))))
	       (incf pen (clim3:text-width port style chars))
               (note-style value)))
      (when (every #'integerp items)
        (note-style (row-value line)))
      (loop for item across items
	    do (etypecase item
                 (run (add-run (style item) (chars item) (run-value item)))
		 (integer (add-stop item))
		 (clim3:zone (add-zone item))))
      (move-ink-inside))
    (let ((format (line-format line)))
      (make-instance 'arrangement
	:positions (loop with left-margin = (left-margin format)
			 for position in (reverse positions)
			 collect (+ left-margin position))
	:width (+ (max pen right) (margins format))
	:ascent ascent
	:depth depth))))

(defmethod arrangement ((line line))
  (or (cached-arrangement line)
      (setf (cached-arrangement line) (compute-arrangement line))))

(defmethod clim3-ext:baseline ((zone line))
  (ascent (arrangement zone)))

(defmethod clim3-ext:compute-hsprawl ((zone line))
  (let ((width (width (arrangement zone))))
    (setf (clim3-ext:hsprawl zone)
	  (clim3-sprawl:sprawl width width nil))))

(defmethod clim3-ext:compute-vsprawl ((zone line))
  (let* ((arrangement (arrangement zone))
	 (height (+ (ascent arrangement) (depth arrangement))))
    (setf (clim3-ext:vsprawl zone)
	  (clim3-sprawl:sprawl height height height))))

(defmethod clim3-ext:compute-height-depends-on-width-p ((zone line))
  nil)

(defmethod clim3-ext:impose-child-layouts ((zone line))
  (let ((arrangement (arrangement zone)))
    (loop for item across (items zone)
	  for position in (positions arrangement)
	  do (when (clim3:zone-p item)
	       (clim3-ext:ensure-hsprawl-valid item)
	       (clim3-ext:ensure-vsprawl-valid item)
	       (setf (clim3-ext:hpos item) position)
	       (setf (clim3-ext:vpos item)
		     (- (ascent arrangement) (clim3-ext:baseline item)))
	       (multiple-value-bind (width height) (clim3:natural-size item)
		 (clim3-ext:impose-size item width height))))))

(defmethod clim3-ext:appearance ((zone line))
  (call-next-method))

;;; Return an area for each word of STRING, which starts at HPOS.
(defun word-areas (port style string hpos vpos height)
  (let ((positions (clim3-fonts:text-positions
		    (clim3-ext:text-style-font port style) string)))
    (flet ((blank-p (char) (member char '(#\Space #\Newline #\Tab)))
	   (place (i) (+ hpos (/ (aref positions i) clim3-ext:*scale*))))
      (loop with count = (length string)
	    for start = (position-if-not #'blank-p string)
	      then (position-if-not #'blank-p string :start end)
	    until (null start)
	    for end = (or (position-if #'blank-p string :start start) count)
	    collect (list (place start) vpos (- (place end) (place start)) height)))))

(defmethod clim3-ext:areas-to-read ((zone line))
  (loop for item across (items zone)
	for position in (positions (arrangement zone))
	when (typep item 'run)
	  append (word-areas (clim3-ext:client zone) (style item) (chars item)
			     position 0 (clim3:height zone))))

(defmethod clim3-ext:looks-the-same-anywhere-p ((zone line))
  :clipped)

(defgeneric paint-feedback (zone))
(defmethod paint-feedback ((zone line)) nil)

(defmethod clim3-ext:paint ((zone line))
  (let ((arrangement (arrangement zone))
        (*feedback-ink* (feedback-ink zone)))
    (dolist (background-pass '(t nil))
      (loop for item across (items zone)
            for position in (positions arrangement)
            for value = (and (typep item 'run) (run-value item))
            when (and value (or (not background-pass) (clim3:rendition-background-ink value)))
              do (clim3:with-position (position 0)
                   (paint-run (chars item) value (ascent arrangement) background-pass)))
      (when background-pass (paint-feedback zone))))
  (call-next-method))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Updating a row.  Its contents are a description, although they are not
;;; given by means of initargs.

(defmethod clim3-ext:slot-roles append ((zone row))
  '((%items :derived) (%line-format :derived)
    (%column :derived) (%version :derived)
    (%motion-text :derived) (%arrangement :derived)))

(defmethod clim3-ext:described-children ((zone row))
  (clim3:children zone))

(defun same-run-p (run1 run2)
  (and (equal (layers run1) (layers run2))
       (string= (chars run1) (chars run2))
       (clim3:text-style-equal (style run1) (style run2))
       (or (eq (color run1) (color run2))
	   (clim3-ext:same-value-p (color run1) (color run2)))))

;;; Any two zones are the same here.
(defun same-item-p (item1 item2)
  (cond ((and (typep item1 'run) (typep item2 'run))
	 (same-run-p item1 item2))
	((and (integerp item1) (integerp item2))
	 (= item1 item2))
	(t
	 (and (clim3:zone-p item1) (clim3:zone-p item2)))))

(defmethod clim3-ext:same-contents-p ((old row) new)
  (and (same-line-format-p (line-format old) (line-format new))
       (= (length (items old)) (length (items new)))
       (every #'same-item-p (items old) (items new))))

(defmethod clim3-ext:visit-children ((old row) new)
  (multiple-value-bind (different-p moved-p) (call-next-method)
    (let ((same-p (clim3-ext:same-contents-p old new)))
      (values (or different-p (not same-p))
	      (or moved-p (not same-p))))))

(defmethod clim3-ext:install-children ((zone row) new)
  (let ((old-zones (clim3:children zone))
	(items (loop for item across (items new)
		     collect (if (clim3:zone-p item)
				 (clim3-ext:successor-for item zone)
				 item))))
    (clim3-zone::release-removed-children zone old-zones items)
    (setf (slot-value zone '%items)
	  (make-array (length items)
		      :adjustable t :fill-pointer t :initial-contents items))
    (loop for item in items
	  do (when (and (clim3:zone-p item)
			(null (clim3-ext:parent item)))
	       (setf (clim3-ext:parent item) zone)))
    (setf (column zone) (column new))
    (setf (line-format zone) (line-format new))
    (resolve-runs zone)
    (note-row-changed zone)))
