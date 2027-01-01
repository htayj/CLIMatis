(cl:in-package #:clim3-gadgets)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Outline.
;;;
;;; An outline is an atomic zone that paints a band along its edges, and
;;; nothing inside the band.  A thickness or a color that is not given
;;; is the one of the theme at the time the zone is painted.

(defclass outline (clim3:standard-zone
		   clim3-ext:atomic-mixin)
  ((%thickness :initform nil :initarg :thickness)
   (%color :initform nil :initarg :color))
  (:default-initargs :hsprawl (clim3-sprawl:sprawl 0 0 nil)
		     :vsprawl (clim3-sprawl:sprawl 0 0 nil)))

(defun current-thickness (outline)
  (inset (or (slot-value outline '%thickness) :outline)))

(defun current-color (outline)
  (or (slot-value outline '%color) (outline-color *theme*)))

(defmethod clim3-ext:appearance ((zone outline))
  (list (current-thickness zone) (current-color zone)))

(defmethod clim3-ext:looks-the-same-anywhere-p ((zone outline))
  (if (thin-band-p (current-thickness zone)) t :clipped))

(defmethod clim3-paint:even-part ((zone outline))
  (part-inside-band (current-thickness zone) (current-color zone) zone))

(defmethod clim3-ext:paint ((zone outline))
  (paint-band (current-thickness zone) (current-color zone)
	      (clim3:width zone) (clim3:height zone)))

(defun outline (&key thickness color)
  (check-type thickness (or null (integer 0)))
  (make-instance 'outline :thickness thickness :color color))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class DECORATED.
;;;
;;; A decorated zone has one child, the CONTENT, that determines its
;;; sprawls together with the space around the content.  BEFORE is the
;;; size of the space to the left of the content and above it, and AFTER
;;; is the size of the space to the right of it and below it.  The other
;;; children are decorations, and they fill the entire zone.

(defclass decorated (clim3:pile)
  ((%content :initarg :content :accessor content)
   (%before :initform 0 :initarg :before :reader before)
   (%after :initform 0 :initarg :after :reader after)))

;;; Numeric insets belong to the caller. A metric key (optionally with
;;; extra padding) is looked up afresh for measurement and placement.
(defun inset (value)
  (etypecase value
    (number value)
    (symbol (metric value))
    (cons (+ (metric (car value)) (cdr value)))))

(defmethod before :around ((zone decorated)) (inset (call-next-method)))
(defmethod after :around ((zone decorated)) (inset (call-next-method)))

(defmethod clim3-ext:refresh-rendition :after ((zone decorated))
  (when (clim3-zone::hsprawl-computed-p zone) (setf (clim3:hsprawl zone) nil))
  (when (clim3-zone::vsprawl-computed-p zone) (setf (clim3:vsprawl zone) nil)))

(defun make-decorated (class content before after decorations)
  (make-instance class
    :content content
    :before before
    :after after
    :children (cons content decorations)))

(defun add-space (sprawl space)
  (let ((max-size (clim3-sprawl:max-size sprawl)))
    (clim3-sprawl:sprawl (+ (clim3-sprawl:min-size sprawl) space)
			 (+ (clim3-sprawl:size sprawl) space)
			 (if (null max-size) nil (+ max-size space)))))

(defmethod clim3-ext:compute-hsprawl ((zone decorated))
  (clim3-ext:ensure-hsprawl-valid (content zone))
  (setf (clim3-ext:hsprawl zone)
	(add-space (clim3:hsprawl (content zone))
		   (+ (before zone) (after zone)))))

(defmethod clim3-ext:compute-vsprawl ((zone decorated))
  (clim3-ext:ensure-vsprawl-valid (content zone))
  (setf (clim3-ext:vsprawl zone)
	(add-space (clim3:vsprawl (content zone))
		   (+ (before zone) (after zone)))))

(defmethod clim3-ext:compute-height-depends-on-width-p ((zone decorated))
  (clim3-ext:height-depends-on-width-p (content zone)))

(defmethod clim3-ext:compute-vsprawl-for-width ((zone decorated) width)
  (let ((space (+ (before zone) (after zone))))
    (add-space (clim3-ext:vsprawl-for-width
		(content zone) (max 0 (- width space)))
	       space)))

(defun impose-area (zone hpos vpos width height)
  (setf (clim3-ext:hpos zone) hpos)
  (setf (clim3-ext:vpos zone) vpos)
  (clim3-ext:impose-size zone (max 0 width) (max 0 height)))

(defmethod clim3-ext:impose-child-layouts ((zone decorated))
  (let ((width (clim3:width zone))
	(height (clim3:height zone))
	(content (content zone))
	(before (before zone))
	(space (+ (before zone) (after zone))))
    (clim3-ext:map-over-children #'clim3-ext:ensure-hsprawl-valid zone)
    (clim3-ext:vsprawl-for-width content (max 0 (- width space)))
    (impose-area content before before (- width space) (- height space))
    (clim3-ext:map-over-children
     (lambda (child)
       (unless (eq child content)
	 (clim3-ext:vsprawl-for-width child width)
	 (impose-area child 0 0 width height)))
     zone)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Function FRAMED.
;;;
;;; Return a zone that shows ZONE inside an outline.  PADDING is the size
;;; of the space between the two.  If BACKGROUND is not NIL, then it is a
;;; color that is painted behind ZONE and behind the padding.

(defun framed (zone &key (padding 0) (thickness nil supplied-p) color background)
  (check-type padding (integer 0))
  (when supplied-p (check-type thickness (integer 0)))
  (let ((space (if supplied-p (+ padding thickness) (cons :outline padding)))
	(decorations '()))
    (unless (null background)
      (let ((opaque (if (typep background 'theme-fill) background
                        (clim3:opaque background))))
	(setf (clim3:depth opaque) (1+ (clim3:depth zone)))
	(push opaque decorations)))
    (unless (and supplied-p (zerop thickness))
      (let ((outline (outline :thickness thickness :color color)))
	(setf (clim3:depth outline) (clim3:depth zone))
	(push outline decorations)))
    (make-decorated 'decorated zone space space decorations)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Function SHADOWED.
;;;
;;; Return a zone that shows ZONE with a shadow to the right and below.
;;; The shadow has the shape of ZONE and is moved by OFFSET.  Only the
;;; part of it that ZONE does not cover is painted, so a translucent zone
;;; does not become darker.

(defclass shadowed (decorated)
  ((%right-part :initarg :right-part :reader right-part)
   (%bottom-part :initarg :bottom-part :reader bottom-part)))

;;; Assign each part its final rectangle once. Stretching the shadow over
;;; the whole popup first (as for a normal DECORATED overlay) and shrinking
;;; it again would leave fresh marks on every layout, even for zero offset.
(defmethod clim3-ext:impose-child-layouts ((zone shadowed))
  (let* ((offset (after zone))
         (content-width (max 0 (- (clim3:width zone) offset)))
         (content-height (max 0 (- (clim3:height zone) offset))))
    (clim3-ext:map-over-children #'clim3-ext:ensure-hsprawl-valid zone)
    (clim3-ext:vsprawl-for-width (content zone) content-width)
    (clim3-ext:vsprawl-for-width (right-part zone) (min content-width offset))
    (clim3-ext:vsprawl-for-width (bottom-part zone) content-width)
    (impose-area (content zone) 0 0 content-width content-height)
    ;; If ZONE is smaller than OFFSET, then its shadow does not touch it.
    (impose-area (right-part zone)
		 (max content-width offset) offset
		 (min content-width offset) (- content-height offset))
    (impose-area (bottom-part zone)
		 offset (max content-height offset)
		 content-width (min content-height offset))))

(defun shadowed (zone &key (offset 4) (opacity 0.3))
  (check-type offset (integer 0))
  (let ((right-part (clim3:darken opacity))
	(bottom-part (clim3:darken opacity)))
    (make-instance 'shadowed
      :content zone
      :before 0
      :after offset
      :right-part right-part
      :bottom-part bottom-part
      :children (list zone right-part bottom-part))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Function LABELLED.
;;;
;;; Return a zone that shows ZONE with LABEL next to it.  LABEL is a zone
;;; or a string.  It has its natural size, and all additional space goes
;;; to ZONE if ZONE can use it.

;;; In these two classes, the size of the label does not limit the size
;;; of the zone that it belongs to, as it would in an ordinary box.

(defclass labelled-vbox (clim3:vbox) ())

(defmethod clim3-ext:compute-hsprawl ((zone labelled-vbox))
  (clim3-ext:map-over-children #'clim3-ext:ensure-hsprawl-valid zone)
  (setf (clim3-ext:hsprawl zone)
	(clim3-sprawl:combine-by-maximum
	 (mapcar #'clim3:hsprawl (clim3:children zone)))))

(defclass labelled-hbox (clim3:hbox) ())

(defmethod clim3-ext:compute-vsprawl ((zone labelled-hbox))
  (clim3-ext:map-over-children #'clim3-ext:ensure-vsprawl-valid zone)
  (setf (clim3-ext:vsprawl zone)
	(clim3-sprawl:combine-by-maximum
	 (mapcar #'clim3:vsprawl (clim3:children zone)))))

(defmethod clim3-ext:compute-vsprawl-for-width ((zone labelled-hbox) width)
  (clim3-ext:map-over-children #'clim3-ext:ensure-hsprawl-valid zone)
  (let ((children (clim3:children zone)))
    (clim3-sprawl:combine-by-maximum
     (mapcar #'clim3-ext:vsprawl-for-width
	     children
	     (clim3-sprawl:sizes-in-series
	      (mapcar #'clim3:hsprawl children) width)))))

;;; ALIGN is one of :LEFT, :CENTER, and :RIGHT if SIDE is :TOP or
;;; :BOTTOM, and one of :TOP, :CENTER, and :BOTTOM otherwise.
(defun labelled (zone label
		 &key (side :top)
		   (align (if (member side '(:top :bottom)) :left :center)))
  (clim3-ext:check-unconnected
   (if (stringp label) (list zone) (list zone label)))
  (let* ((label (if (stringp label) (text label :rendition 'clim3:pane-label) label))
	 (aligned (ecase side
		    ((:top :bottom)
		     (ecase align
		       (:left (clim3:left label))
		       (:center (clim3:center label))
		       (:right (clim3:right label))))
		    ((:left :right)
		     (ecase align
		       (:top (clim3:top label))
		       (:center (clim3:center label))
		       (:bottom (clim3:bottom label))))))
	 (snug (clim3:hsnug (clim3:vsnug aligned))))
    (make-instance (if (member side '(:top :bottom))
		       'labelled-vbox
		       'labelled-hbox)
      :children (if (member side '(:top :left))
		    (list snug zone)
                    (list zone snug)))))

;;; Application chrome. The hierarchy below the frame stays attached;
;;; only generated titles come and go when the treatment changes.
(defun themed-background (&key (role 'clim3:application-background))
  (theme-fill role))

(defun surround (zone)
  (framed (metric-border :surround zone) :thickness 0
          :background (theme-fill :surround)))

(defun ruled-frame (zone metric role)
  (let ((outline (make-instance 'outline :thickness metric))
        (paper (themed-background :role role)))
    (setf (clim3:depth paper) (1+ (clim3:depth zone))
          (clim3:depth outline) (clim3:depth zone))
    (make-decorated 'decorated zone metric metric (list outline paper))))

(defclass title-strip (clim3:wrap)
  ((%label :initarg :label :reader strip-label)
   (%role :initarg :role :reader strip-role)
   (%optional :initarg :optional :reader optional-title-p)
   (%treatment :initform nil :accessor strip-treatment)))

(defmethod clim3-ext:slot-roles append ((zone title-strip))
  '((%treatment :derived)))

(defun title-body (label role treatment)
  (let* ((text (if (stringp label) (text label :rendition role) label))
         (title (metric-border :title-padding
                               (if (eq treatment :banner)
                                   (clim3:left text)
                                   (clim3:center text)))))
    (case treatment
      (:striped (clim3:hbox* (theme-fill :stripes) (clim3:hsnug title)
                             (theme-fill :stripes)))
      (:banner (if (eq role 'clim3:menu-heading)
                   (clim3:vbox* (clim3:hbox* (metric-hframe :menu-edge) title
                                             (metric-hframe :menu-edge))
                                (metric-vframe :outline (theme-fill :outline)))
                   (clim3:hbox* (metric-hframe :caption-inset) title)))
      (t title))))

(defmethod clim3-ext:refresh-rendition ((zone title-strip))
  (let ((treatment (treatment :title)) (label (strip-label zone)) (role (strip-role zone)))
    (unless (eq (strip-treatment zone) treatment)
      (setf (strip-treatment zone) treatment)
      (when (and (clim3:child zone) (not (stringp label)) (clim3-ext:parent label))
        (setf (clim3:child (clim3-ext:parent label)) nil))
      (setf (clim3:child zone)
            (unless (and (optional-title-p zone) (eq treatment :plain))
              (framed (title-body label role treatment) :thickness 0
                      :background (themed-background :role role)))))))

(defun title-strip (label role &optional optional-p)
  (let ((zone (make-instance 'title-strip :label label :role role :optional optional-p)))
    (clim3-ext:refresh-rendition zone)
    (clim3:vsnug zone)))

;;; Reorder in place. In particular the focused editor, open menus and
;;; scroll positions stay attached to the same ancestors during a switch.
(defclass chrome-pair (clim3:vbox)
  ((%part :initarg :part :reader chrome-part)
   (%reversed-p :initform nil :accessor reversed-p)))

(defmethod clim3-ext:slot-roles append ((zone chrome-pair))
  '((%reversed-p :derived)))

(defmethod clim3-ext:refresh-rendition ((zone chrome-pair))
  (let ((reverse-p (case (chrome-part zone)
                     (:caption (eq (treatment :caption) :below))
                     (:workspace (eq (treatment :workspace) :tombstone)))))
    (unless (eq reverse-p (reversed-p zone))
      (setf (clim3:children zone) (reverse (clim3:children zone))
            (reversed-p zone) reverse-p))))

(defun chrome-pair (part first second)
  (let ((zone (make-instance 'chrome-pair :part part :children (list first second))))
    (clim3-ext:refresh-rendition zone)
    zone))

(defun themed-pane (zone &key label (role 'clim3:pane-label))
  "Retain ZONE in a body, mode line or pointer-documentation frame."
  (let ((body (if label (chrome-pair :caption (title-strip label role) zone) zone)))
    (case role
      (clim3:mode-line (ruled-frame (metric-border :mode-padding body) :mode-border role))
      (clim3:pointer-documentation-label
       (ruled-frame (metric-border :doc-padding body) :doc-border role))
      (t (ruled-frame body :pane-border 'clim3:application-background)))))

;;; The heavy "tombstone" belongs to the initial Listener window only.
;;; Ordinary tools and dialogs must not acquire another screen frame.
(defclass initial-frame (clim3:wrap)
  ((%body :initarg :body :reader initial-body)
   (%treatment :initform nil :accessor frame-treatment)))

(defmethod clim3-ext:slot-roles append ((zone initial-frame))
  '((%treatment :derived)))

(defmethod clim3-ext:refresh-rendition ((zone initial-frame))
  (let ((treatment (treatment :workspace))
        (body (initial-body zone)))
    (unless (eq treatment (frame-treatment zone))
      (when (clim3-ext:parent body)
        (setf (clim3:child (clim3-ext:parent body)) nil))
      (setf (clim3:child zone)
            (if (eq treatment :tombstone)
                (let ((inset (clim3:hbox* (clim3:hbrick 10) (clim3:wrap body))))
                  (framed (framed (framed (clim3:border 10 inset) :thickness 3)
                                  :padding 8 :thickness 10)
                          :padding 3 :thickness 1))
                body)
            (frame-treatment zone) treatment))))

(defun initial-workspace (body controls mode hints)
  "Frame the initial work area, keeping the two system lines outside it."
  (let* ((content (chrome-pair :workspace (clim3:vsnug controls) (clim3:sponge body)))
         (frame (make-instance 'initial-frame :body content)))
    (clim3-ext:refresh-rendition frame)
    (surround
     (clim3:vbox*
      (clim3:sponge frame)
      (clim3:vsnug
       (chrome-pair :workspace
                    (themed-pane mode :role 'clim3:mode-line)
                    (themed-pane hints :role 'clim3:pointer-documentation-label)))))))

(defun popup-frame (zone)
  (let ((right (theme-fill :outline)) (bottom (theme-fill :outline))
        (frame (ruled-frame zone :popup-border :foreground)))
    (make-instance 'shadowed :content frame :before 0 :after :shadow
                   :right-part right :bottom-part bottom
                   :children (list frame right bottom))))
