(cl:in-package #:clim3-framebuffer)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Composing an ink over pixels.

(deftype unit () '(double-float 0d0 1d0))

(deftype pixel-array () '(simple-array (unsigned-byte 32) (* *)))

;;; For each value of an 8-bit color channel, that value divided by 255.
(declaim (type (simple-array double-float (256)) **components**))
(global-vars:define-global-var* **components**
    (coerce (loop for value from 0 below 256 collect (/ value 255d0))
	    '(simple-array double-float (256))))

;;; Return the value of a pixel with the value OLD after a color with
;;; the given components and the opacity ALPHA has been painted on it.
(declaim (inline blend))
(defun blend (old r g b alpha)
  (declare (type (unsigned-byte 32) old)
	   (type unit r g b alpha))
  (let ((rest (- 1d0 alpha)))
    (declare (type unit rest))
    (flet ((channel (new position)
	     (declare (type unit new))
	     ;; The sum can be greater than 1 by an error of the arithmetic,
	     ;; which rounding removes.
	     (let ((sum (+ (* new alpha)
			   (* (aref **components** (ldb (byte 8 position) old))
			      rest))))
	       (ash (the (unsigned-byte 8)
			 (round (* 255 (the (double-float 0d0 1.001d0) sum))))
		    position))))
      (declare (inline channel))
      (logior (channel r 16) (channel g 8) (channel b 0)))))

;;; An opacity that is almost 0 or 1 is taken to be 0 or 1.
(defparameter *invisible* 0.002d0)

(defparameter *solid* 0.998d0)

(defmacro with-ink ((r g b alpha) ink &body body)
  `(destructuring-bind (,r ,g ,b ,alpha) (clim3-color:ink-components ,ink)
     (declare (type unit ,r ,g ,b ,alpha))
     ,@body))

;;; Return the value of a pixel with the value OLD after the element ARGB
;;; of an image has been painted on it.
(declaim (inline blend-argb))
(defun blend-argb (old argb)
  (declare (type (unsigned-byte 32) old argb))
  (let* ((alpha (ldb (byte 8 24) argb))
	 (rest (- 255 alpha)))
    (flet ((channel (position)
	     (ash (floor (+ (* alpha (ldb (byte 8 position) argb))
			    (* rest (ldb (byte 8 position) old))
			    127)
			 255)
		  position)))
      (declare (inline channel))
      (cond ((= alpha 255) (ldb (byte 24 0) argb))
	    ((= alpha 0) old)
	    (t (logior (channel 16) (channel 8) (channel 0)))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Painting only what is damaged.

;;; Evaluate BODY with the variables bound to the part of the clipping
;;; region that is damaged, unless there is none.
(defmacro with-damaged-region ((hstart vstart hend vend) &body body)
  `(let ((,hstart (max *hstart* *damage-hstart*))
	 (,vstart (max *vstart* *damage-vstart*))
	 (,hend (min *hend* *damage-hend*))
	 (,vend (min *vend* *damage-vend*)))
     (when (and (< ,hstart ,hend) (< ,vstart ,vend))
       ,@body)))

(defmethod clim3-ext:call-with-zone :around
    ((port framebuffer-port) thunk zone)
  (call-next-method port
		    (lambda ()
		      (with-damaged-region (hstart vstart hend vend)
			(unless (null *pixel-array*)
			  (count-work counters-zones-painted))
			(funcall thunk)))
		    zone))

(defmethod painted-rows ((port framebuffer-port))
  (values (max *vstart* *damage-vstart*)
	  (min *vend* *damage-vend*)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Paint with a tile.

;;; Return an image that covers the area from HSTART, VSTART to HEND, VEND
;;; with TILE when it is repeated, and the position of its upper-left
;;; corner.  *SCALE* must be the one of the zone.
(defun tile-image (tile hstart vstart hend vend)
  (let ((hpos (+ *zone-hpos* (* clim3-ext:*scale* (clim3-color:tile-hpos tile))))
	(vpos (+ *zone-vpos* (* clim3-ext:*scale* (clim3-color:tile-vpos tile)))))
    (if (unscaled-p hpos vpos)
	(values (clim3:pixels tile) hpos vpos)
	(multiple-value-bind (width height) (clim3-color:tile-period tile)
	  ;; The numerator is the smallest multiple of the period that is an
	  ;; entire number of pixels.
	  (flet ((size (period start end)
		   (max 0 (min (numerator (* clim3-ext:*scale* period))
			       (- end start)))))
	    (values (clim3-color:tile-part
		     tile
		     (/ clim3-ext:*scale*)
		     (/ (- hstart hpos) clim3-ext:*scale*)
		     (/ (- vstart vpos) clim3-ext:*scale*)
		     (size width hstart hend)
		     (size height vstart vend))
		    hstart
		    vstart))))))

;;; Call COVERAGE with each position in the given part of the pixel array,
;;; and paint the pixel that PIXELS has there with the opacity that is
;;; returned.  PIXELS is repeated, and one copy is at HPOS, VPOS.
(declaim (inline paint-tile))
(defun paint-tile (pa pixels hpos vpos coverage hstart vstart hend vend)
  (declare (type pixel-array pa pixels)
	   (type fixnum hpos vpos hstart vstart hend vend))
  (let* ((height (array-dimension pixels 0))
	 (width (array-dimension pixels 1))
	 (left (if (zerop width) 0 (mod (- hstart hpos) width)))
	 (top vpos)
	 (solid-limit *solid*)
	 (invisible-limit *invisible*))
    (declare (type fixnum height width left top)
	     (type double-float solid-limit invisible-limit))
    (loop for vp of-type fixnum from vstart below vend
	  for row of-type fixnum = (mod (- vp top) height)
	  do (loop with column of-type fixnum = left
		   for hp of-type fixnum from hstart below hend
		   for alpha of-type unit = (funcall coverage vp hp)
		   for argb = (aref pixels row column)
		   do (cond ((< alpha invisible-limit)
			     nil)
			    ((> alpha solid-limit)
			     (setf (aref pa vp hp)
				   (blend-argb (aref pa vp hp) argb)))
			    (t
			     (flet ((component (position)
				      (/ (ldb (byte 8 position) argb) 255d0)))
			       (declare (inline component))
			       (setf (aref pa vp hp)
				     (blend (aref pa vp hp)
					    (component 16) (component 8)
					    (component 0)
					    (* alpha (component 24)))))))
		      (incf column)
		      (when (= column width)
			(setf column 0))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Paint a single pixel.

;;; Return true if the units at an origin are pixels.
(defun unscaled-p (hpos vpos)
  (and (= clim3-ext:*scale* 1) (integerp hpos) (integerp vpos)))

;;; Paint the unit at the origin, provided that it is in the clipping
;;; region.
(defmethod clim3-ext:paint-pixel
    ((port framebuffer-port) r g b alpha)
  (if (unscaled-p *hpos* *vpos*)
      (paint-single-pixel r g b alpha)
      (call-with-clipped-area
       (lambda ()
	 (clim3-ext:paint-rectangle
	  port (clim3:make-pixel (clim3:make-color r g b) alpha)))
       0 0 1 1)))

(defun paint-single-pixel (r g b alpha)
  (when (and (>= *hpos* *hstart*)
	     (>= *vpos* *vstart*)
	     (< *hpos* *hend*)
	     (< *vpos* *vend*)
	     (<= *damage-hstart* *hpos* (1- *damage-hend*))
	     (<= *damage-vstart* *vpos* (1- *damage-vend*)))
    (setf (aref *pixel-array* *vpos* *hpos*)
	  (blend (aref *pixel-array* *vpos* *hpos*)
		 (coerce r 'double-float) (coerce g 'double-float)
		 (coerce b 'double-float) (coerce alpha 'double-float)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Paint the entire clipping region.

;;; Return the value of an 8-bit color channel with the value OLD after
;;; painting COMPONENT with OPACITY on top of it.
(declaim (inline blend-channel))
(defun blend-channel (old component opacity)
  (declare (type (unsigned-byte 8) old)
	   (type unit component opacity))
  (let ((new (+ (* component opacity)
		(* (/ old 255d0) (- 1d0 opacity)))))
    (declare (type (double-float 0d0 2d0) new))
    (the (unsigned-byte 8) (round (* 255 (min 1d0 new))))))

;;; Return a vector that contains, for each possible value OLD of an
;;; 8-bit color channel, the value of that channel after painting
;;; COMPONENT with OPACITY on top of it.
(defun blending-table (component opacity)
  (declare (type unit component opacity))
  (let ((table (make-array 256 :element-type '(unsigned-byte 8))))
    (dotimes (old 256 table)
      (setf (aref table old)
	    (blend-channel old component opacity)))))

(defun fill-clipping-region (pa value hstart vstart hend vend)
  (declare (type pixel-array pa)
	   (type (unsigned-byte 32) value hstart vstart hend vend))
  (count-work counters-pixels-filled (* (- hend hstart) (- vend vstart)))
  (when (and (< hstart hend) (< vstart vend))
    (let* ((width (array-dimension pa 1))
	   (vector (clim3-runtime:storage-vector pa))
	   (first (+ (* vstart width) hstart))
	   (end (+ (* vstart width) hend)))
      (fill vector value :start first :end end)
      (loop for vpos from (1+ vstart) below vend
	    for row = (* vpos width)
	    do (replace vector vector :start1 (+ row hstart) :end1 (+ row hend)
				      :start2 first :end2 end)))))

(defun blend-clipping-region (pa r g b hstart vstart hend vend)
  (declare (type (simple-array (unsigned-byte 8) (256)) r g b)
	   (type pixel-array pa)
	   (type (unsigned-byte 32) hstart vstart hend vend))
  (loop for vpos of-type (unsigned-byte 32) from vstart below vend
	do (loop for hpos of-type (unsigned-byte 32) from hstart below hend
		 for pixel of-type (unsigned-byte 32) = (aref pa vpos hpos)
		 do (setf (aref pa vpos hpos)
			  (logior (ash (aref r (ldb (byte 8 16) pixel)) 16)
				  (ash (aref g (ldb (byte 8 8) pixel)) 8)
				  (aref b (ldb (byte 8 0) pixel)))))))

;;; Like BLEND-CLIPPING-REGION, for a region with so few pixels that it is
;;; not worth making tables.  The edges of raised borders are such regions.
(defun blend-small-region (pa r g b opacity hstart vstart hend vend)
  (declare (type unit r g b opacity)
	   (type pixel-array pa)
	   (type (unsigned-byte 32) hstart vstart hend vend))
  (loop for vpos of-type (unsigned-byte 32) from vstart below vend
	do (loop for hpos of-type (unsigned-byte 32) from hstart below hend
		 for pixel of-type (unsigned-byte 32) = (aref pa vpos hpos)
		 do (setf (aref pa vpos hpos)
			  (logior
			   (ash (blend-channel (ldb (byte 8 16) pixel) r opacity) 16)
			   (ash (blend-channel (ldb (byte 8 8) pixel) g opacity) 8)
			   (blend-channel (ldb (byte 8 0) pixel) b opacity))))))

(defmethod clim3-ext:paint-rectangle
    ((port framebuffer-port) (ink clim3:tile))
  (with-damaged-region (hstart vstart hend vend)
    (multiple-value-bind (pixels hpos vpos)
	(tile-image ink hstart vstart hend vend)
      (paint-tile *pixel-array* pixels hpos vpos
		  (lambda (vpos hpos) (declare (ignore vpos hpos)) 1d0)
		  hstart vstart hend vend))))

(defmethod clim3-ext:paint-rectangle ((port framebuffer-port) ink)
  (with-damaged-region (hstart vstart hend vend)
    (with-ink (r g b opacity) ink
      (cond ((= opacity 1d0)
	     (fill-clipping-region *pixel-array* (clim3-color:ink-rgb ink)
				   hstart vstart hend vend))
	    ((not (plusp opacity))
	     nil)
	    ((< (* (- hend hstart) (- vend vstart)) 256)
	     (blend-small-region *pixel-array* r g b opacity
				 hstart vstart hend vend))
	    (t
	     (blend-clipping-region *pixel-array*
				    (blending-table r opacity)
				    (blending-table g opacity)
				    (blending-table b opacity)
				    hstart vstart hend vend))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Paint a mask.

;;; Glyphs have masks of double floats, and most of the time needed for
;;; painting a window is spent here.  The function is inline so that the
;;; compiler generates code for each of the types of masks that the
;;; caller distinguishes.
(declaim (inline clamped-opacity mask-opacity))
(defun clamped-opacity (value)
  ;; VALUE can come from the client, and what is not a number is less than
  ;; nothing.
  (declare (optimize (safety 1)))
  ;; Where the strokes of a Camfer glyph overlap, the mask has values
  ;; greater than 1.
  (let ((opacity (coerce value 'double-float)))
    (cond ((>= opacity 1d0) 1d0)
	  ((> opacity 0d0) opacity)
	  (t 0d0))))

(defun mask-opacity (mask row column)
  (clamped-opacity (aref mask row column)))

;;; Paint MASK with its upper-left corner at HPOS, VPOS, but only between the
;;; other four positions.  TO-OPACITY returns the opacity for an element of
;;; MASK.
(declaim (inline paint-mask-part))
(defun paint-mask-part (pa mask to-opacity hpos vpos hstart vstart hend vend
			solid r g b opacity solid-limit invisible-limit)
  (declare (type pixel-array pa)
	   (type (unsigned-byte 32) solid)
	   (type unit r g b opacity)
	   (type double-float solid-limit invisible-limit)
	   (type (signed-byte 32) hpos vpos hstart vstart hend vend))
  (let ((hstart (max hstart hpos 0))
	(vstart (max vstart vpos 0))
	(hend (min hend (+ hpos (the (unsigned-byte 31) (array-dimension mask 1)))
		   (the (unsigned-byte 31) (array-dimension pa 1))))
	(vend (min vend (+ vpos (the (unsigned-byte 31) (array-dimension mask 0)))
		   (the (unsigned-byte 31) (array-dimension pa 0)))))
    (when (< hstart hend)
      (loop with width of-type (unsigned-byte 31) = (- hend hstart)
	    for vp of-type (signed-byte 33) from vstart below vend
	    for index of-type alexandria:array-index
	      = (array-row-major-index pa vp hstart)
	    for mask-index of-type alexandria:array-index
	      = (array-row-major-index mask (- vp vpos) (- hstart hpos))
	    ;; Every index is inside its array, because of the limits above.
	    do (locally (declare (optimize speed (safety 0)))
		 (loop for i of-type (unsigned-byte 31) from 0 below width
		       for alpha of-type unit
			 = (* opacity
			      (the unit
				   (funcall to-opacity
					    (row-major-aref
					     mask (+ mask-index i)))))
		       do (cond ((< alpha invisible-limit)
				 nil)
				((> alpha solid-limit)
				 (setf (row-major-aref pa (+ index i)) solid))
				(t
				 (setf (row-major-aref pa (+ index i))
				       (blend (row-major-aref pa (+ index i))
					      r g b alpha))))))))))

(declaim (inline paint-mask-pixels))
(defun paint-mask-pixels (pa mask ink)
  (with-ink (r g b opacity) ink
    (paint-mask-part pa mask #'clamped-opacity (edge *hpos*) (edge *vpos*)
		     (max *hstart* *damage-hstart*)
		     (max *vstart* *damage-vstart*)
		     (min *hend* *damage-hend*)
		     (min *vend* *damage-vend*)
		     (clim3-color:ink-rgb ink) r g b opacity
		     *solid* *invisible*)))

;;; Paint those of MASKS that are between HSTART and HEND.  The positions in
;;; LEFTS and TOPS are relative to HPOS, VPOS.  Return the number of masks that
;;; were painted.
(defun paint-masks (pa masks lefts tops hpos vpos hstart vstart hend vend ink)
  (declare (type simple-vector masks lefts tops)
	   (type (signed-byte 32) hpos vpos hstart vstart hend vend))
  (with-ink (r g b opacity) ink
    (loop with solid = (clim3-color:ink-rgb ink)
	  with solid-limit of-type double-float = *solid*
	  with invisible-limit of-type double-float = *invisible*
	  for i from 0 below (length masks)
	  for mask of-type (simple-array double-float (* *)) = (svref masks i)
	  for left of-type (signed-byte 32)
	    = (+ hpos (the (signed-byte 31) (svref lefts i)))
	  when (and (< left hend)
		    (> (+ left (the (unsigned-byte 31) (array-dimension mask 1)))
		       hstart))
	    do (paint-mask-part pa mask #'identity left
				(+ vpos (the (signed-byte 31) (svref tops i)))
				hstart vstart hend vend
				solid r g b opacity solid-limit invisible-limit)
	    and count t)))

(defun paint-mask-tile (mask ink)
  (let* ((hpos (edge *hpos*))
	 (vpos (edge *vpos*))
	 (hstart (max *hstart* *damage-hstart* hpos))
	 (vstart (max *vstart* *damage-vstart* vpos))
	 (hend (min *hend* *damage-hend* (+ hpos (array-dimension mask 1))))
	 (vend (min *vend* *damage-vend* (+ vpos (array-dimension mask 0)))))
    (when (and (< hstart hend) (< vstart vend))
      (multiple-value-bind (pixels tile-hpos tile-vpos)
	  (tile-image ink hstart vstart hend vend)
	(paint-tile *pixel-array* pixels tile-hpos tile-vpos
		    (lambda (vp hp) (mask-opacity mask (- vp vpos) (- hp hpos)))
		    hstart vstart hend vend)))))

;;; Paint MASK, the elements of which are for pixels.  *SCALE* is only used
;;; for the ink.
(defun paint-mask-in-pixels (mask ink)
  (count-work counters-masks-painted)
  (cond ((typep ink 'clim3:tile)
	 (paint-mask-tile mask ink))
	((typep mask '(simple-array double-float (* *)))
	 (paint-mask-pixels *pixel-array* mask ink))
	(t
	 (paint-mask-pixels *pixel-array* mask ink))))

(defmethod clim3-ext:paint-mask ((port framebuffer-port) mask ink)
  (if (= clim3-ext:*scale* 1)
      (paint-mask-in-pixels mask ink)
      (call-with-pixel-area
       (lambda (width height)
	 (let ((mask (scaled-mask port mask width height)))
	   (unless (null mask)
	     (paint-mask-in-pixels mask ink))))
       (array-dimension mask 1) (array-dimension mask 0))))

;;; A subclass of FRAMEBUFFER-PORT can have a method on PAINT-MASK, which must be
;;; called for each glyph.  Otherwise, the glyphs of a text are painted
;;; together, which gives the same pixels.

(defparameter *own-mask-method*
  (find-method #'clim3-ext:paint-mask '()
	       (list (find-class 'framebuffer-port) (find-class t) (find-class t))))

;;; Return true if METHOD can be called for a port with the class precedence
;;; list PRECEDENCE-LIST, instead of the method above or around it.
(defun overriding-method-p (method precedence-list)
  (let* ((specializer (first (closer-mop:method-specializers method)))
	 (class (if (typep specializer 'class)
		    specializer
		    (class-of (closer-mop:eql-specializer-object specializer))))
	 (position (position class precedence-list)))
    (and (not (eq method *own-mask-method*))
	 (not (null position))
	 (or (not (null (method-qualifiers method)))
	     (<= position (position (find-class 'framebuffer-port)
				    precedence-list))))))

;;; Maps a class of ports to a CONS of its class precedence list and of true if
;;; the glyphs can be painted together.
(defvar *joint-glyphs* (clim3-runtime:make-shared-table #'eq))

(defun glyphs-together-p (port)
  (let* ((class (class-of port))
	 (precedence-list (closer-mop:class-precedence-list class))
	 (entry (gethash class *joint-glyphs*)))
    (if (and (not (null entry)) (eq (car entry) precedence-list))
	(cdr entry)
	(let ((together-p
		(notany (lambda (method)
			  (overriding-method-p method precedence-list))
			(closer-mop:generic-function-methods
			 #'clim3-ext:paint-mask))))
	  (setf (gethash class *joint-glyphs*)
		(cons precedence-list together-p))
	  together-p))))

(defun forget-joint-glyphs ()
  (clrhash *joint-glyphs*))

(pushnew 'forget-joint-glyphs clim3-zone::*forgetting-functions*)

(defclass mask-watcher () ())

(defmethod closer-mop:update-dependent
    (generic-function (dependent mask-watcher) &rest arguments)
  (declare (ignore generic-function arguments))
  (forget-joint-glyphs))

(defvar *mask-watcher*
  (let ((watcher (make-instance 'mask-watcher)))
    (closer-mop:add-dependent #'clim3-ext:paint-mask watcher)
    watcher))

(defmethod clim3-fonts:paint-glyphs ((port framebuffer-port) font text ink)
  (if (or (typep ink 'clim3:tile)
	  (not (glyphs-together-p port)))
      (call-next-method)
      (with-damaged-region (hstart vstart hend vend)
	(let ((run (clim3-fonts:glyph-run font text)))
	  (count-work counters-masks-painted
		      (paint-masks *pixel-array*
				   (clim3-fonts:run-masks run)
				   (clim3-fonts:run-lefts run)
				   (clim3-fonts:run-tops run)
				   *hpos* *vpos* hstart vstart hend vend
				   ink))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Paint an image, which is a two-dimensional array of pixels.  The
;;; upper-left corner of the image is at *hpos* *vpos*.

(defun blend-image (pa pixels hpos vpos hstart vstart hend vend)
  (declare (type pixel-array pa pixels)
	   (type fixnum hpos vpos)
	   (type (unsigned-byte 32) hstart vstart hend vend))
  (loop for vp of-type (unsigned-byte 32) from vstart below vend
	do (loop for hp of-type (unsigned-byte 32) from hstart below hend
		 do (setf (aref pa vp hp)
			  (blend-argb (aref pa vp hp)
				      (aref pixels (- vp vpos) (- hp hpos)))))))

;;; When there are more pixels in these images than this, all of them are
;;; forgotten.
(defparameter *maximum-scaled-pixels* (expt 2 24))

;;; Return an image of WIDTH by HEIGHT pixels that shows PIXELS, or NIL if
;;; there is nothing to show.
(defun scaled-image (port pixels width height)
  (cond ((or (zerop width) (zerop height)
	     (zerop (array-total-size pixels)))
	 nil)
	((equal (array-dimensions pixels) (list height width))
	 pixels)
	(t
	 (let ((table (scaled-images port))
	       (key (list* width height (clim3-color:image-key pixels))))
	   (or (gethash key table)
	       (progn
		 (when (> (loop for image being the hash-values of table
				sum (array-total-size image))
			  *maximum-scaled-pixels*)
		   (clrhash table))
		 (setf (gethash key table)
		       (clim3-color:scale-image-array
			pixels width height))))))))

;;; Return a mask of WIDTH by HEIGHT pixels that looks like MASK, or NIL.
(defun scaled-mask (port mask new-width new-height)
  (destructuring-bind (height width) (array-dimensions mask)
    (let ((image (make-array (list height width)
			     :element-type '(unsigned-byte 32))))
      (dotimes (row height)
	(dotimes (column width)
	  (setf (aref image row column)
		(ash (round (* 255 (mask-opacity mask row column))) 24))))
      (let ((scaled (scaled-image port image new-width new-height)))
	(if (null scaled)
	    nil
	    (let ((result (make-array (array-dimensions scaled)
				      :element-type 'double-float)))
	      (dotimes (i (array-total-size scaled) result)
		(setf (row-major-aref result i)
		      (/ (ash (row-major-aref scaled i) -24) 255d0)))))))))

(defmethod clim3-ext:paint-image
    ((port framebuffer-port) pixels
     &key (width (array-dimension pixels 1)) (height (array-dimension pixels 0)))
  (call-with-pixel-area
   (lambda (width height)
     (let ((image (scaled-image port pixels width height)))
       (unless (null image)
	 (paint-image-pixels image))))
   width height))

(defun paint-image-pixels (pixels)
  (let ((hstart (max *hstart* *damage-hstart* *hpos*))
	(vstart (max *vstart* *damage-vstart* *vpos*))
	(hend (min *hend* *damage-hend* (+ *hpos* (array-dimension pixels 1))))
	(vend (min *vend* *damage-vend* (+ *vpos* (array-dimension pixels 0)))))
    (when (and (< hstart hend) (< vstart vend))
      (blend-image *pixel-array* pixels *hpos* *vpos*
		   hstart vstart hend vend))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Paint the inside of an outline.

;;; Paint one row of pixels, using the opacities that are in the vector
;;; COVERAGE.  Element 0 of that vector corresponds to the position
;;; ORIGIN.
(defun paint-coverage (pa vpos coverage origin start end solid
		       r g b opacity)
  (declare (type pixel-array pa)
	   (type (simple-array double-float (*)) coverage)
	   (type (unsigned-byte 32) vpos start end solid)
	   (type fixnum origin)
	   (type unit r g b opacity))
  (loop with solid-limit of-type double-float = *solid*
	with invisible-limit of-type double-float = *invisible*
	for hpos of-type (unsigned-byte 32) from start below end
	for alpha of-type unit = (* opacity
				    (the unit (aref coverage (- hpos origin))))
	do (cond ((> alpha solid-limit)
		  (setf (aref pa vpos hpos) solid))
		 ((>= alpha invisible-limit)
		  (setf (aref pa vpos hpos)
			(blend (aref pa vpos hpos) r g b alpha))))))

;;; Return a function that paints a part of one row of pixels.  Its
;;; arguments are those that PAINT-COVERAGE has in the same places.
(defun coverage-painter (pa ink)
  (if (typep ink 'clim3:tile)
      (multiple-value-bind (pixels hpos tile-vpos)
	  (tile-image ink *hstart* *vstart* *hend* *vend*)
       (lambda (vpos coverage origin start end)
	(declare (type (simple-array double-float (*)) coverage)
		 (type fixnum vpos origin start end))
	(paint-tile pa pixels hpos tile-vpos
		    (lambda (vp hp)
		      (declare (ignore vp) (type fixnum hp))
		      (aref coverage (- hp origin)))
		    start vpos end (1+ vpos))))
      (let ((solid (clim3-color:ink-rgb ink)))
	(with-ink (r g b opacity) ink
	  (lambda (vpos coverage origin start end)
	    (paint-coverage pa vpos coverage origin start end solid
			    r g b opacity))))))

;;; OUTLINE is in pixels, relative to the origin rounded to a pixel.  *SCALE*
;;; is only used for the ink.
;;;
;;; The coverage is computed for the entire clipping region down to the last
;;; row that is damaged, because the errors of the arithmetic depend on
;;; where the computation starts.
(defun paint-outline (outline ink rule)
  (with-damaged-region (damage-hstart damage-vstart damage-hend damage-vend)
    (let ((painter (coverage-painter *pixel-array* ink))
	  (hpos (edge *hpos*))
	  (vpos (edge *vpos*))
	  (origin *hstart*))
      (block nil
	(clim3-rendering:map-coverage
	 (lambda (row coverage start end)
	   (let ((row (+ row vpos))
		 (start (max damage-hstart (+ start hpos)))
		 (end (min damage-hend (+ end hpos))))
	     (when (>= row damage-vend)
	       (return))
	     (when (and (>= row damage-vstart) (< start end))
	       (funcall painter row coverage origin start end))))
	 outline
	 (- origin hpos) (- *vstart* vpos) (- *hend* hpos) (- *vend* vpos)
	 :rule rule)))))

;;; Return PATH in pixels, relative to the origin rounded to a pixel.
(defun path-in-pixels (path)
  (if (unscaled-p *hpos* *vpos*)
      path
      (clim3:transform-path
       (clim3:make-transformation clim3-ext:*scale* 0 0 clim3-ext:*scale*
				  (- *hpos* (edge *hpos*))
				  (- *vpos* (edge *vpos*)))
       path)))

(defmethod clim3-ext:fill-path
    ((port framebuffer-port) path ink &key (rule :nonzero))
  (paint-outline (clim3-rendering:path-outline (path-in-pixels path)) ink rule))

;;; When something is scaled, the path is first aligned as if it were not,
;;; because the size and the position of a figure depend on that.  Then the
;;; lines are aligned with the pixels that there are.
(defmethod clim3-ext:stroke-path
    ((port framebuffer-port) path ink line-style)
  (if (unscaled-p *hpos* *vpos*)
      (stroke-in-pixels path ink line-style clim3-rendering:*line-alignment*)
      (let ((alignment clim3-rendering:*line-alignment*)
	    (thickness (coerce (clim3:thickness line-style) 'double-float))
	    (clim3-rendering:*half-down-p* nil))
	(let ((path (path-in-pixels (clim3-rendering:align-path
				     path thickness alignment)))
	      (clim3-rendering:*half-down-p* t))
	  (stroke-in-pixels
	   path ink
	   (clim3-rendering:scale-line-style line-style clim3-ext:*scale*)
	   (if (eq alignment :snap) :snap :exact))))))

(defun stroke-in-pixels (path ink line-style alignment)
  (let ((hpos (edge *hpos*))
	(vpos (edge *vpos*)))
    (paint-outline
     (clim3-rendering:stroke-outline
      path line-style
      :alignment alignment
      :area (list (- *hstart* hpos) (- *vstart* vpos)
		  (- *hend* hpos) (- *vend* vpos)))
     ink :nonzero)))
