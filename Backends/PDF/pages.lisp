(cl:in-package #:clim3-pdf)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Documents.

;;; Widths and heights in points.
(defparameter *paper-sizes*
  '((:a3 842 1191) (:a4 595 842) (:a5 420 595)
    (:letter 612 792) (:legal 612 1008)))

;;; Return a list of the width and the height of PAPER, which is one of the
;;; names above or such a list.
(defun paper-size (paper)
  (cond ((and (listp paper) (= (length paper) 2)
	      (every (lambda (size) (typep size '(real (0)))) paper))
	 paper)
	((rest (assoc paper *paper-sizes*)))
	(t
	 (error "~s is neither a list of a width and a height nor one of ~
		 ~{~s~^, ~}."
		paper (mapcar #'first *paper-sizes*)))))

;;; The scale that gives text the size that its style says.
(defun default-scale ()
  (/ clim3-truetype:+points-per-inch+ clim3-truetype:*screen-resolution*))

(defun define-resources (port)
  (flet ((entries (letter table &optional (key #'identity))
	   (loop for value being the hash-values of table
		 for number = (funcall key value)
		 collect (format nil "/~a~d ~:*~d 0 R" letter number))))
    (define-object (objects port) (resources port)
      "<< /ProcSet [/PDF /Text /ImageC /ImageB] /Font << ~{~a~^ ~} >> ~
       /XObject << ~{~a~^ ~} >> /Pattern << ~{~a~^ ~} >> ~
       /Shading << ~{~a~^ ~} >> /ExtGState << ~{~a~^ ~} >> >>"
      (append (entries "F" (fonts port) #'object)
	      (loop for font in (drawn-fonts port)
		    collect (format nil "/F~d ~:*~d 0 R" (object font))))
      (entries "I" (images port))
      (entries "P" (patterns port))
      (entries "S" (shadings port))
      (entries "G" (opacities port)))))

(defun write-document (port title stream)
  (loop for font being the hash-values of (fonts port)
	do (define-font port font))
  (loop for font in (drawn-fonts port)
	do (define-drawn-font port font))
  (define-resources port)
  (define-object (objects port) (page-tree port)
    "<< /Type /Pages /Count ~d /Kids [~{~d 0 R~^ ~}] >>"
    (length (pages port)) (reverse (pages port)))
  (let ((catalog (add-object (objects port)
			     "<< /Type /Catalog /Pages ~d 0 R >>"
			     (page-tree port)))
	(information (add-object (objects port)
				 "<< /Producer (CLIM3)~@[ /Title ~a~] >>"
				 (if (null title) nil (text-string title)))))
    (write-objects (objects port) catalog information stream)))

(defun call-with-document (function destination
			   &key (paper :a4) (margin 36) (scale (default-scale))
			     title)
  (check-type margin (real 0))
  (check-type scale (real (0)))
  (destructuring-bind (width height) (paper-size paper)
    (unless (< (* 2 margin) (min width height))
      (error "A margin of ~a points leaves no space on a page of ~a by ~a ~
	      points."
	     margin width height))
    (let ((port (make-instance 'pdf-port
		  :paper-width width :paper-height height
		  :margin margin :scale scale)))
      (multiple-value-prog1 (funcall function port)
	(when (null (pages port))
	  (error "The document has no pages."))
	(if (streamp destination)
	    (write-document port title destination)
	    (with-open-file (stream destination
				    :direction :output
				    :if-exists :supersede
				    :element-type '(unsigned-byte 8))
	      (write-document port title stream)))
	(setf (clim3-ext:destroyed-p port) t)))))

;;; Evaluate BODY with PORT bound to a new PDF port, and then write the
;;; document to DESTINATION, which is the name of a file or a binary output
;;; stream.  Nothing is written if BODY transfers control.  Lengths are in
;;; points.  SCALE is the size of a pixel.
(defmacro with-document ((port destination
			  &rest arguments &key paper margin scale title)
			 &body body)
  (declare (ignore paper margin scale title))
  `(call-with-document (lambda (,port) ,@body) ,destination ,@arguments))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Pages.

;;; Return the width and the height in pixels of the area between the
;;; margins.
(defun printable-size (port)
  (flet ((pixels (length)
	   (/ (- length (* 2 (margin port))) (scale port))))
    (values (pixels (paper-width port)) (pixels (paper-height port)))))

;;; Print what ZONE, which is WIDTH units wide, shows between the vertical
;;; positions TOP and BOTTOM, reduced by the factor REDUCTION.  What the port
;;; calls a pixel is a unit of ZONE, so the scale of the screen has no
;;; influence on how large a connected zone is on the page.
(defun add-page (zone port width top bottom reduction)
  (let* ((clim3:*port* port)
	 (zone-scale (clim3-ext:scale zone))
	 (scale (/ (* (scale port) reduction) zone-scale)))
    (setf (matrix port) (list scale 0 0 (- scale)
			      (margin port)
			      (- (paper-height port) (margin port)))
	  (current-clip port) nil
	  (current-ink port) nil)
    (let ((operations
	    (with-output-to-string (stream)
	      (setf (operations port) stream)
	      (emit port "~a cm" (matrix-decimals (matrix port)))
	      (with-entire-array ((* zone-scale width)
				  (* zone-scale (- bottom top)))
		(let ((*vpos* (- (* zone-scale top)))
		      (*zone-vpos* (- (* zone-scale top))))
		  (with-root (zone)
		    (clim3-ext:paint zone))))
	      (remove-clip port))))
      (push (add-object (objects port)
			"<< /Type /Page /Parent ~d 0 R /MediaBox [0 0 ~a] ~
			 /Resources ~d 0 R /Contents ~d 0 R >>"
			(page-tree port)
			(decimals (list (paper-width port) (paper-height port)))
			(resources port)
			(add-stream (objects port) (string-octets operations)
				    ""))
	    (pages port)))))

;;; Return the size that a zone with the sprawl SPRAWL has on a page with
;;; the size AVAILABLE.  It is only larger than its natural size if it is
;;; elastic, and it is never made smaller than that.
(defun size-on-page (sprawl available)
  (let ((size (clim3-sprawl:size sprawl)))
    (if (null (clim3-sprawl:max-size sprawl))
	(max size (floor available))
	size)))

;;; Call FUNCTION when ZONE has a size, and with its width and its height.
;;; A zone that is not connected is connected to PORT meanwhile.  A
;;; connected zone remains as it is on the screen.
(defun call-with-layout (function zone port)
  (when (clim3-ext:destroyed-p port)
    (error "The document of ~s is complete." port))
  (cond ((null (clim3-ext:parent zone))
	 (let ((clim3:*port* port))
	   (unwind-protect
		(progn
		  (setf (clim3-ext:parent zone) port)
		  (clim3-ext:ensure-hsprawl-valid zone)
		  (multiple-value-bind (available-width available-height)
		      (printable-size port)
		    (let* ((width (size-on-page (clim3:hsprawl zone)
						available-width))
			   (height (size-on-page
				    (clim3-ext:vsprawl-for-width zone width)
				    available-height)))
		      (clim3-ext:impose-size zone width height)
		      (layout-visible-zones zone width height)
		      (funcall function width height))))
	     (setf (clim3-ext:parent zone) nil))))
	((null (connected-port zone))
	 (error "The zone ~s has a parent, but it is not connected to a port."
		zone))
	(t
	 ;; Its window can still show boxes instead of some characters.
	 (when (clim3-fonts:wait-for-late-answers)
	   (clim3-ext:update-display (connected-port zone)))
	 (funcall function (clim3:width zone) (clim3:height zone)))))

(defun reduction (available size)
  (if (> size available) (/ available size) 1))

;;; Print ZONE on a page of its own.  If it is too large, then it is made
;;; smaller, but keeps its proportions.
(defun print-page (zone port)
  (call-with-layout
   (lambda (width height)
     (multiple-value-bind (available-width available-height)
	 (printable-size port)
       (add-page zone port width 0 height
		 (min (reduction available-width width)
		      (reduction available-height height)))))
   zone port)
  nil)

;;; Print ZONE on as many pages as its height needs.  It is made smaller
;;; only if it is too wide.  A line of text that is higher than a page is
;;; made smaller on a page of its own.
(defun print-pages (zone port)
  (call-with-layout
   (lambda (width height)
     (declare (ignore height))
     (multiple-value-bind (available-width available-height)
	 (printable-size port)
       (let ((reduction (reduction available-width width)))
	 (loop for (top bottom)
		 in (paginate zone (max 1 (floor available-height reduction)))
	       do (add-page zone port width top bottom
			    (min reduction
				 (reduction available-height
					    (- bottom top))))))))
   zone port)
  nil)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Pagination.

;;; Call FUNCTION with the top and the bottom of each of the zones that
;;; should not be divided, from top to bottom.  They are the children of a
;;; VBOX or of a VTREE, the lines of a paragraph, and of those among them
;;; and the like.  For a line of text, there is a third argument, which is
;;; true.  ZONE starts at TOP.
(defun map-over-rows (function zone &optional (top 0))
  (typecase zone
    (clim3:paragraph
     ;; The width determines all the lines, even those below a fixed height.
     (let ((height (clim3:height zone)))
       (clim3-text:map-over-lines
	(lambda (line-top line-bottom)
	  (when (< line-top height)
	    (funcall function (+ top line-top) (+ top (min line-bottom height)) t)))
	zone)))
    ((or clim3-text:text clim3-text:line)
     (clim3-ext:ensure-vsprawl-valid zone)
     (funcall function
	      top
	      (+ top (min (clim3:height zone)
			  (clim3-sprawl:size (clim3:vsprawl zone))))
	      t))
    ((or clim3-ext:scroll-mixin clim3:window clim3:scaled)
     (funcall function top (+ top (clim3:height zone))))
    ((or clim3:vbox clim3:vtree clim3-layout::node
	 clim3-ext:at-most-one-child-mixin)
     (let ((children '()))
       (clim3-ext:map-over-children (lambda (child) (push child children))
				    zone)
       (if (or (null children) (/= (clim3-ext:child-scale zone) 1))
	   (funcall function top (+ top (clim3:height zone)))
	   (loop for child
		   in (stable-sort
		       (nreverse children)
		       (lambda (a b)
			 (or (< (clim3:vpos a) (clim3:vpos b))
			     (and (= (clim3:vpos a) (clim3:vpos b))
				  (< (clim3:height a) (clim3:height b))))))
		 do (map-over-rows function child
				   (+ top (clim3:vpos child)))))))
    (t
     (funcall function top (+ top (clim3:height zone))))))

;;; Return a list of parts of ZONE, each of which is a list of the vertical
;;; positions of its top and its bottom, such that no part is higher than
;;; HEIGHT.  Together they are all of ZONE.  No row is divided, except one
;;; that is itself higher than that.  A line of text is not divided even
;;; then, because half a line can not be read, and a search would find it
;;; twice.  It is a part of its own.  ZONE must have a size.
(defun paginate (zone height)
  (check-type height (integer 1))
  (let ((parts '())
	(start 0)
	(end 0))
    (labels ((finish ()
	       (when (< start end)
		 (push (list start end) parts)
		 (setf start end)))
	     (add (bottom &optional line-p)
	       (when (> (- bottom start) height)
		 (finish))
	       (cond ((<= (- bottom start) height)
		      (setf end (max end bottom)))
		     (line-p
		      (setf end bottom)
		      (finish))
		     (t
		      (setf end (+ start height))
		      (finish)
		      (add bottom)))))
      ;; The space between two rows, for instance that of a border, is
      ;; like a row.
      (map-over-rows (lambda (top bottom &optional line-p)
		       (add top)
		       (add bottom line-p))
		     zone)
      (add (clim3:height zone))
      (finish))
    (or (nreverse parts)
	(list (list 0 0)))))
