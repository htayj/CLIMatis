;;; nix develop .#ccl -c ccl -n -b -l scripts/ccl-smoke.lisp
(require :asdf)

(asdf:initialize-source-registry
 `(:source-registry
   (:tree ,(uiop:pathname-parent-directory-pathname
	    (uiop:pathname-directory-pathname *load-truename*)))
   :inherit-configuration))

(asdf:load-system "clim3-application")
(asdf:load-system "clim3-framebuffer")
(asdf:load-system "clim3-inspect")

;;; A live style stays interned for EQUAL keys, but the keys must not
;;; keep discarded styles alive. Leave the creating frame before the GC.
(defun make-temporary-styles ()
  (dotimes (i 1000)
    (clim3:make-text-style :sans :roman (+ 1000 i))))

(let* ((clim3-text-style::*text-styles*
         (clim3-runtime:make-shared-table #'equal :weakness :value))
       (live (clim3:make-text-style (copy-seq "Example") :roman 12)))
  (make-temporary-styles)
  (trivial-garbage:gc :full t)
  (assert (eq live (clim3:make-text-style (copy-seq "Example") :roman 12)))
  (let ((count (hash-table-count clim3-text-style::*text-styles*)))
    (assert (<= 1 count 10))
    (format t "~&Weak EQUAL styles: ~D remaining, live style shared: PASS~%" count)))

(let ((counter (clim3-zone::make-counter)))
  (dotimes (i 100)
    (assert (= i (clim3-zone::count-up counter)))))

;;; Paint two rows of different heights. Check every pixel, including
;;; the new boundary when the scale changes.
(let* ((left (clim3:opaque (clim3:make-color 1 0 0)))
       (right (clim3:opaque (clim3:make-color 0 0 1)))
       (top (clim3:hbox* (clim3:brick 13 7 left) (clim3:brick 18 7 right)))
       (bottom (clim3:brick 31 12 (clim3:opaque (clim3:make-color 0 1 0))))
       (picture (clim3:vbox* top bottom)))
  (loop for scale from 1 to 3
	for pixels = (clim3:zone-pixels picture :scale scale)
	do (assert (equal (array-dimensions pixels) (list (* 19 scale) (* 31 scale))))
	   (dotimes (row (* 19 scale))
	     (dotimes (column (* 31 scale))
	       (assert (= (aref pixels row column)
			  (cond ((>= row (* 7 scale)) #xff00ff00)
				((>= column (* 13 scale)) #xff0000ff)
				(t #xffff0000))))))
	   (assert (null (clim3-ext:parent picture))))
  (format t "~&Offscreen ARGB, scales 1 through 3: PASS~%"))

(let ((accent (code-char #x301)))
  (assert (clim3-characters:combining-p accent))
  (assert (= 230 (clim3-characters:combining-class accent)))
  (assert (string= (clim3-characters:normalized-pair #\e accent) (string (code-char #xe9))))
  (assert (clim3-characters:break-allowed-p (code-char #x4e00) (code-char #x4e8c))))

(let* ((paragraph (clim3:paragraph "CLIM3"))
       (stream (clim3:make-text-output-stream paragraph)))
  (write-string " on CCL" stream)
  (finish-output stream)
  (let* ((pixels (clim3:zone-pixels paragraph))
	 (ink (loop for i below (array-total-size pixels)
		    count (plusp (row-major-aref pixels i)))))
    (assert (< 0 ink (array-total-size pixels)))
    (format t "~&Paragraph ~S, ~D pixels with ink: PASS~%" (array-dimensions pixels) ink)))

;;; The update visits slots by location. Description slots can be unbound;
;;; state and shared slots must survive.
(defclass sample-zone (clim3:opaque)
  ((state :initform (list 1) :reader sample-state)
   (value :initarg :value :reader sample-value)
   (shared :initform :shared :allocation :class)))

(clim3-ext:declare-changes-noted '(sample-zone))

(let* ((zone (make-instance 'sample-zone :color clim3:+red+))
       (holder (clim3:wrap zone))
       (state (sample-state zone)))
  (assert (eq zone (clim3:update holder (make-instance 'sample-zone
					 :color clim3:+blue+ :value :new))))
  (assert (eq state (sample-state zone)))
  (assert (eq :new (sample-value zone)))
  (assert (eq :shared (slot-value zone 'shared)))
  (assert (= (aref (clim3:zone-pixels holder :width 1 :height 1) 0 0) #xff0000ff))
  (clim3:update holder (make-instance 'sample-zone :color clim3:+red+))
  (assert (not (slot-boundp zone 'value)))
  (assert (clim3-ext:methods-noted-p zone #'clim3-ext:paint))
  (assert (eq :known (clim3-paint::zone-kind zone)))
  (let ((method (defmethod clim3-ext:paint ((object sample-zone))
		  (declare (ignore object))
		  (clim3:paint-opaque clim3:+blue+))))
    (unwind-protect
	 (progn
	   (assert (not (clim3-ext:methods-noted-p zone #'clim3-ext:paint)))
	   (assert (eq :unknown (clim3-paint::zone-kind zone))))
      (remove-method #'clim3-ext:paint method)))
  (assert (eq :known (clim3-paint::zone-kind zone)))
  (format t "~&Slot update and method invalidation: PASS~%"))

(uiop:quit 0)
