(require :asdf)

(asdf:initialize-source-registry
 `(:source-registry
   (:tree ,(uiop:pathname-parent-directory-pathname
	    (uiop:pathname-directory-pathname *load-truename*)))
   :inherit-configuration))

(let ((*standard-output* (make-broadcast-stream))
      (*error-output* (make-broadcast-stream)))
  (handler-bind ((warning #'muffle-warning))
    (dolist (system '("clim3-sdl" "clim3-gadgets-default" "clim3-demo"))
      (asdf:load-system system))))

(when (equal (uiop:getenv "CLIM3_MEASURE_STAGE") "build")
  (uiop:quit 0))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The time and the memory that each part of a repaint takes.

(defparameter *parts*
  '((:layout clim3-port:layout-visible-zones)
    (:skeleton clim3-framebuffer::build-visible-hierarchy
     clim3-framebuffer::visible-hierarchy-unchanged-p
     clim3-framebuffer::find-damage)
    (:painting clim3-framebuffer::paint-visible-area
     clim3-framebuffer::paint-damage)
    (:handing-over clim3-framebuffer:present
     clim3-framebuffer::present-damage)))

;;; Maps the name of a part to a list of microseconds and bytes.
(defvar *costs* (make-hash-table))

(defvar *inside-p* nil)

(defun microseconds ()
  (multiple-value-bind (seconds nanoseconds)
      (sb-unix:clock-gettime sb-unix:clock-monotonic)
    (+ (* 1000000 seconds) (/ nanoseconds 1000d0))))

(defun call-measured (part function arguments)
  (if *inside-p*
      (apply function arguments)
      (let ((*inside-p* t)
	    (start (microseconds))
	    (bytes (sb-ext:get-bytes-consed)))
	(multiple-value-prog1 (apply function arguments)
	  (let ((cost (gethash part *costs* (list 0 0))))
	    (setf (gethash part *costs*)
		  (list (+ (first cost) (- (microseconds) start))
			(+ (second cost)
			   (- (sb-ext:get-bytes-consed) bytes)))))))))

(sb-ext:without-package-locks
  (loop for (part . names) in *parts*
	do (loop for name in names
		 do (when (fboundp name)
		      (let ((part part))
			(sb-int:encapsulate
			 name 'measure
			 (lambda (function &rest arguments)
			   (call-measured part function arguments))))))))

(defun median (list)
  (elt (sort (copy-list list) #'<) (floor (length list) 2)))

(defparameter *seconds-per-case* 1)

;;; Call CHANGE with 0, 1, and so on, and update the window each time.  Return
;;; the medians for each part, and then those for the entire update.
(defun measure (entry change)
  (let ((samples '())
	(names (mapcar #'first *parts*)))
    (flet ((run (i)
	     (funcall change i)
	     (clrhash *costs*)
	     (let ((start (microseconds))
		   (bytes (sb-ext:get-bytes-consed)))
	       (clim3-framebuffer:update-entry entry)
	       (append (loop for name in names
			     collect (gethash name *costs* (list 0 0)))
		       (list (list (- (microseconds) start)
				   (- (sb-ext:get-bytes-consed) bytes)))))))
      (sb-ext:gc :full t)
      (dotimes (i 3)
	(run i))
      (loop with end = (+ (microseconds) (* 1000000 *seconds-per-case*))
	    for i from 3
	    while (or (< (length samples) 5) (< (microseconds) end))
	    do (push (run i) samples)))
    (loop for column from 0 to (length names)
	  collect (loop for kind in (list #'first #'second)
			collect (median (loop for sample in samples
					      collect (funcall kind (elt sample column))))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The cases.  A case is a function that is given a function that shows a
;;; zone in the window, the zone entry, and the size of the window in units.
;;; It returns the function that changes something.

(defparameter *ink* (clim3:make-color 0 0 0))
(defparameter *style* (clim3:text-style :free :sans :roman 12))
(defparameter *words* "The quick brown fox jumps over the lazy dog near the river bank. ")

(defun on-white (zone)
  (let ((background (clim3:opaque (clim3:make-color 1 1 1))))
    (setf (clim3:depth background) 1000)
    (clim3:pile* zone background)))

(defun point-at (entry zone fraction)
  (let ((hpos (* fraction (clim3:width zone)))
	(vpos (/ (clim3:height zone) 2)))
    (loop for parent = (clim3-ext:parent zone)
	  while (clim3:zone-p parent)
	  do (incf hpos (clim3:hpos zone))
	     (incf vpos (clim3:vpos zone))
	     (setf zone parent))
    (let ((scale (clim3-framebuffer:window-scale entry)))
      (clim3-framebuffer:handle-pointer-position
       entry (floor (* scale hpos)) (floor (* scale vpos))))))

(defun pointer-over-buttons (show entry width height)
  (let* ((buttons (loop repeat (* (floor width 90) (floor height 40))
			collect (clim3-gadgets:button
				 (clim3-text:text "Button" *style* *ink*)
				 (constantly nil)))))
    (funcall show (on-white (clim3:flow buttons :hspacing 8 :vspacing 8)))
    (lambda (i)
      (point-at entry (elt buttons (mod (* i 7) (length buttons))) 1/2))))

(defun new-row-in-the-chat (show entry width height)
  (declare (ignore entry width height))
  (let ((demo (make-instance 'clim3-demo-chat:chat)))
    (loop repeat 500
	  do (clim3-demo-chat::add-message demo))
    (funcall show (on-white (clim3-demo::make-zone demo)))
    (lambda (i)
      (declare (ignore i))
      (clim3-demo-chat::add-message demo))))

(defun caret-in-a-page (show entry width height)
  (declare (ignore entry))
  (let ((caret (clim3:brick 2 16))
	(text (with-output-to-string (stream)
		(loop repeat (floor (* width height) 7500)
		      do (write-string *words* stream)))))
    (setf (clim3:hpos caret) 200
	  (clim3:vpos caret) 200
	  (clim3:depth caret) -10)
    (funcall show (on-white
		   (clim3:pile* (clim3:bboard* caret)
				(clim3:paragraph text :style *style* :color *ink*))))
    (lambda (i)
      (setf (clim3:children caret) (if (evenp i) (clim3:opaque *ink*) nil)))))

(defun dragged-slider (show entry width height)
  (declare (ignore width))
  (let ((sliders (loop repeat (floor height 40)
		       collect (clim3-gadgets:slider :min 0 :max 1000 :value 0))))
    (funcall show
	     (on-white
	      (clim3:vbox (loop for slider in sliders
				collect (clim3:border
					 6 (clim3-gadgets:labelled
					    slider "A label" :side :left))))))
    (let ((slider (elt sliders 3)))
      (point-at entry slider 1/2)
      (clim3-framebuffer:handle-button-press entry 1 0)
      (lambda (i)
	(point-at entry slider (/ (+ 40 (mod i 20)) 100))))))

(defun list-scrolled-by-a-line (show entry width height)
  (declare (ignore entry width height))
  (let* ((rows (clim3:vbox (loop for i below 1000
				 collect (clim3:left
					  (clim3-text:text
					   (format nil "~d ~a" i *words*)
					   *style* *ink*)))))
	 (scroll (clim3:vscroll rows)))
    (funcall show (on-white (clim3:hbox* scroll (clim3-gadgets:vscrollbar scroll))))
    (lambda (i)
      (clim3:scroll-by-units scroll :vertical :line (if (< (mod i 40) 20) 1 -1)))))

(defun rubber-band-over-figures (show entry width height)
  (declare (ignore entry))
  (let* ((state (sb-ext:seed-random-state 1))
	 (figures (loop for i below 1000
			for x = (random (- width 40) state)
			for y = (random (- height 40) state)
			collect (ecase (mod i 3)
				  (0 (clim3:line x y (+ x 40) (+ y 25)))
				  (1 (clim3:circle (+ x 15) (+ y 15) 12 :ink *ink*))
				  (2 (clim3:rectangle x y (+ x 30) (+ y 20)
						      :filled nil)))))
	 (overlay (clim3:bboard '())))
    (setf (clim3:depth overlay) -10)
    (funcall show (on-white (clim3:pile* overlay (clim3:bboard figures))))
    (lambda (i)
      (setf (clim3:children overlay)
	    (list (clim3:rectangle 100 100 (+ 250 (mod (* 5 i) 100))
				   (+ 200 (mod (* 3 i) 100)) :filled nil))))))

(defparameter *cases*
  '(pointer-over-buttons new-row-in-the-chat caret-in-a-page dragged-slider
    list-scrolled-by-a-line rubber-band-over-figures))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The windows.

(defun set-display-scale (scale)
  (let ((output (string-trim '(#\Newline)
			     (uiop:run-program
			      "swaymsg -t get_outputs -r | jq -r '.[0].name'"
			      :output :string))))
    (uiop:run-program (list "swaymsg" "-q" "output" output
			    "resolution" (if (= scale 2) "5120x2880" "5120x1440")
			    "scale" (princ-to-string scale)))))

(defun settle (port entry width height scale)
  (loop repeat 200
	until (and (= scale (clim3-framebuffer:window-scale entry))
		   (= (* scale width) (clim3-framebuffer:width entry))
		   (= (* scale height) (clim3-framebuffer:height entry)))
	do (clim3-framebuffer:request-window-size port entry width height)
	   (clim3:process-events port :timeout 1/20)
	finally (format t "~&The window is ~d by ~d at the scale ~a.~%"
			(clim3-framebuffer:width entry)
			(clim3-framebuffer:height entry)
			(clim3-framebuffer:window-scale entry))))

(defun print-row (name costs)
  (format t "~&~26a~{ ~{~9,2f ~7d~}~}~%" (string-downcase name)
	  (loop for (microseconds bytes) in costs
		collect (list (/ microseconds 1000) (round bytes 1024))))
  (finish-output))

(defun measure-every-case ()
  (dolist (scale '(1 2))
    (set-display-scale scale)
    (loop for (width height) in (if (= scale 2)
				    '((900 640) (2560 1440))
				    '((900 640) (2560 1440) (5120 1440)))
	  do (let* ((port (clim3:make-port :sdl))
		    (root (clim3:wrap (clim3:brick width height)))
		    (clim3:*port* port))
	       (clim3:connect root port)
	       (let ((entry (clim3-framebuffer:find-zone-entry port root)))
		 (flet ((show (zone)
			  (setf (clim3:children root) zone)
			  (clim3-framebuffer:update-entry entry)))
		   (settle port entry width height scale)
		   (format t "~26a~{ ~17@a~}~%" "ms and KB"
			   (append (mapcar #'first *parts*) '(:total)))
		   (dolist (case *cases*)
		     (print-row case
				(measure entry (funcall case #'show entry width height)))
		     (clim3-framebuffer:handle-button-release entry 1 0))))
	       (clim3:disconnect root port)
	       (clim3:destroy-port port)))))

(handler-bind ((error (lambda (condition)
			(format t "~&~a~%" condition)
			(sb-debug:print-backtrace :count 30 :stream *standard-output*)
			(uiop:quit 1))))
  (measure-every-case))
(uiop:quit 0)
