;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The cases.  A case is a function that is given a function that shows a
;;; zone in the window, the zone entry, and the size of the window in units.
;;; It returns the function that changes something, and as a second value NIL
;;; or a function that is called before, and that is not measured.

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
  (let ((buttons (loop repeat (* (floor width 90) (floor height 40))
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

(defun buttons (count)
  (loop repeat count
	collect (clim3-gadgets:button (clim3-text:text "Button" *style* *ink*)
				      (constantly nil))))

(defun buttons-in-a-window (width height)
  (buttons (* (floor width 90) (floor height 40))))

(defun flow-of (zones)
  (clim3:flow zones :hspacing 8 :vspacing 8))

(defun nothing-changes (show entry width height)
  (declare (ignore entry))
  (funcall show (on-white (flow-of (buttons-in-a-window width height))))
  (constantly nil))

;;; Whether such a button is dimmed depends on the application at any time.
(defun nothing-changes-for-commands (show entry width height)
  (declare (ignore entry))
  (let ((application (make-instance 'clim3:standard-application)))
    (flet ((buttons ()
	     (loop repeat (* (floor width 90) (floor height 40))
		   collect (clim3-gadgets:button
			    (clim3-text:text "Button" *style* *ink*)
			    'clim3:quit))))
      (setf clim3:*application* application
	    clim3-ext:*command-table* (clim3:command-table application)
	    clim3-ext:*input-context*
	    (list (make-instance 'clim3:input-context
		    :type (clim3:ptype 'clim3:command) :tag nil)))
      (funcall show (on-white (flow-of (buttons))))
      (constantly nil))))

;;; Classes of an application.  The first one declares nothing, the second one
;;; does, and the layout around the third one has to ask it for its size.
(defclass cell (clim3:wrap) ())

(defclass declared-cell (clim3:wrap) ())

(when (find-symbol "DECLARE-CHANGES-NOTED" '#:clim3-ext)
  (funcall (find-symbol "DECLARE-CHANGES-NOTED" '#:clim3-ext) '(declared-cell)))

(defclass measuring-cell (clim3:wrap) ())

(defmethod clim3:hsprawl ((zone measuring-cell))
  (call-next-method))

(defun cells (class)
  (loop for i below 2000
	collect (make-instance class
		  :child (clim3:brick 60 20 (clim3-text:text (format nil "~d" i)
							     *style* *ink*)))))

(defun nothing-changes-in (class)
  (lambda (show entry width height)
    (declare (ignore entry width height))
    (funcall show (on-white (flow-of (cells class))))
    (constantly nil)))

(defun one-changes-among (class)
  (lambda (show entry width height)
    (declare (ignore entry width height))
    (let* ((cells (cells class))
	   (brick (clim3:child (elt cells 700))))
      (funcall show (on-white (flow-of cells)))
      (lambda (i)
	(setf (clim3:children brick)
	      (clim3-text:text (if (evenp i) "one" "two") *style* *ink*))))))

(defun pointer-inside-a-button (show entry width height)
  (let ((buttons (buttons-in-a-window width height)))
    (funcall show (on-white (flow-of buttons)))
    (lambda (i)
      (point-at entry (elt buttons (floor (length buttons) 3))
		(if (evenp i) 2/5 3/5)))))

(defun in-scroller (zone)
  (let ((scroll (clim3:vscroll zone)))
    (values (on-white (clim3:hbox* scroll (clim3-gadgets:vscrollbar scroll)))
	    scroll)))

(defun buttons-in-a-scroller (show entry width height)
  (let ((buttons (buttons 20000))
	(visible (* (floor width 90) (floor height 60))))
    (funcall show (values (in-scroller (flow-of buttons))))
    (lambda (i)
      (point-at entry (elt buttons (mod (* i 7) visible)) 1/2))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Contents that are larger than the window.

(defun row-text (format i)
  (clim3:left (clim3-text:text (format nil format i *words*) *style* *ink*)))

(defun text-row (i)
  (clim3:wrap (row-text "~d ~a" i)))

(defun change-row (row i)
  (setf (clim3:children row) (row-text "changed ~d ~a" i)))

(defun make-vbox (count)
  (clim3:vbox (loop for i below count collect (text-row i))))

(defun make-vtree (count)
  (let ((tree (clim3:vtree)))
    (dotimes (i count tree)
      (clim3:insert-zone tree (text-row i) i))))

(defgeneric nth-row (rows n))

(defmethod nth-row ((rows clim3:vtree) n)
  (clim3:find-zone rows n))

(defmethod nth-row (rows n)
  (elt (clim3:children rows) n))

(defgeneric add-row (rows row))

(defmethod add-row ((rows clim3:vtree) row)
  (clim3:insert-zone rows row (clim3:zone-count rows)))

(defmethod add-row (rows row)
  (setf (clim3:children rows) (append (clim3:children rows) (list row))))

(defun row-changes (rows)
  (lambda (show entry width height)
    (declare (ignore entry width height))
    (funcall show (values (in-scroller rows)))
    (let ((row (nth-row rows 5)))
      (lambda (i) (change-row row i)))))

(defun row-gets-higher (rows)
  (lambda (show entry width height)
    (declare (ignore entry width height))
    (funcall show (values (in-scroller rows)))
    (let ((row (nth-row rows 5)))
      (lambda (i)
	(setf (clim3:children row)
	      (clim3:border (mod i 5) (row-text "higher ~d ~a" i)))))))

(defun row-is-added (rows)
  (lambda (show entry width height)
    (declare (ignore entry width height))
    (funcall show (values (in-scroller rows)))
    (lambda (i) (add-row rows (text-row i)))))

(defun rows-scrolled-by-a-line (rows)
  (lambda (show entry width height)
    (declare (ignore entry width height))
    (multiple-value-bind (zone scroll) (in-scroller rows)
      (funcall show zone)
      (lambda (i)
	(clim3:scroll-by-units scroll :vertical :line
			       (if (< (mod i 40) 20) 1 -1))))))

;;; What is scrolled in the cases that scroll all the time.  Each function
;;; returns a zone and the scroll zone in it.

(defun find-scroll-zone (zone)
  (when (typep zone 'clim3-ext:scroll-mixin)
    (return-from find-scroll-zone zone))
  (clim3-ext:map-over-children
   (lambda (child)
     (let ((scroll (find-scroll-zone child)))
       (unless (null scroll)
	 (return-from find-scroll-zone scroll))))
   zone)
  nil)

(defun chat-with-many-messages ()
  (let ((demo (make-instance 'clim3-demo-chat:chat)))
    (loop repeat 500
	  do (clim3-demo-chat::add-message demo))
    (let ((zone (on-white (clim3-demo::make-zone demo))))
      (values zone (find-scroll-zone zone)))))

(defun tree-with-100000-rows ()
  (in-scroller (make-vtree 100000)))

(defun flow-with-500-buttons-in-view ()
  (in-scroller (flow-of (loop for button in (buttons 3000)
			      collect (clim3:brick 180 64 button)))))

(defun scroll-back-and-forth (scroll i)
  (clim3:scroll-by-units scroll :vertical :line
			 (if (< (mod i 100) 50) 1 -1)))

(defun scrolling (contents)
  (lambda (show entry width height)
    (declare (ignore entry width height))
    (multiple-value-bind (zone scroll) (funcall contents)
      (funcall show zone)
      (clim3:scroll-to scroll 0 2000)
      (lambda (i)
	(scroll-back-and-forth scroll i)))))

;;; Each step moves another button below the pointer.
(defun scrolling-below-the-pointer (contents)
  (let ((function (scrolling contents)))
    (lambda (show entry width height)
      (prog1 (funcall function show entry width height)
	(clim3-framebuffer:update-entry entry)
	(put-pointer-in-the-middle entry width height)))))

(defun put-pointer-in-the-middle (entry width height)
  (clim3-framebuffer:handle-pointer-position
   entry (floor width 2) (floor height 2)))

(defun pointer-over-rows (rows)
  (lambda (show entry width height)
    (declare (ignore width))
    (funcall show (values (in-scroller rows)))
    (lambda (i)
      (clim3-framebuffer:handle-pointer-position
       entry 100 (mod (* 37 i) height)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Much of the window changes, or all of it.

(defun make-page (width height)
  (clim3:paragraph (with-output-to-string (stream)
		     (loop repeat (floor (* width height) 7500)
			   do (write-string *words* stream)))
		   :style *style* :color *ink*))

;;; The window system has given the window the new size before the time is
;;; measured.
(defun resized (entry width height)
  (let ((port (clim3-framebuffer:port entry)))
    (values
     (lambda (i)
       (declare (ignore i))
       (loop while (clim3-framebuffer:call-posted-function port)))
     (lambda (i)
       (clim3-framebuffer:request-window-size
	port entry (- width (* 8 (1+ (mod i 20)))) height)
       (clim3-framebuffer:wait-for-event port 1)))))

(defun buttons-in-a-resized-window (show entry width height)
  (funcall show (on-white (flow-of (buttons-in-a-window width height))))
  (resized entry width height))

(defun page-in-a-resized-window (show entry width height)
  (funcall show (on-white (make-page width height)))
  (resized entry width height))

(defun typing-in-a-long-text (show entry width height)
  (declare (ignore width height))
  (let* ((text (with-output-to-string (stream)
		 (dotimes (i 10000)
		   (format stream "~:[~%~;~]~d ~a" (zerop i) i *words*))))
	 (editor (clim3-gadgets:text-editor :value text)))
    (funcall show (on-white editor))
    (setf (clim3:focused-zone (clim3-framebuffer:zone entry)) editor)
    (let ((buffer (clim3-gadgets::buffer editor)))
      (clim3-edit:move-mark buffer (clim3-edit:point buffer) (cons 5000 20)))
    (clim3-framebuffer:handle-text-input entry "x")
    (clim3-framebuffer:update-entry entry)
    (lambda (i)
      (if (evenp i)
	  (clim3-framebuffer:handle-text-input entry "x")
	  (clim3-framebuffer:handle-key-press entry 8 0)))))

(defun make-contents (i width height)
  (if (evenp i)
      (on-white (flow-of (buttons-in-a-window width height)))
      (on-white (clim3:vbox (loop for i from i below (+ i (floor height 14))
				  collect (text-row i))))))

(defun new-contents (show entry width height)
  (declare (ignore show))
  (let ((contents nil)
	(root (clim3-framebuffer:zone entry)))
    (values (lambda (i)
	      (declare (ignore i))
	      (setf (clim3:children root) contents))
	    (lambda (i)
	      (setf contents (make-contents i width height))))))

(defun contents-seen-before (show entry width height)
  (declare (ignore show))
  (let ((contents (vector (make-contents 0 width height)
			  (make-contents 1 width height)))
	(root (clim3-framebuffer:zone entry)))
    (lambda (i)
      (setf (clim3:children root) (aref contents (mod i 2))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Many children of one zone, of which one or all are different.

(defun small-tile (i)
  (clim3:brick 24 14 (clim3:opaque (clim3:make-color (/ (mod i 7) 7) 1/2 1/4))))

(defun change-small-cell (cell i)
  (setf (clim3:child cell) (small-tile i)))

(defun small-cells (class count first)
  (loop for i from first below (+ first count)
	collect (make-instance class :child (small-tile i))))

(defun one-child-changes (count)
  (lambda (show entry width height)
    (declare (ignore entry width height))
    (let ((cells (small-cells 'cell count 0)))
      (funcall show (on-white (flow-of cells)))
      (lambda (i)
	(change-small-cell (elt cells (floor count 3)) i)))))

(defun all-children-change (count)
  (lambda (show entry width height)
    (declare (ignore entry width height))
    (let ((cells (small-cells 'clim3:wrap count 0)))
      (funcall show (on-white (flow-of cells)))
      (lambda (i)
	(loop for cell in cells
	      for n from i
	      do (change-small-cell cell n))))))

(defun all-children-are-replaced (count)
  (lambda (show entry width height)
    (declare (ignore entry width height))
    (let ((flow (flow-of (small-cells 'clim3:wrap count 0)))
	  (cells '()))
      (funcall show (on-white flow))
      (values (lambda (i)
		(declare (ignore i))
		(setf (clim3:children flow) cells))
	      (lambda (i)
		(setf cells (small-cells 'clim3:wrap count (1+ i))))))))

(defun all-children-are-reversed (count)
  (lambda (show entry width height)
    (declare (ignore entry width height))
    (let* ((cells (small-cells 'clim3:wrap count 0))
	   (flow (flow-of cells)))
      (funcall show (on-white flow))
      (lambda (i)
	(declare (ignore i))
	(setf cells (reverse cells)
	      (clim3:children flow) cells)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The list of cases.  An element is a name and either a function or a list
;;; that is a call of a function that returns one.

(defparameter *small-cases*
  '(pointer-over-buttons new-row-in-the-chat caret-in-a-page dragged-slider
    list-scrolled-by-a-line rubber-band-over-figures))

(defparameter *cases*
  `(,@(loop for name in *small-cases*
	    collect (list (string-downcase name) name))
    ("nothing-changes" nothing-changes)
    ("pointer-inside-a-button" pointer-inside-a-button)
    ,@(loop for class in '(clim3:wrap declared-cell cell measuring-cell)
	    for name = (string-downcase class)
	    collect `(,(format nil "nothing-changes-2000-~a" name)
		      (nothing-changes-in ,class))
	    collect `(,(format nil "one-changes-2000-~a" name)
		      (one-changes-among ,class)))
    ,@(loop for case in '(one-child-changes all-children-change
			  all-children-are-replaced all-children-are-reversed)
	    append (loop for count in '(2000 8000)
			 collect (list (format nil "~(~a~)-~d" case count)
				       (list case count))))
    ("20000-buttons-in-a-scroller" buttons-in-a-scroller)
    ,@(loop for (kind maker counts) in '(("vtree" make-vtree (1000 100000))
					 ("vbox" make-vbox (1000 10000 100000)))
	    append
	    (loop for (what case) in '(("a-row-changes" row-changes)
				       ("a-row-gets-higher" row-gets-higher)
				       ("a-row-is-added" row-is-added)
				       ("scrolled" rows-scrolled-by-a-line)
				       ("pointer" pointer-over-rows))
		  append
		  (loop for count in counts
			collect (list (format nil "~a-~d-~a" kind count what)
				      (list case (list maker count))))))
    ("scrolling-a-chat" (scrolling chat-with-many-messages))
    ("scrolling-100000-rows" (scrolling tree-with-100000-rows))
    ("scrolling-500-buttons" (scrolling flow-with-500-buttons-in-view))
    ("scrolling-500-buttons-below-the-pointer"
     (scrolling-below-the-pointer flow-with-500-buttons-in-view))
    ("resizing-buttons" buttons-in-a-resized-window)
    ("resizing-a-page" page-in-a-resized-window)
    ("typing-in-10000-lines" typing-in-a-long-text)
    ("new-contents" new-contents)
    ("contents-seen-before" contents-seen-before)
    ;; This one is last because it leaves an application behind.
    ("nothing-changes-for-commands" nothing-changes-for-commands)))

(defun find-case (function)
  (if (consp function)
      (destructuring-bind (case argument) function
	(funcall case (if (consp argument)
			  (funcall (first argument) (second argument))
			  argument)))
      function))
