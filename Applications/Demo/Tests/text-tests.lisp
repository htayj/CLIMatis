(cl:in-package #:clim3-demo-test)

(in-suite :text)

(define-standard-tests clim3-demo-text:text)

(defun text-zones-of-type (type)
  (find-zones-if (lambda (zone) (typep zone type))))

;;; Every cell of the table shows some text.
(test text-table
  (run-script
   'clim3-demo-text:text
   `((:call
      ,(lambda (demo)
	 (declare (ignore demo))
	 (let* ((grid (first (text-zones-of-type 'clim3:grid)))
		(cells (clim3:children grid))
		(frame (current-frame)))
	   (is (equal '(14 4) (array-dimensions cells)))
	   (loop for row from 1 below (array-dimension cells 0)
		 do (loop for column from 0 below (array-dimension cells 1)
			  for cell = (aref cells row column)
			  do (is (< (count-pixels
				     frame
				     (color-pixel
				      (clim3:rendition-background-ink
				       (clim3-ext:effective-rendition 'clim3:application-background)))
				     cell)
				    (* (clim3:width cell)
				       (clim3:height cell))))))
	   ;; There is room for all of the text.
	   (dolist (zone (text-zones-of-type 'clim3-text:text))
	     (is (<= (clim3:natural-size zone) (clim3:width zone)))))
	 nil)))))

;;; There is no ink outside the box that the measurements give, except
;;; for the baseline, and the ink reaches the left and the right edge of
;;; the box.
(test text-measurements
  (run-script
   'clim3-demo-text:text
   `((:call
      ,(lambda (demo)
	 (declare (ignore demo))
	 (let ((zones (text-zones-of-type 'clim3-demo-text::measured-text))
	       (frame (current-frame))
	       (margin clim3-demo-text::*margin*))
	   (is (= 4 (length zones)))
	   (dolist (zone zones)
	     (let* ((style (clim3-demo-text::style zone))
		    (width (clim3:text-width *script-port* style
					     (clim3-demo-text::chars zone)))
		    (height (+ 1
			       (clim3:text-style-ascent *script-port* style)
			       (clim3:text-style-descent
				*script-port* style)))
		    (outside '())
		    (columns '())
		    (inside 0))
	       (is (<= (+ width (* 2 margin)) (clim3:width zone)))
	       (is (<= (+ height (* 2 margin)) (clim3:height zone)))
	       (multiple-value-bind (hstart vstart) (zone-origin zone)
		 (multiple-value-bind (left right)
		     (clim3-demo-text::box-edges zone *script-port*)
		   (dotimes (v (clim3:height zone))
		     (dotimes (h (clim3:width zone))
		       (let ((pixel (pixel frame (+ hstart h) (+ vstart v)))
			     (column (- h margin))
			     (row (- v margin)))
			 (cond ((and (< (1- left) column right)
				     (< -1 row height))
				(when (= pixel (color-pixel clim3-demo:*ink*))
				  (incf inside))
				(unless (or (= pixel (color-pixel clim3-demo-text::*box-color*))
					    (= pixel (color-pixel clim3-demo-text::*baseline-color*)))
				  (push column columns)))
			       ((and (< -1 column width)
				     (= pixel (color-pixel clim3-demo-text::*baseline-color*)))
				nil)
			       ((/= pixel #xffffff)
				(push (list h v) outside))))))
		   (is (= left (reduce #'min columns)))
		   (is (= right (1+ (reduce #'max columns))))))
	       (is (plusp inside))
	       (is (null outside)
		   "The text in the style ~s ~s has ink at ~s."
		   (clim3:family style) (clim3:face style) outside))))
	 nil)))))

;;; The line contains as many characters as there is room for.
(defun check-text-line (demo width)
  (let* ((line (first (text-zones-of-type 'clim3-demo-text::cut-line)))
	 (style (clim3-demo-text::style line))
	 (chars (clim3-demo-text::chars line))
	 (visible (clim3-demo-text::visible-chars line *script-port*))
	 (length (length visible)))
    (is (= width (clim3-demo-text::line-width demo)))
    (is (= width (clim3:width line)))
    (is (<= (clim3:text-width *script-port* style visible) width))
    (when (< length (length chars))
      (is (> (clim3:text-width *script-port* style
			       (subseq chars 0 (1+ length)))
	     width)))
    nil))

(test text-cut
  (flet ((check (width)
	   `(:call ,(lambda (demo) (check-text-line demo width))))
	 (click (action)
	   `(:call ,(lambda (demo)
		      (declare (ignore demo))
		      (list (click-action action))))))
    (run-script
     'clim3-demo-text:text
     (append
      (list (check 240)
	    (click '(clim3-demo-text::change-width 20)) (check 260)
	    (click '(clim3-demo-text::change-width -20)) (check 240))
      (loop repeat 4
	    append (loop for width from 220 downto 40 by 20
			 collect '(:key :left)
			 collect (check width))
	    append (list '(:key :left) (check 40))
	    append (loop for width from 60 to 360 by 20
			 collect '(:key :right)
			 collect (check width))
	    append (list '(:key :right) (check 360))
	    append (loop repeat 6 collect '(:key :left))
	    append (list (click 'clim3-demo-text::next-style)
			 (check 240)))
      (list '(:key #\s) '(:key #\s) '(:key #\s) (check 240)
	    '(:snapshot "camfer"))))))

;;; The menu of styles starts at the current one.
(test text-choose-style
  (flet ((check-style (index)
	   (check (lambda (demo)
		    (let ((styles (clim3-demo-text::line-styles demo)))
		      (is (= 4 (length styles)))
		      (is (clim3:text-style-equal
			   (first styles)
			   (nth index
				(clim3-demo-text::sample-styles 14)))))))))
    (run-script
     'clim3-demo-text:text
     `(,(click-event 'clim3-demo-text::choose-style)
       (:key :down) (:key :down)
       (:snapshot "styles")
       (:key #\Return)
       ,(check-style 2)
       (:key #\c) (:key :down) (:key #\Return)
       ,(check-style 3)
       (:key #\c) (:key #\Esc)
       ,(check-style 3)))))

;;; Every glyph of the fonts that the demo uses can be rendered.
(test text-glyphs
  (loop for (foundry family face) in clim3-demo-text::*faces*
	for style = (clim3:text-style foundry family face 12)
	for font = (clim3-fonts:text-style-to-font style)
	for bad = (loop for code from 33 to 126
			for char = (code-char code)
			unless (ignore-errors
				(clim3-fonts:find-glyph font char))
			  collect char)
	do (is (null bad) "The style ~s ~s ~s has no glyphs for ~s."
	       foundry family face bad)))

;;; The length of a prefix is a number of characters.
(test text-prefix-length
  (dolist (style (clim3-demo-text::sample-styles 12))
    (let ((font (clim3-fonts:text-style-to-font style))
	  (string "abcdefghij"))
      (is (= 0 (clim3-fonts:text-prefix-length font string 0)))
      (is (= 0 (clim3-fonts:text-prefix-length font "" 100)))
      (is (= 10 (clim3-fonts:text-prefix-length font string 1000)))
      (is (< 1 (clim3-fonts:text-prefix-length font string 50) 10)))))

(test text.limits
  (check-limit 'clim3-demo-text:text '(clim3-demo-text::change-width 20)
	       '(clim3-demo-text::change-width -20) 6))
