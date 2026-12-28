(cl:in-package #:clim3-demo-test)

(in-suite :core)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; A demo for testing the application.

(defclass gem-zone (clim3:pile clim3:presentation) ())

(defmethod clim3:highlight ((zone gem-zone)) nil)

(defmethod clim3:unhighlight ((zone gem-zone)) nil)

(clim3-demo:define-demo probe
    ((%gem-zone :accessor gem-zone)
     (%acquired :initform '() :accessor acquired))
  :title "Probe"
  :group :layout
  :documentation "A demo for testing."
  :commands (acquire signal-error break-zones)
  :keystrokes (((#\a) (acquire clim3:?))
	       ((#\f) signal-error)
	       ((#\b) break-zones)))

(clim3:define-command acquire ((number integer))
  (push number (acquired (clim3-demo:current-demo))))

(clim3:define-command signal-error ()
  (error "This command~%always fails."))

(defclass bad-zone (clim3:opaque) ())

(defmethod clim3-ext:paint ((zone bad-zone))
  (error "This zone can not be painted."))

(clim3:define-command break-zones ()
  (setf (clim3:children (gem-zone (clim3-demo:current-demo)))
	(list (make-instance 'bad-zone :color (clim3:make-color 1 0 0)))))

(defmethod clim3-demo:make-zone ((demo probe))
  (setf (gem-zone demo)
	(make-instance 'gem-zone
	  :gem 42
	  :children (list (clim3:opaque (clim3:make-color 1 0 0)))))
  (clim3:hbox* (clim3:hbrick 100 (gem-zone demo)) (clim3:sponge)))

(clim3-demo:define-demo unfinished () :group :games)

(setf clim3-demo:*demos*
      (remove 'probe (remove 'unfinished clim3-demo:*demos*)))

(defmacro with-probe-demos (() &body body)
  `(let ((clim3-demo:*demos*
	   (append clim3-demo:*demos* '(probe unfinished))))
     ,@body))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Input.

;;; Moving the pointer across a clickable zone that is not active must
;;; not change the button handler.
(test inactive-clickable
  (run-script 'probe
	      `((:move 50 300)
		(:call ,(lambda (demo)
			  (declare (ignore demo))
			  (is (eq clim3:*button-handler*
				  clim3:*null-button-handler*))
			  nil))
		(:move 300 300)
		(:press 1)
		(:release 1)
		(:call ,(lambda (demo)
			  (declare (ignore demo))
			  (is (eq clim3:*button-handler*
				  clim3:*null-button-handler*))
			  nil)))))

(test argument-by-clicking
  (run-script 'probe
	      `((:key #\a)
		(:click 50 300)
		(:call ,(lambda (demo)
			  (is (equal '(42) (acquired demo)))
			  nil)))))

;;; Escape gives up acquiring an argument, and otherwise does nothing.
(test escape
  (run-script 'probe
	      `((:key #\a)
		(:key #\f)
		(:key #\Esc)
		(:call ,(lambda (demo)
			  (is (typep demo 'probe))
			  (is (null (acquired demo)))
			  (is (= 1 (length clim3-ext:*input-context*)))
			  (is (typep (clim3:input-context-type
				      (first clim3-ext:*input-context*))
				     'clim3:command-type))
			  nil))
		(:key #\Esc)
		(:key #\Esc)
		(:call ,(lambda (demo) (is (typep demo 'probe)) nil))
		(:key :left :meta)
		(:call ,(lambda (demo) (is (null demo)) nil)))))

(test letter-does-not-quit
  (is (eq :end-of-script
	  (nth-value 1 (run-script nil '((:key #\q) (:key #\Esc)))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The launcher.

(test launcher
  (run-script nil
	      `((:snapshot "900x640")
		(:call ,(lambda (demo)
			  (is (null demo))
			  (dolist (name clim3-demo:*demos*)
			    (is (typep (find-action-zone
					`(clim3-demo:start ,name))
				       'clim3-gadgets:button)))
			  nil))
		(:resize 320 240)
		(:snapshot "320x240")
		(:resize 1600 1000)
		(:snapshot "1600x1000")
		(:resize 0 0)
		(:resize 1 1))))

(test probe-launch
  (with-probe-demos ()
    (check-launch 'probe)
    (check-sizes 'probe)))

;;; A button only acts if it is released where it was pressed.
(test change-of-mind
  (run-script 'probe
	      `((:call ,(lambda (demo)
			  (declare (ignore demo))
			  (let ((there (cons :move
					     (rest (click-action
						    'clim3-demo:back)))))
			    `(,there (:press 1) (:move 300 300) (:release 1)
			      (:move 300 300) (:press 1) ,there (:release 1)
			      ,there (:press 1) (:move 300 300) ,there))))
		(:call ,(lambda (demo) (is (typep demo 'probe)) nil))
		(:release 1)
		(:call ,(lambda (demo) (is (null demo)) nil)))))

(test back-button
  (run-script 'probe
	      `((:call ,(lambda (demo)
			  (is (typep demo 'probe))
			  (list (click-action 'clim3-demo:back))))
		(:call ,(lambda (demo) (is (null demo)) nil)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Leaving the application.

(defun check-exit (name &rest events)
  (let ((port nil))
    (is (null (nth-value 1 (run-script
			    name
			    `((:call ,(lambda (demo)
					(declare (ignore demo))
					(setf port *script-port*)
					nil))
			      ,@events)))))
    (is (null (clim3-framebuffer:zone-entries port)))))

(test quit-key (check-exit nil '(:key #\q :control)))

(test quit-button
  (check-exit nil `(:call ,(lambda (demo)
			     (declare (ignore demo))
			     (list (click-action 'clim3-demo:quit))))))

(test close-launcher (check-exit nil '(:close)))

(test close-demo (check-exit 'probe '(:move 50 300) '(:close)))

(test close-while-acquiring (check-exit 'probe '(:key #\a) '(:close)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Errors.

(defun run-with-errors (name events)
  (let ((*error-output* (make-broadcast-stream)))
    (nth-value 1 (run-script name events :catch-errors t))))

(test error-in-command
  (is (eq :end-of-script
	  (run-with-errors
	   'probe
	   `((:key #\f)
	     (:snapshot "error")
	     (:key #\a)
	     (:click 50 300)
	     (:call ,(lambda (demo)
		       (is (equal '(42) (acquired demo)))
		       nil)))))))

(test error-in-zone
  (is (eq :end-of-script
	  (run-with-errors
	   'probe
	   `((:key #\b)
	     (:call ,(lambda (demo) (is (null demo)) nil)))))))

(test error-in-start
  (with-probe-demos ()
    (is (eq :end-of-script
	    (run-with-errors
	     nil
	     `((:call ,(lambda (demo)
			 (declare (ignore demo))
			 (list (click-action
				'(clim3-demo:start unfinished)))))
	       (:call ,(lambda (demo) (is (null demo)) nil))))))))

(test errors-reach-the-tests
  (signals error (run-script 'probe '((:key #\f)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; A command that is given up.

(defun check-header (string)
  (check (lambda (demo)
	   (declare (ignore demo))
	   (is (equal string
		      (clim3-text:chars
		       (first (zones-inside
			       (clim3-demo::message clim3:*application*)
			       'clim3-text:text))))))))

(test given-up-by-escape
  (run-script 'probe
	      `((:key #\a)
		,(check-header "A demo for testing.")
		(:key #\Esc)
		,(check-header "Acquire was given up.")
		(:key #\a)
		(:click 50 300)
		(:key #\Esc)
		(:call ,(lambda (demo) (is (equal '(42) (acquired demo))) nil)))))

(test finished-command-is-not-given-up
  (run-script 'probe
	      `((:key #\a)
		(:click 50 300)
		(:key #\Esc)
		,(check-header "A demo for testing."))))

;;; What a command said goes away with the next command.
(test message-goes-with-the-next-command
  (run-script 'clim3-demo-boxes:boxes
	      `(,@(loop repeat 5 collect '(:key #\-))
		,(check-header "There is no box left.")
		(:key #\+)
		,(check-header "Zones that lay out other zones."))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The check for text that is too low.

(defvar *zone-with-text*)

(clim3-demo:define-demo with-text ()
  :title "Text"
  :group :layout
  :documentation "A demo that shows any zone.")

(defmethod clim3-demo:make-zone ((demo with-text))
  *zone-with-text*)

(setf clim3-demo:*demos* (remove 'with-text clim3-demo:*demos*))

(defun some-text ()
  (clim3-demo::label "Some text"))

(defun some-lines (count)
  (clim3:vbox (loop repeat count collect (clim3:vsnug (some-text)))))

;;; Return the texts that the check finds while ZONE is shown.
(defun pressed-texts (zone &rest arguments)
  (let ((clim3-demo:*demos* (append clim3-demo:*demos* '(with-text)))
	(*zone-with-text* zone)
	(result '()))
    (apply #'run-script 'with-text
	   `((:call ,(lambda (demo)
		       (declare (ignore demo))
		       (setf result (mapcar #'clim3-ext:zone-copy-text
					    (pressed-zones)))
		       nil)))
	   arguments)
    result))

(test text-with-enough-height
  (is (null (pressed-texts (clim3:top-left (some-text)))))
  (is (null (pressed-texts (clim3:top-left (clim3:scaled 2 (some-text))))))
  (is (null (pressed-texts (clim3:top (clim3:vbrick 40 (some-text))))))
  (is (null (pressed-texts (clim3:top (clim3:vbrick 0 (some-text)))))
      "Whoever wants no height gets none."))

(test text-that-is-too-low
  (is (equal '("Some text")
	     (pressed-texts (clim3:top (clim3:vbrick 8 (some-text))))))
  (is (equal '("Some text")
	     (pressed-texts
	      (clim3:top
	       (clim3:vbrick 20 (clim3:vbox* (clim3:vbrick 20)
					     (clim3:vframe 0 14 nil
							   (some-text)))))))
      "The text has no height at all.")
  (is (equal '("Some text")
	     (pressed-texts
	      (clim3:top (clim3:vbrick 8 (clim3:scaled 2 (some-text))))))))

;;; The zone of the text has its height, but one around it does not.
(test text-that-is-cut-off
  (is (equal '("Some text")
	     (pressed-texts
	      (clim3:top (clim3:vbrick 8 (clim3:top (some-text)))))))
  (is (plusp (length (pressed-texts
		      (clim3:top (clim3:vbrick 50 (some-lines 10))))))))

;;; What is outside a view can be scrolled to, but in the view a text can still
;;; be too low.
(test text-in-a-view
  (is (null (pressed-texts
	     (clim3:top (clim3:vbrick 50 (clim3:vscroll (some-lines 10)))))))
  (is (equal '("Some text")
	     (pressed-texts
	      (clim3:vscroll (clim3:vbox* (clim3:vbrick 8 (some-text))
					  (some-lines 100)))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Pages that scroll in a low window.

;;; Return the names of the demos whose pages scroll, and NIL for the launcher.
(defun low-pages ()
  (cons nil (remove-if (lambda (name)
			 (null (clim3-demo:page-height
				(clim3-demo::demo-prototype name))))
		       clim3-demo:*demos*)))

(defun page-view ()
  (clim3-demo::page-view (clim3-demo::page clim3:*application*)))

(defun page-position ()
  (clim3-ext:scroll-position (page-view) :vertical))

(defun page-limit ()
  (clim3-ext:scroll-limit (page-view) :vertical))

(defun page-bar-width ()
  (clim3:width (clim3-demo::page-bar (clim3-demo::page clim3:*application*))))

(defun check-page (function)
  (check (lambda (demo) (declare (ignore demo)) (funcall function))))

(test low-pages-scroll
  (is (= 12 (length (low-pages))))
  (dolist (name (low-pages))
    (run-script name
		`(,(check-page (lambda ()
				 (is (zerop (page-position)))
				 (is (plusp (page-limit)))
				 (is (plusp (page-bar-width)))))
		  (:move 100 150)
		  ,@(loop repeat 60 collect '(:press 5))
		  ,(check-page (lambda ()
				 (is (= (page-limit) (page-position))
				     "The end of ~a is not in view." name)))
		  (:snapshot "low-window-end")
		  (:resize 900 640)
		  ,(check-page (lambda ()
				 (is (zerop (page-position)))
				 (is (zerop (page-bar-width))))))
		:width 320 :height 240)))

(test high-pages-do-not-scroll
  (dolist (name (low-pages))
    (run-script name
		`((:key :page-down)
		  ,(check-page (lambda ()
				 (is (zerop (page-limit)))
				 (is (zerop (page-bar-width)))
				 (is (= 900 (clim3:width (page-view))))
				 (is (= (clim3:height (page-view))
					(clim3:height (clim3:children
						       (page-view)))))))))))

(test page-keys
  (dolist (name '(nil clim3-demo-boxes:boxes))
    (run-script name
		`((:key :page-down)
		  ,(check-page (lambda () (is (plusp (page-position)))))
		  ,@(loop repeat 9 collect '(:key :page-down))
		  ,(check-page (lambda () (is (= (page-limit) (page-position)))))
		  ,@(loop repeat 9 collect '(:key :page-up))
		  ,(check-page (lambda () (is (zerop (page-position))))))
		:width 320 :height 240)))

;;; What gets the focus comes into view.
(test tab-in-a-low-window
  (let ((positions '()))
    (run-script nil
		(loop repeat (length clim3-demo:*demos*)
		      collect '(:key #\Tab)
		      collect (check-page
			       (lambda ()
				 (let* ((zone (clim3:focused-zone
					       (clim3-ext:root-zone (page-view))))
					(vpos (nth-value 1 (zone-origin zone))))
				   (push (page-position) positions)
				   (is (<= 0 vpos (+ vpos (clim3:height zone))
					   240))))))
		:width 320 :height 240)
    (is (some #'plusp positions))))

;;; The arrow keys are for the tiles, also if the page could move.
(test arrow-keys-in-a-low-window
  (let ((*commands-run* '()))
    (run-script 'clim3-demo-fifteen:fifteen
		`((:key :up) (:key :down)
		  ,(check-page (lambda () (is (zerop (page-position))))))
		:width 320 :height 240)
    (is (member 'clim3-demo-fifteen::slide *commands-run*))))
