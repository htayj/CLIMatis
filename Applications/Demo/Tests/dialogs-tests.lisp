(cl:in-package #:clim3-demo-test)

(in-suite :dialogs)

(define-standard-tests clim3-demo-dialogs:dialogs)

(defun check-dialog (open-p)
  (check (lambda (demo)
	   (declare (ignore demo))
	   (is (eq open-p (not (null clim3-application::*dialog*)))))))

;;; Check the most recent note, and how many there are.
(defun check-note (count text size levels day)
  (check (lambda (demo)
	   (let ((note (first (clim3-demo-dialogs::notes demo))))
	     (is (= count (length (clim3-demo-dialogs::notes demo))))
	     (is (equal text (clim3-demo-dialogs::text note)))
	     (is (eq size (clim3-demo-dialogs::size note)))
	     (is (equal levels (clim3-demo-dialogs::levels-of-color
				(clim3-demo-dialogs::color note))))
	     (is (eql day (clim3-demo-dialogs::day note)))))))

(test dialogs.defaults
  (run-script
   'clim3-demo-dialogs:dialogs
   `(,(click-event 'clim3-demo-dialogs::add-note)
     ,(check-dialog t)
     (:snapshot "dialog")
     ;; The text is missing.
     (:key #\Return)
     ,(check-dialog t)
     ,@(type-events "Milk")
     (:key #\Return)
     ,(check-dialog nil)
     ,(check-note 2 "Milk" :small '(9 8 4) nil))))

(test dialogs.every-field
  (run-script
   'clim3-demo-dialogs:dialogs
   `(,(click-event 'clim3-demo-dialogs::add-note)
     ,@(type-events "Milk")
     (:key #\Tab)
     (:key :down)
     ;; The sliders for red and for blue.
     (:key #\Tab)
     (:key :left)
     (:key #\Tab)
     (:key #\Tab)
     (:key :right)
     (:key #\Tab)
     (:key #\Space)
     (:snapshot "urgent")
     ;; Now the day is missing.
     (:key #\Return)
     ,(check-dialog t)
     ,@(type-events "24")
     (:key #\Return)
     ,(check-dialog nil)
     ,(check-note 2 "Milk" :large '(8 8 5) 24))))

(test dialogs.cancel
  (run-script
   'clim3-demo-dialogs:dialogs
   `(,(click-event 'clim3-demo-dialogs::add-note)
     ,@(type-events "Milk")
     (:key #\Esc)
     ,(check-dialog nil)
     ,(check-note 1 "Water the plants" :small '(9 8 4) nil))))

;;; The dialog does the same wherever it is.
(test dialogs.places
  (loop for (place) in clim3-demo-dialogs::*places*
	do (let ((place place))
	     (run-script
	      'clim3-demo-dialogs:dialogs
	      `(,(check (lambda (demo)
			  (setf (clim3-demo-dialogs::place demo) place)))
		,(click-event 'clim3-demo-dialogs::add-note)
		,(check-dialog t)
		,@(type-events "Milk")
		(:key #\Return)
		,(check-dialog nil)
		,(check-note 2 "Milk" :small '(9 8 4) nil)
		;; No key gets lost.
		(:key #\n)
		,(check-dialog t)
		(:key #\Esc)
		,(check-dialog nil)
		,(check-note 2 "Milk" :small '(9 8 4) nil))))))
