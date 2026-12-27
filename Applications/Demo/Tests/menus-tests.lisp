(cl:in-package #:clim3-demo-test)

(in-suite :menus)

(define-standard-tests clim3-demo-menus:menus)

(defun document-names (demo)
  (mapcar #'clim3-demo-menus::name (clim3-demo-menus::documents demo)))

(defun check-documents (&rest names)
  (check (lambda (demo) (is (equal names (document-names demo))))))

;;; Return a list of events that press and release the right button on the
;;; text STRING.
(defun menu-on-text (string)
  (list `(:call ,(lambda (demo)
		   (declare (ignore demo))
		   (list (list* :move
				(rest (click-on (first (find-texts string))))))))
	'(:press 3) '(:release 3)))

(test menus.bar
  (run-script
   'clim3-demo-menus:menus
   `(,(check-documents "Letter" "Budget" "Plan" "Recipe")
     ,(click-text "Sort")
     (:snapshot "bar")
     ,(click-text "By name")
     ,(check-documents "Budget" "Letter" "Plan" "Recipe")
     ;; With the keyboard, from the first menu to the second one.
     ,(click-text "Document")
     (:key :right) (:key :down) (:key #\Return)
     ,(check-documents "Plan" "Budget" "Recipe" "Letter")
     ,(click-text "Document")
     ,(click-text "New")
     ,(check-documents "Plan" "Budget" "Recipe" "Letter" "New 1")
     ;; The command asks for a document.
     ,(click-text "Document")
     ,(click-text "Copy")
     ,(click-text "Plan")
     ,(check-documents "Plan" "Budget" "Recipe" "Letter" "New 1" "Plan copy"))))

(defun check-color (name color)
  (check (lambda (demo)
	   (is (eq color
		   (clim3-demo-menus::color
		    (find name (clim3-demo-menus::documents demo)
			  :key #'clim3-demo-menus::name :test #'string=)))))))

(test menus.context-menu
  (run-script
   'clim3-demo-menus:menus
   `(,@(menu-on-text "Budget")
     (:key :down) (:key :down) (:key :right)
     (:snapshot "context-menu")
     (:key #\r)
     (:key #\Return)
     ,(check-color "Budget" :red)
     ;; A press outside only closes the menu.
     ,@(menu-on-text "Plan")
     (:click 850 600)
     ,(check-documents "Letter" "Budget" "Plan" "Recipe")
     ;; Submenus of the bar.
     ,(click-text "Document")
     ,(click-text "Color")
     ,(click-text "Other")
     (:snapshot "submenus")
     ,(click-text "Blue")
     ,(click-text "Letter")
     ,(check-color "Letter" :blue))))

(test menus.documents-below-the-window-can-be-reached
  (run-script
   'clim3-demo-menus:menus
   `((:snapshot "low-window")
     ,@(scrollbar-events :vertical))
   :height 200))

(test menus.notification
  (run-script
   'clim3-demo-menus:menus
   `(,@(menu-on-text "Budget")
     ,(click-text "Delete")
     (:snapshot "notification")
     ;; Nothing behind the question reacts.
     (:click 850 20)
     ,(click-text "Letter")
     (:key #\n)
     ,(check-documents "Letter" "Budget" "Plan" "Recipe")
     ,(click-text "Keep")
     ,(check-documents "Letter" "Budget" "Plan" "Recipe")
     ;; The return key stands for the harmless choice.
     ,@(menu-on-text "Budget")
     ,(click-text "Delete")
     (:key #\Return)
     ,(check-documents "Letter" "Budget" "Plan" "Recipe")
     ,@(menu-on-text "Budget")
     ,(click-text "Delete")
     (:key #\Tab) (:key #\Tab)
     (:snapshot "notification-focus")
     (:key #\Return)
     ,(check-documents "Letter" "Plan" "Recipe")
     (:key #\d)
     ,(click-text "Plan")
     ,(click-text "Keep")
     ,(click-text "Document")
     ,(click-text "Delete all")
     (:key #\Esc)
     ,(check-documents "Letter" "Plan" "Recipe")
     ,(click-text "Document")
     ,(click-text "Delete all")
     ,(click-text "Delete")
     ,(check-documents)
     ;; What needs a document can not be chosen now.
     ,(click-text "Document")
     (:snapshot "disabled")
     ,(click-text "Copy")
     (:key #\Esc)
     ,(check-documents)
     ,(click-text "Help")
     ,(click-text "About")
     (:snapshot "about")
     (:key #\Return))))

(test menus.question
  (loop for (width height) in '((900 640) (5120 1440))
	do (run-script
	    'clim3-demo-menus:menus
	    `((:key #\d)
	      (:snapshot ,(format nil "question-~d" width))
	      ,(check (lambda (demo)
			(declare (ignore demo))
			(let ((text (first (zones-inside (question-pane)
							  'clim3-text:text))))
			  (is (not (null text)))
			  (unless (null text)
			    (is (< (nth-value 1 (zone-origin text)) 120))))))
	      (:key #\Esc)
	      ,(check-header "Delete Document was given up."))
	    :width width :height height)))

(test menus.keys-move-the-view
  (run-script 'clim3-demo-menus:menus
	      `(,@(loop repeat 60 collect '(:key #\n))
		,@(view-key-events))
	      :height 300))

(defun document-frame-pixel (demo)
  (let ((zone (first (zones-inside (clim3-demo-menus::documents-wrap demo)
				   'clim3:presentation))))
    (multiple-value-call #'pixel (current-frame) (zone-origin zone 1 1))))

;;; A click changes nothing, and the pointer lights the document up.
(test menus.click-on-a-document
  (let ((before nil))
    (run-script
     'clim3-demo-menus:menus
     `((:move 850 600)
       ,(check (lambda (demo) (setf before (document-frame-pixel demo))))
       ,(click-text "Letter")
       ,(check (lambda (demo) (is (/= before (document-frame-pixel demo)))))
       (:snapshot "hover")
       ,(click-text "Letter")
       ,(check-documents "Letter" "Budget" "Plan" "Recipe")
       ,(check-header "Letter is yellow.  The right button shows its menu.")))))

(test menus.copies-have-names-of-their-own
  (run-script
   'clim3-demo-menus:menus
   `(,@(loop repeat 3
	     append `(,(click-text "Document") ,(click-text "Copy")
		      ,(click-text "Plan")))
     ,(check-documents "Letter" "Budget" "Plan" "Recipe"
		       "Plan copy" "Plan copy 2" "Plan copy 3"))))

;;; The question goes away when it has been answered, also while the dialog
;;; is there.
(test menus.no-question-behind-the-dialog
  (run-script
   'clim3-demo-menus:menus
   `((:key #\d)
     ,(check-request-line "Delete Document: choose a document")
     ,(click-text "Budget")
     ,(check-text "Keep")
     ,(check-request-line "")
     (:snapshot "dialog-without-question"))))
