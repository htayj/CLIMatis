(cl:in-package #:clim3-demo-scaling)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The demo.

(defparameter *factors* '(1/2 3/4 1 5/4 3/2 2 3))

(define-demo scaling
    (;; The zone that scales the page.
     (%scaled :accessor scaled)
     ;; The scroller that shows it.
     (%scroller :accessor scroller)
     ;; A WRAP that contains the factor as a text.
     (%factor-wrap :initform (clim3:wrap) :reader factor-wrap)
     (%click-count :initform 0 :accessor click-count)
     ;; A WRAP that contains the number of clicks as a text.
     (%count-wrap :initform (clim3:wrap) :reader count-wrap))
  :title "Scaling"
  :group :graphics
  :documentation "A page that is painted with more or fewer pixels. Its gadgets still work."
  :commands (change-scale reset-scale count-click)
  :keystrokes (((#\-) (change-scale -1))
	       ((#\+) (change-scale 1))
	       ((#\=) (change-scale 1))
	       ((#\0) reset-scale)))

(defun percentage (factor)
  (format nil "~d %" (round (* 100 factor))))

(defun show-factor (demo)
  (setf (clim3:children (factor-wrap demo))
	(label (percentage (clim3:scale-factor (scaled demo))))))

(defun set-factor (demo factor)
  (setf (clim3:scale-factor (scaled demo)) factor)
  (show-factor demo))

;;; Go to the factor that is STEPS places after the current one.
(clim3:define-command change-scale (steps)
  (let* ((demo (current-demo))
	 (place (position (clim3:scale-factor (scaled demo)) *factors*)))
    (set-factor demo
		(elt *factors*
		     (max 0 (min (1- (length *factors*)) (+ place steps)))))))

(clim3:define-command reset-scale ()
  (set-factor (current-demo) 1))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The page.  Nothing in it knows that it is scaled.

(defparameter *page-width* 380)

(defparameter *text*
  "The lines of this paragraph end at the same words at every scale. Letters, lines and patterns are painted again with the pixels that there are, and not enlarged.")

(defun show-count (demo)
  (setf (clim3:children (count-wrap demo))
	(label (format nil "~d click~:p" (click-count demo)))))

(clim3:define-command count-click ()
  (let ((demo (current-demo)))
    (incf (click-count demo))
    (show-count demo)))

(defun swatch (ink)
  (clim3:brick 60 40 (clim3-gadgets:framed (clim3:opaque ink))))

(defun figures ()
  (clim3:brick
   110 40
   (clim3:bboard*
    (clim3:circle 20 20 17 :filled nil :ink *accent*)
    (clim3:circle 20 20 8 :ink (clim3:make-color 0.7 0.1 0.1))
    (clim3:arrow 45 36 100 6 :ink *ink*))))

(defun page (demo)
  (clim3:border
   14
   (clim3:hbrick
    *page-width*
    (clim3:vbox*
     (heading "A page")
     (clim3:vbrick 6)
     (clim3:paragraph *text* :style *label-style* :color *ink*)
     (clim3:vbrick 10)
     (toolbar (swatch (clim3:hatch :rising *accent*))
	      (swatch (clim3:hatch :vertical *ink* :spacing 5))
	      (figures))
     (clim3:vbrick 10)
     (toolbar (command-button "Click" 'count-click)
	      (clim3:center (count-wrap demo)))
     (clim3:vbrick 10)
     (clim3:vsnug (clim3:left (clim3-gadgets:toggle "A toggle" :value t)))
     (clim3:vbrick 10)
     (clim3:vsnug (clim3-gadgets:slider :min 0 :max 10 :value 4
					:label "A slider"))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The zone of the demo.

(defmethod make-zone ((demo scaling))
  (show-count demo)
  (setf (scaled demo)
	(clim3:scaled 1 (panel (page demo) (clim3:make-color 1 1 1))))
  (setf (scroller demo) (clim3-gadgets:scroller (scaled demo)))
  (show-factor demo)
  (clim3:border
   16
   (clim3:vbox*
    (toolbar (command-button "Smaller" '(change-scale -1))
	     (command-button "Larger" '(change-scale 1))
	     (command-button "Normal size" 'reset-scale)
	     (clim3:center (factor-wrap demo)))
    (clim3:vbrick 10)
    (scroller demo))))

(defmethod action-useful-p ((demo scaling) action)
  (let ((place (position (clim3:scale-factor (scaled demo)) *factors*)))
    (cond ((eq action 'reset-scale)
	   (/= 1 (elt *factors* place)))
	  ((and (consp action) (eq (first action) 'change-scale))
	   (< -1 (+ place (second action)) (length *factors*)))
	  (t t))))
