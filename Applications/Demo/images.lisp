(cl:in-package #:clim3-demo-images)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The demo.

;;; The possible sizes in pixels of the details of the images.
(defparameter *minimum-grain* 5)

(defparameter *maximum-grain* 40)

(define-demo images
    ((%grain :initform 20 :accessor grain)
     ;; For each pattern, a list of the WRAPs that contain an image of
     ;; it.
     (%image-wraps :initform '() :accessor image-wraps))
  :title "Images"
  :group :graphics
  :page-width 860
  :page-height 470
  :documentation "Generated images, some with transparent pixels, on two backgrounds."
  :commands (finer coarser)
  :keystrokes (((#\+) coarser)
	       ((#\=) coarser)
	       ((#\-) finer)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generating images.

(defparameter *image-size* 140)

;;; Return a square array, the elements of which are the values of
;;; calling FUNCTION with a horizontal and a vertical position.
(defun make-pixels (function)
  (let ((pixels (make-array (list *image-size* *image-size*))))
    (dotimes (vpos *image-size* pixels)
      (dotimes (hpos *image-size*)
	(setf (aref pixels vpos hpos) (funcall function hpos vpos))))))

;;; Red varies horizontally and blue varies vertically, in steps of
;;; GRAIN pixels.
(defun gradient (grain)
  (flet ((level (position)
	   (/ (* grain (floor position grain)) (float *image-size* 1d0))))
    (make-pixels
     (lambda (hpos vpos)
       (clim3:make-pixel
	(clim3:make-color (level hpos) 0.4d0 (level vpos)) 1d0)))))

;;; The squares are opaque, half transparent, and fully transparent.
(defun checkerboard (grain)
  (let* ((color (clim3:make-color 0.85d0 0.3d0 0.1d0))
	 (pixels (vector (clim3:make-pixel color 1d0)
			 (clim3:make-pixel color 0.5d0)
			 (clim3:make-pixel color 0d0))))
    (make-pixels
     (lambda (hpos vpos)
       (aref pixels (mod (+ (floor hpos grain) (floor vpos grain)) 3))))))

;;; The opacity varies smoothly with the distance to the center.
(defun rings (grain)
  (let ((color (clim3:make-color 0.1d0 0.55d0 0.3d0))
	(center (/ (1- *image-size*) 2d0)))
    (make-pixels
     (lambda (hpos vpos)
       (let ((distance (sqrt (+ (expt (- hpos center) 2)
				(expt (- vpos center) 2)))))
	 (clim3:make-pixel
	  color (/ (1+ (cos (/ (* pi distance) grain))) 2)))))))

(defparameter *patterns*
  '((gradient "Gradient") (checkerboard "Checkerboard") (rings "Rings")))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Commands.

(defun update-images (demo)
  (loop for (pattern) in *patterns*
	for wraps in (image-wraps demo)
	for pixels = (funcall pattern (grain demo))
	do (loop for wrap in wraps
		 do (setf (clim3:children wrap) (clim3:image pixels)))))

(defun change-grain (grain)
  (let ((demo (current-demo)))
    (when (<= *minimum-grain* grain *maximum-grain*)
      (setf (grain demo) grain)
      (update-images demo))))

(clim3:define-command finer ()
  (change-grain (/ (grain (current-demo)) 2)))

(clim3:define-command coarser ()
  (change-grain (* (grain (current-demo)) 2)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The zone of the demo.

(defparameter *background-colors*
  (list (clim3:make-color 1 1 1) (clim3:make-color 0.15 0.15 0.35)))

(defun pattern-zone (title wraps)
  (clim3:vbox
   (cons (heading title)
	 (loop for wrap in wraps
	       for color in *background-colors*
	       collect (clim3:vbrick 6)
	       collect (clim3:vsnug
			(clim3:left
			 (panel (clim3:border 16 wrap) color)))))))

(defmethod make-zone ((demo images))
  (setf (image-wraps demo)
	(loop repeat (length *patterns*)
	      collect (loop repeat (length *background-colors*)
			    collect (clim3:wrap))))
  (update-images demo)
  (clim3:border
   20
   (clim3:vbox*
    (clim3:hbox
     (loop for (nil title) in *patterns*
	   for wraps in (image-wraps demo)
	   for first = t then nil
	   unless first
	     collect (clim3:hbrick 24)
	   collect (pattern-zone title wraps)))
    (clim3:vbrick 12)
    (toolbar (command-button "Finer" 'finer)
	     (command-button "Coarser" 'coarser))
    (clim3:sponge))))

(defmethod action-useful-p ((demo images) action)
  (case action
    (finer (>= (grain demo) (* 2 *minimum-grain*)))
    (coarser (<= (* 2 (grain demo)) *maximum-grain*))
    (t t)))
