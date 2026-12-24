(cl:in-package #:clim3-demo-colors)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The demo.

;;; The mixer has one level for each component of a translucent color.
;;; A level is an integer between 0 and *MAXIMUM-LEVEL*.
(defparameter *maximum-level* 10)

(defparameter *components*
  '((:red "Red") (:green "Green") (:blue "Blue") (:opacity "Opacity")))

(define-demo colors
    ((%levels :initform (list :red 9 :green 5 :blue 1 :opacity 7)
	      :reader levels)
     ;; For each component, a slider and a WRAP that contains the level as
     ;; a text.
     (%mixer-parts :initform '() :accessor mixer-parts)
     ;; A WRAP that contains a zone with the mixed color.
     (%mixture :initform (clim3:wrap) :reader mixture)
     ;; The colored squares that overlap.
     (%layers :initform '() :accessor layers))
  :title "Colors"
  :group :graphics
  :documentation "Opaque and translucent zones, zones with a mask, and a color mixer."
  :commands (step-level set-level rotate-depths)
  :keystrokes (((#\r) (step-level :red 1))
	       ((#\R) (step-level :red -1))
	       ((#\g) (step-level :green 1))
	       ((#\G) (step-level :green -1))
	       ((#\b) (step-level :blue 1))
	       ((#\B) (step-level :blue -1))
	       ((#\o) (step-level :opacity 1))
	       ((#\O) (step-level :opacity -1))
	       ((#\d) rotate-depths)))

(defun section (title zone)
  (clim3:vbox* (heading title) (clim3:vbrick 6) zone (clim3:sponge)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Opaque swatches.

(defparameter *swatch-colors*
  (loop for (red green blue) in '((0.75 0.15 0.15) (0.9 0.5 0.1)
				  (0.95 0.85 0.2) (0.3 0.65 0.25)
				  (0.1 0.6 0.6) (0.2 0.35 0.75)
				  (0.5 0.25 0.65) (0.35 0.35 0.35))
	collect (clim3:make-color red green blue)))

(defun swatches-zone ()
  (clim3:vbrick
   48
   (clim3:hbox
    (loop for color in *swatch-colors*
	  collect (clim3:opaque color)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Overlapping zones.

(defun place (zone hpos vpos width height depth)
  (let ((brick (clim3:brick width height zone)))
    (setf (clim3:hpos brick) hpos
	  (clim3:vpos brick) vpos
	  (clim3:depth brick) depth)
    brick))

(defun make-layers ()
  (loop for (red green blue hpos vpos depth) in '((0.9 0.1 0.1 20 20 30)
						  (0.1 0.7 0.2 70 50 20)
						  (0.1 0.2 0.9 40 90 10))
	collect (place (clim3:translucent
			(clim3:make-color red green blue) 0.6)
		       hpos vpos 110 90 depth)))

;;; The squares are on top of a white background, and there is a
;;; lighter and a darker stripe on top of the squares.
(defun overlap-zone (layers)
  (clim3:brick
   200 200
   (clim3:bboard
    (list* (place (clim3:opaque (clim3:make-color 1 1 1)) 0 0 200 200 1000)
	   (place (clim3:lighten 0.5) 0 60 200 16 2)
	   (place (clim3:darken 0.5) 0 116 200 16 1)
	   layers))))

(clim3:define-command rotate-depths ()
  (let* ((layers (layers (current-demo)))
	 (depths (mapcar #'clim3:depth layers)))
    (loop for layer in layers
	  for depth in (append (rest depths) (list (first depths)))
	  do (setf (clim3:depth layer) depth))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Zones with a mask.

(defparameter *icon-names* '(:left :up :down :right :speaker))

(defun icons-zone ()
  (let ((rows (loop for size in '(24 40 64)
		    for font = (clim3-icons:make-icons size)
		    collect (clim3:hbox
			     (loop for name in *icon-names*
				   for color in *swatch-colors*
				   collect (clim3:center
					    (clim3:masked
					     color
					     (clim3-icons:find-icon
					      font name))))))))
    (clim3:vsnug (panel (clim3:border 6 (clim3:vbox rows))
		  (clim3:make-color 1 1 1)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The mixer.

(defun level (demo component)
  (getf (levels demo) component))

(defun (setf level) (new-level demo component)
  (setf (getf (slot-value demo '%levels) component) new-level))

(defun fraction (demo component)
  (/ (level demo component) *maximum-level*))

(defun update-mixer (demo)
  (loop for (component slider wrap) in (mixer-parts demo)
	do (setf (clim3-gadgets:value slider) (level demo component))
	   (setf (clim3:children wrap)
		 (clim3:center
		  (label (format nil "~d %"
				 (round (* 100 (fraction demo component))))))))
  (setf (clim3:children (mixture demo))
	(clim3:translucent
	 (clim3:make-color (fraction demo :red)
			   (fraction demo :green)
			   (fraction demo :blue))
	 (fraction demo :opacity))))

(defun change-level (demo component new-level)
  (setf (level demo component) (max 0 (min *maximum-level* new-level)))
  (update-mixer demo))

(clim3:define-command step-level (component amount)
  (let ((demo (current-demo)))
    (change-level demo component (+ (level demo component) amount))))

(clim3:define-command set-level (component (level integer))
  (change-level (current-demo) component level))

;;; The mixture changes while the bar is being dragged, and the command
;;; is executed when the button is released.
(defun level-slider (demo component)
  (clim3-gadgets:slider
   :min 0 :max *maximum-level* :step 1 :value (level demo component)
   :on-drag (lambda (slider level)
	      (declare (ignore slider))
	      (change-level demo component level))
   :on-change `(set-level ,component clim3:?)))

(defun mixer-row (component title slider wrap)
  (clim3:vbox*
   (clim3:vbrick
    36
    (clim3:hbox*
     (clim3:hbrick 68 (clim3:left (label title)))
     (clim3:hbrick 32 (command-button "-" `(step-level ,component -1)))
     (clim3:hbrick 56 wrap)
     (clim3:hbrick 32 (command-button "+" `(step-level ,component 1)))
     (clim3:sponge)))
   (clim3:vbrick 4)
   slider))

;;; The left half of the mixture is on top of white, and the right half
;;; is on top of black.
(defun mixture-zone (demo)
  (let ((background (clim3:hbox*
		     (clim3:opaque (clim3:make-color 1 1 1))
		     (clim3:opaque (clim3:make-color 0 0 0)))))
    (setf (clim3:depth background) 1000)
    (clim3:brick 188 70 (clim3:pile* (mixture demo) background))))

(defun mixer-zone (demo)
  (setf (mixer-parts demo)
	(loop for (component) in *components*
	      collect (list component (level-slider demo component)
			    (clim3:wrap))))
  (update-mixer demo)
  (clim3:vbox
   (append (loop for (component title) in *components*
		 for (nil slider wrap) in (mixer-parts demo)
		 collect (mixer-row component title slider wrap)
		 collect (clim3:vbrick 8))
	   (list (clim3:vsnug (clim3:left (mixture-zone demo)))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The zone of the demo.

(defmethod make-zone ((demo colors))
  (setf (layers demo) (make-layers))
  (clim3:border
   20
   (clim3:vbox*
    (clim3:vsnug (section "Opaque" (swatches-zone)))
    (clim3:vbrick 20)
    (clim3:hbox*
     (section "Translucent, lighten, darken"
	      (clim3:vbox*
	       (clim3:vsnug (clim3:left (overlap-zone (layers demo))))
	       (clim3:vbrick 10)
	       (toolbar (command-button "Rotate depths" 'rotate-depths))))
     (clim3:hbrick 24)
     (section "Masked" (icons-zone))
     (clim3:hbrick 24)
     (section "Mixer" (mixer-zone demo))))))
