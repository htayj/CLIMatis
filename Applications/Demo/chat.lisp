(cl:in-package #:clim3-demo-chat)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The demo.

;;; The number of messages that are kept.
(defparameter *scrollback* 2000)

;;; The numbers of messages per second to choose from.
(defparameter *rates* #(1 2 5 10 20 50 100 200 500 1000 2000))

(define-demo chat
    ((%scroller :initform (make-instance 'follow-scroll
			    :children (selectable-rows))
		:reader follower)
     ;; An index into *RATES*.
     (%rate-index :initform 5 :accessor rate-index)
     (%random-state :initform (clim3-runtime:seed-random-state 1)
		    :reader message-random-state)
     ;; The thread that has messages added, or NIL when paused.
     (%producer :initform nil :accessor producer)
     ;; The field for what the user has to say.
     (%message-field :accessor message-field)
     ;; A WRAP that contains what the button for pausing does.
     (%pause-wrap :initform (clim3:wrap) :reader pause-wrap))
  :title "Chat"
  :group :live
  :page-width 1000
  :documentation "Scroll up to stop the messages from moving."
  :commands (change-speed pause
	     view-lines view-pages view-oldest jump-to-bottom)
  :keystrokes (((:up) (view-lines -1))
	       ((:down) (view-lines 1))
	       ((:page-up) (view-pages -1))
	       ((:page-down) (view-pages 1))
	       ((:home) view-oldest)
	       ((:end) jump-to-bottom)
	       ((#\+) (change-speed 1))
	       ((#\=) (change-speed 1))
	       ((#\-) (change-speed -1))
	       ((#\Space) pause)))

(defun rate (demo)
  (elt *rates* (rate-index demo)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generating messages.

(defparameter *nicknames*
  #("mossgrid" "quillfin" "tarnhopper" "zebulox" "wickerjay" "plumbline9"
    "ondafel" "krillwave" "sootsprite" "vexmarrow" "duskpail" "hexturnip"
    "ravelin_" "ogglethorn" "brineloop" "cindermoth" "yarrowbit" "fenwhistle"
    "lintgoblin" "umberkite" "jotterfox" "nimbusk" "palegrout" "thimblerig"))

(defparameter *subjects*
  #("the build" "my kettle" "that parser" "the night bus" "the new layout"
    "this keyboard" "the third patch" "our bot" "the moon" "the old server"
    "the scroll position" "everyone's clock"))

(defparameter *verbs*
  #("keeps restarting" "finally works" "makes a strange noise"
    "is slower than yesterday" "needs a second look" "ate my configuration"
    "looks better in green" "forgot what day it is" "is on fire again"
    "passed all the tests"))

(defparameter *endings*
  #("" "" "" " :)" ", as usual" ", or is it just me?" ", don't ask me why"
    ", and I have been staring at it for so long that I no longer remember
what it was supposed to do in the first place"
    ", but only when somebody is watching, which makes it rather difficult
to show to anybody else"
    ". Has anyone else seen that?"))

(defparameter *short-lines*
  #("hello all" "brb" "what?" "no idea" "+1" "good point" "same here"
    "let me check" "lunch" "haha" "who moved the topic?" "back" "ok, fixed"))

(defun pick (vector random-state)
  (elt vector (random (length vector) random-state)))

(defun random-text (random-state)
  (if (zerop (random 3 random-state))
      (pick *short-lines* random-state)
      (substitute #\Space #\Newline
		  (concatenate 'string
			       (pick *subjects* random-state) " "
			       (pick *verbs* random-state)
			       (pick *endings* random-state)))))

;;; The colors are dark enough to be read on white, and neighbors in
;;; this list are easy to tell apart.
(defparameter *nickname-colors*
  (loop for (red green blue)
	  in '((0.75 0.1 0.1) (0.05 0.45 0.15) (0.1 0.25 0.75) (0.6 0.35 0.0)
	       (0.5 0.1 0.6) (0.0 0.45 0.5) (0.75 0.1 0.45) (0.35 0.4 0.05))
	collect (clim3:make-color red green blue)))

(defun nickname-color (index)
  (elt *nickname-colors* (mod index (length *nickname-colors*))))

(defun time-of-day ()
  (multiple-value-bind (second minute hour) (get-decoded-time)
    (format nil "~2,'0d:~2,'0d:~2,'0d" hour minute second)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; A zone that shows the time and the text of a message.

(defparameter *nickname-style* (clim3:text-style :free :sans :bold 12))

(defparameter *time-color* (clim3:make-color 0.5 0.5 0.55))

(defparameter *left-margin* 8)

(defparameter *time-width* 80)

(defparameter *right-margin* 8)

(defparameter *smallest-text-width* 60)

(defclass message-row (clim3:wrap)
  ((%paragraph :initarg :paragraph :reader paragraph)))

(defmethod clim3-ext:slot-roles append ((row message-row))
  '((%paragraph :description)))

;;; The user can mark the text of a message, which starts with the name.
(defmethod clim3-ext:output-content ((row message-row))
  (paragraph row))

(defun make-row (time nickname color text)
  (let ((paragraph (clim3:paragraph "" :style *label-style* :color *ink*
				       :line-spacing 2)))
    (flet ((add (string style color)
	     (clim3-ext:append-text paragraph string 0 (length string)
				    style color)))
      (add nickname *nickname-style* color)
      (add ": " *nickname-style* color)
      (add text *label-style* *ink*))
    (make-instance 'message-row
      :paragraph paragraph
      :children
      (clim3:hbox*
       (clim3:hbrick *left-margin*)
       (clim3:hbrick *time-width*
		     (clim3:top-left
		      (clim3-text:text time *label-style* *time-color*)))
       ;; The texts are aligned whatever the words are.
       (clim3:hframe *smallest-text-width* *smallest-text-width* nil
		     paragraph)
       (clim3:hbrick *right-margin*)))))

(defun make-message (demo)
  (let* ((random-state (message-random-state demo))
	 (index (random (length *nicknames*) random-state)))
    (make-row (time-of-day)
	      (elt *nicknames* index)
	      (nickname-color index)
	      (random-text random-state))))

(defun append-message (demo row)
  (let ((scroller (follower demo)))
    (append-row scroller row)
    (loop while (> (clim3:zone-count (rows-of scroller)) *scrollback*)
	  do (remove-oldest-row scroller))))

(defun add-message (demo)
  (append-message demo (make-message demo)))

;;; Add what the user has typed, and show it.
(defun say (demo text)
  (unless (string= text "")
    (setf (following-p (follower demo)) t)
    (append-message demo (make-row (time-of-day) "you" *accent* text))
    (setf (clim3-gadgets:value (message-field demo)) "")))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The thread, and the commands that control it.

(defun show-pause-button (demo)
  (setf (clim3:children (pause-wrap demo))
	(label (if (null (producer demo)) "Continue" "Pause"))))

(defmethod stop-activity ((demo chat))
  (unless (null (producer demo))
    (stop-producer (producer demo))
    (setf (producer demo) nil))
  (show-pause-button demo))

(defun show-rate (demo)
  (show-state (format nil "~:[Paused, ~;~]~d message~:p per second.  ~a"
		      (producer demo) (rate demo)
		      (documentation 'chat 'type))))

(defmethod start-activity ((demo chat))
  (stop-activity demo)
  (let ((rate (rate demo))
	(random-state (clim3-runtime:seed-random-state 2)))
    (setf (producer demo)
	  (start-producer (lambda () (/ (random 2.0 random-state) rate))
			  (lambda () (add-message demo))))
    (show-pause-button demo)
    (show-rate demo)))

(clim3:define-command change-speed ((steps integer))
  (let ((demo (current-demo)))
    (setf (rate-index demo)
	  (max 0 (min (1- (length *rates*)) (+ (rate-index demo) steps))))
    (if (null (producer demo))
	(show-rate demo)
	(start-activity demo))))

;;; Stop the messages, or let them continue if they are stopped.
(clim3:define-command pause ()
  (let ((demo (current-demo)))
    (cond ((null (producer demo))
	   (start-activity demo))
	  (t
	   (stop-activity demo)
	   (show-rate demo)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The zone of the demo.

(defmethod make-zone ((demo chat))
  (show-pause-button demo)
  (setf (message-field demo)
	(clim3-gadgets:text-field
	 :prompt "Say something"
	 :on-activate (lambda (field text)
			(declare (ignore field))
			(say demo text))))
  (clim3:border
   16
   (clim3:vbox*
    (toolbar (command-button "Slower" '(change-speed -1))
	     (command-button "Faster" '(change-speed 1))
	     (command-button (clim3:hbrick 70 (clim3:center (pause-wrap demo)))
			     'pause :key "Space")
	     (command-button "Oldest message" 'view-oldest)
	     (command-button "Page up" '(view-pages -1))
	     (command-button "Page down" '(view-pages 1)))
    (clim3:vbrick 12)
    (follow-zone (follower demo) "message")
    (clim3:vbrick 8)
    (message-field demo))))

(defmethod action-useful-p ((demo chat) action)
  (cond ((and (consp action) (eq (first action) 'change-speed))
	 (< -1 (+ (rate-index demo) (second action)) (length *rates*)))
	(t t)))
