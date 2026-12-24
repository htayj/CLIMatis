(cl:in-package #:clim3-demo-chat)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The demo.

;;; The number of messages that are kept.
(defparameter *scrollback* 2000)

;;; The numbers of messages per second to choose from.
(defparameter *rates* #(1 2 5 10 20 50 100 200 500 1000 2000))

(define-demo chat
    ((%scroller :initform (make-instance 'follow-scroll) :reader follower)
     ;; An index into *RATES*.
     (%rate-index :initform 5 :accessor rate-index)
     (%random-state :initform (sb-ext:seed-random-state 1)
		    :reader message-random-state)
     ;; The thread that has messages added, or NIL when paused.
     (%producer :initform nil :accessor producer))
  :title "Chat"
  :group :live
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
;;; A zone that shows a message in three columns.

(defparameter *nickname-style* (clim3:text-style :free :sans :bold 12))

(defparameter *time-color* (clim3:make-color 0.5 0.5 0.55))

(defparameter *time-position* 8)

(defparameter *nickname-position* 88)

(defparameter *text-position* 196)

(defparameter *right-margin* 8)

;;; The text is never cut into lines narrower than this.
(defparameter *smallest-text-width* 60)

(defclass message-row (clim3:standard-zone clim3-ext:atomic-mixin)
  ((%time :initarg :time :reader message-time)
   (%nickname :initarg :nickname :reader nickname)
   (%color :initarg :color :reader color)
   (%text :initarg :text :reader text)
   (%lines :initform '() :accessor lines))
  (:default-initargs :hsprawl (clim3-sprawl:sprawl 0 0 0)
		     :vsprawl (clim3-sprawl:sprawl 0 0 0)))

(defmethod fit-row ((row message-row) width)
  (setf (lines row)
	(wrap-lines clim3:*port* *label-style* (text row)
		    (max *smallest-text-width*
			 (- width *text-position* *right-margin*))))
  (set-row-size row width
		(* (length (lines row))
		   (line-height clim3:*port* *label-style*))))

(defmethod clim3-ext:appearance ((row message-row))
  (lines row))

(defmethod clim3-ext:paint ((row message-row))
  (clim3:with-position (*time-position* 0)
    (clim3:paint-text (message-time row) *label-style* *time-color*))
  (clim3:with-position (*nickname-position* 0)
    (clim3:paint-text (nickname row) *nickname-style* (color row)))
  (clim3:with-position (*text-position* 0)
    (paint-lines (lines row) *label-style* *ink*)))

(defun make-message (demo)
  (let* ((random-state (message-random-state demo))
	 (index (random (length *nicknames*) random-state)))
    (make-instance 'message-row
      :time (time-of-day)
      :nickname (elt *nicknames* index)
      :color (nickname-color index)
      :text (random-text random-state))))

(defun add-message (demo)
  (let ((scroller (follower demo)))
    (append-row scroller (make-message demo))
    (loop while (> (clim3:zone-count (rows-of scroller)) *scrollback*)
	  do (remove-oldest-row scroller))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The thread, and the commands that control it.

(defmethod stop-activity ((demo chat))
  (unless (null (producer demo))
    (stop-producer (producer demo))
    (setf (producer demo) nil)))

(defmethod start-activity ((demo chat))
  (stop-activity demo)
  (let ((rate (rate demo))
	(random-state (sb-ext:seed-random-state 2)))
    (setf (producer demo)
	  (start-producer (lambda () (/ (random 2.0 random-state) rate))
			  (lambda () (add-message demo))))
    (show-message (format nil "~d message~:p per second.  ~a"
			  rate (documentation 'chat 'type)))))

(clim3:define-command change-speed ((steps integer))
  (let ((demo (current-demo)))
    (setf (rate-index demo)
	  (max 0 (min (1- (length *rates*)) (+ (rate-index demo) steps))))
    (start-activity demo)))

;;; Stop the messages, or let them continue if they are stopped.
(clim3:define-command pause ()
  (let ((demo (current-demo)))
    (cond ((null (producer demo))
	   (start-activity demo))
	  (t
	   (stop-activity demo)
	   (show-message "Paused.")))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The zone of the demo.

(defmethod make-zone ((demo chat))
  (clim3:border
   16
   (clim3:vbox*
    (toolbar (command-button "Slower" '(change-speed -1))
	     (command-button "Faster" '(change-speed 1))
	     (command-button "Pause or continue" 'pause)
	     (command-button "Oldest message" 'view-oldest)
	     (command-button "Page up" '(view-pages -1))
	     (command-button "Page down" '(view-pages 1)))
    (clim3:vbrick 12)
    (follow-zone (follower demo) "message"))))
