(cl:in-package #:clim3-framebuffer)

;;; The array that is being painted.
(defparameter *pixel-array* nil)

;;; Only the pixels in this area are painted.  It is not a part of the
;;; clipping region, because the clipping region has an influence on which
;;; pixel a zone gets that is thinner than a pixel.
(defparameter *damage-hstart* 0)
(defparameter *damage-vstart* 0)
(defparameter *damage-hend* most-positive-fixnum)
(defparameter *damage-vend* most-positive-fixnum)

(defclass framebuffer-port (clim3-port:clipping-port)
  ((%zone-entries :initform '() :accessor zone-entries)
   ;; Listings of the motion zones that have the port as their client, in
   ;; whatever window they are, or in none, and how many can be added before
   ;; somebody looks which ones are still needed.
   (%motion-listings :initform '() :accessor motion-listings)
   (%motion-room :initform 16 :accessor motion-room)
   (%mailbox :initform (clim3-port:make-mailbox)
	     :reader clim3-ext:event-queue)
   ;; Images that are shown with another number of pixels than they have.
   ;; Keys consist of the size, and of what IMAGE-KEY returns.
   (%scaled-images :initform (make-hash-table :test #'equal)
		   :reader scaled-images)
   ;; The most recent target of the keys, or NIL.  See the class TARGET.
   (%target :initform nil :accessor target)
   ;; The hints that are shown, or NIL.  See the class HINT-SET.
   (%hint-set :initform nil :accessor hint-set)
   ;; The last arguments of SET-CURSOR, a root zone and a shape.
   (%shown-cursor :initform '(nil . nil) :accessor shown-cursor)
   ;; The threads that run the event loop, the one that has done so for
   ;; the longest time first.  See ENTER-EVENT-LOOP.
   (%runners :initform '() :accessor runners)
   (%baton :initform (make-baton) :reader baton)
   ;; The threads that run the event loop and did not take their turn when
   ;; the oldest event was theirs, the events that wait for threads that
   ;; were not there, as lists of a thread and its events, the oldest
   ;; first, and the thread for which the others wait with the time since
   ;; when they do.  See CLAIMABLE-P.
   (%away :initform '() :accessor away)
   (%set-aside :initform '() :accessor set-aside)
   (%stall :initform nil :accessor stall)
   (%away-lock :initform (bt:make-lock "CLIM3 away") :reader away-lock)
   (%loop-lock :initform (bt:make-lock "CLIM3 event loop") :reader loop-lock)
   ;; The time at which the event loop last asked for an event.
   (%last-poll :initform 0 :accessor last-poll)))

;;; The ports to tell when a font has been found late.
(defvar *ports* (make-hash-table :test #'eq :weakness :key :synchronized t))

(defmethod initialize-instance :after ((port framebuffer-port) &key)
  (setf (gethash port *ports*) t))
