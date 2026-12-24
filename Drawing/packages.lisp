(cl:in-package #:common-lisp-user)

(defpackage #:clim3-rendering
  (:use #:common-lisp)
  (:export
   #:outline
   #:make-outline
   #:add-edge
   #:add-polygon
   #:map-coverage
   #:polygons-outline
   #:trapezoids-outline
   #:render-trapezoids
   #:render-polygons
   #:strokes-outline))
