(cl:in-package #:common-lisp-user)

(defpackage #:clim3-rendering
  (:use #:common-lisp)
  (:export
   #:outline
   #:make-outline
   #:add-edge
   #:add-polygon
   #:map-coverage
   #:path-outline
   #:stroke-outline
   #:polygons-outline
   #:polygons-path
   #:trapezoids-path
   #:outline-extent
   #:map-stroke-polygons
   #:aligned-lines
   #:align-path
   #:path-with-dot-p
   #:visible-line-style
   #:*line-alignment*
   #:*half-down-p*
   #:scale-line-style
   #:*default-line-style*
   #:render-outline
   #:render-trapezoids
   #:render-polygons))
