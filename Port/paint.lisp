(cl:in-package #:clim3-port)

;;; The parameter INK of the functions below is an instance of the class
;;; CLIM3:INK.

(defgeneric clim3-ext:paint-pixel (port r g b alpha))

;;; PIXELS is an array of the type CLIM3-COLOR:IMAGE-ARRAY.
(defgeneric clim3-ext:paint-image (port pixels))

(defgeneric clim3-ext:paint-mask (port mask ink))

(defgeneric clim3-ext:paint-rectangle (port ink))

(defgeneric clim3-ext:paint-text (port text text-style ink))

(defgeneric clim3-ext:paint-trapezoids (port trapezoids ink))

(defgeneric clim3-ext:paint-polygons (port polygons ink))

(defgeneric clim3-ext:paint-paths (port paths ink stroke-width))

(defun clim3:paint-pixel (r g b alpha)
  (clim3-ext:paint-pixel clim3:*port* r g b alpha))

(defun clim3:paint-image (pixels)
  (clim3-ext:paint-image clim3:*port*
			 (clim3-color:ensure-image-array pixels)))

(defun clim3:paint-mask (mask ink)
  (clim3-ext:paint-mask clim3:*port* mask ink))

(defun clim3:paint-rectangle (ink)
  (clim3-ext:paint-rectangle clim3:*port* ink))

(defun clim3:paint-opaque (color)
  (clim3:paint-rectangle color))

(defun clim3:paint-translucent (color opacity)
  (clim3:paint-rectangle (clim3:make-pixel color opacity)))

(defun clim3:paint-text (text text-style ink)
  (clim3-ext:paint-text clim3:*port* text text-style ink))

(defun clim3:paint-trapezoids (trapezoids ink)
  (clim3-ext:paint-trapezoids clim3:*port* trapezoids ink))

(defun clim3:paint-polygons (polygons ink)
  (clim3-ext:paint-polygons clim3:*port* polygons ink))

(defun clim3:paint-paths (paths ink stroke-width)
  (clim3-ext:paint-paths clim3:*port* paths ink stroke-width))
