(cl:in-package #:clim3-color)

(define-symbol-macro clim3:+black+
    (load-time-value (clim3:find-color "black" :errorp t) t))

(define-symbol-macro clim3:+white+
    (load-time-value (clim3:find-color "white" :errorp t) t))

(define-symbol-macro clim3:+gray+
    (load-time-value (clim3:find-color "gray" :errorp t) t))

(define-symbol-macro clim3:+red+
    (load-time-value (clim3:find-color "red" :errorp t) t))

(define-symbol-macro clim3:+green+
    (load-time-value (clim3:find-color "green" :errorp t) t))

(define-symbol-macro clim3:+blue+
    (load-time-value (clim3:find-color "blue" :errorp t) t))

(define-symbol-macro clim3:+yellow+
    (load-time-value (clim3:find-color "yellow" :errorp t) t))

(define-symbol-macro clim3:+cyan+
    (load-time-value (clim3:find-color "cyan" :errorp t) t))

(define-symbol-macro clim3:+magenta+
    (load-time-value (clim3:find-color "magenta" :errorp t) t))

(define-symbol-macro clim3:+orange+
    (load-time-value (clim3:find-color "orange" :errorp t) t))
