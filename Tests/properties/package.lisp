(cl:defpackage #:clim3-properties
  (:use #:common-lisp)
  ;; mallet:suppress unused-imported-symbols -- the other files use them
  (:import-from #:check-it
                #:generator #:generate #:shrink #:def-genex-macro
                #:tuple #:chain #:*size* #:*list-size*)
  (:export #:defproperty #:holds #:discard #:classify #:define-regression
           #:replay #:run-properties #:main #:property-violation
           #:check-property #:deep-budget-p
           #:define-planted-defect #:call-original #:with-planted-defect
           #:check-planted-defects
           #:define-generator #:define-descriptor #:realize #:valid-descriptor-p
           #:frequency #:gen-integer-in #:gen-member #:gen-natural #:gen-boolean))

(cl:in-package #:clim3-properties)

(5am:def-suite :clim3.properties)

(macrolet ((define-module-suites (&rest modules)
             `(progn
                ,@(loop for module in modules
                        collect `(5am:def-suite
                                     ,(alexandria:make-keyword
                                       (format nil "CLIM3.PROPERTIES.~A" module))
                                   :in :clim3.properties)))))
  (define-module-suites
    self-test
    trials
    runtime
    sprawl
    children
    mailbox
    calls
    timers
    gestures
    keys
    events
    reader
    render
    drawing
    color
    tiles
    image-files
    pixels
    path
    stroke
    transformation
    figures
    regions
    placement
    borders
    tables
    wrapping
    scaled
    pointer
    sensitivity
    presentation-types
    syntax
    forms
    input-contexts
    pointer-documentation
    pointing
    tracking
    focus
    scrolling
    gadgets
    splits
    choices
    cursors
    clipboard
    ports
    session
    stateful
    follow
    command
    command-table
    key-processor
    application
    windows
    frames
    layers
    menus
    options
    presentation-menus
    dragging
    modal
    text
    outlines
    fallback
    edit
    fields
    editors
    text-objects
    typed-input
    input-history
    typed-fields
    pickers
    command-dialogs
    typein
    keep-line
    dialogs
    input-combinations
    inspect
    keyboard
    transcript
    buffers
    paragraph
    bidi
    pdf
    sdl
    displays
    update
    damage
    text-streams
    select-text
    wide-values
    graphs
    moves
    cover
    runs
    measuring
    threads
    limits
    marks
    listener
    backends
    connection))
