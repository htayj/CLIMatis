(cl:in-package #:clim3-properties)

;;; Text with characters that the font of its style does not have. All fonts are
;;; those of WITH-TEST-FONTS. What a character looks like is known, and it must not
;;; matter what else has been shown.

(defparameter *mixed-characters*
  (concatenate 'string "a gÉf.jW" "漢字かカ。「한"
               (map 'string #'code-char
                    ;; Letters that are too high, an emoji, characters that nobody
                    ;; has, and combining characters.
                    '(#x9b31 #xe000 #x1f600 #xe123 #x4e8c #x301 #x323 #x302 #x327 #xfe0f))))

(define-generator gen-mixed-text () #'stringp
  (map (lambda (indices)
         (map 'string (lambda (index) (char *mixed-characters* index)) indices))
       (list (gen-integer-in 0 (1- (length *mixed-characters*))) :max-length 12)))

(defun combined-p (char)
  (and (find (char-code char) '(#x301 #x323 #x302 #x327 #xfe0f)) t))

(defun mixed-text-pixels (text style scale)
  "What a text with some space around it looks like."
  (clim3:zone-pixels
   (clim3:pile* (clim3:bboard* (clim3:at 10 10 (clim3-text:text text style clim3:+black+)))
                (white-background))
   :width 420 :height 60 :scale scale))

(defun mixed-look (text style)
  (let ((port (make-instance 'test-port)))
    (list (clim3:text-positions port style text)
          (multiple-value-list (clim3:text-ink-extents port style text))
          (mixed-text-pixels text style 1))))

(5am:def-test fallback.replacing-a-font-file (:suite :clim3.properties.fallback)
  (with-fonts ()
    (let ((clim3-fonts::*font-loaders* (clim3-runtime:make-shared-table #'equal))
          (clim3-fonts::*font-generation* 0)
          (style (clim3:make-text-style "Replacement" :roman 12)))
      (uiop:with-temporary-file (:pathname file :type "ttf")
        (flet ((install (name)
                 (uiop:with-temporary-file (:pathname new :type "ttf")
                   (uiop:copy-file (clim3-fonts::find-font-file name t) new)
                   (uiop:rename-file-overwriting-target new file))
                 (clim3-fonts::register-font-family
                  "Replacement" :generic :sans :files (list (list :roman (namestring file))))
                 (clim3-truetype:font-loader (clim3-fonts:text-style-to-font style))))
          (let ((old (install "FreeSans.ttf"))
                (new (install "FreeSerif.ttf")))
            (5am:is (not (eq old new)))
            (5am:is (string= "FreeSans" (clim3-truetype:postscript-name old)))
            (5am:is (string= "FreeSerif" (clim3-truetype:postscript-name new)))
            (5am:is (equalp (clim3-pdf::file-octets (clim3-fonts::find-font-file "FreeSans.ttf" t))
                            (clim3-pdf::loader-octets old)))))))))

(5am:def-test fallback.sizes-and-runs-are-bounded (:suite :clim3.properties.fallback)
  (with-fonts ()
    (let ((clim3-fonts::*maximum-scaled-fonts* 2)
          (clim3-fonts::*maximum-run-characters* 3))
      (loop for size from 12 to 14
            for style = (clim3:make-text-style "FreeSans" :roman size)
            for font = (clim3-fonts:text-style-to-font style)
            do (clim3-fonts:text-width font "abcd")
               (5am:is (zerop (clim3-fonts::known-run-characters
                               (clim3-fonts::known-characters font)))))
      (5am:is (<= (hash-table-count clim3-fonts::*fonts*) 2)))))

(defproperty fallback.measured-like-painted
    ((style (gen-text-style)) (text (gen-mixed-text)))
    (:suite :clim3.properties.fallback)
  (with-test-fonts ()
    (let* ((style (aref *text-styles* style))
           (port (make-instance 'test-port))
           (positions (clim3:text-positions port style text))
           (ascent (clim3:text-style-ascent port style))
           (descent (clim3:text-style-descent port style)))
      (dotimes (i (length positions))
        (holds (= (aref positions i) (clim3:text-width port style (subseq text 0 i)))))
      (holds (apply #'<= 0 (coerce positions 'list)))
      (loop for char across text
            for i from 0
            do (when (combined-p char)
                 (holds (= (aref positions i) (aref positions (1+ i))))))
      (multiple-value-bind (left right top bottom)
          (clim3:text-ink-extents port style text)
        (let ((box (ink-box (mixed-text-pixels text style 1)))
              (hpos (- 10 (min 0 left)))
              (vpos (+ 10 ascent)))
          (holds (equal box (if (= left right)
                                nil
                                (list (+ hpos left) (+ hpos right)
                                      (+ vpos (max top (- ascent)))
                                      (+ vpos (min bottom (1+ descent)))))))
          ;; Some letters of FreeFont are higher than its ascent.
          (clim3-fonts:map-over-glyphs
           (lambda (glyph origin pen)
             (declare (ignore origin pen))
             (when (and (typep glyph 'clim3-truetype:glyph-instance)
                        (or (clim3-fonts:foreign-p glyph)
                            (/= 0 (clim3-truetype:vshift glyph))))
               (let ((edges (clim3-fonts::ink-edges glyph)))
                 (when edges
                   (holds (<= (- ascent) (third edges)))
                   (holds (<= (fourth edges) (1+ descent)))))))
           (clim3-fonts:text-style-to-font style) text))))))

(defproperty fallback.order-of-use-does-not-matter
    ((style (gen-text-style)) (first (gen-mixed-text)) (second (gen-mixed-text)))
    (:suite :clim3.properties.fallback)
  (let ((style (aref *text-styles* style)))
    (holds (equalp (with-test-fonts () (mixed-look first style) (mixed-look second style))
                   (with-test-fonts () (mixed-look second style))))))

(defproperty fallback.widths-are-those-of-the-font
    ((indices (list (gen-integer-in 0 (1- (length *foreign-glyphs*))) :max-length 8))
     (style (gen-integer-in 0 3)))
    (:suite :clim3.properties.fallback)
  "There is no kerning, and the glyphs have the size of the style."
  (with-test-fonts ()
    (let* ((style (aref *text-styles* style))
           (glyphs (loop for index in indices collect (nth index *foreign-glyphs*)))
           (pixel-size (* 100/72 (clim3:size style))))
      (holds (= (clim3:text-width (make-instance 'test-port) style
                                  (map 'string (lambda (glyph) (code-char (first glyph)))
                                       glyphs))
                (loop for (nil width) in glyphs
                      sum (round (* width pixel-size) 1000)))))))

(defproperty fallback.a-font-has-one-size
    ((style (gen-text-style)))
    (:suite :clim3.properties.fallback)
  "A font with letters that are too high is made smaller, with all of its glyphs."
  (with-test-fonts ()
    (let ((font (text-font style)))
      (flet ((size (code)
               (clim3-truetype:pixel-size (clim3-fonts:find-glyph font (code-char code)))))
        (holds (= (size #x9b31) (size #x9f8d) (size #xe000) (size #x1f600)))
        (holds (< (size #x9b31) (size #x6f22)))
        (when (< style 4)
          (holds (= (size #x6f22) (size #x304b)
                    (* 100/72 (clim3:size (aref *text-styles* style))))))))))

(defproperty fallback.the-first-font-is-used
    ((swapped (gen-boolean)) (family (gen-member :sans :serif :fixed)))
    (:suite :clim3.properties.fallback)
  "The families that are registered for the generic family come first, and then the
fonts in the order of the list. The other registered families are the last resort."
  (flet ((font (width) (font-file-octets :cff (list (list #x4e00 width 0 '(:box 0 0 600 600))
                                                    (list 65 width 0 '(:box 0 0 600 600))))))
    (let ((fonts (list (font 500) (font 900))))
      (when swapped (setf fonts (reverse fonts)))
      (with-fonts ((first fonts) (second fonts))
        (let* ((port (make-instance 'test-port))
               (style (clim3:make-text-style family :roman 72))
               (known (clim3:text-width port style "A")))
          (holds (= (if swapped 90 50)
                    (clim3:text-width port style (string (code-char #x4e00)))))
          (holds (not (member known '(50 90))))
          ;; Only FreeSerif has this one.
          (holds (null (clim3-truetype:glyph
                        (clim3-fonts:find-glyph (clim3-fonts:text-style-to-font style)
                                                (code-char #x4e00)))))
          (holds (plusp (clim3:text-width port style (string (code-char #x1d49c))))))))))

;;; Characters that nobody has

(defmacro counting-calls ((count function) &body body)
  "Bind the function COUNT to one that returns how often FUNCTION has been called."
  (alexandria:with-gensyms (calls)
    `(let ((,calls 0))
       (flet ((,count () ,calls))
         (wrap-function ',function 'counting-calls
                        (lambda (function &rest arguments)
                          (incf ,calls)
                          (apply function arguments)))
         (unwind-protect (progn ,@body)
           (unwrap-function ',function 'counting-calls))))))

(defproperty fallback.looked-for-once
    ((text (gen-mixed-text)) (sizes (list (gen-integer-in 6 9) :min-length 1 :max-length 4)))
    (:suite :clim3.properties.fallback)
  "The list of fonts is only made when a character is missing, and a character is not
looked for again, at whatever size."
  (with-test-fonts ()
    (let ((port (make-instance 'test-port))
          (lists 0))
      (let ((clim3-fonts::*candidate-source*
              (let ((source clim3-fonts::*candidate-source*))
                (lambda (&rest arguments)
                  (incf lists)
                  (apply source arguments)))))
        (flet ((measure (text size)
                 (clim3:text-width port (clim3:make-text-style :sans :roman size) text)))
          (measure "The quick brown fox" 6)
          (holds (zerop lists))
          (measure text 6)
          (counting-calls (calls-so-far clim3-fonts::candidate-glyph)
            (dolist (size sizes) (measure text size))
            (holds (zerop (calls-so-far))))
          (holds (<= lists 1)))))))

(defun missing-glyph-p (style code)
  "True if the glyph for CODE is the box with which the font of STYLE begins."
  (let* ((font (clim3-fonts:text-style-to-font style))
         (glyph (clim3-truetype:glyph (clim3-fonts:find-glyph font (code-char code)))))
    (and glyph (zerop (zpb-ttf:font-index glyph)))))

(defproperty fallback.nobody-has-it
    ((style (gen-integer-in 0 3)) (code (gen-member #x4e8c #x3042 #x1f600 #x10fffd)))
    (:suite :clim3.properties.fallback)
  (with-fonts ()
    (let ((style (aref *text-styles* style)))
      (holds (missing-glyph-p style code))
      (holds (ink-box (mixed-text-pixels (string (code-char code)) style 1)))
      (holds (= (clim3:text-width (make-instance 'test-port) style
                                  (string (code-char code)))
                (clim3:text-width (make-instance 'test-port) style
                                  (string (code-char #x4e8d))))))))

;;; Programs that take the place of those of Fontconfig

(defun call-with-program (function commands)
  "Call FUNCTION with the name of a program that executes COMMANDS, and with a
function that returns the numbers of the processes that did so."
  (uiop:with-temporary-file (:pathname log)
    (uiop:with-temporary-file (:pathname pathname :stream stream)
      (format stream "#!/bin/sh~%LOG=~A~%echo $$ >> $LOG~%~A~%" (namestring log) commands)
      :close-stream
      (make-program-executable (namestring pathname))
      (funcall function (namestring pathname)
               (lambda () (mapcar #'parse-integer (uiop:read-file-lines log)))))))

(defun alive-p (process-number)
  (process-number-alive-p process-number))

(defun call-with-font-programs (function match-program &key (list-program "/no/such/program")
                                                         (short-wait 1) (long-wait 60))
  "Call FUNCTION when only these programs know fonts for missing characters."
  (with-fonts ()
    (let ((clim3-fonts::*candidate-source* 'clim3-fonts::fontconfig-candidates)
          (clim3-fonts::*match-program* match-program)
          (clim3-fonts::*list-program* list-program)
          (clim3-fonts::*short-wait* short-wait)
          (clim3-fonts::*long-wait* long-wait))
      (unwind-protect (funcall function)
        (clim3-fonts::forget-questions)))))

(defun seconds-since (start)
  (/ (- (get-internal-real-time) start) internal-time-units-per-second))

(defun wait-for-all-answers (seconds)
  "Return true if every program has ended within SECONDS."
  (loop with start = (get-internal-real-time)
        thereis (every #'clim3-fonts::question-done-p (clim3-fonts::all-questions))
        while (< (seconds-since start) seconds)
        do (sleep 1/50)))

(5am:def-test fallback.an-old-search-cannot-refill-the-cache (:suite :clim3.properties.fallback)
  (with-fonts ()
    ;; Invalidate the caches while the search is outside the lock.
    (let ((clim3-fonts::*font-families* nil)
          (clim3-fonts::*candidate-source*
            (lambda (&rest arguments)
              (declare (ignore arguments))
              (clim3-fonts::forget-found-glyphs)
              nil)))
      (clim3-fonts::search-glyph :sans :roman #\A nil)
      (5am:is (not (nth-value 1 (gethash '(:sans :roman :fontconfig)
                                         clim3-fonts::*candidates*))))
      (5am:is (zerop (hash-table-count clim3-fonts::*found-glyphs*))))))

(5am:def-test fallback.bar-in-a-filename (:suite :clim3.properties.fallback)
  (let ((candidates (clim3-fonts::parse-candidates
                     '("/fonts/A|B.ttf|0|TrueType|True|False|41-5a") :roman)))
    (5am:is (= 1 (length candidates)))
    (when candidates
      (5am:is (equal #p"/fonts/A|B.ttf" (clim3-fonts::candidate-pathname (first candidates)))))))

(defproperty fallback.fontconfig-can-fail
    ((commands (gen-member "sleep 20" "exec sleep 20" "exit 1" "kill -9 $$" "yes x"
                           "echo '||||'" "echo 'a|0|TrueType|True|False|zz-'"
                           "trap '' TERM; echo a; sleep 20" "exec >&-; sleep 20"
                           "cat /dev/zero" "head -c 300000 /dev/urandom"
                           nil)))
    (:suite :clim3.properties.fallback :cost :window)
  "A box is shown, all styles together wait for a moment, no program is started twice
or remains."
  (flet ((check (program processes)
           (call-with-font-programs
            (lambda ()
              (flet ((check-boxes ()
                       (dotimes (i 3)
                         (holds (missing-glyph-p (aref *text-styles* i) #x4e8c)))))
                (let ((start (get-internal-real-time)))
                  (check-boxes)
                  (holds (< (seconds-since start) 10)))
                (holds (wait-for-all-answers 10))
                (clim3-fonts:font-generation)
                (check-boxes)
                (holds (<= (length (funcall processes))
                           (length (clim3-fonts::all-questions))))
                (holds (notany #'alive-p (funcall processes)))))
            program :short-wait 1/2 :long-wait 1)))
    (if (null commands)
        (check "/no/such/program" (constantly '()))
        (call-with-program #'check commands))))

(defproperty fallback.endless-answers-cost-little
    ((commands (gen-member "yes x" "cat /dev/zero" "yes ''")))
    (:suite :clim3.properties.fallback :cost :window)
  "A program that never stops writing is stopped before its answer fills the memory."
  (call-with-program
   (lambda (program processes)
     (call-with-font-programs
      (lambda ()
        (let ((before (allocated-bytes)))
          (holds (null (clim3-fonts::ask-fontconfig (list program) t)))
          (holds (< (- (allocated-bytes) before) (expt 2 26)))
          (holds (notany #'alive-p (funcall processes)))))
      program :short-wait 20 :long-wait 20))
   commands))

(defproperty fallback.long-answers-are-read
    ((count (gen-integer-in 0 40000)) (name (gen-member "a" "é" "字")))
    (:suite :clim3.properties.fallback :cost :window)
  "Nothing is lost where one part of the answer ends and the next one begins."
  (call-with-program
   (lambda (program processes)
     (declare (ignore processes))
     (call-with-font-programs
      (lambda ()
        (let ((lines (clim3-fonts::ask-fontconfig (list program) t)))
          (holds (= (length lines) count))
          (holds (every (lambda (line) (string= line name)) lines))))
      program :short-wait 20 :long-wait 20))
   (format nil "yes '~A' | head -n ~D" name count)))

(defun fontconfig-threads ()
  (remove-if-not (lambda (thread)
                   (and (bt:thread-alive-p thread)
                        (let ((name (bt:thread-name thread)))
                          (or (equal name "Fontconfig")
                              (eql 0 (search "Monitor thread for external process" name))))))
                 (bt:all-threads)))

;;; A binding in the asking thread is not seen by the answering thread.
(defmacro with-late-callback ((callback &key awaited-p) &body body)
  `(let ((table clim3-fonts::*questions*)
         (function ,callback))
     (wrap-function 'clim3-fonts::find-answer 'late-callback
                    (lambda (original question)
                      (let ((clim3-fonts::*questions* table)
                            (clim3-fonts:*late-answer-functions* (list function)))
                        ,@(when awaited-p
                            '((setf (clim3-fonts::question-awaited-p question) t)))
                        (funcall original question))))
     (unwind-protect (progn ,@body)
       (unwrap-function 'clim3-fonts::find-answer 'late-callback))))

(5am:def-test fallback.a-callback-can-forget-its-own-question (:suite :clim3.properties.fallback)
  (with-fonts ()
    (let ((called nil))
      (with-late-callback ((lambda () (clim3-fonts::forget-questions) (setf called t))
                           :awaited-p t)
        (let* ((question (clim3-fonts::ensure-question '("/bin/sh" "-c" ":")))
               (thread (clim3-fonts::question-thread question)))
          (join-thread-quietly thread 5)
          (5am:is (not (bt:thread-alive-p thread)))
          (5am:is-true called)
          (5am:is (null (clim3-fonts::all-questions))))))))

(5am:def-test fallback.an-answer-can-be-held-at-exit (:suite :clim3.properties.fallback)
  (dolist (exit-p '(t nil))
    (with-fonts ()
      (let ((entered (bt:make-semaphore))
            (release (bt:make-semaphore))
            (clim3-fonts::*questions-closed-p* nil))
        (with-late-callback ((lambda ()
                               (bt:signal-semaphore entered)
                               (bt:wait-on-semaphore release :timeout 12))
                             :awaited-p t)
          (let* ((question (clim3-fonts::ensure-question '("/bin/sh" "-c" ":")))
                 (thread (clim3-fonts::question-thread question)))
            (unwind-protect
                 (progn
                   (5am:is-true (bt:wait-on-semaphore entered :timeout 5))
                   (let ((start (get-internal-real-time)))
                     (if exit-p (clim3-fonts::stop-questions) (clim3-fonts::forget-questions))
                     (5am:is (< (seconds-since start) (if exit-p 2 9))))
                   ;; An image can only be saved when it has ended.
                   (5am:is (eq exit-p (bt:thread-alive-p thread)))
                   (when exit-p
                     (5am:is (equal '(nil nil) (multiple-value-list
                                                (clim3-fonts::ask-fontconfig '("/bin/sh" "-c" ":") nil))))
                     (5am:is (null (clim3-fonts::all-questions)))
                     (clim3-fonts::reopen-questions))
                   (5am:is (not clim3-fonts::*questions-closed-p*)))
              (bt:signal-semaphore release)
              (join-thread-quietly thread 5))))))))

(5am:def-test fallback.a-question-is-not-locked-during-startup (:suite :clim3.properties.fallback)
  (let ((question (clim3-fonts::%make-question :command '("/bin/sh" "-c" ":")))
        (free nil) (published nil))
    (wrap-function 'clim3-runtime:start-program 'check-start
                   (lambda (original &rest arguments)
                     (let ((lock (clim3-fonts::question-lock question)))
                       (when (bt:acquire-lock lock nil)
                         (bt:release-lock lock)
                         (setf free t)))
                     (apply original arguments)))
    (wrap-function 'clim3-fonts::end-process 'check-end
                   (lambda (original process)
                     (setf published (eq process (clim3-fonts::question-process question)))
                     (funcall original process)))
    (unwind-protect (clim3-fonts::read-lines question)
      (unwrap-function 'clim3-runtime:start-program 'check-start)
      (unwrap-function 'clim3-fonts::end-process 'check-end))
    (5am:is-true free)
    (5am:is-true published)
    (5am:is (null (clim3-fonts::question-process question)))))

(defproperty fallback.a-cancelled-program-ends-promptly
    ((already-killed-p (gen-boolean)))
    (:suite :clim3.properties.fallback :cost :window)
  ;; When saving, the thread that is starting a program can find it already
  ;; cancelled. It must reap it without relying on delivery of an interrupt.
  (clim3-runtime:without-leaving
    (let ((process (clim3-runtime:start-program "sleep" '("40"))))
      (when already-killed-p (clim3-runtime:kill-program process))
      (let ((start (get-internal-real-time)))
        (clim3-runtime:end-program process)
        (holds (< (seconds-since start) 3/10))))))

(defproperty fallback.bad-octets-do-not-hide-the-next-line
    ((kind (gen-member :starter :tail :replacement :supplementary)))
    (:suite :clim3.properties.fallback)
  (let* ((bytes (ecase kind
                  (:starter '(255 10 65)) (:tail '(226 130))
                  (:replacement '(239 191 189)) (:supplementary '(240 159 152 128))))
         (octets (make-array (length bytes) :element-type '(unsigned-byte 8)
                                            :initial-contents bytes)))
    (holds (equal (clim3-fonts::decode-utf-8 octets)
                  (map 'string #'code-char (case kind
                                            (:starter '(65533 10 65))
                                            (:supplementary '(128512))
                                            (t '(65533))))))))

(defproperty fallback.questions-end-cleanly
    ((kind (gen-member :answers :hangs :child-hangs :endless :missing))
     (when-forgotten (gen-member nil 0 1 10)))
    (:suite :clim3.properties.fallback :cost :window)
  "A program that answers, hangs, starts a child and hangs, writes without end,
or is missing leaves neither a running or unreaped process nor a thread, also
when the questions are forgotten right away; without Fontconfig the registered
families still work."
  (with-font-octets (font (first *test-fonts*))
    (let ((expected-known (with-fonts () (mixed-look "Wave" (aref *text-styles* 0)))))
      (flet ((check (program processes)
               (unwind-protect
                    (call-with-font-programs
                     (lambda ()
                       (let ((start (get-internal-real-time))
                             (style (aref *text-styles* 0)))
                         (if (null when-forgotten)
                             (progn
                               (if (eq kind :answers)
                                   (holds (not (missing-glyph-p style #x6f22)))
                                   (progn
                                     (holds (missing-glyph-p style #x4e8c))
                                     (holds (equalp expected-known
                                                    (mixed-look "Wave" style)))))
                               (holds (< (seconds-since start) 10))
                               (holds (wait-for-all-answers 10))
                               (clim3-fonts::forget-questions))
                             (let ((late-calls 0))
                               (with-late-callback ((lambda () (incf late-calls)))
                                 (let ((clim3-fonts::*short-wait* 0))
                                   (clim3-fonts::ask-fontconfig (list program) nil)
                                   (when (plusp when-forgotten)
                                     (sleep (/ when-forgotten 10000)))
                                   (clim3-fonts::forget-questions)))
                               (when (member kind '(:hangs :child-hangs))
                                 (holds (zerop late-calls)))
                               (holds (< (seconds-since start) 10))))
                         (holds (null (fontconfig-threads)))
                         (holds (notany #'alive-p (funcall processes)))))
                     program :short-wait (if (eq kind :answers) 5 1/5) :long-wait 3/5)
                 (mapc #'kill-process-number (funcall processes)))))
        (if (eq kind :missing)
            (check "/no/such/program" (constantly '()))
            (call-with-program
             #'check
             (ecase kind
               (:answers
                (format nil "echo '~A|0|TrueType|True|False|~(~{~X~^ ~}~)'"
                        (namestring font)
                        (sort (mapcar #'first *foreign-glyphs*) #'<)))
               (:hangs "sleep 20")
               (:child-hangs (format nil "sleep 20 &~%echo $! >> $LOG~%wait"))
               (:endless "yes x"))))))))

;;; Answers that come late

(defun call-with-late-font (function seconds &rest arguments)
  "Call FUNCTION when a program needs SECONDS to find the first test font, with a
function that returns the numbers of the processes."
  (with-font-octets (font (first *test-fonts*))
    (call-with-program
     (lambda (program processes)
       (apply #'call-with-font-programs
              (lambda () (funcall function processes)) program arguments))
     (format nil "sleep ~,2F~%echo '~A|0|TrueType|True|False|~(~{~X~^ ~}~)'"
             seconds (namestring font) (sort (mapcar #'first *foreign-glyphs*) #'<)))))

(defun build-late-text (kind string)
  (let ((style (aref *text-styles* 0)))
    (ecase kind
      (:text (clim3-text:text string style clim3:+black+))
      (:line (let ((line (make-instance 'clim3-text:line :style style)))
               (clim3-text::append-chars line string 0 (length string) style clim3:+black+)
               line))
      (:paragraph (clim3:paragraph string :style style))
      (:field (clim3-gadgets:text-field :value string))
      (:editor (clim3-gadgets:text-editor :value string :rows 2 :columns 12)))))

(defun grant-requested-size (entry)
  "Give the window of ENTRY the size that it was asked to have, if there is one."
  (let ((port (clim3-framebuffer:port entry))
        (scale (clim3-framebuffer:window-scale entry)))
    (when (test-port-requested-size port)
      (destructuring-bind (width height) (test-port-requested-size port)
        (setf (test-port-requested-size port) nil)
        (set-test-entry-size entry (floor (+ (* scale width) 1/2))
                             (floor (+ (* scale height) 1/2)))
        (clim3-framebuffer:update-entry entry)))))

(defun late-text-window (kind string scale)
  "Return a new port that shows STRING, and the entry of the window."
  (let ((port (make-instance 'test-port :scale scale))
        (root (clim3:wrap (build-late-text kind string))))
    (clim3:connect root port)
    (let ((entry (clim3-framebuffer:find-zone-entry port root)))
      (grant-requested-size entry)
      (values port entry))))

(defproperty fallback.late-glyphs-are-shown
    ((kind (gen-member :text :line :paragraph :field :editor))
     (string (gen-member "漢" "a漢字b" "かな カ。" "e漢́"))
     (scale (gen-member 1 3/2 2))
     (seconds (gen-member '(1/10 3/10) '(1/5 1/2)))
     (meanwhile (gen-member :nothing :wait :update)))
    (:suite :clim3.properties.fallback :cost :window)
  "SECONDS are how long the display waits, and when the answer is there. MEANWHILE is
what happens before the event loop runs: the answer can arrive, and then the window can
be updated for another reason. The event loop shows the glyphs without any input. The
window is then what it would have been if the answer had been there."
  (destructuring-bind (short-wait answer) seconds
    (call-with-late-font
     (lambda (processes)
       (let ((clim3:*key-handler* clim3:*null-key-handler*)
             (clim3:*button-handler* clim3:*null-button-handler*)
             (start (get-internal-real-time)))
         (multiple-value-bind (port entry) (late-text-window kind string scale)
           (holds (< (seconds-since start) (+ short-wait 1)))
           (unless (eq meanwhile :nothing)
             (sleep (+ answer 1/10))
             (when (eq meanwhile :update)
               (clim3-framebuffer:update-entry entry)))
           (let ((first-look (alexandria:copy-array
                              (clim3-framebuffer:pixel-array entry)))
                 (looked (seconds-since start)))
             (classify (list meanwhile (if (< looked answer) :before :after)))
             (if (< looked answer)
                 (loop while (equalp first-look (shown-pixels entry))
                       ;; It must not be the time limit that ends the waiting.
                       do (holds (< (seconds-since start) (+ answer 3)) "Nothing happened.")
                          (clim3:process-events port :timeout (+ answer 4)))
                 ;; The first look can have the glyphs already.
                 (progn
                   (clim3:process-events port :timeout 4)
                   (holds (< (seconds-since start) (+ looked 3)) "Nothing happened."))))
           (grant-requested-size entry)
           (holds (equalp (shown-pixels entry)
                          (shown-pixels (nth-value 1 (late-text-window kind string scale)))))
           (holds (= 1 (length (funcall processes))))
           (clim3:destroy-port port))))
     answer :short-wait short-wait)))

(defproperty fallback.fonts-of-styles-are-waited-for
    ((seconds (gen-member '(1/10 3/10) '(1/5 1/2))) (camfer-p (gen-boolean)))
    (:suite :clim3.properties.fallback :cost :window)
  "Only the program that lists the files knows where the fonts are. The other one can
have failed before."
  (destructuring-bind (short-wait answer) seconds
    (let ((variable "CLIM3_FONT_PATH")
          (expected (with-fonts () (mixed-look "Wave" (aref *text-styles* 0)))))
      (let ((path (uiop:getenv variable))
            (files (loop for (nil source)
                           in (clim3-fonts::sources (first *known-families*))
                         collect (namestring (clim3-fonts::find-font-file source t)))))
        (call-with-program
         (lambda (program processes)
           (unwind-protect
                (progn
                  (setf (uiop:getenv variable) "")
                  (call-with-font-programs
                   (lambda ()
                     (let ((clim3-fonts::*font-directories* '())
                           (clim3-fonts::*font-loaders* (make-hash-table :test #'equal)))
                       (when camfer-p
                         (clim3:text-width (make-instance 'test-port)
                                           (clim3:make-text-style "Camfer" :roman 12)
                                           "漢"))
                       (holds (equalp expected (mixed-look "Wave" (aref *text-styles* 0))))
                       (holds (= 1 (length (funcall processes))))))
                   "/no/such/program" :list-program program :short-wait short-wait))
             (setf (uiop:getenv variable) path)))
         (format nil "sleep ~,2F~%echo '~{~A~%~}'" answer files))))))

;;; Lisp ends, or is saved, while a program is running.

(defun run-limited-command (command &key (seconds 60))
  "Run COMMAND in a process group of its own with standard input on /dev/null
and error output merged into standard output, return what it wrote within
SECONDS, and always end and reap its whole process group."
  (let ((process nil))
    (unwind-protect
         (progn
           (clim3-runtime:without-leaving
             (setf process
                   (clim3-runtime:start-program
                    "/bin/sh" (list* "-c" "exec \"$@\" 2>&1" "sh" command))))
           (let ((end (+ (get-internal-real-time)
                         (round (* seconds internal-time-units-per-second))))
                 (stream (clim3-runtime:program-output process))
                 (total 0))
             (loop for left = (/ (- end (get-internal-real-time))
                                 internal-time-units-per-second)
                   for buffer = (make-array 65536 :element-type '(unsigned-byte 8))
                   for count = (if (plusp left)
                                   (clim3-runtime:read-octets buffer stream left)
                                   (error "The program ~S did not end within ~A s."
                                          command seconds))
                   collect (subseq buffer 0 count) into buffers
                   do (incf total count)
                   until (< count (length buffer))
                   finally (return (clim3-fonts::decode-utf-8
                                    (clim3-fonts::join-buffers buffers total))))))
      (clim3-runtime:without-deadline
        (unless (null process)
          (clim3-runtime:end-program process))))))

(defun other-lisp-output (&rest forms)
  "Have another Lisp process evaluate FORMS, and return what it printed."
  (run-limited-command
   (other-lisp-command
    (list* "(require :asdf)"
           (format nil "(asdf:initialize-source-registry '(:source-registry (:tree ~S) :inherit-configuration))"
                   (namestring (asdf:system-relative-pathname
                                "clim3-properties" "../../")))
           "(let ((*standard-output* (make-broadcast-stream)) (*error-output* (make-broadcast-stream))) (handler-bind ((warning #'muffle-warning)) (asdf:load-system \"clim3-framebuffer\")))"
           forms))
   :seconds 120))

(defun ask-in-other-lisp (program)
  "Forms that show a character for which PROGRAM is asked."
  (list (format nil "(progn (setf clim3-fonts::*font-families* (remove \"Ubuntu\" clim3-fonts::*font-families* :key #'clim3-fonts::name :test (lambda (a b) (eql 0 (search a b)))) clim3-fonts::*match-program* ~S) (defun show () (print (list :width (clim3:text-width (make-instance 'clim3-framebuffer:framebuffer-port) (clim3:make-text-style :sans :roman 72) (string (code-char #x6f22))))) (finish-output)))"
                program)
        "(show)"))

(5am:def-test fallback.no-program-outlives-lisp (:suite :clim3.properties.fallback)
  (call-with-program
   (lambda (program processes)
     (unwind-protect
          (let* ((start (get-internal-real-time)) ; mallet:suppress needless-let* -- the order matters
                 (output (apply #'other-lisp-output
                                (append (ask-in-other-lisp program)
                                        (list (exit-lisp-form))))))
            (5am:is (search ":WIDTH" output) "~A" output)
            (5am:is (< (seconds-since start) 25))
            (5am:is (= 2 (length (funcall processes))))
            (5am:is (notany #'alive-p (funcall processes))))
       (mapc #'kill-process-number (funcall processes))))
   (format nil "sleep 40 &~%echo $! >> $LOG~%wait")))

(defun check-saving-during-answer (kind)
  (call-with-program
   (lambda (program processes)
     (unwind-protect
          (uiop:with-temporary-file (:pathname core :type "core")
            (let ((output
                    (other-lisp-output
                     "(setf clim3-fonts::*short-wait* 0)"
                     "(defvar *entered* (bt:make-semaphore))"
                     (ecase kind
                       (:child "nil")
                       (:callback
                        "(push (lambda () (bt:signal-semaphore *entered*) (sleep 40))
                               clim3-fonts:*late-answer-functions*)")
                       (:new-question
                        (format nil "(push (lambda () (bt:signal-semaphore *entered*)
                                             (sleep 1/2)
                                             (clim3-fonts::ask-fontconfig '(~S \"again\") t))
                                           clim3-fonts:*late-answer-functions*)" program)))
                     (format nil "(clim3-fonts::ask-fontconfig '(~S) nil)" program)
                     (if (eq kind :child) "(sleep 1/2)"
                         "(assert (bt:wait-on-semaphore *entered* :timeout 10))")
                     (save-lisp-form
                      core "(assert (equal '(\"yes\") (clim3-fonts::ask-fontconfig
                                '(\"/bin/sh\" \"-c\" \"echo yes\") t))) (write-line \"ANSWERED\")"))))
              (let ((saved (with-open-file (stream core :element-type '(unsigned-byte 8)
                                                       :if-does-not-exist nil)
                             (and stream (plusp (file-length stream))))))
                (5am:is-true saved "~A: ~A" kind output)
                (when saved
                  (let ((answer (run-limited-command (saved-lisp-command core) :seconds 30)))
                    (5am:is (search "ANSWERED" answer) "~A: ~A ~A" kind output answer))))
              (let ((pids (funcall processes)))
                (5am:is (case kind
                          (:callback (= (length pids) 1))
                          ;; Forgetting can win the race with starting the second program.
                          (:new-question (<= 1 (length pids) 2))
                          (:child (= (length pids) 2))) "~A: ~S" kind pids)
                ;; The child that survives its parent is outside the guarantee.
                (unless (eq kind :child)
                  (5am:is (notany #'alive-p pids))))))
       (mapc #'kill-process-number (funcall processes))))
   (case kind
     (:child "sleep 40 & echo $! >> $LOG; exit 0")
     (t "if [ \"$1\" = again ]; then exec sleep 40; fi; sleep 0.3; echo done"))))

(5am:def-test fallback.image-can-be-saved-meanwhile (:suite :clim3.properties.fallback)
  (mapc #'check-saving-during-answer '(:child :callback :new-question))
  (call-with-late-font
   (lambda (processes)
     (unwind-protect
          (uiop:with-temporary-file (:pathname core :type "core")
            (let ((output (apply #'other-lisp-output
                                 (append (ask-in-other-lisp clim3-fonts::*match-program*)
                                         (list "(defvar *restarted-category* nil)"
                                               "(clim3-runtime:on-restart (lambda () (setf *restarted-category* (clim3-characters:general-category (code-char #x6f22)))))"
                                               (save-lisp-form
                                                core
                                                "(print (list :category *restarted-category*)) (setf clim3-fonts::*short-wait* 30) (show)"))))))
              (5am:is (search ":WIDTH" output) "~A" output)
              (5am:is (not (search "(:WIDTH 100)" output)) "~A" output)
              (5am:is (= 1 (length (funcall processes))))
              (5am:is (notany #'alive-p (funcall processes)))
              (let ((output (run-limited-command (saved-lisp-command core) :seconds 30)))
                (5am:is (search "(:CATEGORY :LO)" output) "~A" output)
                (5am:is (search "(:WIDTH 100)" output) "~A" output)
                (5am:is (= 2 (length (funcall processes)))))
              (let ((environment (missing-character-library-environment)))
                (unless (null environment)
                  (let ((output (run-limited-command
                                 (list* "env" (append environment (saved-lisp-command core)))
                                 :seconds 30)))
                    (5am:is (search "/no/such/libicuuc.so" output) "~A" output)
                    (5am:is (not (search "(:WIDTH 100)" output)) "~A" output))))))
       (mapc #'kill-process-number (funcall processes))))
   3))

(defproperty fallback.found-again-after-a-restart
    ((codes (list (gen-member #x6f22 #x304b #x4e8c) :min-length 1 :max-length 3)))
    (:suite :clim3.properties.fallback)
  "When a saved image starts, the fonts can be in other places."
  (with-test-fonts ()
    (let* ((clim3-fonts::*font-loaders* (make-hash-table :test #'equal))
           (text (map 'string #'code-char codes))
           (style (aref *text-styles* 0))
           (look (mixed-look text style)))
      (let ((clim3-fonts::*candidate-source* (constantly '())))
        (clim3-fonts::forget-installed-fonts)
        (dolist (code codes)
          (holds (missing-glyph-p style code))))
      (clim3-fonts::forget-installed-fonts)
      (holds (equalp look (mixed-look text style))))
    (holds (registered-on-restart-p 'clim3-fonts::forget-installed-fonts))))

;;; Combining characters

(5am:def-test fallback.leading-camfer-mark (:suite :clim3.properties.fallback)
  (with-fonts ()
    (let* ((clim3-fonts::*font-families*
             (remove-if-not (lambda (family) (equal (clim3-fonts::name family) "Camfer"))
                            clim3-fonts::*font-families*))
           (font (clim3-fonts:text-style-to-font (clim3:make-text-style "Camfer" :roman 12)))
           (mark (string (code-char #x301))))
      (5am:is (zerop (clim3-fonts:text-width font mark)))
      (5am:is (= (clim3-fonts:text-width font "a")
                 (clim3-fonts:text-width font (concatenate 'string "a" mark)))))))

(defproperty fallback.accents-are-where-they-belong
    ((style (gen-integer-in 0 3)) (base (gen-member #\a #\W #\g #\É #\x #\漢 #\j))
     (mark (gen-member #x301 #x302 #x323)))
    (:suite :clim3.properties.fallback)
  "An accent does not touch the ink of a letter, unless there is no room for it, and
is close to the middle of it."
  (with-test-fonts ()
    (let* ((style (aref *text-styles* style))
           (font (clim3-fonts:text-style-to-font style))
           (string (coerce (list base (code-char mark)) 'string)))
      (destructuring-bind (glyph accent) (clim3-fonts::cluster-glyphs font string)
        (classify (if (clim3-truetype:composed glyph) :composed :placed))
        (if (clim3-truetype:composed glyph)
            (holds (null (clim3-fonts::ink-edges accent)))
            (destructuring-bind ((left right top bottom)
                                 (accent-left accent-right accent-top accent-bottom))
                (list (clim3-fonts::ink-edges glyph) (clim3-fonts::ink-edges accent))
              (holds (<= (abs (- (+ left right) accent-left accent-right)) 1))
              (if (= mark #x323)
                  (holds (or (> accent-top bottom)
                             (= accent-bottom (1+ (clim3-fonts:descent font)))))
                  (holds (or (< accent-bottom top)
                             (= accent-top (- (clim3-fonts:ascent font))))))))))))

(defproperty fallback.a-letter-with-an-accent-is-one-character
    ((style (gen-integer-in 0 3)))
    (:suite :clim3.properties.fallback)
  "Both ways to write it look the same if the font has the letter."
  (with-test-fonts ()
    (let ((style (aref *text-styles* style)))
      (loop for (composed base mark) in '((#xe9 #\e #x301) (#xca #\E #x302) (#xf1 #\n #x303))
            do (holds (equalp (mixed-text-pixels (string (code-char composed)) style 1)
                              (mixed-text-pixels
                               (coerce (list base (code-char mark)) 'string) style 1)))))))
