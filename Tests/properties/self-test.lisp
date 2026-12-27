(cl:in-package #:clim3-properties)

(5am:in-suite :clim3.properties.self-test)

(defparameter *domain-trials* 1000)

(defun find-domain-escape (name domain seed)
  "Draw from the generator NAME and shrink each value twice, with a test that
always fails and with one that fails at random. Return the first value outside
DOMAIN with its trial."
  (let ((generator (funcall name)))
    (dotimes (trial *domain-trials*)
      (let* ((*size* (+ 2 (mod trial 29)))
             (*list-size* (trial-list-size :light *size*))
             (*random-state* (trial-random-state seed name trial)))
        (flet ((check (value)
                 (unless (funcall domain value)
                   (return-from find-domain-escape (list trial (copy-tree value))))))
          (check (generate generator))
          (check (shrink generator (lambda (value)
                                     (check value)
                                     (zerop (random 2)))))
          (check (shrink generator (lambda (value)
                                     (check value)
                                     nil))))))))

(5am:test self-test.generators-stay-in-domain
  (let ((seed (or *run-seed* (default-seed))))
    (loop for (name domain) in *generators*
          for escape = (find-domain-escape name domain seed)
          do (5am:is (null escape) "~S with seed ~D left its domain at trial ~D: ~S"
                     name seed (first escape) (second escape)))))

(defun stopped-p (function)
  "Return true if FUNCTION is stopped by a time limit of 1/10 s."
  (handler-case (progn (call-with-time-limit 1/10 function) nil)
    (time-limit-exceeded () t)))

(defun kernel-seconds ()
  (/ (nth-value 2 (sb-unix:unix-getrusage +current-thread+)) 1000000))

(defun use-kernel-time (seconds)
  "Have the kernel supply memory and take it back for SECONDS."
  (let ((end (+ (kernel-seconds) seconds))
        (size (* 8 1024 1024)))
    (loop while (< (kernel-seconds) end)
          do (let ((pointer (sb-posix:mmap nil size (logior sb-posix:prot-read sb-posix:prot-write)
                                           (logior sb-posix:map-private sb-posix:map-anon)
                                           -1 0)))
               (loop for offset from 0 below size by 4096
                     do (setf (sb-sys:sap-ref-8 pointer offset) 1))
               (sb-posix:munmap pointer size)))))

(5am:test self-test.time-limits-count-computing-only
  (5am:is-true (stopped-p (lambda () (loop))))
  (5am:is-false (stopped-p (lambda () (use-kernel-time 3/10)))))

(defproperty self-test-passes ((number (gen-natural))) (:suite nil)
  (holds (<= 0 number)))

(defproperty self-test-fails ((number (gen-natural))) (:suite nil)
  (holds (< number 0)))

(defproperty self-test-is-known-to-fail ((number (gen-natural)))
    (:suite nil :known-failure "This is a test.")
  (holds (< number 0)))

(5am:test self-test.a-planted-run-shows-what-fails-without-a-defect
  (flet ((run (&rest names)
           (let* ((values '())
                  (output (with-output-to-string (*standard-output*)
                            (setf values (multiple-value-list
                                          (sound-properties (mapcar #'find-property names) 1))))))
             (list* output (mapcar #'property-name (first values)) (rest values)))))
    (destructuring-bind (output sound failed-p)
        (run 'self-test-passes 'self-test-is-known-to-fail)
      (5am:is (equal '(self-test-passes) sound))
      (5am:is (null failed-p))
      (5am:is (search "is a known failure: This is a test." output)))
    (destructuring-bind (output sound failed-p) (run 'self-test-fails 'self-test-passes)
      (5am:is (equal '(self-test-passes) sound))
      (5am:is-true failed-p)
      (5am:is (search "self-test-fails: fails without a planted defect" output))
      (5am:is (search "shrunk:    0" output)))))

;;; The parts of the planted defects

(defproperty self-test.each-planted-defect-is-in-one-part
    ((defects (list (gen-natural) :max-length 40)) (count (gen-integer-in 1 9)))
    (:suite :clim3.properties.self-test)
  (let ((parts (loop for part from 1 to count
                     collect (defects-of-part defects part count))))
    (holds (equal (sort (copy-list defects) #'<) (sort (copy-list (reduce #'append parts)) #'<)))
    (holds (<= (- (reduce #'max parts :key #'length) (reduce #'min parts :key #'length))
               1))))

;;; Tests that leave the run

(5am:def-suite self-test-leaving)

(5am:def-test self-test-leaves-by-abort (:suite self-test-leaving)
  (abort))

(5am:def-test self-test-leaves-by-throw (:suite self-test-leaving)
  (throw 'self-test-outside nil))

(5am:def-test self-test-leaves-by-throw-to-nowhere (:suite self-test-leaving)
  (throw 'self-test-nowhere nil))

(5am:def-test self-test-leaves-by-exit (:suite self-test-leaving)
  (sb-ext:exit :code 0))

(5am:def-test self-test-leaves-by-exit-at-once (:suite self-test-leaving)
  (sb-ext:exit :code 0 :abort t))

(5am:def-test self-test-leaves-by-exit-in-a-thread (:suite self-test-leaving)
  (sb-thread:join-thread (sb-thread:make-thread (lambda () (sb-ext:exit :code 0 :abort t)))
                         :default nil))

(5am:def-test self-test-stays (:suite self-test-leaving)
  (5am:pass))

(5am:test self-test.a-test-that-leaves-the-run-fails
  (let* ((complete-p nil)
         (output (make-string-output-stream))
         (results (catch 'self-test-outside
                    (let ((5am:*test-dribble* output))
                      (multiple-value-bind (results every-test-p)
                          (clim3-test-guard:run-tests 'self-test-leaving)
                        (setf complete-p every-test-p)
                        results)))))
    (5am:is-true complete-p)
    (5am:is (search "ran=7 defined=7" (get-output-stream-string output)))
    (5am:is (equal '((self-test-leaves-by-abort nil)
                     (self-test-leaves-by-exit nil)
                     (self-test-leaves-by-exit-at-once nil)
                     (self-test-leaves-by-exit-in-a-thread nil)
                     (self-test-leaves-by-throw nil)
                     (self-test-leaves-by-throw-to-nowhere nil)
                     (self-test-stays t))
                   (sort (loop for result in results
                               collect (list (5am::name (5am::test-case result))
                                             (typep result '5am::test-passed)))
                         #'string< :key #'first)))))

(5am:test self-test.a-test-that-has-not-run-is-missed
  (let ((output (make-string-output-stream))
        (method (find-method #'5am::run-test-lambda '(:around)
                             (list (find-class '5am::test-case)))))
    (remove-method #'5am::run-test-lambda method)
    (unwind-protect
         (let ((complete-p t) (5am:*test-dribble* output))
           (catch 'self-test-outside
             (with-simple-restart (abort "Leave the run.")
               (setf complete-p (nth-value 1 (clim3-test-guard:run-tests 'self-test-one)))))
           (5am:is-false complete-p))
      (add-method #'5am::run-test-lambda method))
    (5am:is (search "not run: self-test-is-not-seen" (get-output-stream-string output)))))

(5am:def-suite self-test-one)

(5am:def-test self-test-is-not-seen (:suite self-test-one)
  (5am:pass))

(5am:test self-test.a-test-without-a-suite-is-missed
  (let ((output (make-string-output-stream))
        (nobody-s-tests (5am::tests (5am:get-test nil))))
    (push 'self-test-is-not-seen (5am::%test-names nobody-s-tests))
    (unwind-protect
         (let ((5am:*test-dribble* output))
           (5am:is-false (nth-value 1 (clim3-test-guard:run-tests 'self-test-one))))
      (pop (5am::%test-names nobody-s-tests)))
    (5am:is (search "without a suite: self-test-is-not-seen" (get-output-stream-string output)))))

(defproperty self-test-aborts ((number (gen-integer-in 0 100))) (:suite nil)
  (when (> number 3)
    (abort)))

(5am:test self-test.a-property-that-leaves-the-run-fails
  (let ((failure (outcome-failure (check-property 'self-test-aborts :seed 1))))
    (5am:is-true failure)
    (when failure
      (5am:is (equal '(4) (failure-shrunk failure)))
      (5am:is (search "ABORT" (failure-condition failure))))))

;;; Planted defects that no longer fit what they replace

(5am:test self-test.what-a-replacement-accepts
  (loop for (replacement original fits-p)
          in '(((a b) (a b) t)
               ((a b) (a b c) nil)
               ((a b c) (a b) nil)
               ((&rest arguments) (a b &key c) t)
               ((a) (a &optional b) nil)
               ((a &optional b) (a) t)
               ((a b) (a &rest b) nil)
               ((a &key b) (a &key b) t)
               ((a &key b) (a &key b c) nil)
               ((a &key ((:b d)) &allow-other-keys) (a &key b c) t)
               ((a &key b) (a b) nil)
               ((a &key b) (a) t)
               ((a &key b) (a &rest c) nil)
               ((a &key b) (a &key b &allow-other-keys) nil)
               ((a &rest c &key b) (a &key b c) nil)
               ((&rest c &key b) (a &key b) nil)
               ((a &key) (a &key b) nil)
               ((a &key) (a &key) t)
               ((a &aux b) (a) t)
               ((a &aux b) (a b) nil)
               ((a &optional b) (a &optional b &key c) nil)
               ((a &key b) (a &key keywords) nil)
               ((a &key b &allow-other-keys) (a &key keywords) t)
               ((a &key ((t b))) (a &key b &allow-other-keys) nil)
               ((a &key b &allow-other-keys) (a &key ((t b))) t)
               ((a &key b) (a &key b allow-other-keys) t))
        do (5am:is (eq fits-p (and (accepts-the-same-p replacement original) t))
                   "~A for ~A" replacement original)))

(defun self-test-replaced (a b)
  (list a b))

(5am:test self-test.a-stale-defect-is-not-tried
  (flet ((output (replacement)
           (let ((defect (make-planted-defect
                          :name 'self-test-stale :suite :clim3.properties.self-test
                          :function 'self-test-replaced
                          :make-replacement (constantly replacement))))
             (5am:is-true (stale-reason defect))
             (with-output-to-string (*standard-output*)
               (5am:is-false (check-planted-defect defect '() '() 1))))))
    (5am:is (search "PLANTED-STALE self-test-stale: it takes (a), but"
                    (output (lambda (a) a))))))

;;; The scripts

(defun script-output (name &rest arguments)
  "The exit code of a script, and what it writes to the error output."
  (multiple-value-bind (output errors code)
      (uiop:run-program (list* "bash"
                               (uiop:native-namestring
                                (asdf:system-relative-pathname
                                 "clim3-properties" (format nil "../../scripts/~A" name)))
                               arguments)
                        :error-output :string :ignore-error-status t)
    (declare (ignore output))
    (values code errors)))

;;; With --help at the end, a script that accepts the options does not run any test either.
(5am:test self-test.scripts-refuse-a-repeated-option
  (loop for (script . arguments)
          in '(("properties" "--suite" "render" "--suite" "text")
               ("properties" "--seed" "1" "--suite" "text" "--seed" "1")
               ("properties" "--defect" "a" "--defect" "b")
               ("properties" "--deep" "--deep")
               ("demo-tests" "--demo" "chart" "--demo" "text"))
        do (multiple-value-bind (code errors)
               (apply #'script-output script (append arguments '("--help")))
             (5am:is (= 2 code) "~A ~A" script arguments)
             (5am:is (search "can only be given once" errors))))
  (5am:is (= 0 (script-output "properties" "--suite" "seed" "--seed" "1" "--help")))
  (5am:is (= 0 (script-output "demo-tests" "--demo" "--check-changes" "--check-changes" "--help"))))
