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

;;; The parts of the planted defects

(defproperty self-test.each-planted-defect-is-in-one-part
    ((defects (list (gen-natural) :max-length 40)) (count (gen-integer-in 1 9)))
    (:suite :clim3.properties.self-test)
  (let ((parts (loop for part from 1 to count
                     collect (defects-of-part defects part count))))
    (holds (equal (sort (copy-list defects) #'<) (sort (copy-list (reduce #'append parts)) #'<)))
    (holds (<= (- (reduce #'max parts :key #'length) (reduce #'min parts :key #'length))
               1))))
