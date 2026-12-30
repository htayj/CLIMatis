(cl:in-package #:clim3-sdl)

(defun copy-memory (to from size)
  (cffi:foreign-funcall "memcpy" :pointer to :pointer from :size size :pointer))

;;; An ordinary store reads a line of memory into the cache before it changes
;;; it.  That is a waste of time if so much is copied that the target is not in
;;; the cache.  MOVNTDQ writes past the cache.  Every x86-64 processor has it.
;;; TO is the address of a line of 64 bytes, and COUNT is not 0.
#+(and sbcl x86-64)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (sb-c:defknown copy-lines-past-cache
      ((unsigned-byte 64) (unsigned-byte 64) (unsigned-byte 64)) (values) ()
    :overwrite-fndb-silently t)

  (sb-c:define-vop (copy-lines-past-cache)
    (:translate copy-lines-past-cache)
    (:policy :fast-safe)
    (:args (to-argument :scs (sb-vm::unsigned-reg) :target to)
	   (from-argument :scs (sb-vm::unsigned-reg) :target from)
	   (count-argument :scs (sb-vm::unsigned-reg) :target count))
    (:arg-types sb-vm::unsigned-num sb-vm::unsigned-num sb-vm::unsigned-num)
    (:temporary (:sc sb-vm::unsigned-reg :from (:argument 0)) to)
    (:temporary (:sc sb-vm::unsigned-reg :from (:argument 1)) from)
    (:temporary (:sc sb-vm::unsigned-reg :from (:argument 2)) count)
    (:temporary (:sc sb-vm::int-sse-reg) a)
    (:temporary (:sc sb-vm::int-sse-reg) b)
    (:temporary (:sc sb-vm::int-sse-reg) c)
    (:temporary (:sc sb-vm::int-sse-reg) d)
    (:generator 100
      (sb-c:move to to-argument)
      (sb-c:move from from-argument)
      (sb-c:move count count-argument)
      LOOP
      (loop for register in (list a b c d)
	    for offset from 0 by 16
	    do (sb-assem:inst movdqu register (sb-vm::ea offset from)))
      (loop for register in (list a b c d)
	    for offset from 0 by 16
	    do (sb-assem:inst movntdq (sb-vm::ea offset to) register))
      (sb-assem:inst add from 64)
      (sb-assem:inst add to 64)
      (sb-assem:inst sub count 1)
      (sb-assem:inst jmp :nz LOOP))))

#+(and sbcl x86-64)
(defun copy-past-cache (to from size)
  (declare (type (unsigned-byte 48) size))
  (let ((to-address (cffi:pointer-address to))
	(from-address (cffi:pointer-address from)))
    (declare (type (unsigned-byte 62) to-address from-address))
    (let* ((head (min size (logand (- to-address) 63)))
	   (count (floor (- size head) 64))
	   (end (+ head (* 64 count))))
      (unless (zerop head)
	(copy-memory to from head))
      (unless (zerop count)
	(copy-lines-past-cache (+ to-address head) (+ from-address head) count))
      (unless (= end size)
	(copy-memory (cffi:inc-pointer to end) (cffi:inc-pointer from end)
		     (- size end)))))
  to)

#-(and sbcl x86-64)
(defun copy-past-cache (to from size)
  (copy-memory to from size))

;;; What was written past the cache can be seen by others only after this.
(defun finish-copies ()
  #+sbcl (sb-thread:barrier (:memory))
  #-sbcl nil)

;;; With fewer pixels than this the target is likely to be in the cache.
(defparameter *past-cache-size* (expt 2 21))
