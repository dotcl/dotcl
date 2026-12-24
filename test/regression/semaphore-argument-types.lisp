;;; MAKE-SEMAPHORE :COUNT must be a non-negative integer and SIGNAL-SEMAPHORE's N a positive integer.

(require "dotcl-thread")

(deftest semaphore-arguments.type-errors
  (let ((s (dotcl-thread:make-semaphore :count 1)))
    (list (handler-case (dotcl-thread:make-semaphore :count 1.5) (type-error () :err))
          (handler-case (dotcl-thread:make-semaphore :count -1) (type-error () :err))
          (handler-case (dotcl-thread:make-semaphore :count nil) (type-error () :err))
          (handler-case (dotcl-thread:signal-semaphore s -1) (type-error () :err))
          (handler-case (dotcl-thread:signal-semaphore s 0) (type-error () :err))
          (handler-case (dotcl-thread:signal-semaphore s 1.5) (type-error () :err))
          (progn (dotcl-thread:signal-semaphore s 2) :ok)
          (progn (dotcl-thread:wait-on-semaphore s) (dotcl-thread:wait-on-semaphore s)
                 (dotcl-thread:wait-on-semaphore s) :three)))
  (:err :err :err :err :err :err :ok :three))

;;; Counts up to 2^64-1 are accepted (as SBCL); a value too large for the host int saturates,
;;; so a token can still be taken afterwards. 2^64 and above is a type error.
(deftest semaphore-arguments.large-counts-accepted
  (flet ((takes (n)
           (let ((s (dotcl-thread:make-semaphore :count n)))
             (dotcl-thread:wait-on-semaphore s :timeout 1))))
    (list (takes most-positive-fixnum)
          (takes (expt 2 31))
          (takes (expt 2 40))
          (takes (1- (expt 2 64)))
          (handler-case (dotcl-thread:make-semaphore :count (expt 2 64)) (type-error () :err))
          (handler-case (dotcl-thread:signal-semaphore (dotcl-thread:make-semaphore) (expt 2 64))
            (type-error () :err))))
  (t t t t :err :err))

(deftest semaphore-arguments.signal-large
  (let ((s (dotcl-thread:make-semaphore)))
    (dotcl-thread:signal-semaphore s most-positive-fixnum)
    (dotcl-thread:signal-semaphore s most-positive-fixnum)
    (dotcl-thread:signal-semaphore s (1- (expt 2 64)))
    (list (dotcl-thread:wait-on-semaphore s :timeout 1)
          (dotcl-thread:wait-on-semaphore s :timeout 1)))
  (t t))
