;;; A CONDITION-WAIT that nobody interrupted does not yield the processor when it wakes
;;; (it used to call Thread.Sleep(0) on every wake-up to absorb a poke that was never sent);
;;; a wait that was poked still absorbs it.

(require "dotcl-thread")

(defun %cwy-yields () (dotnet:static "DotCL.Runtime" "WaitAbsorbYields"))

(defun %cwy-pingpong (n)
  (let* ((lock (dotcl-thread:make-lock)) (cv (dotcl-thread:make-condition-variable)) (turn 0)
         (th (dotcl-thread:make-thread
              (lambda ()
                (dotimes (i n)
                  (dotcl-thread:with-lock-held (lock)
                    (loop until (= turn 1) do (dotcl-thread:condition-wait cv lock))
                    (setf turn 0)
                    (dotcl-thread:condition-notify cv)))))))
    (let ((y0 (%cwy-yields)))
      (dotimes (i n)
        (dotcl-thread:with-lock-held (lock)
          (setf turn 1)
          (dotcl-thread:condition-notify cv)
          (loop until (= turn 0) do (dotcl-thread:condition-wait cv lock))))
      (dotcl-thread:thread-join th)
      (- (%cwy-yields) y0))))

(deftest condition-wait-no-yield.unpoked
  (%cwy-pingpong 300)
  0)

(deftest condition-wait-no-yield.poked-wait-still-absorbs
  (let* ((lock (dotcl-thread:make-lock)) (cv (dotcl-thread:make-condition-variable))
         (state (list nil))
         (th (dotcl-thread:make-thread
              (lambda ()
                (dotcl-thread:with-lock-held (lock)
                  (loop until (car state) do (dotcl-thread:condition-wait cv lock))
                  (list :done (%cwy-yields)))))))
    (sleep 0.1)
    (dotcl:interrupt-thread th (lambda () (setf (car state) :interrupted)))
    (let ((r (dotcl-thread:thread-join th)))
      (list (car r) (> (second r) 0))))
  (:done t))
