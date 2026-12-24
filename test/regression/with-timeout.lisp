;;; DOTCL:WITH-TIMEOUT: a body that runs too long gets TIMEOUT-ERROR in its own thread, its cleanup
;;; forms run, calls nest, and a timeout never fires after its body is over.

(defmacro %wt-try (form)
  `(handler-case ,form (dotcl:timeout-error (c) (list :timeout (dotcl:timeout-error-seconds c)))))

(deftest with-timeout.times-out-a-sleep
  (%wt-try (dotcl:with-timeout (0.3) (sleep 5) :late))
  (:timeout 0.3))

(deftest with-timeout.times-out-a-busy-loop
  (%wt-try (dotcl:with-timeout (0.3) (loop)))
  (:timeout 0.3))

(deftest with-timeout.returns-the-values-of-the-body
  (list (multiple-value-list (dotcl:with-timeout (5) (values 1 2 3)))
        (dotcl:with-timeout (nil) (sleep 0.05) :no-limit)
        (dotcl:with-timeout (5) (sleep 0.05) :early))
  ((1 2 3) :no-limit :early))

(deftest with-timeout.cleanup-forms-run
  (let ((log '()))
    (list (%wt-try (dotcl:with-timeout (0.3)
                     (unwind-protect (sleep 5) (push :cleanup log))))
          (reverse log)))
  ((:timeout 0.3) (:cleanup)))

(deftest with-timeout.nested-the-inner-expires
  (list (%wt-try (dotcl:with-timeout (10) (dotcl:with-timeout (0.3) (sleep 5))))
        :after-outer-still-armed
        (handler-case (progn (sleep 0.05) :fine) (dotcl:timeout-error () :leaked)))
  ((:timeout 0.3) :after-outer-still-armed :fine))

(deftest with-timeout.nested-the-outer-expires
  (%wt-try (dotcl:with-timeout (0.3) (dotcl:with-timeout (10) (sleep 5))))
  (:timeout 0.3))

(deftest with-timeout.zero-expires-at-once
  (%wt-try (dotcl:with-timeout (0) (sleep 1) :late))
  (:timeout 0))

(deftest with-timeout.bad-seconds
  (list (handler-case (dotcl:with-timeout ('x) 1) (type-error () :type-error))
        (handler-case (dotcl:with-timeout (-1) 1) (type-error () :type-error)))
  (:type-error :type-error))

(deftest with-timeout.a-late-interrupt-does-not-leak
  ;; many bodies that end about when their time is up; whichever way each goes, nothing fires afterwards
  (let ((fired 0))
    (dotimes (i 150)
      (handler-case (dotcl:with-timeout (0.003) (sleep 0.003)) (dotcl:timeout-error () (incf fired))))
    (sleep 0.3)
    (list (<= 0 fired 150)
          (handler-case (progn (sleep 0.2) :quiet) (dotcl:timeout-error () :leaked))))
  (t :quiet))

(deftest with-timeout.is-an-error-condition
  (list (subtypep 'dotcl:timeout-error 'error)
        (handler-case (error 'dotcl:timeout-error :seconds 7)
          (error (c) (list (typep c 'dotcl:timeout-error) (dotcl:timeout-error-seconds c)))))
  (t (t 7)))

(deftest with-timeout.in-another-thread
  (let* ((result nil)
         (th (dotcl:make-thread (lambda ()
                                  (setf result (%wt-try (dotcl:with-timeout (0.2) (sleep 5))))))))
    (dotcl:thread-join th)
    result)
  (:timeout 0.2))
