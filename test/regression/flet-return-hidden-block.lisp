;;; A local function whose body RETURNs from an outer BLOCK NIL is substituted at a call inside a LOOP
;;; (which has a NIL block of its own) without throwing: the body still means the outer block.

(defun %frh-bytes (thunk)
  (funcall thunk)
  (round (min-allocated-bytes-logged (lambda () (dotimes (i 200) (funcall thunk)))) 200))

(defun %frh-split (string &key max (separator '(#\Space #\Tab)))
  (block ()
    (let ((list nil) (words 0) (end (length string)))
      (when (zerop end) (return nil))
      (flet ((separatorp (char) (find char separator))
             (done () (return (cons (subseq string 0 end) list))))
        (loop
          :for start = (if (and max (>= words (1- max)))
                           (done)
                           (position-if #'separatorp string :end end :from-end t))
          :do (when (null start) (done))
              (push (subseq string (1+ start) end) list)
              (incf words)
              (setf end start))))))

(defun %frh-find (list target)
  ;; two nested hidden blocks: DONE returns from the outer NIL block, the loop's own NIL block is
  ;; left by the inner RETURN.
  (block ()
    (flet ((hit (x) (return (list :found x))))
      (dolist (x list)
        (loop for y from 0 below 3
              do (when (and (eql x target) (= y 1)) (hit x))
                 (when (eql y 2) (return)))))
    :none))

(defun %frh-uw (n)
  (let ((log '()))
    (block ()
      (flet ((out (v) (return (list v (reverse log)))))
        (unwind-protect
             (loop for i from 0
                   do (push i log)
                      (when (>= i n) (out :done)))
          (push :cleanup log))))))

(defun %frh-in-closure (list)
  ;; called from inside a lambda: not substituted, and still correct
  (block ()
    (flet ((done () (return :closure-exit)))
      (mapc (lambda (x) (when (eql x 3) (done))) list)
      :not-found)))

(deftest flet-return-hidden-block.split-values
  (list (%frh-split "alpha,beta,gamma" :separator ",")
        (%frh-split "" :separator ",")
        (%frh-split "abc" :separator ",")
        (%frh-split "a,b,c,d" :separator "," :max 2)
        (%frh-split (format nil "a b~Cc" #\Tab)))
  (("alpha" "beta" "gamma") nil ("abc") ("a,b,c" "d") ("a" "b" "c")))

(deftest flet-return-hidden-block.nested-and-hidden
  (list (%frh-find '(1 2 3) 2) (%frh-find '(1 2 3) 9))
  ((:found 2) :none))

(deftest flet-return-hidden-block.unwind-protect
  (%frh-uw 2)
  (:done (0 1 2)))

(deftest flet-return-hidden-block.in-closure
  (list (%frh-in-closure '(1 2 3 4)) (%frh-in-closure '(1 2)))
  (:closure-exit :not-found))

(deftest-compiled-only flet-return-hidden-block.no-throw
  (< (%frh-bytes (lambda () (%frh-split "alpha,beta,gamma,delta,epsilon" :separator ","))) 1000)
  t)
