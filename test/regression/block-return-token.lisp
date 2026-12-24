;;; A local function that takes the exit-token protocol (it returns from a block outside itself,
;;; and is only called by name) and whose own body holds a block of the same name as the one it
;;; returns from, with a local function inside that block returning from it. The call of the
;;; inner function sits in the outer function's body; its token names the inner block, and
;;; passing it on past the block turned it into a BLOCK-RETURN-EXCEPTION nothing caught
;;; ("Error: block return", not even a condition).
;;;
;;; BRT-REDUCED is a reduction of the expansion of a MATCH* form with two REAL-SUBTYPE patterns
;;; around a MULTIPLE-VALUE-MATCH (trivia). The free variables are special variables.

(defvar what1370 nil)
(defvar cons290 nil)
(defvar cons152 nil)
(defvar unused-param nil)

(defun brt-reduced (x y)
  (declare (ignorable x y))
  (progn
      nil
      (let
        nil
        nil
        (block
          whole
          (block
            clause
            (flet
              ((fn325
                 (h1 l1)
                 nil
                 (let
                   nil
                   nil
                   (block
                     whole
                     (flet
                       ((fn341
                          (h2 l2)
                          (declare)
                          (return-from
                            whole
                            (let
                              ((what1356 nil))
                              (declare)
                              (lambda
                                (&optional g357 g358 &rest ignore)
                                (declare)
                                (block
                                  whole
                                  (block
                                    clause
                                    (let
                                      ((m1 what1370))
                                      (return-from
                                        whole
                                        (locally
                                          (let
                                            ((what1371 g358))
                                            (declare)
                                            (block
                                              whole
                                              (block
                                                clause
                                                (let
                                                  ((it361 what1371))
                                                  (declare)
                                                  (if
                                                    (eq it361 (quote t))
                                                    (progn
                                                      (locally
                                                        (declare)
                                                        (return-from
                                                          whole
                                                          (locally
                                                            (let
                                                              ((what1374 nil))
                                                              (declare)
                                                              (block
                                                                whole
                                                                (block
                                                                  clause
                                                                  (let
                                                                    ((it366
                                                                       what1374))
                                                                    (declare)
                                                                    (return-from
                                                                      whole
                                                                      (locally
                                                                        (list
                                                                          m1)))))
                                                                (let
                                                                  ((it367
                                                                     what1374))
                                                                  (declare)
                                                                  (return-from
                                                                    whole
                                                                    (locally
                                                                      (return-from
                                                                        clause
                                                                        nil)))))))))))))
                                              (let
                                                ((it368 what1371))
                                                (declare)
                                                (return-from
                                                  whole
                                                  (locally
                                                    (return-from clause nil))))))))))
                                  (let
                                    ((it362 what1370))
                                    (declare)
                                    (let
                                      ((what1375 g358))
                                      (declare)
                                      (block
                                        whole
                                        (let
                                          ((it363 what1375))
                                          (declare)
                                          (return-from
                                            whole
                                            (let
                                              ((what1376 nil))
                                              (declare)
                                              (block
                                                whole
                                                (let
                                                  ((it369 what1376))
                                                  (declare)
                                                  (return-from
                                                    whole
                                                    (locally nil))))))))))))))))
                       nil
                       nil
                       nil
                       nil
                       nil
                       nil
                       nil
                       nil
                       (flet
                         ((fn350 (l2 h2) nil (fn341 h2 l2)))
                         nil
                         (flet
                           ((fn351 (l2 h2) nil (fn350 l2 h2)))
                           nil
                           nil
                           nil
                           nil
                           nil
                           nil
                           (let
                             nil
                             nil
                             (let
                               nil
                               nil
                               (let
                                 (l2 '*)
                                 (let (h2 '*) (fn351 l2 h2)))))
                           nil
                           nil)
                         (flet
                           ((fn352 nil nil (fn350 l2 h2)))
                           nil
                           (flet
                             ((fn353
                                nil
                                (declare)
                                (let
                                  ((h2 (car cons290)))
                                  (let
                                    ((it291 (cdr cons290)))
                                    (declare)
                                    (if
                                      (null it291)
                                      (locally (declare) (fn352 l2 h2)))))))
                             nil
                             nil
                             nil
                             nil
                             nil
                             nil
                             nil
                             nil
                             nil)
                           nil
                           nil)))
                     (return-from clause nil)))))
              nil
              nil
              nil
              nil
              nil
              nil
              nil
              nil
              (flet
                ((fn334 (l1 h1) nil (fn325 h1 l1)))
                nil
                (flet
                  ((fn335 (l1 h1) nil (fn334 l1 h1)))
                  nil
                  nil
                  nil
                  nil
                  nil
                  nil
                  nil
                  nil
                  (let
                    nil
                    nil
                    (let
                      nil
                      nil
                      (let (l1 '*) (let (h1 '*) (fn335 l1 h1))))))
                (flet
                  ((fn336 nil nil (fn334 l1 h1)))
                  nil
                  (flet
                    ((fn337
                       nil
                       (declare)
                       (let
                         ((h1 (car cons152)))
                         (let
                           ((it153 (cdr cons152)))
                           (declare)
                           (if (null it153) (locally (declare) (fn336 l1 h1)))))))
                    nil
                    nil
                    nil
                    nil
                    nil
                    nil
                    nil
                    nil
                    nil)
                  nil
                  nil))))
          nil))))

(deftest block-return-token.reduced-trivia-match
  (multiple-value-list (brt-reduced 'real 'integer))
  (nil))

;;; The token of a function called from a block of the same name, nested inside the block the
;;; function returns from, still leaves the outer block; a token for a block inside the
;;; function's own body is taken there.
(defun brt-work (x) (if (numberp x) (+ x 1) x))

(defun brt-outer-token (x)
  (block w
    (flet ((f (a)
             (when (brt-work a) (return-from w (list :out a)))
             :not-reached))
      (block w
        (f x)
        (f x)
        :inner-fell-through)
      :outer-fell-through)))

(defun brt-own-block (x)
  (block outer
    (flet ((f (a)
             (block w
               (flet ((g (b) (when (brt-work b) (return-from w (list :g b))) :no))
                 (g a)
                 (g a)
                 :not-reached))
             (when (eq a :leave) (return-from outer :left))
             :fell))
      (list (f x) (f x)))))

(deftest block-return-token.neighbours
  (list (brt-outer-token 1)
        (brt-own-block 1)
        (brt-own-block :leave))
  ((:out 1) (:fell :fell) :left))

;;; More exits through the same token protocol: cleanup forms and handlers on the way out,
;;; multiple values, and a closure that returns from a block outside the function.
(defun brt-unwind (x)
  (let ((log nil))
    (list (block w
            (flet ((f (a)
                     (unwind-protect (return-from w (list :f a))
                       (push :cleanup log))))
              (f x)
              :not-reached))
          (reverse log))))

(defun brt-handler (x)
  (block w
    (flet ((f (a)
             (handler-case (return-from w (list :left a))
               (error () :caught))))
      (f x)
      :not-reached)))

(defun brt-handler-inner (x)
  (block w
    (flet ((f (a)
             (return-from w
               (block w
                 (flet ((g (b)
                          (handler-case (return-from w (list :g b))
                            (error () :caught))))
                   (g a)
                   :not-reached)))))
      (f x)
      :not-reached)))

(defun brt-values (x)
  (block w
    (flet ((f (a) (return-from w (values a (1+ a) :three))))
      (f x)
      :not-reached)))

(defun brt-values-inner (x)
  (block w
    (flet ((f (a)
             (return-from w
               (block w
                 (flet ((g (b) (return-from w (values b :g))))
                   (g a)
                   :not-reached)))))
      (f x)
      :not-reached)))

(defun brt-closure (x)
  (block w
    (let ((k (lambda (v) (return-from w (list :closure v)))))
      (flet ((f (a) (funcall k a)))
        (f x)
        :not-reached))))

(defun brt-closure-outer (x)
  (block outer
    (flet ((f (a)
             (block w
               (funcall (lambda (v) (return-from outer (list :out v))) a)
               :not-reached)))
      (f x)
      :not-reached)))

(deftest block-return-token.cleanup-and-handlers
  (list (brt-unwind 1) (brt-handler 1) (brt-handler-inner 1))
  (((:f 1) (:cleanup)) (:left 1) (:g 1)))

(deftest block-return-token.multiple-values
  (list (multiple-value-list (brt-values 1))
        (multiple-value-list (brt-values-inner 1)))
  ((1 2 :three) (1 :g)))

(deftest block-return-token.closures
  (list (brt-closure 1) (brt-closure-outer 1))
  ((:closure 1) (:out 1)))
