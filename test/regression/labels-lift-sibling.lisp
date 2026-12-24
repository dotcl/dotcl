;;; A LABELS function that calls a capture-lifted sibling is lifted too: the sibling's function object and the
;;; variables it takes travel as extra arguments, so entering the LABELS allocates no closure for either.

;; B is lifted (it reads and writes the captured state S); A calls B and reads more captured variables, so A
;; would be the one closure per entry that remained.
(defun %lsl-run (n)
  (declare (type fixnum n))
  (let ((stack (list 0)) (pos 0) (total 0) (limit n))
    (declare (type fixnum pos total limit))
    (labels ((push-st (x) (setq stack (cons x stack)) (incf total x) x)
             (read-el (k)
               (if (< pos limit)
                   (progn (incf pos) (push-st (+ k pos)) (incf total))
                   (push-st k))
               (car stack)))
      (let ((acc 0))
        (declare (type fixnum acc))
        (dotimes (i 3) (incf acc (the fixnum (read-el i))))
        (list acc pos total (length stack))))))

(deftest labels-lift-sibling.shared-mutated-capture
  (%lsl-run 10)
  (9 3 12 4))

;; A calls B and B is passed on: the sibling reached through another lifted function, two levels deep.
(defun %lsl-chain (n)
  (declare (type fixnum n))
  (let ((count 0) (log '()) (scale 3))
    (declare (type fixnum count scale))
    (labels ((note (x) (push x log) (incf count))
             (mid (x) (note (* x scale)) (when (> x 0) (note x)))
             (top (x) (mid x) (mid (1+ x)) (values count (length log))))
      (let ((r nil))
        (dotimes (i n) (setq r (multiple-value-list (top i))))
        (list r (reverse (subseq log 0 3)))))))

(deftest labels-lift-sibling.chain-and-multiple-values
  (%lsl-chain 4)
  ((15 15) (3 12 4)))

;; A sibling used as a value (#'note) is not lifted; the result must not change.
(defun %lsl-value (n)
  (let ((seen '()) (k 2))
    (labels ((note (x) (push (* x k) seen))
             (run (x) (note x) (mapc #'note (list x (1+ x))) (length seen)))
      (list (run n) seen))))

(deftest labels-lift-sibling.function-as-value
  (%lsl-value 5)
  (3 (12 10 10)))

;; A BLOCK and a TAGBODY crossed from the lifted caller, and a special bound around the call.
(defvar *lsl-special* 0)
(defun %lsl-control ()
  (let ((out '()) (n 0))
    (declare (type fixnum n))
    (labels ((emit (x) (push (list x *lsl-special*) out) (incf n))
             (visit (x)
               (block found
                 (let ((*lsl-special* x))
                   (emit x)
                   (when (> x 1) (return-from found :early))
                   (emit (+ x 10)))
                 :late)))
      (let ((r (list (visit 0) (visit 5))))
        (tagbody
          (emit 99)
          (go done)
          (emit 100)
         done)
        (list r (reverse out) n)))))

(deftest labels-lift-sibling.block-tagbody-special
  (%lsl-control)
  ((:late :early) ((0 0) (10 0) (5 5) (99 0)) 4))

;; READ-EL is large and takes PUSH-ST's function and captures along as extra arguments.
(defun %lsl-enter (n)
  (declare (type fixnum n))
  (let ((c 0)) (declare (type fixnum c))
    (dotimes (k n) (incf c (the fixnum (%lsl-one 4 k))))
    c))
(defun %lsl-one (limit extra)
  (let ((st (make-array 2 :initial-element 0)))
    (labels ((push-st (x) (setf (svref st 0) x) x)
             (read-el (y)
               (let ((n (svref st 1)))
                 (declare (type fixnum n))
                 (cond ((< n (the fixnum limit))
                        (setf (svref st 1) (1+ n))
                        (push-st (+ y (the fixnum extra))))
                       ((= y 1000) (push-st (* y 2)) (push-st (* y 3)) (push-st (* y 5)))
                       ((= y 2000) (push-st (- y 1)) (push-st (- y 2)) (push-st (- y 3)))
                       ((= y 3000) (setf (svref st 0) (list y y y y)) (push-st y))
                       (t (push-st y)))
                 (svref st 1))))
      (read-el 1)
      (read-el 2))))

(deftest-compiled-only labels-lift-sibling.no-closure-per-entry
  (progn (%lsl-enter 2000)
         (let ((got (/ (min-allocated-bytes (lambda () (%lsl-enter 20000)) 5) 20000.0)))
           ;; before: 328 (the state vector and a closure for READ-EL, 200 bytes, per entry)
           (if (<= got 200) :ok got)))
  :ok)

;; The same LABELS form compiled with and without passing lifted siblings along (*LIFT-SIBLINGS*), same arguments:
;; the results must agree, and with it on the counter shows the lifted path was taken (NIL entries where the shape
;; cannot be lifted, e.g. a captured variable that is assigned).
(defun %lsl-compare (form args)
  (flet ((run (on)
           (progv (list 'dotcl-internal::*lift-siblings* 'dotcl-internal::*lifted-sibling-count*)
               (list on 0)
             (let ((f (compile nil form)))
               (list (multiple-value-list (apply f args))
                     (plusp (symbol-value 'dotcl-internal::*lifted-sibling-count*)))))))
    (let ((on (run t)) (off (run nil)))
      (list (equal (first on) (first off)) (second on) (second off) (car (first on))))))

(defvar *lsl-depth* 0)

;; Lifted caller and lifted sibling, captured variables read-only: BLOCK / RETURN-FROM, a special binding and
;; multiple values cross the sibling call.
(defparameter *lsl-mix*
  '(lambda (vec scale)
    (let ((log (list nil)))
      (labels ((note (x) (setf (car log) (cons (list x *lsl-depth*) (car log))) (values x (length (car log))))
               (scan (i)
                 (block out
                   (let ((*lsl-depth* (1+ *lsl-depth*)))
                     (loop for j from i below (length vec)
                           do (let ((v (svref vec j)))
                                (cond ((eql v :stop) (return-from out (values :stopped j)))
                                      ((eql v :deep) (note (list :deep (* j scale))))
                                      ((numberp v) (note (* v scale)))
                                      (t (note v)))))
                     (multiple-value-bind (a b) (note :end) (values :done (list a b)))))))
        (declare (notinline note scan))
        (multiple-value-bind (r1 r2) (scan 0)
          (multiple-value-bind (r3 r4) (scan 2)
            (list r1 r2 r3 r4 (reverse (car log)))))))))

(deftest-compiled-only labels-lift-sibling.lifted-block-special-values
  (%lsl-compare *lsl-mix* (list (vector 1 2 :deep 4 :stop 6) 10))
  (t t nil (:stopped 4 :stopped 4
            ((10 1) (20 1) ((:deep 20) 1) (40 1) ((:deep 20) 1) (40 1)))))

(deftest-compiled-only labels-lift-sibling.lifted-block-special-values-completing
  (%lsl-compare *lsl-mix* (list (vector 1 :x 3) 7))
  (t t nil (:done (:end 4) :done (:end 6)
            ((7 1) (:x 1) (21 1) (:end 1) (21 1) (:end 1)))))

;; A TAGBODY / GO inside the lifted caller, around calls of the sibling.
(defparameter *lsl-tagbody*
  '(lambda (items limit)
    (let ((acc (list nil)))
      (labels ((emit (x) (push x (car acc)) (length (car acc)))
               (walk (n)
                 (let ((i 0) (r nil))
                   (tagbody
                    top
                      (when (>= i (length items)) (go done))
                      (setq r (emit (list (elt items i) n limit)))
                      (incf i)
                      (when (< i limit) (go top))
                    done)
                   (values r i))))
        (declare (notinline walk))
        (multiple-value-bind (a b) (walk 1)
          (list a b (walk 2) (reverse (car acc))))))))

(deftest-compiled-only labels-lift-sibling.lifted-tagbody-go
  (%lsl-compare *lsl-tagbody* (list (list 'a 'b 'c 'd) 3))
  (t t nil (3 3 6 ((a 1 3) (b 1 3) (c 1 3) (a 2 3) (b 2 3) (c 2 3)))))

;; A DYNAMIC-EXTENT list handed to the sibling.
(defparameter *lsl-dx*
  '(lambda (a b)
    (let ((out (list nil)))
      (labels ((take (l) (push (reduce #'+ l) (car out)) (car (car out)))
               (use (x y)
                 (let ((l (list x y (+ x y) (* x y))))
                   (declare (dynamic-extent l))
                   (take l)
                   (take (cdr l)))))
        (declare (notinline use))
        (list (use a b) (use b a) (car out))))))

(deftest-compiled-only labels-lift-sibling.lifted-dynamic-extent
  (%lsl-compare *lsl-dx* (list 3 4))
  (t t nil (23 22 (22 26 23 26))))

;; Two lifted siblings reaching each other in definition order, and a mutually recursive pair (not liftable: the
;; earlier one names the later). Both must give the same result lifted or not.
(defparameter *lsl-order*
  '(lambda (k)
    (let ((v (vector 0 0)))
      (labels ((a (n) (setf (svref v 0) (+ (svref v 0) n k)) (svref v 0))
               (b (n) (+ (a n) (a (1+ n))))
               (c (n) (let ((x (b n))) (when (> x 100) (setf (svref v 1) x)) (list x (svref v 0) (svref v 1)))))
        (declare (notinline b c))
        (list (c 1) (c 50) (c 7))))))

(deftest-compiled-only labels-lift-sibling.chain-of-three
  (%lsl-compare *lsl-order* (list 2))
  (t t nil ((10 7 0) (171 112 171) (252 131 252))))

(defparameter *lsl-mutual*
  '(lambda (n)
    (let ((seen (list nil)))
      (labels ((ev (k) (push (list :ev k) (car seen)) (if (zerop k) t (od (1- k))))
               (od (k) (push (list :od k) (car seen)) (if (zerop k) nil (ev (1- k)))))
        (list (ev n) (od n) (length (car seen)))))))

(deftest-compiled-only labels-lift-sibling.mutual-recursion
  (%lsl-compare *lsl-mutual* (list 5))
  (t nil nil (nil t 12)))

;; A captured variable that A and B both assign is boxed, so neither is lifted: same results, no lifted path.
(defparameter *lsl-shared*
  '(lambda (n)
    (let ((count 0) (trail nil))
      (labels ((bump (x) (incf count x) (push count trail) count)
               (twice (x) (bump x) (bump (* 2 x)) (setq count (1+ count)) count))
        (list (twice n) (twice 1) count (reverse trail))))))

(deftest-compiled-only labels-lift-sibling.shared-assigned-capture
  (%lsl-compare *lsl-shared* (list 3))
  (t nil nil (10 14 14 (3 9 11 13))))

;; The sibling taken as a value stays a closure, and a function trace on a global called from the lifted pair
;; (and its redefinition after the outer function was compiled) still behave the same.
(defun %lsl-ext (x) (* x 2))
(defparameter *lsl-ext*
  '(lambda (v)
    (let ((out (list nil)))
      (labels ((keep (x) (push x (car out)) x)
               (go-on (x) (keep (%lsl-ext x)) (keep (%lsl-ext (1+ x))) (length (car out))))
        (declare (notinline go-on))
        (list (go-on v) (car out))))))

(deftest-compiled-only labels-lift-sibling.redefined-global-callee
  (let ((f (compile nil *lsl-ext*)) (r nil))
    (push (funcall f 5) r)
    (setf (symbol-function '%lsl-ext) (lambda (x) (+ x 100)))
    (push (funcall f 5) r)
    (setf (symbol-function '%lsl-ext) (lambda (x) (* x 2)))
    (nreverse r))
  ((2 (12 10)) (2 (106 105))))

(deftest-compiled-only labels-lift-sibling.traced-global-callee
  (let ((f (compile nil *lsl-ext*)) (r nil))
    (trace %lsl-ext)
    (unwind-protect (setq r (let ((*trace-output* (make-broadcast-stream))) (funcall f 5)))
      (untrace %lsl-ext))
    r)
  (2 (12 10)))

;; The 8-argument limit: a lifted caller that needs more than eight parameters with the sibling's own captures
;; stays a closure, with the same result.
(defparameter *lsl-wide*
  '(lambda (a b c d e f g)
    (labels ((s (x) (list x a b c d e f g))
             (r (y) (list (s y) (length (s (1+ y))))))
      (r 1))))

(deftest-compiled-only labels-lift-sibling.too-many-captures
  (%lsl-compare *lsl-wide* (list 1 2 3 4 5 6 7))
  (t nil nil ((1 1 2 3 4 5 6 7) 8)))

;; The same two bodies as ordinary DEFUNs, so every evaluator mode (the emit-free one cannot COMPILE) runs them lifted.
(defmacro %lsl-defun (name var) `(defun ,name ,@(cdr (symbol-value var))))
(%lsl-defun %lsl-mix-fn *lsl-mix*)
(%lsl-defun %lsl-tagbody-fn *lsl-tagbody*)

(deftest labels-lift-sibling.defun-block-special-values
  (list (%lsl-mix-fn (vector 1 2 :deep 4 :stop 6) 10) (%lsl-mix-fn (vector 1 :x 3) 7))
  ((:stopped 4 :stopped 4 ((10 1) (20 1) ((:deep 20) 1) (40 1) ((:deep 20) 1) (40 1)))
   (:done (:end 4) :done (:end 6) ((7 1) (:x 1) (21 1) (:end 1) (21 1) (:end 1)))))

(deftest labels-lift-sibling.defun-tagbody-go
  (%lsl-tagbody-fn (list 'a 'b 'c 'd) 3)
  (3 3 6 ((a 1 3) (b 1 3) (c 1 3) (a 2 3) (b 2 3) (c 2 3))))
