;;; dotcl:async with the control flow a handler is written in: IF and the
;;; macros that expand to it (WHEN, UNLESS, COND, CASE, AND, OR), SETQ, an await in
;;; the argument of a call, LET with an await binding, MULTIPLE-VALUE-BIND, and
;;; loops (DOTIMES, DOLIST, DO, LOOP, BLOCK / RETURN-FROM / TAGBODY / GO) with an
;;; await in the body. Each used to stop with "ASYNC: unsupported form containing
;;; await", so a WebSocket echo loop, or any `if (await x)', could not be written.

(defun %acf-fr (n)
  (dotnet:static-generic "System.Threading.Tasks.Task" "FromResult" '("System.Int32") n))

(defun %acf-delay () (dotnet:static "System.Threading.Tasks.Task" "Delay" 1))

(defmacro %acf (&body body) `(dotnet:await (dotcl:async ,@body)))

(deftest async-control-flow.if
  (list (%acf (if (dotcl:await (%acf-fr 1)) :then :else))
        (%acf (if nil (dotcl:await (%acf-fr 1)) (dotcl:await (%acf-fr 2))))
        (%acf (if (= 1 (dotcl:await (%acf-fr 2))) :a :b))
        (%acf (if nil :a)))
  (:then 2 :b nil))

(deftest async-control-flow.conditionals
  (list (%acf (when t (dotcl:await (%acf-fr 5))))
        (%acf (unless nil (dotcl:await (%acf-fr 6)) 7))
        (%acf (cond ((plusp (dotcl:await (%acf-fr 0))) 1) (t (dotcl:await (%acf-fr 2)))))
        (%acf (case (dotcl:await (%acf-fr 2)) (1 :one) (2 (dotcl:await (%acf-delay)) :two) (t :other)))
        (%acf (list (and (dotcl:await (%acf-fr 1)) (dotcl:await (%acf-fr 2)))
                    (or nil (dotcl:await (%acf-fr 3))))))
  (5 7 2 :two (2 3)))

(deftest async-control-flow.setq-and-call-arguments
  (list (%acf (let ((n 0)) (setq n (dotcl:await (%acf-fr 5))) n))
        (%acf (+ 1 (dotcl:await (%acf-fr 2)) (dotcl:await (%acf-fr 3))))
        (%acf (list (dotcl:await (%acf-fr 1)) :x (dotcl:await (%acf-fr 2))))
        (%acf (let ((a (dotcl:await (%acf-fr 1))) (b (dotcl:await (%acf-fr 2)))) (list a b)))
        (%acf (multiple-value-bind (a b) (values 1 2) (+ a b (dotcl:await (%acf-fr 3))))))
  (5 6 (1 :x 2) (1 2) 6))

(deftest async-control-flow.argument-order
  (let ((trace nil))
    (flet ((note (x) (push x trace) x))
      (%acf (list (note 1) (dotcl:await (%acf-fr (note 2))) (note 3))))
    (nreverse trace))
  (1 2 3))

(deftest async-control-flow.dotimes-and-dolist
  (list (%acf (let ((s 0)) (dotimes (i 5) (dotcl:await (%acf-delay)) (incf s (dotcl:await (%acf-fr i)))) s))
        (%acf (let ((acc nil)) (dolist (x '(1 2 3)) (push (dotcl:await (%acf-fr (* x x))) acc)) (nreverse acc))))
  (10 (1 4 9)))

(deftest async-control-flow.do-and-loop
  (list (%acf (do ((i 0 (1+ i)) (s 0)) ((= i 4) s) (incf s (dotcl:await (%acf-fr i)))))
        (%acf (loop for i from 1 to 4 collect (dotcl:await (%acf-fr i))))
        (%acf (let ((n 0)) (loop (when (>= n 3) (return (list :done n))) (incf n (dotcl:await (%acf-fr 1))))))
        (%acf (loop for x in '(1 2 3) while (< (dotcl:await (%acf-fr x)) 3) collect x)))
  (6 (1 2 3 4) (:done 3) (1 2)))

(deftest async-control-flow.block-and-return-from
  (list (%acf (block b (dotcl:await (%acf-delay)) (return-from b :early) :late))
        (%acf (let ((s 0))
                (dotimes (i 3) (dotimes (j 3) (when (= j 2) (return)) (incf s (dotcl:await (%acf-fr (+ i j))))))
                s)))
  (:early 9))

(deftest async-control-flow.tagbody-and-go
  (%acf (let ((n 0) (acc nil))
          (tagbody
           top
             (when (>= n 3) (go done))
             (push (dotcl:await (%acf-fr n)) acc)
             (incf n)
             (go top)
           done)
          (nreverse acc)))
  (0 1 2))

(deftest async-control-flow.handler-case-in-a-loop
  (%acf (let ((n 0))
          (dotimes (i 3)
            (handler-case (progn (dotcl:await (%acf-delay)) (when (= i 1) (error "x")) (incf n))
              (error () (incf n 10))))
          n))
  12)

(deftest async-control-flow.error-in-a-loop-faults-the-task
  (handler-case (%acf (dotimes (i 3) (dotcl:await (%acf-delay)) (when (= i 1) (error "boom"))) :fin)
    (error () :caught))
  :caught)

(deftest async-control-flow.declarations-stay-with-their-variables
  (%acf (let* ((a (dotcl:await (%acf-fr 1))) (b (* a 2))) (declare (fixnum a b)) (+ a b)))
  3)

;; A loop whose body only sometimes waits must not deepen the stack by a call per
;; iteration. Compiled, 300000 iterations take milliseconds; the interpreter is
;; too slow for the number that overflowed the stack.
(deftest-emitting-only async-control-flow.loop-without-waiting-keeps-the-stack
  (flet ((run (n)
           (dotnet:await (dotcl:async (let ((s 0))
                                        (dotimes (i n) (when (= i -1) (dotcl:await (%acf-delay))) (incf s))
                                        s)))))
    (run 300000))
  300000)
