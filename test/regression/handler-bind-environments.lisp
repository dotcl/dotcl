;;; HANDLER-BIND against threads, handlers that signal, HANDLER-CASE / RESTART-CASE, non-local exits through UNWIND-PROTECT
;;; and WITH-OPEN-FILE, deep recursion and the async path (dotcl:async / await). The expected values are the results of the
;;; previous release (0.1.38), which keeps its handler clusters in a list: the array-based cluster stack must agree.

(require "dotcl-thread")

(defmacro hbt-t (name expected &body body)
  `(deftest ,(intern (format nil "HANDLER-BIND-ENV.~a" (symbol-name name))) (progn ,@body) ,expected))

(defvar *log* nil)
(defun logp (x) (push x *log*))

;; (1) threads
(defun hbt-join (th) (dotcl-thread:thread-join th))
(hbt-t thread-child-own-handler (:CHILD)
  (progn (setq *log* nil)
    (hbt-join (dotcl-thread:make-thread
      (lambda ()
        (ignore-errors
          (handler-bind ((error (lambda (c) (declare (ignore c)) (logp :child))))
            (error "x"))))))
    (reverse *log*)))
(hbt-t thread-parent-handler-visible-in-child NIL
  (progn (setq *log* nil)
    (handler-bind ((error (lambda (c) (declare (ignore c)) (logp :parent))))
      (hbt-join (dotcl-thread:make-thread (lambda () (signal (make-condition 'simple-error :format-control "x"))))))
    (reverse *log*)))
(hbt-t thread-loop-handlers-per-thread (0 200 400 600)
  (progn (setq *log* nil)
    (let ((ths (loop for k below 4 collect
                 (let ((k k))
                   (dotcl-thread:make-thread
                    (lambda ()
                      (let ((n 0))
                        (dotimes (i 200)
                          (ignore-errors
                            (handler-bind ((error (lambda (c) (declare (ignore c)) (incf n k))))
                              (error "x"))))
                        n)))))))
      (mapcar #'hbt-join ths))))
;; (2) handler inside handler
(hbt-t handler-inner-bind (:OUTER :INNER)
  (progn (setq *log* nil)
    (ignore-errors
      (handler-bind ((error (lambda (c) (declare (ignore c)) (logp :outer)
                              (ignore-errors
                                (handler-bind ((error (lambda (c2) (declare (ignore c2)) (logp :inner))))
                                  (error "second"))))))
        (error "first")))
    (reverse *log*)))
(hbt-t handler-signals-from-handler (:W :CAUGHT)
  (progn (setq *log* nil)
    (handler-case
        (handler-bind ((warning (lambda (c) (declare (ignore c)) (logp :w) (error "from-handler"))))
          (signal (quote simple-warning) :format-control "w"))
      (error () (logp :caught)))
    (reverse *log*)))
(hbt-t handler-sees-outer-handlers-removed (:B :A)
  (progn (setq *log* nil)
    (ignore-errors
      (handler-bind ((error (lambda (c) (declare (ignore c)) (logp :a))))
        (handler-bind ((error (lambda (c) (declare (ignore c)) (logp :b)
                                (ignore-errors (error "again")))))
          (error "x"))))
    (reverse *log*)))
;; (3) mixes
(hbt-t case-inside-bind (:CASE)
  (progn (setq *log* nil)
    (handler-bind ((error (lambda (c) (declare (ignore c)) (logp :bind))))
      (handler-case (error "x") (error () (logp :case))))
    (reverse *log*)))
(hbt-t bind-inside-case (:BIND :CASE)
  (progn (setq *log* nil)
    (handler-case (handler-bind ((error (lambda (c) (declare (ignore c)) (logp :bind)))) (error "x"))
      (error () (logp :case)))
    (reverse *log*)))
(hbt-t restart-case-with-bind (42 (:H :RESTART))
  (progn (setq *log* nil)
    (list (restart-case
              (handler-bind ((error (lambda (c) (declare (ignore c)) (logp :h) (invoke-restart 'use-value 42))))
                (error "x"))
            (use-value (v) (logp :restart) v))
          (reverse *log*))))
(hbt-t bind-in-loop-with-restarts (0 10 20)
  (progn (setq *log* nil)
    (loop for i below 3
          collect (restart-case
                      (handler-bind ((error (lambda (c) (declare (ignore c)) (invoke-restart 'skip i))))
                        (error "x"))
                    (skip (v) (* v 10))))))
;; (4) unwind-protect / with-open-file
(hbt-t nonlocal-exit-through-unwind-protect (:H :CLEANUP)
  (progn (setq *log* nil)
    (block out
      (handler-bind ((error (lambda (c) (declare (ignore c)) (logp :h) (return-from out :left))))
        (unwind-protect (error "x") (logp :cleanup))))
    (reverse *log*)))
(hbt-t nonlocal-exit-through-with-open-file (:LEFT (:H) NIL)
  (progn (setq *log* nil)
    (let* ((stream nil)
           (r (block out
                (handler-bind ((error (lambda (c) (declare (ignore c)) (logp :h) (return-from out :left))))
                  (with-open-file (s (regression-temp-file "hbt-scratch.txt") :direction :output :if-exists :supersede)
                    (setq stream s)
                    (write-line "x" s)
                    (error "x"))))))
      (list r (reverse *log*) (open-stream-p stream)))))
(hbt-t throw-through-bind (:THROWN (:H :CLEAN))
  (progn (setq *log* nil)
    (list (catch 'k (handler-bind ((error (lambda (c) (declare (ignore c)) (logp :h) (throw 'k :thrown))))
                      (error "x")))
          (progn (handler-case (error "after") (error () (logp :clean))) (reverse *log*)))))
;; (5) deep recursion
(defun hbt-deep (n)
  (if (zerop n)
      (handler-case (error "bottom") (error () 0))
      (handler-bind ((error (lambda (c) (declare (ignore c)) (logp n))))
        (+ 1 (hbt-deep (1- n))))))
(hbt-t deep-recursion (3000 T)
  (let ((d0 (values (dotcl:%handler-cluster-depth))))
    (list (hbt-deep 3000) (= d0 (values (dotcl:%handler-cluster-depth))))))
(defun hbt-deep-signal (n)
  (if (zerop n)
      (error "bottom")
      (handler-bind ((error (lambda (c) (declare (ignore c)) (when (zerop (mod n 1000)) (logp n)))))
        (+ 1 (hbt-deep-signal (1- n))))))
(hbt-t deep-signal-through-all (:CAUGHT (1000 2000 3000) T)
  (progn (setq *log* nil)
    (let ((d0 (values (dotcl:%handler-cluster-depth))))
      (list (handler-case (hbt-deep-signal 3000) (error () :caught))
            (reverse *log*)
            (= d0 (values (dotcl:%handler-cluster-depth)))))))
;; (6) async
(defun %a-fr (v) (dotnet:static "System.Threading.Tasks.Task" "FromResult" v))
(hbt-t async-bind-across-await (:CAUGHT-OUTER (:HANDLED))
  (progn (setq *log* nil)
    (list (handler-case
              (dotnet:await
               (dotcl:async
                 (handler-bind ((error (lambda (c) (declare (ignore c)) (logp :handled))))
                   (dotcl:await (dotnet:static "System.Threading.Tasks.Task" "Delay" 5))
                   (error "boom"))))
            (error () :caught-outer))
          (reverse *log*))))
(hbt-t async-bind-in-loop ((1 2) (:FIRST :SECOND))
  (progn (setq *log* nil)
    (list (dotnet:await
           (dotcl:async
             (let ((acc nil))
               (ignore-errors
                (handler-bind ((error (lambda (c) (declare (ignore c)) (logp :first))))
                  (push (dotcl:await (%a-fr 1)) acc)
                  (error "x")))
               (ignore-errors
                (handler-bind ((error (lambda (c) (declare (ignore c)) (logp :second))))
                  (push (dotcl:await (%a-fr 2)) acc)
                  (error "y")))
               (nreverse acc))))
          (reverse *log*))))
(hbt-t async-outer-handler-snapshot (:INNER :CAUGHT)
  (progn (setq *log* nil)
    (handler-bind ((error (lambda (c) (declare (ignore c)) (logp :outer))))
      (handler-case
          (dotnet:await
           (dotcl:async
             (handler-bind ((error (lambda (c) (declare (ignore c)) (logp :inner))))
               (dotcl:await (dotnet:static "System.Threading.Tasks.Task" "Delay" 5))
               (error "boom"))))
        (error () (logp :caught))))
    (reverse *log*)))
;; The two tasks may resume on two threads at once, so each keeps its own log.
(hbt-t async-reentry-two-tasks ((:A) (:B))
  (flet ((job (tag)
           (let ((seen nil))
             (dotcl:async
               (ignore-errors
                (handler-bind ((error (lambda (c) (declare (ignore c)) (push tag seen))))
                  (dotcl:await (dotnet:static "System.Threading.Tasks.Task" "Delay" 5))
                  (error "x")))
               seen))))
    (let ((a (job :a)) (b (job :b)))
      (list (dotnet:await a) (dotnet:await b)))))
