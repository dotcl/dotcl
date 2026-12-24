;;; GETHASH at the tail of a function (a lookup wrapper) answers its caller's value mode: a caller that wants
;;; one value, or reads two out of the thread state, no longer gets a 40 B MvReturn built and taken apart
;;; (every (defun lookup (k) (gethash k *table*)) call). (VALUES (GETHASH ..)) and a returned LET variable in
;;; single-value position take the primary-only entry. Same values for every way of calling.

(require "dotcl-thread")

(defun %gt-bytes (thunk)
  (funcall thunk)
  (min-allocated-bytes-logged thunk 3))

(defvar *gt-h* (make-hash-table :test 'equal))
(setf (gethash "a" *gt-h*) 1 (gethash "b" *gt-h*) nil)
(declaim (notinline gt-tail gt-special gt-default gt-values gt-let gt-if gt-cond))
(defun gt-tail (h k) (gethash k h))
(defun gt-special (k) (gethash k *gt-h*))
(defun gt-default (h k) (gethash k h :dflt))
(defun gt-values (h k) (values (gethash k h)))
(defun gt-let (h k) (let ((x (gethash k h))) x))
(defun gt-if (h k f) (if f (gethash k h) (values nil nil)))
(defun gt-cond (h k f) (cond ((eq f :a) (gethash k h)) (t (gethash k h :other))))

(defun %gt-run-one (n) (let ((s nil)) (dotimes (i n) (setq s (gt-tail *gt-h* "a"))) s))
(defun %gt-run-special (n) (let ((s nil)) (dotimes (i n) (setq s (gt-special "a"))) s))
(defun %gt-run-values (n) (let ((s nil)) (dotimes (i n) (setq s (gt-values *gt-h* "a"))) s))
(defun %gt-run-let (n) (let ((s nil)) (dotimes (i n) (setq s (gt-let *gt-h* "a"))) s))
(defun %gt-run-mvb (n) (let ((s 0)) (dotimes (i n) (multiple-value-bind (v p) (gt-tail *gt-h* "a") (when p (setq s v)))) s))
(defun %gt-run-if (n) (let ((s nil)) (dotimes (i n) (setq s (gt-if *gt-h* "a" t))) s))
(defun %gt-run-default (n) (let ((s nil)) (dotimes (i n) (setq s (gt-default *gt-h* "zz"))) s))

(deftest-compiled-only gethash-tail-value-mode.no-values-record
  (list (< (%gt-bytes (lambda () (%gt-run-one 10000))) 100000)
        (< (%gt-bytes (lambda () (%gt-run-special 10000))) 100000)
        (< (%gt-bytes (lambda () (%gt-run-values 10000))) 100000)
        (< (%gt-bytes (lambda () (%gt-run-let 10000))) 100000)
        (< (%gt-bytes (lambda () (%gt-run-mvb 10000))) 100000)
        (< (%gt-bytes (lambda () (%gt-run-if 10000))) 100000)
        (< (%gt-bytes (lambda () (%gt-run-default 10000))) 100000))
  (t t t t t t t))

(deftest gethash-tail-value-mode.values
  (list (multiple-value-list (gt-tail *gt-h* "a"))
        (multiple-value-list (gt-tail *gt-h* "b"))
        (multiple-value-list (gt-tail *gt-h* "zz"))
        (multiple-value-list (gt-special "a"))
        (multiple-value-list (gt-default *gt-h* "zz"))
        (multiple-value-list (gt-default *gt-h* "a"))
        (multiple-value-list (gt-values *gt-h* "a"))
        (multiple-value-list (gt-let *gt-h* "b"))
        (multiple-value-list (gt-if *gt-h* "a" t))
        (multiple-value-list (gt-if *gt-h* "a" nil))
        (multiple-value-list (gt-cond *gt-h* "a" :a))
        (multiple-value-list (gt-cond *gt-h* "zz" :b))
        (gt-tail *gt-h* "a")
        (list (gt-tail *gt-h* "a"))
        (multiple-value-bind (v p) (gt-tail *gt-h* "b") (list v p))
        (multiple-value-bind (v p) (gt-tail *gt-h* "zz") (list v p))
        (multiple-value-call #'list (gt-tail *gt-h* "a") (gt-tail *gt-h* "zz"))
        (nth-value 1 (gt-tail *gt-h* "a"))
        (multiple-value-list (funcall #'gt-tail *gt-h* "a"))
        (multiple-value-list (apply #'gt-tail (list *gt-h* "b")))
        (multiple-value-list (gt-tail (make-hash-table) 'k))
        (handler-case (gt-tail :not-a-table "a") (error () :type-error))
        (handler-case (multiple-value-list (gt-tail nil 1)) (error () :type-error-2)))
  ((1 t) (nil t) (nil nil) (1 t) (:dflt nil) (1 t) (1) (nil) (1 t) (nil nil) (1 t) (:other nil)
    1 (1) (nil t) (nil nil) (1 t nil nil) t (1 t) (nil t) (nil nil) :type-error :type-error-2))

;; A table that changes between calls, and the key a function's own recursion looks up
(defvar *gt-memo* (make-hash-table))
(declaim (notinline gt-fib))
(defun gt-fib (n)
  (or (gethash n *gt-memo*)
      (setf (gethash n *gt-memo*) (if (< n 2) n (+ (gt-fib (- n 1)) (gt-fib (- n 2)))))))
(deftest gethash-tail-value-mode.memo
  (progn (clrhash *gt-memo*) (list (gt-fib 30) (hash-table-count *gt-memo*) (multiple-value-list (gt-special "a"))))
  (832040 31 (1 t)))

(deftest gethash-tail-value-mode.threads
  (let* ((ths (loop for k below 4
                    collect (let ((k k))
                              (dotcl-thread:make-thread
                               (lambda ()
                                 (let ((ok t) (h (make-hash-table)))
                                   (setf (gethash k h) (* k 10))
                                   (dotimes (i 3000)
                                     (multiple-value-bind (v p) (gt-tail h k)
                                       (unless (and (eql v (* k 10)) p) (setq ok nil)))
                                     (unless (eql (gt-values h k) (* k 10)) (setq ok nil))
                                     (unless (equal (multiple-value-list (gt-tail h -1)) '(nil nil)) (setq ok nil)))
                                   ok))))))
         (results (mapcar #'dotcl-thread:thread-join ths)))
    results)
  (t t t t))
