;;; (READ-FROM-STRING string) with one argument is a direct call with no argument array, and in single-value
;;; position or at the tail of a function it answers its caller's value mode: a plain number read from a string
;;; (yason's parse-number, every JSON number) built a 32 B argument array and a 40 B MvReturn. Same values for
;;; every kind of string, number and way of calling.

(require "dotcl-thread")

(defun %rf-bytes (thunk)
  (funcall thunk)
  (min-allocated-bytes-logged thunk 3))

(declaim (notinline rf-tail rf-values rf-mvb rf-mvb2 rf-adj rf-opts))
(defun rf-tail (s) (read-from-string s))
(defun rf-values (s) (values (read-from-string s)))
(defun rf-mvb (s) (multiple-value-bind (v p) (read-from-string s) (if (plusp p) v nil)))
(defun rf-mvb2 (s) (multiple-value-bind (v p) (read-from-string s) (list v p)))
(defun rf-adj (s)
  (let ((b (make-array 16 :element-type 'character :adjustable t :fill-pointer 0)))
    (loop for c across s do (vector-push-extend c b))
    (values (read-from-string b))))
(defun rf-opts (s) (read-from-string s nil :eof :start 1))

(defmacro %rf-loop (form) `(lambda () (let ((s nil)) (dotimes (i 10000) (setq s ,form)) s)))

(deftest-compiled-only read-from-string-tail-value-mode.no-array-no-values-record
  (list (< (%rf-bytes (%rf-loop (rf-tail "12345"))) 100000)
        (< (%rf-bytes (%rf-loop (rf-values "12345"))) 100000)
        (< (%rf-bytes (%rf-loop (rf-mvb "12345"))) 100000)
        (< (%rf-bytes (%rf-loop (rf-values "-7"))) 100000))
  (t t t t))

(deftest read-from-string-tail-value-mode.values
  (list (multiple-value-list (rf-tail "12345")) (multiple-value-list (rf-tail "-7")) (multiple-value-list (rf-tail "+8"))
        (multiple-value-list (rf-tail "0")) (multiple-value-list (rf-tail "12.5")) (multiple-value-list (rf-tail "1/2"))
        (multiple-value-list (rf-tail "123456789012345678901234567890"))
        (multiple-value-list (rf-tail "1e3")) (multiple-value-list (rf-tail "foo")) (multiple-value-list (rf-tail "(1 2 3)"))
        (multiple-value-list (rf-tail "12 ")) (multiple-value-list (rf-tail "12 34"))
        (multiple-value-list (rf-tail "\"str\"")) (multiple-value-list (rf-tail ":kw"))
        (rf-values "42") (rf-values "(a b)") (rf-values "4.5")
        (rf-mvb2 "99") (rf-mvb2 "x y")
        (rf-adj "321") (rf-adj "1.5") (rf-adj "-12")
        (multiple-value-list (rf-opts "x77 8")) (rf-mvb "7")
        (nth-value 1 (rf-tail "12345"))
        (multiple-value-call #'list (rf-tail "1") (rf-tail "22"))
        (multiple-value-list (funcall #'read-from-string "55"))
        (multiple-value-list (apply #'read-from-string (list "66")))
        (handler-case (rf-tail "") (end-of-file () :eof))
        (handler-case (rf-tail "(1 2") (end-of-file () :eof))
        (handler-case (rf-tail 5) (error () :type-error))
        (let ((*read-default-float-format* 'double-float)) (type-of (rf-values "12.5")))
        (type-of (rf-values "12.5")))
  ((12345 5) (-7 2) (8 2) (0 1) (12.5 4) (1/2 3) (123456789012345678901234567890 30) (1000.0 3) (foo 3)
   ((1 2 3) 7) (12 3) (12 3) ("str" 5) (:kw 3) 42 (a b) 4.5 (99 2) (x 2)
   321 1.5 -12 (77 4) 7 5 (1 1 22 2) (55 2) (66 2) :eof :eof :type-error double-float single-float))

(deftest read-from-string-tail-value-mode.threads
  (let* ((ths (loop for k below 4
                    collect (let ((k k))
                              (dotcl-thread:make-thread
                               (lambda ()
                                 (let ((ok t))
                                   (dotimes (i 3000)
                                     (multiple-value-bind (v n) (rf-tail (format nil "~D" (+ i k)))
                                       (unless (and (= v (+ i k)) (= n (length (format nil "~D" (+ i k))))) (setq ok nil)))
                                     (unless (eql (rf-values "5") 5) (setq ok nil)))
                                   ok))))))
         (results (mapcar #'dotcl-thread:thread-join ths)))
    results)
  (t t t t))
