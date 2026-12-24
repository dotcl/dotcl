;;; PARSE-INTEGER, FIND-SYMBOL, READ-LINE and SUBTYPEP at the tail of a function answer their caller's value
;;; mode: a caller that wants one value no longer gets a 40 B MvReturn built and taken apart (cl-unicode's
;;; parse-hex, (defun f (s) (parse-integer s))). Same values for every way of calling.

(require "dotcl-thread")

(defun %rd-bytes (thunk)
  (funcall thunk)
  (min-allocated-bytes-logged thunk 3))

(declaim (notinline rd-pi rd-pi-se rd-pi-junk rd-pi-radix rd-pi-sej rd-fs1 rd-fs2 rd-sub rd-rl))
(defun rd-pi (s) (parse-integer s))
(defun rd-pi-se (s) (parse-integer s :start 1 :end 4))
(defun rd-pi-junk (s) (parse-integer s :junk-allowed t))
(defun rd-pi-radix (s) (parse-integer s :radix 16))
(defun rd-pi-sej (s) (parse-integer s :start 1 :end 4 :junk-allowed t))
(defun rd-fs1 (s) (find-symbol s))
(defun rd-fs2 (s p) (find-symbol s p))
(defun rd-sub (a b) (subtypep a b))
(defun rd-rl (in) (read-line in nil :eof))

(defmacro %rd-loop (form) `(lambda () (let ((s nil)) (dotimes (i 10000) (setq s ,form)) s)))

(deftest-compiled-only reader-tail-value-mode.no-values-record
  (list (< (%rd-bytes (%rd-loop (rd-pi "12345"))) 100000)
        (< (%rd-bytes (%rd-loop (rd-pi-se "x1234y"))) 100000)
        (< (%rd-bytes (%rd-loop (rd-pi-junk "12x"))) 100000)
        (< (%rd-bytes (%rd-loop (rd-pi-radix "ff"))) 100000)
        (< (%rd-bytes (%rd-loop (rd-pi-sej "x1234y"))) 100000)
        (< (%rd-bytes (%rd-loop (rd-fs1 "CAR"))) 100000)
        (< (%rd-bytes (%rd-loop (rd-fs2 "CAR" :cl))) 100000)
        (< (%rd-bytes (%rd-loop (rd-sub 'fixnum 'integer))) 100000))
  (t t t t t t t t))

;; READ-LINE returns the line itself (80 B); the MvReturn was 40 B more
(defvar *rd-text* (format nil "~{~A~%~}" (loop repeat 20000 collect "line of text")))
(deftest-compiled-only reader-tail-value-mode.read-line
  (let ((in (make-string-input-stream *rd-text*)))
    (< (%rd-bytes (lambda () (dotimes (i 10000) (rd-rl in)))) 1000000))
  t)

(deftest reader-tail-value-mode.values
  (list (multiple-value-list (rd-pi "12345")) (multiple-value-list (rd-pi "-7"))
        (multiple-value-list (rd-pi-se "x1234y")) (multiple-value-list (rd-pi-junk "12x"))
        (multiple-value-list (rd-pi-junk "xx")) (multiple-value-list (rd-pi-radix "ff"))
        (multiple-value-list (rd-pi-sej "x12yz")) (multiple-value-list (rd-pi-sej "xzzz"))
        (rd-pi "99") (list (rd-pi-radix "10"))
        (multiple-value-bind (v i) (rd-pi-se "x1234y") (list v i))
        (multiple-value-bind (v i) (rd-pi-junk "12x") (list v i))
        (nth-value 1 (rd-pi "12345"))
        (multiple-value-call #'list (rd-pi "5") (rd-pi "6"))
        (multiple-value-list (funcall #'rd-pi "42"))
        (handler-case (rd-pi "12x") (parse-error () :parse-error))
        (handler-case (rd-pi "") (parse-error () :parse-error))
        (handler-case (rd-pi-radix "zz") (parse-error () :parse-error))
        (handler-case (rd-pi-se "ab") (error () :bounds))
        (handler-case (rd-pi 5) (error () :type-error))
        (multiple-value-list (rd-fs1 "CAR")) (multiple-value-list (rd-fs1 "RD-NO-SUCH-SYMBOL-XYZ"))
        (multiple-value-list (rd-fs2 "CAR" :cl)) (multiple-value-list (rd-fs2 "NOPE-RD" :cl))
        (multiple-value-list (rd-fs2 "LIST" :cl-user))
        (rd-fs1 "CAR") (multiple-value-bind (s st) (rd-fs2 "CAR" :cl) (list (symbol-name s) st))
        (multiple-value-list (rd-sub 'fixnum 'integer)) (multiple-value-list (rd-sub 'integer 'fixnum))
        (multiple-value-list (rd-sub 'list 'sequence)) (rd-sub 'fixnum 'integer)
        (multiple-value-bind (a b) (rd-sub 'string 'vector) (list a b))
        (nth-value 1 (rd-sub 'cons 'list)))
  ((12345 5) (-7 2) (123 4) (12 2) (nil 0) (255 2) (12 3) (nil 1) 99 (16)
   (123 4) (12 2) 5 (5 1 6 1) (42 2)
   :parse-error :parse-error :parse-error :bounds :type-error
   (car :inherited) (nil nil) (car :external) (nil nil) (list :inherited)
   car ("CAR" :external)
   (t t) (nil t) (t t) t (t t) t))

(deftest reader-tail-value-mode.read-line-values
  (let ((in (make-string-input-stream (format nil "ab~%cd"))))
    (list (multiple-value-list (rd-rl in)) (multiple-value-list (rd-rl in)) (multiple-value-list (rd-rl in))
          (progn (setq in (make-string-input-stream (format nil "x~%")))
                 (multiple-value-bind (l m) (rd-rl in) (list l m)))
          (nth-value 1 (rd-rl (make-string-input-stream "no newline")))
          (rd-rl (make-string-input-stream (format nil "one~%")))))
  (("ab" nil) ("cd" t) (:eof t) ("x" nil) t "one"))

(deftest reader-tail-value-mode.threads
  (let* ((ths (loop for k below 4
                    collect (let ((k k))
                              (dotcl-thread:make-thread
                               (lambda ()
                                 (let ((ok t))
                                   (dotimes (i 3000)
                                     (multiple-value-bind (v n) (rd-pi (format nil "~D" (+ i k)))
                                       (unless (and (= v (+ i k)) (= n (length (format nil "~D" (+ i k))))) (setq ok nil)))
                                     (unless (eq (rd-fs1 "CAR") 'car) (setq ok nil))
                                     (unless (eq (rd-sub 'fixnum 'integer) t) (setq ok nil)))
                                   ok))))))
         (results (mapcar #'dotcl-thread:thread-join ths)))
    results)
  (t t t t))
