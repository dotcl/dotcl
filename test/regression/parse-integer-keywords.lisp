;;; (PARSE-INTEGER string k v ...) with any of :START :END :RADIX :JUNK-ALLOWED written as literal keywords, each
;;; once, is a direct call: no argument array and no keyword parsing (:start alone, or :junk-allowed with :radix,
;;; 104 B and 57-64 ns a call; a line-oriented parser spent 9% of its time there). Same values and errors as the
;;; general call for every subset of the keywords. Expected values from SBCL.

(require "dotcl-thread")

(defun %pk-bytes (thunk)
  (funcall thunk)
  (min-allocated-bytes-logged thunk 3))

(defvar *pk-line* (copy-seq "  key1234 = Value 3702  "))
(declaim (notinline pk-start pk-start-junk pk-radix-junk pk-end pk-all pk-tail pk-values))
(defun pk-start (s n) (parse-integer s :start n))
(defun pk-start-junk (s n) (parse-integer s :start n :junk-allowed t))
(defun pk-radix-junk (s) (parse-integer s :radix 16 :junk-allowed t))
(defun pk-end (s n) (parse-integer s :end n))
(defun pk-all (s a b r j) (parse-integer s :junk-allowed j :end b :radix r :start a))
(defun pk-tail (s) (parse-integer s :start 18))
(defun pk-values (s) (values (parse-integer s :start 18)))

(defmacro %pk-loop (form) `(lambda () (let ((s nil)) (dotimes (i 10000) (setq s ,form)) s)))

(deftest-compiled-only parse-integer-keywords.no-array
  (list (< (%pk-bytes (%pk-loop (pk-start *pk-line* 18))) 100000)
        (< (%pk-bytes (%pk-loop (pk-start-junk *pk-line* 18))) 100000)
        (< (%pk-bytes (%pk-loop (pk-radix-junk "ff"))) 100000)
        (< (%pk-bytes (%pk-loop (pk-end "12345" 3))) 100000)
        (< (%pk-bytes (%pk-loop (pk-all *pk-line* 18 22 10 nil))) 100000)
        (< (%pk-bytes (%pk-loop (pk-tail *pk-line*))) 100000)
        (< (%pk-bytes (%pk-loop (pk-values *pk-line*))) 100000))
  (t t t t t t t))

(deftest parse-integer-keywords.values
  (list (multiple-value-list (pk-start *pk-line* 18))
        (multiple-value-list (pk-start "123456" 2))
        (multiple-value-list (pk-start-junk *pk-line* 18))
        (multiple-value-list (pk-start-junk *pk-line* 2))
        (multiple-value-list (pk-start-junk "12abc" 0))
        (multiple-value-list (pk-radix-junk "ffzz"))
        (multiple-value-list (pk-radix-junk "zz"))
        (multiple-value-list (pk-radix-junk ""))
        (multiple-value-list (pk-end "12345" 3))
        (multiple-value-list (pk-end "12345" nil))
        (multiple-value-list (pk-end " 12 " 3))
        (multiple-value-list (pk-all *pk-line* 18 22 10 nil))
        (multiple-value-list (pk-all "-ff" 0 3 16 nil))
        (multiple-value-list (pk-all "101" 0 3 2 nil))
        (multiple-value-list (pk-all "zz" 0 2 36 nil))
        (multiple-value-list (pk-all "12x" 0 3 10 t))
        (multiple-value-list (pk-all "+7 " 0 3 10 nil))
        (multiple-value-list (pk-tail *pk-line*))
        (pk-tail *pk-line*) (pk-values *pk-line*)
        (multiple-value-bind (v i) (pk-start-junk *pk-line* 18) (list v i))
        (nth-value 1 (pk-start "xx99" 2))
        (multiple-value-list (funcall #'pk-radix-junk "7f"))
        (multiple-value-call #'list (pk-start "5" 0) (pk-start "66" 0)))
  ((3702 24) (3456 6) (3702 22) (nil 2) (12 2) (255 2) (nil 0) (nil 0) (123 3) (12345 5) (12 3)
   (3702 22) (-255 3) (5 3) (1295 2) (12 2) (7 3) (3702 24) 3702 3702 (3702 22) 4 (127 2) (5 1 66 2)))

(deftest parse-integer-keywords.errors
  (list (handler-case (pk-start "12x" 0) (parse-error () :parse-error))
        (handler-case (pk-start "" 0) (parse-error () :parse-error))
        (handler-case (pk-start "12" 5) (error () :bounds))
        (handler-case (pk-start "12" -1) (error () :bad-index))
        (handler-case (pk-start "12" 'a) (error () :bad-index))
        (handler-case (pk-end "12" 5) (error () :bounds))
        (handler-case (pk-all "12" 1 0 10 nil) (error () :bounds))
        (handler-case (pk-all "12" 0 2 1 nil) (error () :bad-radix))
        (handler-case (pk-all "12" 0 2 37 nil) (error () :bad-radix))
        (handler-case (pk-all "12" 0 2 nil nil) (error () :bad-radix))
        (handler-case (pk-radix-junk 5) (error () :type-error))
        (handler-case (pk-start-junk 'abc 0) (error () :type-error)))
  (:parse-error :parse-error :bounds :bad-index :bad-index :bounds :bounds :bad-radix :bad-radix :bad-radix
   :type-error :type-error))

(deftest parse-integer-keywords.other-shapes-unchanged
  (list (multiple-value-list (parse-integer "12" :start 0 :start 1))
        (multiple-value-list (parse-integer "12" :junk-allowed t :junk-allowed nil))
        (multiple-value-list (parse-integer "12x" :junk-allowed t :allow-other-keys t))
        (multiple-value-list (parse-integer "12" :bogus 1 :allow-other-keys t))
        (let ((k :radix)) (multiple-value-list (parse-integer "ff" k 16))))
  ((12 2) (12 2) (12 2) (12 2) (255 2)))

(deftest parse-integer-keywords.threads
  (let* ((ths (loop for k below 4
                    collect (let ((k k))
                              (dotcl-thread:make-thread
                               (lambda ()
                                 (let ((ok t))
                                   (dotimes (i 3000)
                                     (multiple-value-bind (v n) (pk-start (format nil "x~D" (+ i k)) 1)
                                       (unless (and (= v (+ i k)) (= n (length (format nil "x~D" (+ i k))))) (setq ok nil)))
                                     (unless (eql (pk-radix-junk "ff") 255) (setq ok nil)))
                                   ok))))))
         (results (mapcar #'dotcl-thread:thread-join ths)))
    results)
  (t t t t))
