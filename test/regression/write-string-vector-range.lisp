;;; WRITE-STRING / WRITE-LINE with :START and :END on a character vector used to
;;; copy the whole vector to a string before choosing the slice. A range of an
;;; append-only adjustable string therefore cost the whole buffer on every piece.

(deftest write-string-vector-range.values
  (let* ((v (let ((v (make-array 20 :element-type 'character :adjustable t
                                  :fill-pointer 10 :initial-element #\a)))
              (replace v "abcdefghij")
              v))
         (base (make-array 6 :element-type 'base-char :adjustable t :fill-pointer 6
                             :initial-contents "abcdef"))
         (disp (make-array 4 :element-type 'character :displaced-to "abcdefgh"
                             :displaced-index-offset 2)))
    (list (with-output-to-string (s) (write-string v s :start 2 :end 6))
          (with-output-to-string (s) (write-line v s :start 2 :end 6))
          (with-output-to-string (s) (write-string v s :start 8))
          (with-output-to-string (s) (write-line v s :end 3))
          (with-output-to-string (s) (write-string v s :start 10 :end 10))
          (with-output-to-string (s) (write-string base s :start 1 :end 4))
          (with-output-to-string (s) (write-line base s :start 2))
          (with-output-to-string (s) (write-string disp s :start 1 :end 3))
          (with-output-to-string (s) (write-line disp s :start 0 :end 2))
          (handler-case (with-output-to-string (s) (write-string v s :start 11))
            (type-error () :type-error))
          (handler-case (with-output-to-string (s) (write-string v s :start 4 :end 3))
            (type-error () :type-error))
          (handler-case (with-output-to-string (s) (write-string base s :start -1))
            (type-error () :type-error))))
  ("cdef" "cdef
" "ij" "abc
" "" "bcd" "cdef
" "de" "cd
" :type-error :type-error :type-error))

(defun %wsvr-bytes (line)
  (let ((v (make-array 100000 :element-type 'character :adjustable t :fill-pointer 100000
                         :initial-element #\x))
        (out (make-string-output-stream)))
    (min-allocated-bytes
      (lambda ()
        (dotimes (i 1000)
          (if line
              (write-line v out :start 10 :end 15)
              (write-string v out :start 10 :end 15)))
        (get-output-stream-string out))
      5)))

(deftest-compiled-only write-string-vector-range.no-whole-vector-copy
  (list (< (%wsvr-bytes nil) 1000000)
        (< (%wsvr-bytes t) 1000000))
  (t t))

;;; Line tracking after a ranged write, and the refusals, as SBCL answers them.
(deftest write-string-vector-range.line-state
  (let ((nl (make-array 5 :element-type 'character :adjustable t :fill-pointer 5
                          :initial-contents (coerce '(#\a #\Newline #\b #\Newline #\c) 'string))))
    (list (with-output-to-string (s) (write-string nl s :start 0 :end 2) (fresh-line s) (write-char #\z s))
          (with-output-to-string (s) (write-string nl s :start 0 :end 1) (fresh-line s) (write-char #\z s))
          (with-output-to-string (s) (write-string nl s :start 2 :end 2) (fresh-line s) (write-char #\z s))
          (with-output-to-string (s) (write-line nl s :start 4) (fresh-line s) (write-char #\z s))
          (handler-case (with-output-to-string (s) (write-string 'abc s :start 0 :end 2)) (error () :error))
          (handler-case (with-output-to-string (s) (write-string #\a s)) (error () :error))
          (handler-case (with-output-to-string (s) (write-line "abc" s :start 4)) (error () :error))
          (handler-case (with-output-to-string (s) (write-string nl s :end 11)) (error () :error))
          (eq nl (write-string nl (make-broadcast-stream) :start 1 :end 2))))
  ("a
z" "a
z" "z" "c
z" :error :error :error :error t))
