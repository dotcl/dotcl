;;; (MAKE-ARRAY n :ELEMENT-TYPE 'CHARACTER ...) with :ADJUSTABLE and / or :FILL-POINTER (the string buffer every
;;; parser makes) is built from a template of the character vector: no element-type name is parsed, upgraded and
;;; compared again for each vector. The vectors are what the general path made: the same type, element type,
;;; fill pointer, adjustability, contents and errors. The counter reads how often the template was used.

(defun %mac-fast () (dotnet:static "DotCL.Runtime" "CharVectorFastMakes"))

(defun mac-buffer (n) (make-array n :adjustable t :fill-pointer 0 :element-type 'character))
(defun mac-fp-t (n) (make-array n :fill-pointer t :element-type 'character))
(defun mac-fp-n (n k) (make-array n :fill-pointer k :element-type 'character))
(defun mac-adj (n) (make-array n :adjustable t :element-type 'character))
(defun mac-simple (n) (make-array n :element-type 'character))
(defun mac-adj-nil (n) (make-array n :adjustable nil :fill-pointer nil :element-type 'character))
(defun mac-key-order (n) (make-array n :element-type 'character :fill-pointer 0 :adjustable t))

(deftest make-array-character-buffer.shape
  (flet ((shape (v) (list (type-of v) (array-element-type v) (length v) (array-total-size v) (adjustable-array-p v)
                          (array-has-fill-pointer-p v) (and (array-has-fill-pointer-p v) (fill-pointer v))
                          (stringp v) (simple-string-p v) (typep v '(vector character)))))
    (list (shape (mac-buffer 20)) (shape (mac-fp-t 5)) (shape (mac-fp-n 5 2)) (shape (mac-adj 4)) (shape (mac-simple 3))
          (shape (mac-adj-nil 3)) (shape (mac-key-order 6)) (shape (mac-buffer 0))))
  (((vector character 20) character 0 20 t t 0 t nil t)
   ((vector character 5) character 5 5 t t 5 t nil t)
   ((vector character 5) character 2 5 t t 2 t nil t)
   ((vector character 4) character 4 4 t nil nil t nil t)
   ((simple-array character (3)) character 3 3 nil nil nil t t t)
   ((simple-array character (3)) character 3 3 nil nil nil t t t)
   ((vector character 6) character 0 6 t t 0 t nil t)
   ((vector character 0) character 0 0 t t 0 t nil t)))

(deftest make-array-character-buffer.contents-and-growth
  (let ((b (mac-buffer 3)) (s (mac-simple 4)))
    (dotimes (i 10) (vector-push-extend (code-char (+ 97 i)) b))
    (list (coerce b 'simple-string) (length b) (>= (array-total-size b) 10) (map 'list #'char-code s)
          (let ((c (mac-fp-t 3))) (list (length c) (map 'list #'char-code c)))
          (progn (setf (fill-pointer b) 2) (coerce b 'simple-string))
          (with-output-to-string (o) (write-string (mac-fp-n 5 0) o) (write-char #\x o))
          (let ((d (mac-adj 3))) (setf (aref d 1) #\z) (adjust-array d 5) (list (length d) (char d 1) (char-code (char d 4))))))
  ("abcdefghij" 10 t (0 0 0 0) (3 (0 0 0)) "ab" "x" (5 #\z 0)))

(deftest make-array-character-buffer.errors
  (list (handler-case (mac-fp-n 3 4) (error () :error))
        (handler-case (mac-fp-n 3 -1) (error () :error))
        (handler-case (make-array 3 :element-type 'character :fill-pointer 'x) (error () :error))
        (handler-case (make-array -1 :element-type 'character :adjustable t) (error () :error))
        (handler-case (make-array 3 :element-type 'character :fill-pointer 0 :adjustable t :initial-element 7) (error () :error))
        (handler-case (make-array '(2 2) :element-type 'character :fill-pointer 0) (error () :error)))
  (:error :error :error :error :error :error))

(deftest make-array-character-buffer.other-forms-are-unchanged
  (list (let ((v (make-array 3 :element-type 'character :adjustable t :fill-pointer 0 :initial-element #\a))) (list (length v) (char v 0)))
        (let ((v (make-array 3 :element-type 'character :initial-contents "abc" :adjustable t))) (coerce v 'simple-string))
        (let ((v (make-array '(2 3) :element-type 'character :initial-element #\q))) (list (array-rank v) (aref v 1 2)))
        (let ((et 'character)) (let ((v (make-array 3 :element-type et :fill-pointer 0 :adjustable t))) (list (type-of v) (array-element-type v))))
        (array-element-type (make-array 3 :element-type 'base-char :adjustable t :fill-pointer 0))
        (array-element-type (make-array 3 :element-type 'standard-char :adjustable t))
        (array-element-type (make-array 3 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
        (array-element-type (make-array 3 :adjustable t :fill-pointer 0)))
  ((0 #\a) "abc" (2 #\q)
   ((vector character 3) character)
   base-char base-char (unsigned-byte 8) t))

(deftest make-array-character-buffer.threads
  (let ((ts (loop repeat 4 collect (dotcl:make-thread (lambda () (let ((n 0)) (dotimes (i 2000) (let ((b (mac-buffer 8))) (vector-push-extend #\a b) (incf n (length b)))) n))))))
    (mapcar #'dotcl-internal::%thread-join ts))
  (2000 2000 2000 2000))

;; the template is what the calls of a loop use
(deftest-compiled-only make-array-character-buffer.counted
  (let ((f0 (%mac-fast)))
    (dotimes (i 100) (mac-buffer 20) (mac-fp-t 3) (mac-fp-n 4 1) (mac-adj 2) (mac-simple 5) (mac-key-order 7))
    (list (- (%mac-fast) f0)
          (let ((f1 (%mac-fast)))
            (dotimes (i 100) (make-array 3 :element-type 'character :initial-element #\a) (make-array 3 :element-type 'base-char :adjustable t) (make-array 3 :adjustable t :fill-pointer 0))
            (- (%mac-fast) f1))))
  (500 0))
