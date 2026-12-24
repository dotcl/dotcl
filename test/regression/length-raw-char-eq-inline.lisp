;;; (LENGTH x) used as a count (a loop bound, a comparison) is read as a raw integer, a string answered
;;; inline; CHAR= / CHAR/= of two characters is compared inline. The answers and the errors are those of
;;; SBCL (the type errors for a non-sequence and for a non-character).

(defun %lc-len-loop (x) (let ((s 0)) (dotimes (i (length x)) (incf s (1+ (length x)))) s))
(defun %lc-len-idx (x) (loop for i from 0 below (length x) collect i))
(defun %lc-len-cmp (x i) (= i (length x)))
(defun %lc-len-cmp2 (x) (< (length x) 3))
(defun %lc-run2 (f &rest a) (handler-case (apply f a) (error (e) (type-of e))))
(defun %lc-run (f &rest a) (handler-case (apply f a) (error (e) (type-of e))))
(defun %lc-split (line sep)
  (let ((parts '()) (start 0))
    (loop for i from 0 to (length line)
          do (when (or (= i (length line)) (char= (char line i) sep))
               (push (subseq line start i) parts) (setf start (1+ i))))
    (nreverse parts)))
(defun %lc-ne (line sep) (let ((n 0)) (dotimes (i (length line)) (when (char/= (char line i) sep) (incf n))) n))

(deftest length-raw.counts-and-errors
  (list (%lc-run2 '%lc-len-loop "abc") (%lc-run2 '%lc-len-loop '(1 2)) (%lc-run2 '%lc-len-loop nil)
        (%lc-run2 '%lc-len-loop (vector 1 2 3 4))
        (%lc-run2 '%lc-len-loop (make-array 5 :fill-pointer 2 :adjustable t))
        (%lc-run2 '%lc-len-loop (make-array 3 :element-type 'bit))
        (%lc-run2 '%lc-len-loop 5) (%lc-run2 '%lc-len-loop 'sym) (%lc-run2 '%lc-len-loop (cons 1 2))
        (%lc-run2 '%lc-len-idx "hello") (%lc-run2 '%lc-len-idx #(1 2 3))
        (%lc-run2 '%lc-len-cmp "ab" 2) (%lc-run2 '%lc-len-cmp '(1) 2)
        (%lc-run2 '%lc-len-cmp2 "ab") (%lc-run2 '%lc-len-cmp2 5)
        (%lc-run2 '%lc-len-loop (make-string 3 :initial-element #\x)))
  (12 6 0 20 6 12 type-error type-error type-error (0 1 2 3 4) (0 1 2) t nil t type-error 12))

(deftest char-eq-inline.split-and-errors
  (list (%lc-run '%lc-split "a,b,,c" #\,) (%lc-run '%lc-split "" #\,) (%lc-run '%lc-split "abc" 5)
        (%lc-run '%lc-split "abc" nil) (%lc-run '%lc-split '(1 2) #\a) (%lc-run '%lc-split 5 #\a)
        (%lc-run '%lc-ne "aXbXc" #\X) (%lc-run '%lc-ne "aXbXc" "X"))
  (("a" "b" "" "c") ("") type-error type-error type-error type-error 3 type-error))
