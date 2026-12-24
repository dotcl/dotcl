;;; A parameter declared (SIMPLE-ARRAY CHARACTER (*)) takes a string without asking the general
;;; type test: a LispString is always a simple vector of CHARACTER (TYPEP says the same). The
;;; entry check of a string argument cost twice that of a vector of the same declared type.

(defun %dsa-string-arg (s) (declare (type (simple-array character (*)) s)) (length s))
(defun %dsa-string-arg3 (s) (declare (type (simple-array character (3)) s)) (length s))

(deftest declared-string-argument-check.accepts-strings
  (list (%dsa-string-arg "abc") (%dsa-string-arg (make-string 5 :initial-element #\x))
        (%dsa-string-arg3 "abc"))
  (3 5 3))

(deftest declared-string-argument-check.still-refuses-others
  (flet ((try (f x) (handler-case (funcall f x) (type-error () :type-error))))
    (list (try #'%dsa-string-arg 5)
          (try #'%dsa-string-arg nil)
          (try #'%dsa-string-arg (make-array 3 :element-type 'character :fill-pointer 2))
          (try #'%dsa-string-arg (make-array 3 :element-type '(unsigned-byte 8)))
          (try #'%dsa-string-arg3 "ab")
          (try #'%dsa-string-arg3 (list 1 2 3))))
  (:type-error :type-error :type-error :type-error :type-error :type-error))

;;; The check of a string argument asks no general TYPEP: the count of general interpretations does not
;;; move over a thousand calls (before: the entry check was twice as slow as a byte vector's).
(defun %dsa-general () (dotnet:static "DotCL.Runtime" "TypepGeneralCallCount"))

(deftest-compiled-only declared-string-argument-check.asks-no-general-typep
  (let ((s (make-string 1 :initial-element #\a)))
    (dotimes (i 10) (%dsa-string-arg s) (%dsa-string-arg3 "abc"))
    (let ((g0 (%dsa-general)))
      (dotimes (i 1000) (%dsa-string-arg s))
      (let ((g1 (%dsa-general)))
        (dotimes (i 1000) (%dsa-string-arg3 "abc"))
        (list (- g1 g0) (- (%dsa-general) g1)))))
  (0 0))
