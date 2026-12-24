;;; DOTCL-FLOAT bit conversions: values at the edges, and that a call is not a
;;; reflective DOTNET:STATIC lookup (about 500 bytes of garbage per call; the
;;; direct runtime functions allocate only the result).

(require "dotcl-float")

(deftest dotcl-float-bits.double-roundtrip
  (mapcar (lambda (b) (dotcl-float:double-float-bits (dotcl-float:bits-double-float b)))
          '(0 1 #x000FFFFFFFFFFFFF #x0010000000000000 #x3FF0000000000000
            #x7FEFFFFFFFFFFFFF #x7FF0000000000000 #x7FF0000000000001
            #x7FF8000000000000 #x8000000000000000 #x8000000000000001
            #xBFF0000000000000 #xFFF0000000000000 #xFFF8000000000000
            #xFFFFFFFFFFFFFFFF))
  (0 1 #x000FFFFFFFFFFFFF #x0010000000000000 #x3FF0000000000000
   #x7FEFFFFFFFFFFFFF #x7FF0000000000000 #x7FF0000000000001
   #x7FF8000000000000 #x8000000000000000 #x8000000000000001
   #xBFF0000000000000 #xFFF0000000000000 #xFFF8000000000000
   #xFFFFFFFFFFFFFFFF))

(deftest dotcl-float-bits.double-values
  (list (dotcl-float:bits-double-float #x3FF8000000000000)
        (dotcl-float:bits-double-float #xBFF0000000000000)
        (dotcl-float:bits-double-float 1)
        (dotcl-float:bits-double-float #x0010000000000000)
        (dotcl-float:double-float-bits 1.5d0)
        (dotcl-float:double-float-bits -2d0)
        (dotcl-float:double-float-bits -0d0)
        (dotcl-float:double-float-bits 0d0)
        (dotcl-float:double-float-bits least-positive-double-float)
        (dotcl-float:double-float-bits dotcl-float:+double-float-negative-infinity+)
        (minusp (float-sign (dotcl-float:bits-double-float #x8000000000000000)))
        (dotcl-float:float-nan-p (dotcl-float:bits-double-float #x7FF0000000000001))
        (dotcl-float:float-infinity-p (dotcl-float:bits-double-float #xFFF0000000000000)))
  (1.5d0 -1d0 4.9406564584124654d-324 2.2250738585072014d-308
   #x3FF8000000000000 #xC000000000000000 #x8000000000000000 0 1
   #xFFF0000000000000 t t t))

(deftest dotcl-float-bits.single-roundtrip
  (mapcar (lambda (b) (dotcl-float:single-float-bits (dotcl-float:bits-single-float b)))
          '(0 1 #x007FFFFF #x00800000 #x3F800000 #x7F7FFFFF #x7F800000
            #x7F800001 #x7FC00000 #x80000000 #x80000001 #xBF800000
            #xFF800000 #xFFC00000 #xFFFFFFFF))
  (0 1 #x007FFFFF #x00800000 #x3F800000 #x7F7FFFFF #x7F800000
   #x7F800001 #x7FC00000 #x80000000 #x80000001 #xBF800000
   #xFF800000 #xFFC00000 #xFFFFFFFF))

(deftest dotcl-float-bits.single-values
  (list (dotcl-float:bits-single-float #x3FC00000)
        (dotcl-float:bits-single-float #xBF800000)
        (dotcl-float:bits-single-float 1)
        (dotcl-float:single-float-bits 1.5)
        (dotcl-float:single-float-bits -2.0)
        (dotcl-float:single-float-bits -0.0)
        (dotcl-float:single-float-bits least-positive-single-float)
        (dotcl-float:single-float-bits dotcl-float:+single-float-positive-infinity+)
        (dotcl-float:float-nan-p (dotcl-float:bits-single-float #x7F800001)))
  (1.5 -1.0 1.4012985e-45 #x3FC00000 #xC0000000 #x80000000 1 #x7F800000 t))

(deftest dotcl-float-bits.bits-above-width-are-masked
  (list (dotcl-float:bits-double-float (+ #x3FF0000000000000 (expt 2 64)))
        (dotcl-float:bits-double-float (- #x3FF0000000000000 (expt 2 64)))
        (dotcl-float:bits-single-float (+ #x3F800000 (expt 2 32)))
        (dotcl-float:bits-single-float (- #x3F800000 (expt 2 32))))
  (1d0 1d0 1.0 1.0))

(defun %float-bits-loop ()
  (let ((x 0))
    (dotimes (i 1000)
      (setq x (dotcl-float:bits-double-float (+ #x3FF0000000000000 i)))
      (setq x (dotcl-float:double-float-bits x))
      (setq x (dotcl-float:bits-single-float (+ #x3F800000 i)))
      (setq x (dotcl-float:single-float-bits x)))
    x))

(deftest-compiled-only dotcl-float-bits.no-reflection-garbage
  (progn (%float-bits-loop)
         ;; 4 conversions x 1000: about 500 bytes each through DOTNET:STATIC, under 100 now.
         (< (min-allocated-bytes #'%float-bits-loop) 400000))
  t)
