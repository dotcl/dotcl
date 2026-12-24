;;; ARRAY-ELEMENT-TYPE answers a numeric vector's element type from a table (no string parse per call), and
;;; still hands back a fresh list each time, so changing one answer does not change the next.

(defun %aet-bytes (thunk)
  (funcall thunk)
  (round (min-allocated-bytes-logged (lambda () (dotimes (i 1000) (funcall thunk)))) 1000))

(defun %aet-hits () (dotnet:static "DotCL.Runtime" "ElementTypeCacheHits"))

(defun %aet (v) (array-element-type v))

(deftest array-element-type-cache.values
  (list (%aet (make-array 3 :element-type '(unsigned-byte 8)))
        (%aet (make-array 3 :element-type '(signed-byte 32)))
        (%aet (make-array 3 :element-type 'double-float))
        (%aet (make-array 3 :element-type 'single-float))
        (%aet (make-array 3))
        (%aet (make-array 3 :element-type 'character))
        (%aet (make-array 3 :element-type 'bit))
        (%aet "abc")
        (%aet (make-array 3 :element-type '(complex double-float))))
  ((unsigned-byte 8) (signed-byte 32) double-float single-float t character bit character (complex double-float)))

(deftest array-element-type-cache.fresh-list-per-call
  (let* ((v (make-array 3 :element-type '(unsigned-byte 8)))
         (a (%aet v)) (b (%aet v)))
    (setf (second a) 99)
    (nconc a (list :junk))
    (list (eq a b) (equal b '(unsigned-byte 8)) (equal (%aet v) '(unsigned-byte 8))
          (equal (%aet (make-array 1 :element-type '(unsigned-byte 8))) '(unsigned-byte 8))))
  (nil t t t))

(deftest array-element-type-cache.answers-from-the-table
  (let ((v (make-array 3 :element-type '(unsigned-byte 8))))
    (%aet v)
    (let ((h0 (%aet-hits)))
      (dotimes (i 10) (%aet v))
      (> (- (%aet-hits) h0) 5)))
  t)

(deftest-compiled-only array-element-type-cache.allocation
  (let ((v (make-array 3 :element-type '(unsigned-byte 8))))
    (< (%aet-bytes (lambda () (%aet v))) 100))
  t)
