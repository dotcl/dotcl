;;; MAKE-ARRAY with a :ELEMENT-TYPE that is a runtime value reuses what it worked out for the same
;;; specifier object, and still follows the specifier if a list is changed in place or DEFTYPE changes a name.

(defun %mrt-hits () (dotnet:static "DotCL.Runtime" "MakeArrayElementTypeHits"))

(defun %mrt-make (n et) (make-array n :element-type et))

(defvar *mrt-spec* (list 'unsigned-byte 8))

(deftest make-array-runtime-element-type.hits-and-results
  (let ((h0 (%mrt-hits)))
    (let ((a (%mrt-make 3 *mrt-spec*)) (b (%mrt-make 3 *mrt-spec*)) (c (%mrt-make 2 'character))
          (d (%mrt-make 2 'character)) (e (%mrt-make 2 't)) (f (%mrt-make 2 't)))
      (list (>= (- (%mrt-hits) h0) 2)
            (array-element-type a) (array-element-type b) (array-element-type c)
            (array-element-type e) (array-element-type f)
            (length a) (aref a 0) (stringp d) (aref e 0))))
  (t (unsigned-byte 8) (unsigned-byte 8) character t t 3 0 t nil))

(deftest make-array-runtime-element-type.list-changed-in-place
  (let ((spec (list 'unsigned-byte 8)))
    (%mrt-make 2 spec) (%mrt-make 2 spec)
    (setf (second spec) 16)
    (let ((v (%mrt-make 2 spec)))
      (setf (first spec) 'signed-byte (second spec) 32)
      (list (array-element-type v) (array-element-type (%mrt-make 2 spec)))))
  ((unsigned-byte 16) (signed-byte 32)))

(deftype mrt-byte () '(unsigned-byte 8))

(deftest make-array-runtime-element-type.deftype-name-and-errors
  (let ((v1 (%mrt-make 2 'mrt-byte)))
    (eval '(deftype mrt-byte () '(unsigned-byte 16)))
    (let ((v2 (%mrt-make 2 'mrt-byte)))
      (list (array-element-type v1) (array-element-type v2)
            (handler-case (%mrt-make 2 'no-such-type-mrt) (error () :error))
            (handler-case (%mrt-make 2 'no-such-type-mrt) (error () :error)))))
  ((unsigned-byte 8) (unsigned-byte 16) :error :error))

(deftest-compiled-only make-array-runtime-element-type.allocation
  (let ((spec *mrt-spec*))
    (%mrt-make 3 spec)
    (< (round (min-allocated-bytes-logged (lambda () (dotimes (i 1000) (%mrt-make 3 spec)))) 1000) 160))
  t)
