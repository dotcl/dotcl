;;; SUBTYPEP of two COMMON-LISP symbols is answered from a cache once it has been computed, with
;;; the same two values; a DEFTYPE drops the cache, and symbols outside COMMON-LISP are never cached.

(defun %spc-hits () (dotnet:static "DotCL.Runtime" "SubtypepPairCacheHits"))

(defparameter *spc-names*
  '(character base-char standard-char string simple-string integer fixnum bignum real number float
    single-float double-float rational ratio sequence list cons null symbol keyword vector
    simple-vector array t nil atom function hash-table condition error))

(defun %spc-all ()
  (loop for a in *spc-names*
        append (loop for b in *spc-names*
                     collect (multiple-value-list (subtypep a b)))))

(deftest subtypep-cl-pair-cache.same-answers-cached-and-computed
  (let* ((first (%spc-all)) (h0 (%spc-hits)) (second (%spc-all)))
    (list (equal first second) (> (- (%spc-hits) h0) 500)))
  (t t))

(deftest subtypep-cl-pair-cache.values
  (list (multiple-value-list (subtypep 'fixnum 'integer))
        (multiple-value-list (subtypep 'integer 'fixnum))
        (multiple-value-list (subtypep 'base-char 'character))
        (multiple-value-list (subtypep 'character 'base-char))
        (multiple-value-list (subtypep 'character 'base-char))
        (multiple-value-list (subtypep 'string 'sequence)))
  ((t t) (nil t) (t t) (nil t) (nil t) (t t)))

(deftype spc-user-type () 'integer)

(deftest subtypep-cl-pair-cache.deftype-clears-and-user-symbols-are-not-cached
  (progn
    (subtypep 'integer 'number) (subtypep 'integer 'number)
    (let ((h0 (%spc-hits)))
      (subtypep 'spc-user-type 'number) (subtypep 'spc-user-type 'number)
      (subtypep 'spc-user-type 'cl:number)
      (let ((user-hits (- (%spc-hits) h0)))
        (eval '(deftype spc-user-type-2 () 'string))
        (let ((h1 (%spc-hits)))
          (subtypep 'integer 'number)
          (list user-hits (- (%spc-hits) h1)
                (multiple-value-list (subtypep 'integer 'number))
                (multiple-value-list (subtypep 'spc-user-type 'number)))))))
  (0 0 (t t) (t t)))
