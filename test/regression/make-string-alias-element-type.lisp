;;; (make-string n :element-type 'ALIAS) with a DEFTYPE alias of CHARACTER or BASE-CHAR (closure-common's
;;; (deftype rune () 'character), made by (make-rod n)) is answered from a per-DEFTYPE-epoch table: no argument array and
;;; no type parse per call. A redefined alias is looked at again.

(defun %msa-hits () (dotnet:static "DotCL.Runtime" "MakeStringElementTypeHits"))
(defun %msa-make (n et) (make-string n :element-type et))
(defun %msa-bytes (fn &rest args)
  (apply fn args) (apply fn args)
  (floor (min-allocated-bytes-logged (lambda () (dotimes (k 50) (apply fn args)))) 50))

(deftype msa-char () 'character)
(deftype msa-char2 () 'msa-char)
(deftype msa-base () 'base-char)
(deftype msa-fix () 'fixnum)
(deftype msa-moving () 'character)

(deftest %msa-values
  (let* ((a (%msa-make 3 'msa-char)) (b (%msa-make 2 'msa-char2)) (c (%msa-make 2 'msa-base)) (d (%msa-make 0 'msa-char)))
    (list (length a) (length b) (length c) (length d)
          (equal (array-element-type a) (array-element-type (%msa-make 3 'character)))
          (equal (array-element-type c) (array-element-type (%msa-make 2 'base-char)))
          (every (lambda (ch) (zerop (char-code ch))) a)
          (handler-case (%msa-make 2 'msa-fix) (error () :error))
          (handler-case (%msa-make -1 'msa-char) (error () :error))
          (handler-case (%msa-make 2 'msa-undefined-alias) (error () :error))))
  (3 2 2 0 t t t :error :error :error))

(deftest %msa-redefined-alias
  (list (length (%msa-make 4 'msa-moving))
        (progn (deftype msa-moving () 'fixnum) (handler-case (%msa-make 4 'msa-moving) (error () :error)))
        (progn (deftype msa-moving () 'base-char) (array-element-type (%msa-make 4 'msa-moving)))
        (progn (deftype msa-moving () 'character) (array-element-type (%msa-make 4 'msa-moving))))
  (4 :error base-char character))

(deftest-emitting-only %msa-hits-and-allocation
  (let ((h0 (%msa-hits)))
    (%msa-make 3 'msa-char) (%msa-make 3 'msa-char)
    (list (- (%msa-hits) h0)
          (< (%msa-bytes #'%msa-make 4 'msa-char) 100)))
  (2 t))
