;;; (MAKE-STRING n :ELEMENT-TYPE 'CHARACTER) and 'BASE-CHAR take the direct three-argument entry (no
;;; argument array, no type parse); a DEFTYPE alias of either is kept per DEFTYPE epoch (see make-string-alias-element-type);
;;; every other element type still takes the general path.

(defun %mse-hits () (dotnet:static "DotCL.Runtime" "MakeStringElementTypeHits"))

(defun %mse-make (n et) (make-string n :element-type et))

(deftype mse-user-char () 'character)

(deftest make-string-element-type-direct.counter-and-results
  (let* ((h0 (%mse-hits))
         (a (make-string 3 :element-type 'character))
         (b (make-string 4 :element-type 'base-char))
         (c (%mse-make 5 'character))
         (d (%mse-make 0 'base-char))
         (hits (- (%mse-hits) h0)))
    (list hits (length a) (length b) (length c) (length d)
          (array-element-type a) (array-element-type b)
          (stringp a) (stringp b)
          (every (lambda (ch) (zerop (char-code ch))) a)))
  (4 3 4 5 0 character base-char t t t))

(deftest make-string-element-type-direct.alias-takes-the-cached-entry-others-the-general-path
  (let* ((h0 (%mse-hits))
         (a (%mse-make 2 'standard-char))
         (b (%mse-make 2 'mse-user-char))
         (d (make-string 3 :element-type 'character :initial-element #\x)))
    (list (- (%mse-hits) h0) (length a) (length b) d))
  (1 2 2 "xxx"))

(deftest make-string-element-type-direct.errors
  (list (handler-case (%mse-make -1 'character) (error () :error))
        (handler-case (%mse-make 'a 'character) (error () :error))
        (handler-case (%mse-make 2 'integer) (error () :error))
        (handler-case (%mse-make 2 '(unsigned-byte 8)) (error () :error)))
  (:error :error :error :error))

;;; A compound type that names CHARACTER gives the same kind of string as the plain symbol.

(deftest make-string-element-type-direct.or-character-same-result
  (let ((s (%mse-make 3 '(or character))))
    (list (length s) (equal (array-element-type s) (array-element-type (%mse-make 3 'character)))
          (typep s '(simple-array character (*)))
          (equal (type-of s) (type-of (%mse-make 3 'character)))))
  (3 t t t))
