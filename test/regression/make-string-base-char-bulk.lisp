;;; A base string made from a Lisp string (MAKE-STRING with :ELEMENT-TYPE BASE-CHAR, or through a DEFTYPE alias of
;;; BASE-CHAR, and the conversions to a base string) is checked and copied in one block. The result, the element
;;; type, and the error for a character that is not a base character are those of the character-at-a-time loop.

(deftype mbc-base () 'base-char)
(deftype mbc-char () 'character)
(deftype mbc-std () 'standard-char)

(defun mbc-bulk () (dotnet:static "DotCL.Runtime" "BaseStringBulkCopies"))

(deftest make-string-base.sizes-and-types
  (list (let ((s (make-string 0 :element-type 'base-char))) (list (length s) (array-element-type s) (simple-string-p s)))
        (let ((s (make-string 1 :element-type 'base-char))) (list (length s) (char-code (char s 0)) (array-element-type s)))
        (let ((s (make-string 5 :element-type 'base-char :initial-element #\x))) (list (coerce s 'list) (array-element-type s)))
        (let ((s (make-string 3 :element-type 'mbc-base :initial-element #\y))) (list (coerce s 'list) (array-element-type s)))
        (let ((s (make-string 3 :element-type 'mbc-base))) (list (length s) (every (lambda (c) (= (char-code c) 0)) s)))
        (let ((s (make-string 2 :element-type 'mbc-std :initial-element #\z))) (list (coerce s 'list) (array-element-type s)))
        (let ((s (make-string 2 :element-type 'mbc-char :initial-element #\w))) (list (coerce s 'list) (array-element-type s))))
  ((0 base-char t) (1 0 base-char) ((#\x #\x #\x #\x #\x) base-char) ((#\y #\y #\y) base-char) (3 t)
   ((#\z #\z) base-char) ((#\w #\w) character)))

(deftest make-string-base.limit-of-base-characters
  (list (let ((s (make-string 2 :element-type 'base-char :initial-element (code-char 127)))) (map 'list #'char-code s))
        (handler-case (make-string 2 :element-type 'base-char :initial-element (code-char 128)) (error () :error))
        (handler-case (make-string 2 :element-type 'base-char :initial-element (code-char 955)) (error () :error))
        (handler-case (make-string 2 :element-type 'mbc-base :initial-element (code-char 233)) (error () :error))
        (handler-case (make-string 2 :element-type 'base-char :initial-element 65) (error () :error)))
  ((127 127) :error :error :error :error))

(deftest make-string-base.stores-and-conversions
  (let ((s (make-string 4 :element-type 'base-char :initial-element #\a)))
    (setf (char s 1) #\b (char s 3) #\d)
    (list (coerce s 'list)
          (handler-case (progn (setf (char s 0) (code-char 233)) :stored) (error () :error))
          (let ((b (coerce "hello" 'simple-base-string))) (list (length b) (array-element-type b) (coerce b 'list)))
          (handler-case (coerce (string (code-char 955)) 'simple-base-string) (error () :error))
          (handler-case (coerce (format nil "ab~Ccd" (code-char 8364)) 'simple-base-string) (error () :error))
          (equal (make-string 3 :element-type 'base-char :initial-element #\q) "qqq")
          (length (make-string 100000 :element-type 'base-char :initial-element #\k))))
  ((#\a #\b #\a #\d) :error (5 base-char (#\h #\e #\l #\l #\o)) :error :error t 100000))

(deftest-compiled-only make-string-base.bulk-path-is-taken
  (let ((b0 (mbc-bulk)))
    (make-string 10 :element-type 'base-char)
    (make-string 10 :element-type 'mbc-base :initial-element #\a)
    (make-string 10 :element-type 'character)
    (handler-case (make-string 10 :element-type 'base-char :initial-element (code-char 200)) (error () nil))
    (- (mbc-bulk) b0))
  2)
