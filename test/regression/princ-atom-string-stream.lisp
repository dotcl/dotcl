;;; PRINC of a fixnum or a symbol to a string output stream: the text the printer variables ask for.

(defun %pa-princ (x) (with-output-to-string (s) (princ x s)))

(defpackage :pa-test-pkg (:use) (:export #:ext))

(deftest princ-atom-string-stream.defaults
  (list (%pa-princ 0) (%pa-princ -5) (%pa-princ 12345) (%pa-princ 1000000000000)
        (%pa-princ -999999999999999) (%pa-princ (expt 2 70)) (%pa-princ (- (expt 3 40)))
        (%pa-princ 'hello-world) (%pa-princ :keyword) (%pa-princ (make-symbol "UNINT"))
        (%pa-princ '|a b|) (%pa-princ '|MiXed|) (%pa-princ 'pa-test-pkg:ext) (%pa-princ nil) (%pa-princ t))
  ("0" "-5" "12345" "1000000000000" "-999999999999999" "1180591620717411303424"
   "-12157665459056928801" "HELLO-WORLD" "KEYWORD" "UNINT" "a b" "MiXed" "EXT" "NIL" "T"))

(deftest princ-atom-string-stream.print-base-and-radix
  (list (let ((*print-base* 2)) (%pa-princ 5))
        (let ((*print-base* 16)) (%pa-princ 255))
        (let ((*print-base* 36)) (%pa-princ 35))
        (let ((*print-base* 8)) (%pa-princ -64))
        (let ((*print-radix* t)) (%pa-princ 255))
        (let ((*print-base* 16) (*print-radix* t)) (%pa-princ 255))
        (let ((*print-base* 2) (*print-radix* t)) (%pa-princ -5))
        (let ((*print-base* 16)) (%pa-princ 'abc)))
  ("101" "FF" "Z" "-100" "255." "#xFF" "#b-101" "ABC"))

(deftest princ-atom-string-stream.print-case
  (list (let ((*print-case* :downcase)) (%pa-princ 'hello-world))
        (let ((*print-case* :capitalize)) (%pa-princ 'hello-world))
        (let ((*print-case* :upcase)) (%pa-princ 'hello-world))
        (let ((*print-case* :downcase)) (%pa-princ '|MiXed|))
        (let ((*print-case* :downcase)) (%pa-princ 12))
        (let ((*readtable* (copy-readtable)))
          (setf (readtable-case *readtable*) :preserve)
          (let ((*print-case* :downcase)) (%pa-princ 'hello)))
        (let ((*readtable* (copy-readtable)))
          (setf (readtable-case *readtable*) :invert)
          (%pa-princ 'hello)))
  ("hello-world" "Hello-World" "HELLO-WORLD" "mixed" "12" "HELLO" "hello"))

(deftest princ-atom-string-stream.escape-readably-pretty
  (list (let ((*print-escape* t)) (%pa-princ '|a b|))
        (let ((*print-escape* t)) (%pa-princ 'hello))
        (let ((*print-readably* t)) (%pa-princ 'hello))
        (let ((*print-readably* t)) (%pa-princ 42))
        (let ((*print-pretty* nil)) (%pa-princ 'foo))
        (let ((*print-pretty* t)) (%pa-princ 'foo))
        (let ((*print-pretty* t)) (%pa-princ 42))
        (let ((*package* (find-package :pa-test-pkg))) (%pa-princ 'foo)))
  ("a b" "HELLO" "HELLO" "42" "FOO" "FOO" "42" "FOO"))

(deftest princ-atom-string-stream.pprint-dispatch-entry
  ;; a dispatch entry for integers or symbols still decides under *print-pretty*, not otherwise
  (let ((*print-pprint-dispatch* (copy-pprint-dispatch)))
    (set-pprint-dispatch 'integer (lambda (s o) (format s "<int ~d>" o)))
    (set-pprint-dispatch 'symbol (lambda (s o) (declare (ignore o)) (write-string "<sym>" s)))
    (list (let ((*print-pretty* t)) (%pa-princ 7))
          (let ((*print-pretty* t)) (%pa-princ 'foo))
          (let ((*print-pretty* nil)) (%pa-princ 7))
          (let ((*print-pretty* nil)) (%pa-princ 'foo))))
  ("<int 7>" "<sym>" "7" "FOO"))

(deftest princ-atom-string-stream.column-tracking
  (list (with-output-to-string (s) (write-string "ab" s) (princ 12 s) (fresh-line s) (princ 'x s))
        (with-output-to-string (s) (princ 'x s) (terpri s) (fresh-line s) (princ 3 s)))
  ("ab12
X" "X
3"))
