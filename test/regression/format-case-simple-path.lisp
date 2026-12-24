;;; (FORMAT NIL "...~(~A~)...") of plain atoms: case conversion around plain directives and text gives the
;;; text the general directive parser gives, with the printer variables honored.

(defun %fc-fmt (control &rest args) (apply #'format nil control args))

(deftest format-case-simple-path.basic
  (list (%fc-fmt "~(~A~)" "Hello WORLD")
        (%fc-fmt "~:(~A~)" "hello wORLD 3rd")
        (%fc-fmt "~@(~A~)" "hELLO wORLD")
        (%fc-fmt "~:@(~A~)" "Hello World")
        (%fc-fmt "x~(~A~)y~A" "AB" "CD")
        (%fc-fmt "[~(~A~)] [~:@(~A~)]" "Ab" "cD")
        (%fc-fmt "~(~A ~S~)" "Ab" "Cd")
        (%fc-fmt "~(~D~)" 255)
        (%fc-fmt "~(~A~) ~(~A~)" "X" "Y"))
  ("hello world" "Hello World 3rd" "Hello world" "HELLO WORLD" "xabyCD" "[ab] [CD]" "ab \"cd\"" "255" "x y"))

(deftest format-case-simple-path.symbols-and-numbers
  (list (%fc-fmt "~(~A~)" 'hello-world)
        (%fc-fmt "~(~A~)" :keyword)
        (%fc-fmt "~(~A~)" (make-symbol "UNINT"))
        (%fc-fmt "~(~A~)" '|a B|)
        (%fc-fmt "~:@(~A~)" 'cl:car)
        (%fc-fmt "~(~A~)" nil)
        (%fc-fmt "~(~A~)" -5)
        (%fc-fmt "~(~A~)" (expt 2 70))
        (%fc-fmt "~(~S~)" '|a B|))
  ("hello-world" "keyword" "unint" "a b" "CAR" "nil" "-5" "1180591620717411303424" "|a b|"))

(deftest format-case-simple-path.print-case
  (list (let ((*print-case* :downcase)) (%fc-fmt "~:@(~A~)" 'foo))
        (let ((*print-case* :capitalize)) (%fc-fmt "~(~A~)" 'foo))
        (let ((*print-case* :downcase)) (%fc-fmt "~@(~A~)" 'foo))
        (let ((*print-case* :capitalize)) (%fc-fmt "~:(~A~)" 'foo-bar)))
  ("FOO" "foo" "Foo" "Foo-Bar"))

(deftest format-case-simple-path.print-base-and-radix
  (list (let ((*print-base* 16)) (%fc-fmt "~(~A~)" 255))
        (let ((*print-base* 2)) (%fc-fmt "~:@(~A~)" 5))
        (let ((*print-base* 36)) (%fc-fmt "~(~A~)" 35))
        (let ((*print-base* 16)) (%fc-fmt "~(~D~)" 255))
        (let ((*print-radix* t)) (%fc-fmt "~(~A~)" 255))
        (let ((*print-base* 16) (*print-radix* t)) (%fc-fmt "~(~A~)" 255)))
  ("ff" "101" "z" "255" "255." "#xff"))

(deftest format-case-simple-path.other-shapes-take-the-general-path
  (list (%fc-fmt "~(~(~A~)~)" "AB")
        (%fc-fmt "~(~A~~~)" "AB")
        (%fc-fmt "~(a~%B~)~A" "X")
        (%fc-fmt "~(~A~)" '(A B))
        (handler-case (%fc-fmt "~2(~A~)" "AB") (error () :error))
        (%fc-fmt "~(~)~A" "q")
        (handler-case (%fc-fmt "~(~A" "x") (error () :error))
        (handler-case (%fc-fmt "~(~A~) ~A" 1) (error () :error)))
  ("ab" "ab~" "a
bX" "(a b)" :error "q" :error :error))

