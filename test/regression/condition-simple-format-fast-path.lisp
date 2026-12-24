;;; ERROR conditions with simple format controls report through the fast format path.

(defun %csf-report (thunk)
  (handler-case (progn (funcall thunk) :no-error)
    (error (e) (princ-to-string e))))

(deftest condition-simple-fast-path.messages
  (list (%csf-report (lambda () (error "unexpected token ~S" :rparen)))
        (%csf-report (lambda () (error "~A" "boom")))
        (%csf-report (lambda () (error "value ~D" 10)))
        (let ((c (handler-case (error "val ~A" 'foo) (error (e) e))))
          (let ((*print-case* :downcase)) (princ-to-string c)))
        (let ((c (handler-case (error "unexpected token ~S" :rparen) (error (e) e))))
          (list (princ-to-string c)
                (let ((*print-case* :downcase)) (princ-to-string c))))
        (let ((c (handler-case (error 'simple-error :format-control "val ~A"
                                                       :format-arguments '(foo))
                               (error (e) e))))
          (let ((*print-case* :downcase) (*print-readably* t)) (princ-to-string c))))
  ("unexpected token :RPAREN" "boom" "value 10" "val foo"
   ("unexpected token :RPAREN" "unexpected token :rparen") "val foo"))

(deftest condition-simple-fast-path.accessors
  (handler-case (error "x ~A ~S" 'a "b")
    (simple-error (c)
      (list (simple-condition-format-control c)
            (simple-condition-format-arguments c)
            (type-of c)
            (princ-to-string c))))
  ("x ~A ~S" (A "b") simple-error "x A \"b\""))

(deftest condition-simple-fast-path.simple-format-path
  (let* ((r0 (dotnet:static "DotCL.Runtime" "SimpleFormatRuns"))
         (live (progn (princ-to-string (handler-case (error "x ~S" :y) (error (e) e)))
                      (> (dotnet:static "DotCL.Runtime" "SimpleFormatRuns") r0)))
         (r1 (dotnet:static "DotCL.Runtime" "SimpleFormatRuns"))
         (c (handler-case (error "unexpected token ~S" :rparen) (error (e) e)))
         (msg (princ-to-string c)))
    (list msg (or (not live) (> (dotnet:static "DotCL.Runtime" "SimpleFormatRuns") r1))))
  ("unexpected token :RPAREN" t))

(deftest condition-simple-fast-path.fallback-general-format
  (list (%csf-report (lambda () (error "~{~A~^,~}" '(1 2 3))))
        (%csf-report (lambda () (error "~5A|" "ab"))))
  ("1,2,3" "ab   |"))

;;; Reports under other printer settings, symbols in other packages, and a format
;;; argument changed after the error was signalled: the text is the one SBCL
;;; produces (the report is made when the condition is printed).
(defpackage :csf-pkg (:use) (:export #:ex))
(defvar *csf-l* (list 1 2))
(defun %csf-rep (thunk) (handler-case (progn (funcall thunk) :none) (error (e) e)))
(defun %csf-show (c)
  (list (princ-to-string c)
        (let ((*print-case* :downcase)) (princ-to-string c))
        (let ((*print-base* 16)) (princ-to-string c))
        (let ((*print-pretty* t)) (princ-to-string c))
        (format nil "~A" c)
        (format nil "~S" (simple-condition-format-control c))
        (simple-condition-format-arguments c)))
(defun %csf-big ()
  (let* ((c1 (%csf-rep (lambda () (error "tok ~S ~A" 'foo 'bar))))
         (c2 (%csf-rep (lambda () (error "k ~S ~A ~S" :kw 'csf-pkg:ex (make-symbol "U")))))
         (c3 (%csf-rep (lambda () (error "n ~A ~S ~D ~X" 255 "s" 255 255))))
         (c4 (%csf-rep (lambda () (error "~A" *csf-l*))))
         (c5 (%csf-rep (lambda () (error "plain no tilde"))))
         (c6 (%csf-rep (lambda () (error "~~ tilde ~A" 1))))
         (c8 (%csf-rep (lambda () (error "list ~S" '(a "b" #\c 1.5d0)))))
         (c10 (%csf-rep (lambda () (error "chars ~S ~A" #\a #\a))))
         (c11 (%csf-rep (lambda () (error "~10A|~S" 'x "q\"q")))))
    (setf (second *csf-l*) 99)
    (let ((*print-pretty* nil))
      (prin1-to-string
       (list (mapcar #'%csf-show (list c1 c2 c3 c4 c5 c6 c8 c10 c11))
             (let ((*print-circle* t)) (princ-to-string c1))
             (let ((*print-escape* t)) (princ-to-string c1))
             (write-to-string c1 :escape nil))))))

(deftest condition-simple-fast-path.printer-settings
  (%csf-big)
"(((\"tok FOO BAR\" \"tok foo bar\" \"tok FOO BAR\" \"tok FOO BAR\" \"tok FOO BAR\" \"\\\"tok ~S ~A\\\"\" (FOO BAR)) (\"k :KW EX #:U\" \"k :kw ex #:u\" \"k :KW EX #:U\" \"k :KW EX #:U\" \"k :KW EX #:U\" \"\\\"k ~S ~A ~S\\\"\" (:KW CSF-PKG:EX #:U)) (\"n 255 \\\"s\\\" 255 FF\" \"n 255 \\\"s\\\" 255 FF\" \"n FF \\\"s\\\" 255 FF\" \"n 255 \\\"s\\\" 255 FF\" \"n 255 \\\"s\\\" 255 FF\" \"\\\"n ~A ~S ~D ~X\\\"\" (255 \"s\" 255 255)) (\"(1 99)\" \"(1 99)\" \"(1 63)\" \"(1 99)\" \"(1 99)\" \"\\\"~A\\\"\" ((1 99))) (\"plain no tilde\" \"plain no tilde\" \"plain no tilde\" \"plain no tilde\" \"plain no tilde\" \"\\\"plain no tilde\\\"\" NIL) (\"~ tilde 1\" \"~ tilde 1\" \"~ tilde 1\" \"~ tilde 1\" \"~ tilde 1\" \"\\\"~~ tilde ~A\\\"\" (1)) (\"list (A \\\"b\\\" #\\\\c 1.5d0)\" \"list (a \\\"b\\\" #\\\\c 1.5d0)\" \"list (|A| \\\"b\\\" #\\\\c 1.5d0)\" \"list (A \\\"b\\\" #\\\\c 1.5d0)\" \"list (A \\\"b\\\" #\\\\c 1.5d0)\" \"\\\"list ~S\\\"\" ((A \"b\" #\\c 1.5d0))) (\"chars #\\\\a a\" \"chars #\\\\a a\" \"chars #\\\\a a\" \"chars #\\\\a a\" \"chars #\\\\a a\" \"\\\"chars ~S ~A\\\"\" (#\\a #\\a)) (\"X         |\\\"q\\\\\\\"q\\\"\" \"x         |\\\"q\\\\\\\"q\\\"\" \"X         |\\\"q\\\\\\\"q\\\"\" \"X         |\\\"q\\\\\\\"q\\\"\" \"X         |\\\"q\\\\\\\"q\\\"\" \"\\\"~10A|~S\\\"\" (X \"q\\\"q\"))) \"tok FOO BAR\" \"tok FOO BAR\" \"tok FOO BAR\")"
)
