;;; A decimal literal (1.50m0) compiled into a fasl keeps its value and its scale when another
;;; process loads the fasl: it is written as the four words of decimal.GetBits, not as a
;;; reference into the compiling process's constant pool.

(defvar *dfx-exe*
  (or (ignore-errors (dotnet:static "System.Environment" "ProcessPath"))
      (error "cannot locate this process's executable")))

(defvar *dfx-core* (regression-child-core))

(defun %dfx-run (text)
  (let* ((dir (regression-temp-dir))
         (src (merge-pathnames "dfx.lisp" dir))
         (fasl (merge-pathnames "dfx.fasl" dir)))
    (with-open-file (s src :direction :output :if-exists :supersede)
      (write-string text s))
    (let ((*error-output* (make-broadcast-stream)))
      (compile-file src :output-file fasl))
    (let ((r (dotcl:run-process *dfx-exe*
                                (list "--core" *dfx-core* "--eval"
                                      (format nil "(load ~S)" (namestring fasl))))))
      (string-trim '(#\Newline #\Space #\Return) (second r)))))

(deftest-compiled-only decimal-fasl-cross-process.scale-and-value
  (%dfx-run "(defun dfx-scale (d)
  (ldb (byte 8 16) (aref (dotnet:static \"System.Decimal\" \"GetBits\" d) 3)))
(defparameter *dfx-list*
  (list 1.50m0 15.m0 -0.250m0 0.m0 0.00m0 79228162514264337593543950335.m0
        -79228162514264337593543950335.m0 0.0000000000000000000000000001m0
        7.9228162514264337593543950335m0 100.0m0))
(let ((*print-pretty* nil)) (princ (mapcar (lambda (d) (list (dotcl:decimalp d) (dfx-scale d) (prin1-to-string d)))
               *dfx-list*)))")
  "((T 2 1.50m0) (T 0 15.m0) (T 3 -0.250m0) (T 0 0.m0) (T 2 0.00m0) (T 0 79228162514264337593543950335.m0) (T 0 -79228162514264337593543950335.m0) (T 28 0.0000000000000000000000000001m0) (T 28 7.9228162514264337593543950335m0) (T 1 100.0m0))")

(deftest-compiled-only decimal-fasl-cross-process.in-code-and-eql
  (%dfx-run "(defun dfx-price () 19.99m0)
(defun dfx-same (x) (eql x 1.50m0))
(princ (list (dfx-price) (dfx-same 1.50m0) (dfx-same 1.5m0) (= (dfx-price) 1999/100)))")
  "(19.99m0 T NIL T)")
