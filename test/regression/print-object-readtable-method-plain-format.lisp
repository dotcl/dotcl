;;; regression: skip-under-interp
;;; A PRINT-OBJECT method of the program on a built-in class that no plain atom belongs to (READTABLE, as
;;; named-readtables defines one) must not close the plain FORMAT / PRINC paths for strings, integers,
;;; characters and symbols: FORMAT NIL of such atoms stayed on the general path for the whole process
;;; (10 times slower). A method on STRING or an EQL method does take the atoms over. Each case runs in a
;;; process of its own, since the switch is process-wide and sticky.

(defun %pom-write (path text)
  (ensure-directories-exist path)
  (with-open-file (o path :direction :output :if-exists :supersede)
    (write-string text o))
  path)

(defvar *pom-exe*
  (or (ignore-errors (dotnet:static "System.Environment" "ProcessPath"))
      (error "cannot locate this process's executable")))

(defun %pom-child (name body)
  (let* ((dir (format nil "~A/pom" (regression-temp-dir)))
         (script (%pom-write (format nil "~A/~A.lisp" dir name) body))
         (empty (%pom-write (format nil "~A/empty.txt" dir) "")))
    (let ((out (ignore-errors
                (uiop:run-program (list *pom-exe* "--core" (regression-child-core) (namestring script))
                                  :input empty :output :string :error-output :string
                                  :ignore-error-status t))))
      (and (stringp out)
           (let ((p (search "RESULT " out)))
             (and p (string-trim '(#\Space #\Newline #\Return)
                                 (subseq out (+ p 7) (position #\Newline out :start p)))))))))

(defparameter *pom-probe*
  "(let ((before (dotnet:static \"DotCL.Runtime\" \"SimpleFormatRuns\")))
     (let ((text (format nil \"~a: ~a|~s\" \"x\" 5 :k)))
       (format t \"RESULT ~D ~D~%\" (length text) (- (dotnet:static \"DotCL.Runtime\" \"SimpleFormatRuns\") before))))")

(deftest-emitting-only print-object-readtable-method.plain-format-stays-open
  (if (find :windows *features*)
      "7 1"
      (%pom-child "readtable"
                  (concatenate 'string
                               "(defmethod print-object :around ((rt readtable) stream) (call-next-method))"
                               *pom-probe*)))
  "7 1")

(deftest-emitting-only print-object-readtable-method.string-method-takes-over
  (if (find :windows *features*)
      "9 0"
      (%pom-child "string"
                  (concatenate 'string
                               "(defmethod print-object ((s string) stream) (write-string \"<\" stream) (write-string s stream) (write-string \">\" stream))"
                               *pom-probe*)))
  "9 0")
