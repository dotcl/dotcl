;;; A style warning raised while COMPILE-FILE compiles a file names the file (and line) and the
;;; top-level form it comes from, under the warning's own first line.

(defun %cwc-compile-output (body)
  "COMPILE-FILE a temp file holding BODY; the text written to *ERROR-OUTPUT*."
  (let* ((dir (format nil "~a/dotcl-cwc-~a/" (regression-temp-dir) (get-internal-real-time)))
         (src (concatenate 'string dir "cwc.lisp"))
         (fasl (concatenate 'string dir "cwc.fasl")))
    (ensure-directories-exist dir)
    (with-open-file (s src :direction :output :if-exists :supersede)
      (write-string body s))
    (let ((text (with-output-to-string (e)
                  (let ((*error-output* e))
                    (compile-file src :output-file fasl)))))
      (ignore-errors (delete-file fasl))
      (values text src))))

(defun %cwc-has (text &rest parts)
  (every (lambda (p) (search p text)) parts))

(deftest-emitting-only compile-warning-context.unused-variable
  (let ((text (%cwc-compile-output
               "(defun cwc-outer (x)
  (labels ((start-drag (item gk) (list gk x)))
    (start-drag 1 2)))")))
    (%cwc-has text "STYLE-WARNING: The variable ITEM is defined but never used."
              "cwc.lisp:1" "in: DEFUN CWC-OUTER"))
  t)

(deftest-emitting-only compile-warning-context.names-the-right-form
  (let ((text (%cwc-compile-output
               "(defun cwc-first (a) a)
(defun cwc-second (b) (let ((unused 1)) b))")))
    (list (%cwc-has text "in: DEFUN CWC-SECOND" "cwc.lisp:2")
          (not (search "in: DEFUN CWC-FIRST" text))))
  (t t))

(deftest-emitting-only compile-warning-context.undefined-variable
  (let ((text (%cwc-compile-output
               "(defun cwc-uses () (list cwc-never-defined-var))")))
    (%cwc-has text "STYLE-WARNING: undefined variable: CWC-NEVER-DEFINED-VAR"
              "in: DEFUN CWC-USES"))
  t)

(deftest-emitting-only compile-warning-context.first-line-unchanged
  (let ((text (%cwc-compile-output "(defun cwc-f (y) (let ((unused 1)) y))")))
    (let ((line (subseq text 0 (position #\Newline text))))
      line))
  "STYLE-WARNING: The variable UNUSED is defined but never used.")

(deftest compile-warning-context.no-context-outside-compile-file
  (let ((text (with-output-to-string (e)
                (let ((*error-output* e))
                  (warn "plain ~a" 1)))))
    (list (search "plain 1" text) (search "file:" text) (search "in: " text)))
  (#.(length "WARNING: ") nil nil))

(defun %cwc-load-output (body)
  "LOAD a temp source file holding BODY; the text written to *ERROR-OUTPUT*."
  (let* ((dir (format nil "~a/dotcl-cwcl-~a/" (regression-temp-dir) (get-internal-real-time)))
         (src (concatenate 'string dir "cwcl.lisp")))
    (ensure-directories-exist dir)
    (with-open-file (s src :direction :output :if-exists :supersede)
      (write-string body s))
    (with-output-to-string (e)
      (let ((*error-output* e))
        (load src)))))

(deftest-emitting-only compile-warning-context.load-source-unused-variable
  (let ((text (%cwc-load-output
               "(defun cwcl-a (a) a)
(defun cwcl-b (b) (let ((unused 1)) b))")))
    (list (%cwc-has text "STYLE-WARNING: The variable UNUSED is defined but never used."
                    "cwcl.lisp:2" "in: DEFUN CWCL-B")
          (not (search "in: DEFUN CWCL-A" text))))
  (t t))

(deftest-emitting-only compile-warning-context.load-source-run-time-warn-has-none
  (let ((text (%cwc-load-output "(warn \"cwcl-run ~a\" 1)")))
    (list (search "cwcl-run 1" text) (search "file:" text) (search "in: " text)))
  (#.(length "WARNING: ") nil nil))
