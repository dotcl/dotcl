;;; A source file that is a component of two ASDF systems (serapeum's package-inferred subsystems
;;; share unlocked.lisp) is compiled once, not once per component: each extra compile rewrote the
;;; fasl after the other system's files were compiled against it, and the next run compiled them
;;; again (a quickload of serapeum took 13 s, 8 s, 8 s and then 1.7 s).

(defvar *asfc-dir* (format nil "~a/asfc-~a/" (regression-temp-dir) (get-internal-real-time)))

(defun asfc-write (name text)
  (with-open-file (s (merge-pathnames name *asfc-dir*) :direction :output :if-exists :supersede)
    (write-string text s)))

(defun asfc-run ()
  (require "asdf")
  (ensure-directories-exist *asfc-dir*)
  (let ((dir (truename *asfc-dir*)))
    (asfc-write "count.txt" "")
    (asfc-write "asfc-shared.lisp"
                (format nil "(eval-when (:compile-toplevel) (with-open-file (s ~S :direction :output :if-exists :append) (write-line \"c\" s)))~%(defun asfc-shared-fn () 1)~%"
                        (namestring (merge-pathnames "count.txt" dir))))
    (asfc-write "asfc-one.lisp" "(defun asfc-one-fn () (asfc-shared-fn))")
    (asfc-write "asfc-two.lisp" "(defun asfc-two-fn () (asfc-shared-fn))")
    (asfc-write "asfc-one.asd" "(defsystem \"asfc-one\" :components ((:file \"asfc-shared\") (:file \"asfc-one\" :depends-on (\"asfc-shared\"))))")
    (asfc-write "asfc-two.asd" "(defsystem \"asfc-two\" :components ((:file \"asfc-shared\") (:file \"asfc-two\" :depends-on (\"asfc-shared\"))))")
    (funcall (find-symbol "INITIALIZE-OUTPUT-TRANSLATIONS" "ASDF")
             `(:output-translations (,(namestring dir) ,(concatenate (quote string) (namestring dir) "out/"))
               :inherit-configuration))
    (funcall (find-symbol "LOAD-ASD" "ASDF") (merge-pathnames "asfc-one.asd" dir))
    (funcall (find-symbol "LOAD-ASD" "ASDF") (merge-pathnames "asfc-two.asd" dir))
    (asfc-write "asfc-all.asd" "(defsystem \"asfc-all\" :depends-on (\"asfc-one\" \"asfc-two\"))")
    (funcall (find-symbol "LOAD-ASD" "ASDF") (merge-pathnames "asfc-all.asd" dir))
    (funcall (find-symbol "LOAD-SYSTEM" "ASDF") "asfc-all")
    (with-open-file (s (merge-pathnames "count.txt" dir))
      (loop while (read-line s nil nil) count t))))

(deftest-compiled-only asdf-shared-file-compiled-once
  (asfc-run)
  1)

;;; The skip above is only for a file another system wrote. A system loaded again in the same image,
;;; after something its files depend on was edited, compiles the unchanged files again.

(defun asfc-reload (system files edits probe)
  "Write FILES, load SYSTEM and call PROBE, then for each of EDITS write that file, load SYSTEM
again and call PROBE. Return the values of PROBE."
  (require "asdf")
  (ensure-directories-exist *asfc-dir*)
  (let ((dir (truename *asfc-dir*)))
    (flet ((step! ()
             (funcall (find-symbol "LOAD-SYSTEM" "ASDF") system)
             (funcall probe)))
      (loop for (name text) in files do (asfc-write name text))
      (loop for (name) in files
            when (equal (pathname-type name) "asd")
              do (funcall (find-symbol "LOAD-ASD" "ASDF") (merge-pathnames name dir)))
      (cons (step!)
            (loop for (name text) in edits
                  ;; A later second, so that the file time shows the edit.
                  do (sleep 2)
                     (asfc-write name text)
                  collect (step!))))))

(deftest-compiled-only asdf-reload-after-macro-edit
  (asfc-reload "asfc-macro"
               '(("asfc-mac.lisp" "(defmacro asfc-m () 1)")
                 ("asfc-use.lisp" "(defun asfc-use-fn () (asfc-m))")
                 ("asfc-macro.asd" "(defsystem \"asfc-macro\" :serial t :components ((:file \"asfc-mac\") (:file \"asfc-use\")))"))
               '(("asfc-mac.lisp" "(defmacro asfc-m () 2)")
                 ("asfc-mac.lisp" "(defmacro asfc-m () 3)"))
               (lambda () (funcall 'asfc-use-fn)))
  (1 2 3))

(deftest-compiled-only asdf-reload-after-package-file-edit
  (asfc-reload "asfc-pkg"
               '(("asfc-package.lisp" "(defpackage \"ASFC-P\" (:use \"COMMON-LISP\"))")
                 ("asfc-count.lisp" "(defun asfc-nickname-count () #.(length (package-nicknames \"ASFC-P\")))")
                 ("asfc-pkg.asd" "(defsystem \"asfc-pkg\" :serial t :components ((:file \"asfc-package\") (:file \"asfc-count\")))"))
               '(("asfc-package.lisp" "(defpackage \"ASFC-P\" (:use \"COMMON-LISP\") (:nicknames \"ASFC-P1\"))")
                 ("asfc-package.lisp" "(defpackage \"ASFC-P\" (:use \"COMMON-LISP\") (:nicknames \"ASFC-P1\" \"ASFC-P2\"))"))
               (lambda () (funcall 'asfc-nickname-count)))
  (0 1 2))

(deftest-compiled-only asdf-reload-after-macro-edit-in-another-system
  (asfc-reload "asfc-app"
               '(("asfc-lib-mac.lisp" "(defmacro asfc-lm () 1)")
                 ("asfc-mid.lisp" "(defmacro asfc-mm () (list 'list (macroexpand-1 '(asfc-lm))))")
                 ("asfc-top.lisp" "(defun asfc-top-fn () (asfc-mm))")
                 ("asfc-lib.asd" "(defsystem \"asfc-lib\" :components ((:file \"asfc-lib-mac\")))")
                 ("asfc-mid.asd" "(defsystem \"asfc-mid\" :depends-on (\"asfc-lib\") :components ((:file \"asfc-mid\")))")
                 ("asfc-app.asd" "(defsystem \"asfc-app\" :depends-on (\"asfc-mid\") :components ((:file \"asfc-top\")))"))
               '(("asfc-lib-mac.lisp" "(defmacro asfc-lm () 2)")
                 ("asfc-lib-mac.lisp" "(defmacro asfc-lm () 3)"))
               (lambda () (funcall 'asfc-top-fn)))
  ((1) (2) (3)))
