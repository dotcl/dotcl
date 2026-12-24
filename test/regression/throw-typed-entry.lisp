;; A THROW in a function with a typed entry (fixnum parameters, object result) that its own CATCH called directly returns to
;; the CATCH instead of raising a .NET exception. The values, the cleanups, nested catches of one tag and a THROW that
;; crosses other functions are compared with the same functions defined without the declarations, and the CTAK
;; benchmark does not allocate an exception per THROW.

(defvar *tte-log* nil)

(defmacro %tte-define-pair (&rest defuns)
  "Each DEFUN as written (fixnum declarations and all) and again with the names suffixed -U and no declarations."
  (let* ((names (mapcar #'second defuns))
         (renames (mapcar (lambda (n) (cons n (intern (concatenate 'string (symbol-name n) "-U")))) names)))
    (labels ((strip (form)
               (cond ((atom form) form)
                     ((and (consp form) (eq (car form) 'declare)) nil)
                     ((and (consp form) (eq (car form) 'the) (consp (cdr form)) (eq (cadr form) 'fixnum)) (strip (caddr form)))
                     (t (let ((r '())) (dolist (f form) (let ((s (strip f))) (unless (and (consp f) (eq (car f) 'declare)) (push s r)))) (nreverse r))))))
      `(progn ,@defuns
              ,@(mapcar (lambda (d) (sublis renames (strip d))) defuns)))))

(%tte-define-pair
 (defun %tte-aux (x y z)
   (declare (fixnum x y z))
   (cond ((not (< y x)) (throw 'tte z))
         (t (%tte-aux (catch 'tte (%tte-aux (the fixnum (1- x)) y z))
                      (catch 'tte (%tte-aux (the fixnum (1- y)) z x))
                      (catch 'tte (%tte-aux (the fixnum (1- z)) x y))))))
 (defun %tte (x y z) (declare (fixnum x y z)) (catch 'tte (%tte-aux x y z)))
 ;; cleanup in the thrower, and multiple values
 (defun %tte-clean (n)
   (declare (fixnum n))
   (if (<= n 0)
       (unwind-protect (throw 'tte-c (values :bottom n))
         (push :cleanup *tte-log*))
       (list (catch 'tte-c (%tte-clean (the fixnum (1- n)))))))
 ;; a THROW of a tag whose CATCH is further out
 (defun %tte-other (n)
   (declare (fixnum n))
   (if (<= n 0) (throw 'tte-outer :outer) (catch 'tte-inner (%tte-other (the fixnum (1- n))))))
 ;; a nested CATCH of the same tag between the thrower and the outer CATCH takes the THROW
 (defun %tte-nest (n)
   (declare (fixnum n))
   (if (<= n 0)
       (throw 'tte-n :thrown)
       (list n (catch 'tte-n (%tte-nest (the fixnum (1- n)))))))
 ;; the THROW crosses another function
 (defun %tte-thrower (n) (declare (fixnum n)) (throw 'tte-via (* n 2)))
 (defun %tte-via (n) (declare (fixnum n)) (%tte-thrower n))
 (defun %tte-catcher (n)
   (declare (fixnum n))
   (if (<= n 0) (%tte-via 21) (catch 'tte-via (%tte-catcher (the fixnum (1- n)))))))

(defun %tte-run (suffix)
  (flet ((f (name) (fdefinition (intern (concatenate 'string name suffix) :cl-user))))
    (setq *tte-log* nil)
    (list (funcall (f "%TTE") 18 12 6) (funcall (f "%TTE") 22 12 8) (funcall (f "%TTE") 12 6 0)
          (multiple-value-list (catch 'tte-c (funcall (f "%TTE-CLEAN") 3)))
          (multiple-value-list (catch (quote tte-c) (funcall (f "%TTE-CLEAN") 0)))
          *tte-log*
          (catch 'tte-outer (funcall (f "%TTE-OTHER") 3))
          (funcall (f "%TTE-NEST") 2)
          (funcall (f "%TTE-CATCHER") 3))))

(deftest throw-typed-entry.same-as-untyped
  (let ((typed (handler-case (%tte-run "") (error (e) (list :error (type-of e)))))
        (untyped (handler-case (%tte-run "-U") (error (e) (list :error (type-of e))))))
    (list (equal typed untyped) (first typed) (second typed)))
  (t 7 9))

(deftest-compiled-only throw-typed-entry.no-exception-per-throw
  (progn
    (%tte 22 12 8)
    (< (/ (min-allocated-bytes-logged (lambda () (dotimes (i 5) (%tte 22 12 8)))) 5.0) 500000))
  t)
