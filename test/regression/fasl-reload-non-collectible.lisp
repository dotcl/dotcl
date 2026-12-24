;;; Loading the same fasl path again in one process (an ASDF test run does it for a test file that is
;;; never "done") puts the module in a context that is not collectible, up to a budget of bytes: the
;;; runtime compiles a collectible assembly's methods straight to optimized code, which made such a
;;; reload cost several times a first load. Past the budget a reload is collectible again (see
;;; fasl-reload-collectible). Either way the reloaded definitions are the newest ones.

(defun frn-dir ()
  (let ((dir (format nil "~a/frn-~a/" (regression-temp-dir) (get-internal-real-time))))
    (ensure-directories-exist dir)
    dir))

(defun frn-compile (dir name n)
  (let ((src (format nil "~a~a.lisp" dir name)) (fasl (format nil "~a~a.fasl" dir name)))
    (with-open-file (o src :direction :output :if-exists :supersede)
      (format o "(defun ~a-f () ~d)~%" name n)
      (format o "(defstruct ~a-s (a ~d))~%" name n)
      (format o "(defclass ~a-c () ((x :initform ~d :accessor ~a-cx)))~%" name n name)
      (format o "(defgeneric ~a-g (o))~%(defmethod ~a-g ((o ~a-c)) (~a-cx o))~%" name name name name))
    (let ((*standard-output* (make-broadcast-stream)) (*error-output* (make-broadcast-stream)))
      (compile-file src :output-file fasl))
    fasl))

(defun frn-load (fasl)
  (let ((*standard-output* (make-broadcast-stream)) (*error-output* (make-broadcast-stream)))
    (load fasl)))

(defun frn-answers (name)
  (flet ((sym (s) (intern (format nil "~:@(~a~)" s) :cl-user)))
    (list (funcall (sym (format nil "~a-f" name)))
          (funcall (sym (format nil "~a-g" name)) (make-instance (sym (format nil "~a-c" name))))
          (funcall (sym (format nil "~a-s-a" name)) (funcall (sym (format nil "make-~a-s" name)))))))

(defun frn-stat (name) (dotnet:static "DotCL.Runtime" name))

(defun frn-with-budget (bytes thunk)
  (let ((old (dotnet:static "DotCL.Runtime" "SetFaslReloadBudget" bytes)))
    (unwind-protect (funcall thunk)
      (dotnet:static "DotCL.Runtime" "SetFaslReloadBudget" old))))

(deftest-emitting-only fasl-reload-non-collectible.redefinitions-win
  ;; function, structure, class and method redefined by each reload, under the default budget
  (let ((dir (frn-dir)) (seen '()))
    (dolist (n '(1 2 3 4 5))
      (frn-load (frn-compile dir "frna" n))
      (push (frn-answers "frna") seen))
    (reverse seen))
  ((1 1 1) (2 2 2) (3 3 3) (4 4 4) (5 5 5)))

(deftest-emitting-only fasl-reload-non-collectible.counted
  (let* ((dir (frn-dir)) (fasl (frn-compile dir "frnb" 7))
         (nc0 (frn-stat "FaslsReloadedNonCollectible")) (bytes0 (frn-stat "FaslReloadNonCollectibleBytes")))
    (frn-with-budget (* 32 1024 1024)
      (lambda ()
        (frn-load fasl) (frn-load fasl) (frn-load fasl)
        (list (>= (- (frn-stat "FaslsReloadedNonCollectible") nc0) 2)
              (> (frn-stat "FaslReloadNonCollectibleBytes") bytes0)
              (frn-answers "frnb")))))
  (t t (7 7 7)))

(deftest-emitting-only fasl-reload-non-collectible.past-the-budget-is-collectible
  ;; room for two reloads of this file, then collectible again; the answers are the newest each time
  (let* ((dir (frn-dir)) (fasl (frn-compile dir "frnc" 1))
         (size (with-open-file (in fasl :element-type '(unsigned-byte 8)) (file-length in))))
    (frn-load fasl)
    (let ((nc0 (frn-stat "FaslsReloadedNonCollectible")) (c0 (frn-stat "FaslsReloadedCollectible"))
          (answers '()))
      (frn-with-budget (+ (frn-stat "FaslReloadNonCollectibleBytes") (* 2 size) 10)
        (lambda ()
          (dolist (n '(2 3 4 5 6))
            (frn-load (frn-compile dir "frnc" n))
            (push (first (frn-answers "frnc")) answers))))
      (list (- (frn-stat "FaslsReloadedNonCollectible") nc0)
            (- (frn-stat "FaslsReloadedCollectible") c0)
            (reverse answers))))
  (2 3 (2 3 4 5 6)))

(deftest-emitting-only fasl-reload-non-collectible.no-budget-is-the-old-route
  (let* ((dir (frn-dir)) (fasl (frn-compile dir "frnd" 1)))
    (frn-load fasl)
    (let ((nc0 (frn-stat "FaslsReloadedNonCollectible")) (c0 (frn-stat "FaslsReloadedCollectible")))
      (frn-with-budget 0
        (lambda ()
          (frn-load fasl) (frn-load fasl)))
      (list (- (frn-stat "FaslsReloadedNonCollectible") nc0)
            (- (frn-stat "FaslsReloadedCollectible") c0))))
  (0 2))

(deftest-emitting-only fasl-reload-non-collectible.compile-then-load-is-not-a-reload
  ;; the module COMPILE-FILE just emitted is loaded from memory: neither counter moves for that load
  (let* ((dir (frn-dir))
         (nc0 (frn-stat "FaslsReloadedNonCollectible")) (c0 (frn-stat "FaslsReloadedCollectible"))
         (fasl (frn-compile dir "frne" 9)))
    (frn-load fasl)
    (list (- (frn-stat "FaslsReloadedNonCollectible") nc0) (- (frn-stat "FaslsReloadedCollectible") c0)
          (frn-answers "frne")))
  (0 0 (9 9 9)))
