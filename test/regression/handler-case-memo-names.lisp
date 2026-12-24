;;; The memo cell of a HANDLER-CASE clause (the HandlerBinding made once per site) is named from the label
;;; counter of the top level form being compiled, not from the global gensym counter: compiling the same
;;; source twice gives the same code whatever else the process has done between, and sites in different
;;; functions of one file never share a cell.

(defun %hcm-sil (source)
  (let ((old dotcl:*save-sil*))
    (setf dotcl:*save-sil* t)
    (unwind-protect
         (progn (eval source)
                (with-output-to-string (*standard-output*) (disassemble 'hcm-probe)))
      (setf dotcl:*save-sil* old))))

(defparameter *hcm-source*
  '(defun hcm-probe (x)
     (list (handler-case (funcall x) (type-error () :te) (division-by-zero () :dz))
           (handler-case (funcall x) (error () :err)))))

(deftest-compiled-only handler-case-memo-names.same-source-same-code
  (let* ((a (%hcm-sil *hcm-source*))
         (burn (dotimes (i 5000) (gensym)))
         (b (progn burn (%hcm-sil *hcm-source*))))
    (list (plusp (length a)) (string= a b)
          ;; the cells are named, and by something the gensym counter does not move
          (and (search "HCB_" a) t)))
  (t t t))

(defparameter *hcm-file-text* "
(defun hcm-a (f) (handler-case (funcall f) (type-error () :a-te) (division-by-zero () :a-dz)))
(defun hcm-b (f) (handler-case (funcall f) (division-by-zero () :b-dz) (type-error () :b-te)))
(defun hcm-c (f) (handler-case (funcall f) (simple-error () :c-se)))
(defun hcm-d (f) (handler-case (handler-case (funcall f) (type-error () :d-inner)) (error () :d-outer)))
(defvar *hcm-top* (list (handler-case (error 'type-error :datum 1 :expected-type 'string) (type-error () :top-te))
                        (handler-case (/ 1 0) (division-by-zero () :top-dz))
                        (handler-case (error \"x\") (type-error () :wrong) (simple-error () :top-se))))
")

(defun %hcm-write (path)
  (with-open-file (s path :direction :output :if-exists :supersede) (write-string *hcm-file-text* s)))

(deftest-emitting-only handler-case-memo-names.sites-of-a-file-do-not-share-cells
  (let* ((src (merge-pathnames (format nil "dotcl-hcm-~d.lisp" (dotcl:getpid)) (dotnet:static "System.IO.Path" "GetTempPath")))
         (fasl (compile-file-pathname src)))
    (unwind-protect
         (progn
           (%hcm-write src)
           (let ((*error-output* (make-broadcast-stream))) (compile-file src :output-file fasl))
           (load fasl)
           (let ((te (lambda () (error 'type-error :datum 1 :expected-type 'string)))
                 (dz (lambda () (/ 1 0)))
                 (se (lambda () (error "boom"))))
             (list (list (hcm-a te) (hcm-a dz) (hcm-b te) (hcm-b dz) (hcm-c se) (hcm-d te) (hcm-d dz))
                   (symbol-value '*hcm-top*))))
      (when (probe-file src) (delete-file src))
      (when (probe-file fasl) (delete-file fasl))))
  ((:a-te :a-dz :b-te :b-dz :c-se :d-inner :d-outer) (:top-te :top-dz :top-se)))
