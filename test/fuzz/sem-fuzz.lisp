;;;; Differential fuzz of the library semantics: CLOS dispatch and method combination, the condition system, FORMAT,
;;;; and the sequence / string functions with their keyword arguments.
;;;;
;;;; The same file runs on dotcl (compiled, or with the evaluator in interpret mode) and on SBCL, as opt-fuzz.lisp does:
;;;; cases come from a seed with the file's own generator, and each case writes one line  INDEX TAB RESULT  where RESULT is
;;;; the printed list of values, or (:ERROR CATEGORY) for a condition. Diff the result files of two runs.
;;;;
;;;; Parameters (set with --eval before --load):
;;;;   cl-user::*fz-n*, *fz-seed*, *fz-mode*, *fz-out*, *fz-cases*  as in opt-fuzz.lisp
;;;;   cl-user::*fz-areas*  a list of :clos :cond :format :seq (default all)

(defpackage :sf (:use :cl))
(in-package :sf)

(defvar cl-user::*fz-n* 2000)
(defvar cl-user::*fz-seed* 1)
(defvar cl-user::*fz-mode* :compile)
(defvar cl-user::*fz-out* "sf-result.txt")
(defvar cl-user::*fz-cases* nil)
(defvar cl-user::*fz-areas* '(:clos :cond :format :seq))

(defvar *state* 1)
(defun rnd (n)
  (setf *state* (mod (+ (* *state* 6364136223846793005) 1442695040888963407) 18446744073709551616))
  (mod (ash *state* -33) n))
(defun pick (list) (nth (rnd (length list)) list))
(defvar *trace* nil)
(defun tr (x) (push x *trace*) x)

;;; ---- CLOS ----
(defclass c0 () ((x :initarg :x :initform 0 :accessor c0-x) (y :initform 1 :accessor c0-y)))
(defclass c1 (c0) ((z :initarg :z :initform 2 :accessor c1-z) (x :initform 10)))
(defclass c2 (c1) ((w :initform :w)))
(defclass m1 () ((tag :initform :m1 :reader m1-tag)))
(defclass c3 (c2 m1) ())
(defclass c4 (m1 c2) ())
(defgeneric g (o &optional k))
(defmethod g ((o c0) &optional k) (tr (list :c0 k)) :c0)
(defmethod g ((o c1) &optional k) (tr (list :c1 k)) (list :c1 (call-next-method)))
(defmethod g ((o c2) &optional k) (tr (list :c2 (next-method-p))) (list :c2 (call-next-method o (list k))))
(defmethod g :around ((o c1) &optional k) (tr :around-c1) (let ((r (call-next-method))) (tr :after-around-c1) (list :a1 r)))
(defmethod g :around ((o c3) &optional k) (tr :around-c3) (call-next-method o :from-c3))
(defmethod g :before ((o c0) &optional k) (tr :before-c0))
(defmethod g :before ((o c2) &optional k) (tr :before-c2))
(defmethod g :after ((o c0) &optional k) (tr :after-c0))
(defmethod g :after ((o c1) &optional k) (tr :after-c1))
(defmethod g :before ((o m1) &optional k) (tr :before-m1))
(defmethod g ((o m1) &optional k) (tr :m1) :m1)
(defgeneric h (o p))
(defmethod h ((o c0) (p integer)) (list :c0-int p))
(defmethod h ((o c0) (p (eql 5))) (list :c0-five (call-next-method)))
(defmethod h ((o c1) p) (list :c1-any (if (next-method-p) (call-next-method) :none)))
(defmethod h (o (p symbol)) (list :any-sym p))
(defmethod h ((o t) (p t)) :fallback)
(defgeneric nm (o))
(defmethod nm ((o c1)) (call-next-method))
(defmethod initialize-instance :after ((o c2) &key) (tr :init-c2) (setf (slot-value o 'w) (list (slot-value o 'x))))
(defun make (cls &rest args) (apply #'make-instance cls args))

(defun cpl-names (o)
  (remove-if-not (lambda (n) (member n '(c0 c1 c2 c3 c4 m1)))
   (mapcar #'class-name
          #+sbcl (sb-mop:class-precedence-list (class-of o))
          #+dotcl (dotcl-mop:class-precedence-list (class-of o)))))

(defun clos-template ()
  (let ((cls (pick '(c0 c1 c2 c3 c4))))
    (pick (list
           `(lambda (a b c d) (let ((o (make ',cls :x a))) (list (g o b) (reverse *trace*))))
           `(lambda (a b c d) (let ((o (make ',cls :x a))) (list (h o b) (h o c) (h o 5) (h o 'k))))
           `(lambda (a b c d) (let ((o (make ',cls))) (list (typep o 'c1) (typep o 'm1) (class-name (class-of o)) (cpl-names o))))
           `(lambda (a b c d) (let ((o (make ',cls :x a))) (list (slot-value o 'x) (slot-boundp o 'y) (setf (slot-value o 'y) b) (c0-y o) (slot-value o 'y))))
           `(lambda (a b c d) (let ((o (make 'c1 :x a :z b))) (change-class o ',cls) (list (class-name (class-of o)) (slot-value o 'x) (ignore-errors (slot-value o 'z)))))
           `(lambda (a b c d) (let ((o (make 'c0 :x a))) (change-class o ',cls) (list (class-name (class-of o)) (slot-value o 'x) (ignore-errors (slot-value o 'z)) (ignore-errors (slot-value o 'w)))))
           `(lambda (a b c d) (let ((o (make ',cls :x a))) (list (nm o))))
           `(lambda (a b c d) (let ((o (make ',cls))) (list (slot-value o 'nosuch))))
           `(lambda (a b c d) (let ((o (make ',cls :x a))) (setf (c0-x o) b (slot-value o 'y) c) (list (c0-x o) (c0-y o) (reverse *trace*))))
           `(lambda (a b c d) (let ((o (make ',cls :x a)) (p (make 'c0 :x b))) (list (eq (class-of o) (class-of p)) (typep p ',cls) (subtypep ',cls 'c0) (subtypep 'c0 ',cls))))
           `(lambda (a b c d) (let ((o (make ',cls :x a))) (list (g o) (g o b) (reverse *trace*))))
           `(lambda (a b c d) (let ((o (make ',cls :x a))) (list (h b o))))
           `(lambda (a b c d) (let ((o (make ',cls :x a))) (reinitialize-instance o :x b) (list (slot-value o 'x))))))))

;;; ---- conditions ----
(define-condition e1 (error) ((v :initarg :v :initform 0 :reader e1-v)))
(define-condition e2 (e1) ())
(define-condition w1 (warning) ((v :initarg :v :initform 0 :reader w1-v)))
(define-condition s1 (condition) ((v :initarg :v :initform 0 :reader s1-v)))

(defun gen-cond (depth)
  "A random form over the condition system, nesting up to DEPTH, that leaves a record in *TRACE*."
  (if (<= depth 0)
      (pick `((tr :leaf) (signal 'e1 :v 1) (error 'e2 :v 2) (progn (tr :w) (warn 'w1 :v 3) :warned) (signal 's1 :v 4)
              (invoke-restart 'r1) (if (find-restart 'r1) (invoke-restart 'r1) :no-r1) (throw :t1 :thrown)
              (return-from blk :returned) (error "plain ~a" 1) (progn (signal 'e2) :signalled) (car 5) (/ 1 0)
              (list (tr :v) (values 1 2)) (cerror "go" 'e1 :v 9) (length (list 1 2))))
      (let ((x (gen-cond (1- depth))) (y (gen-cond (1- depth))))
        (pick `((handler-case ,x (e1 (c) (tr (list :hc-e1 (e1-v c))) :h1) (error (c) (declare (ignore c)) (tr :hc-error) :h2))
                (handler-case ,x (e2 () (tr :hc-e2) :h3) (condition () (tr :hc-cond) :h4))
                (handler-case (progn ,x ,y) (w1 () (tr :hc-w) :h5) (:no-error (&rest v) (tr :no-error) (list :ok v)))
                (handler-bind ((e1 (lambda (c) (tr (list :hb-e1 (e1-v c))))) (warning (lambda (c) (tr :hb-w) (muffle-warning c)))) ,x)
                (handler-bind ((e1 (lambda (c) (declare (ignore c)) (tr :hb-skip) nil))) ,x)
                (handler-bind ((error (lambda (c) (declare (ignore c)) (tr :hb-return) (invoke-restart 'r1)))) ,x)
                (handler-bind ((s1 (lambda (c) (tr (list :hb-s1 (s1-v c)))))) (progn ,x ,y))
                (restart-case ,x (r1 (&optional v) (tr (list :rc-r1 v)) (list :r1 v)) (r2 () (tr :rc-r2) :r2))
                (restart-case (progn ,x ,y) (r1 (&optional v) :report "r1" (tr :rc2) (list :r1b v)))
                (with-simple-restart (r1 "retry") (progn ,x ,y))
                (unwind-protect ,x (tr :uw) ,(pick '((tr :uw2) (when (find-restart 'r1) (tr :has-r1)) nil)))
                (catch :t1 (progn ,x ,y))
                (block blk (progn ,x ,y))
                (ignore-errors ,x)
                (multiple-value-list ,x)
                (list ,x ,y)
                (progn (handler-bind ((e1 (lambda (c) (declare (ignore c)) (tr :outer-hb)))) (handler-case ,x (e2 () (tr :inner-hc) :ih))))
                (handler-case (handler-bind ((e1 (lambda (c) (declare (ignore c)) (tr :inner-hb)))) ,x) (e1 () (tr :outer-hc) :oh))
                (let ((n 0)) (handler-bind ((e1 (lambda (c) (declare (ignore c)) (incf n) (when (< n 2) (tr :retry) (invoke-restart 'r1))))) (restart-case ,x (r1 (&optional v) (list :restarted v)))))))))
  )

(defun cond-template ()
  (let ((body (gen-cond (1+ (rnd 3)))))
    `(lambda (a b c d) (block blk (catch :t1 (restart-case (list ,body) (r1 (&optional v) (tr (list :top-r1 v)) (list :top v))))))))

;;; ---- FORMAT ----
(defparameter +fargs+
  (list 0 1 -1 5 42 -42 255 1000 123456789 1234567890123 -7 3.14159d0 -2.5d0 0.001d0 12345.678d0 1d10 1.5f0 100d0 0.5d0 1/3 "str" "" "a b" :kw 'sym nil t #\a #\Space
        '(1 2 3) '(a "b" #\c) '() '((1 2) (3 4)) #(1 2)))
(defparameter +ctl-pieces+
  '("~A" "~S" "~D" "~5D" "~:D" "~@D" "~5,'0D" "~,2F" "~8,3F" "~F" "~E" "~,2E" "~G" "~B" "~O" "~X" "~8,'0X" "~C" "~:C" "~@C"
    "~*" "~:*" "~2*" "~{~A~^,~}" "~{~A ~}" "~@{~A~^;~}" "~:{~A-~A~^ ~}" "~[zero~;one~;two~]" "~[zero~;one~:;many~]" "~:[no~;yes~]" "~@[yes ~A~]"
    "~^" "~10T" "~5<ab~>" "~10<abc~;def~>" "~10:@<x~>" "~(~A~)" "~:(~A~)" "~@(~A~)" "~:@(~A~)" "~%" "~&" "~~" "~5A" "~@A" "~3@A" "~#D" "~?" "~/sf::format-test/" "~P" "~:P" "~@P"
    "-" " " ", " "x"))
(defun format-test (stream arg colon at &rest params) (declare (ignore colon at params)) (format stream "<~a>" arg))
(defun format-template ()
  (let* ((n (1+ (rnd 4)))
         (ctl (apply #'concatenate 'string (loop repeat n collect (pick +ctl-pieces+))))
         (args (loop repeat (rnd 5) collect (pick +fargs+))))
    (pick (list
           `(lambda (a b c d) (format nil ,ctl ,@(mapcar (lambda (x) `',x) args)))
           `(lambda (a b c d) (apply #'format nil ,ctl ',args))
           `(lambda (a b c d) (let ((s (make-string-output-stream))) (format s ,ctl ,@(mapcar (lambda (x) `',x) args)) (get-output-stream-string s)))
           `(lambda (a b c d) (with-output-to-string (s) (format s ,ctl ,@(mapcar (lambda (x) `',x) args))))
           `(lambda (a b c d) (with-output-to-string (s) (funcall (formatter ,ctl) s ,@(mapcar (lambda (x) `',x) args))))
           `(lambda (a b c d) (format nil ,(pick '("~R" "~:R" "~@R" "~:@R" "~D" "~:D" "~B" "~8,'0X" "~,,'.,4:D")) ,(pick (list 0 1 4 9 14 40 99 400 1994 3999 4000 -5 123456 1000000))))))))

;;; ---- sequences ----
(defparameter +seqs+
  (list '(1 2 3 4 5) '(5 3 1 4 2) '(1 1 2 2 3 3) '() '(7) '(3 1 2 3 1 2) #(1 2 3 4 5) #(5 3 1 4 2 5) #() "hello" "abcabc" "AbCaBc" "" "a" "hello world"
        '("a" "B" "c" "A") '(#\a #\B #\c) '((1 . a) (2 . b) (1 . c) (3 . d)) #((1 . a) (2 . b))))
(defparameter +keyfns+ '(nil nil #'identity #'car #'1+ #'char-upcase #'string-upcase #'length #'abs))
(defparameter +testfns+ '(nil nil #'eql #'equal #'equalp #'= #'< #'> #'<= #'string= #'string-equal #'char= #'char-equal))

(defun kw-args (seq)
  "A random property list of :start :end :from-end :key and :test / :test-not for a sequence function on SEQ."
  (let ((len (length seq)) (out '()))
    (when (< (rnd 3) 1) (setf out (list* :start (pick (list 0 1 2 (min 3 len) len (1+ len) -1)) out)))
    (when (< (rnd 3) 1) (setf out (list* :end (pick (list 0 1 2 (min 3 len) len (1+ len) nil)) out)))
    (when (< (rnd 3) 1) (setf out (list* :from-end (pick '(t nil)) out)))
    (let ((k (pick +keyfns+))) (when k (setf out (list* :key k out))))
    (let ((tst (pick +testfns+))) (when tst (setf out (list* (pick '(:test :test :test :test-not)) tst out))))
    out))
(defun only (kw keys)
  (loop for (k v) on kw by #'cddr when (member k keys) append (list k v)))

(defun seq-template ()
  (let* ((s1 (pick +seqs+)) (s2 (pick +seqs+)) (item (pick '(1 2 3 5 #\a #\b "a" "B" a (1 . a) 9 nil)))
         (kw (kw-args s1))
         (pred (pick '(#'< #'> #'<= #'string< #'char< #'string-lessp #'(lambda (x y) (< (length (princ-to-string x)) (length (princ-to-string y)))))))
         (sk (let ((k (pick +keyfns+))) (and k (list :key k))))
         (pred2 (pick '(#'< #'> #'<= #'string< #'char< #'string-lessp))))
    `(lambda (a b c d)
       ,(pick `((position ',item ',s1 ,@kw) (find ',item ',s1 ,@kw) (count ',item ',s1 ,@kw) (remove ',item ',s1 ,@kw)
                (substitute 'x ',item ',s1 ,@kw) (search ',s2 ',s1 ,@kw) (mismatch ',s1 ',s2 ,@kw)
                (delete-duplicates (copy-seq ',s1) ,@kw) (remove-duplicates ',s1 ,@kw)
                (position-if #'numberp ',s1 ,@(only kw '(:start :end :from-end :key)))
                (count-if #'characterp ',s1 ,@(only kw '(:start :end :from-end :key)))
                (subseq ',s1 ,(pick '(0 1 2 5 -1)) ,(pick '(nil 0 2 3 5 9)))
                (replace (copy-seq ',s1) ',s2 :start1 ,(pick '(0 1 2)) :end2 ,(pick '(0 1 2 nil)))
                (,(if sk 'stable-sort 'sort) (copy-seq ',s1) ,pred2 ,@sk)
                (stable-sort (copy-seq ',s1) ,pred ,@sk)
                (merge ',(if (listp s1) 'list 'vector) (stable-sort (copy-seq ',s1) ,pred) (stable-sort (copy-seq ',s2) ,pred) ,pred)
                (reverse ',s1) (concatenate ',(if (stringp s1) 'string 'list) ',s1 ',s2)
                (fill (copy-seq ',s1) ',item ,@(only kw '(:start :end)))
                (remove-if-not #'numberp ',s1 ,@(only kw '(:start :end :from-end :key)))
                (reduce #'list ',s1 ,@(only kw '(:start :end :from-end :key)))
                (string-upcase ',(if (stringp s1) s1 "abc") ,@(only kw '(:start :end)))
                (nsubstitute-if 'x #'numberp (copy-seq ',s1) ,@(only kw '(:start :end :from-end :key))))))))

(defun gen-case ()
  (let ((area (pick cl-user::*fz-areas*)))
    (cons (ecase area (:clos (clos-template)) (:cond (cond-template)) (:format (format-template)) (:seq (seq-template)))
          (list (pick '(0 1 2 3 5 -1 :a "s" nil)) (pick '(0 1 2 3 5 :b nil)) (pick '(0 1 :c)) 0))))

(defun category (e)
  "A coarse class of the condition: the class hierarchies below ERROR differ between implementations."
  (typecase e
    (arithmetic-error :arith)
    (error :error)
    (storage-condition :storage)
    (t :condition)))

(defun canon (x)
  "X with every condition object replaced by its type name, so a result prints the same everywhere."
  (typecase x
    (condition (type-of x))
    (cons (cons (canon (car x)) (canon (cdr x))))
    (t x)))

(defun run-case (form args)
  (let ((fn (handler-bind ((warning #'muffle-warning))
              (if (eq cl-user::*fz-mode* :compile) (compile nil form) (eval form)))))
    (handler-case
        (let ((*trace* nil) (*error-output* (make-broadcast-stream)))
          (canon (multiple-value-list (handler-bind ((warning #'muffle-warning)) (apply fn args)))))
      (serious-condition (e) (list :error (category e))))))

(defun flat (s)
  "S with every newline written as the two characters backslash n, so a result stays on one line."
  (with-output-to-string (o)
    (loop for ch across s do (if (char= ch #\Newline) (write-string "\\n" o) (write-char ch o)))))

(defun run ()
  (setf *state* (+ 777 cl-user::*fz-seed*))
  (let ((*package* (find-package :sf)) (*print-pretty* nil) (*print-circle* nil)
        (*read-default-float-format* 'single-float))
    (with-open-file (out cl-user::*fz-out* :direction :output :if-exists :supersede)
      (let ((cases (and cl-user::*fz-cases* (open cl-user::*fz-cases* :direction :output :if-exists :supersede))))
        (dotimes (i cl-user::*fz-n*)
          (destructuring-bind (form . args) (gen-case)
            (when cases (format cases "~d~C~s~C~s~%" i #\Tab form #\Tab args) (force-output cases))
            (let ((r (run-case form args)))
              (format out "~d~C~a~%" i #\Tab (flat (prin1-to-string r)))
              (force-output out))))
        (when cases (close cases))))))

(run)
