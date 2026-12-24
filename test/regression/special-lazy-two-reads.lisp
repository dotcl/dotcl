;;; A function that binds nothing and reads two or more special variables takes
;;; the thread's binding stack once, even when the function that binds them is
;;; compiled after it (a library's readers often come first).

(defvar *s2r-a* :a-global)
(defvar *s2r-b* :b-global)
(defvar *s2r-init* (list :init))

;; Readers first: nothing compiled so far binds these variables.
(defun %s2r-read () (list *s2r-a* *s2r-b*))
(defun %s2r-read-twice () (list *s2r-a* *s2r-a* *s2r-b*))
(defun %s2r-read-init () (list *s2r-init* *s2r-init*))
(defun %s2r-read-smacro ()
  (symbol-macrolet ((m *s2r-a*))
    (list m *s2r-b*)))
(defun %s2r-set-read (v) (setq *s2r-a* v) (list *s2r-a* *s2r-b*))
(defun %s2r-mv () (values *s2r-a* *s2r-b*))

;; Binders after the readers.
(defun %s2r-bind (a b f) (let ((*s2r-a* a) (*s2r-b* b)) (funcall f)))
(defun %s2r-bind-a (a f) (let ((*s2r-a* a)) (funcall f)))
(defun %s2r-bind-init (v f) (let ((*s2r-init* v)) (funcall f)))

(deftest special-lazy-two-reads.global
  (list (%s2r-read) (%s2r-read-twice) (%s2r-read-init) (multiple-value-list (%s2r-mv)))
  ((:a-global :b-global) (:a-global :a-global :b-global) ((:init) (:init)) (:a-global :b-global)))

(deftest special-lazy-two-reads.rebind-and-nesting
  (list (%s2r-bind 1 2 #'%s2r-read)
        (%s2r-bind 1 2 (lambda () (%s2r-bind-a 3 #'%s2r-read-twice)))
        (%s2r-bind 1 2 (lambda () (%s2r-bind-a 3 (lambda () (list (%s2r-read) (let ((*s2r-b* 9)) (%s2r-read)))))))
        (%s2r-read))
  ((1 2) (3 3 2) ((3 2) (3 9)) (:a-global :b-global)))

(deftest special-lazy-two-reads.unwind
  (list (catch 'out (%s2r-bind 1 2 (lambda () (throw 'out (%s2r-read)))))
        (%s2r-read)
        (ignore-errors (%s2r-bind 5 6 (lambda () (error "x"))))
        (%s2r-read)
        (block b (%s2r-bind 7 8 (lambda () (return-from b :left))))
        (%s2r-read))
  ((1 2) (:a-global :b-global) nil (:a-global :b-global) :left (:a-global :b-global)))

(deftest special-lazy-two-reads.setq-and-values
  (list (%s2r-set-read :set-global)
        (%s2r-bind 1 2 (lambda () (%s2r-set-read :set-bound)))
        (%s2r-read)
        (%s2r-bind 1 2 (lambda () (multiple-value-list (%s2r-mv))))
        (progn (setq *s2r-a* :a-global) (%s2r-read)))
  ((:set-global :b-global) (:set-bound 2) (:set-global :b-global) (1 2) (:a-global :b-global)))

(deftest special-lazy-two-reads.progv-and-defvar-init
  (list (progv '(*s2r-a* *s2r-b*) '(:p :q) (%s2r-read))
        (progv '(*s2r-a*) '() (handler-case (%s2r-read) (unbound-variable () :unbound)))
        (%s2r-read-init)
        (%s2r-bind-init :over #'%s2r-read-init)
        (%s2r-read-init))
  ((:p :q) :unbound ((:init) (:init)) (:over :over) ((:init) (:init))))

(deftest special-lazy-two-reads.symbol-macrolet
  (list (%s2r-read-smacro)
        (%s2r-bind 1 2 #'%s2r-read-smacro))
  ((:a-global :b-global) (1 2)))

(deftest special-lazy-two-reads.threads
  (let* ((threads (loop for k below 4
                        collect (let ((k k))
                                  (dotcl:make-thread
                                   (lambda ()
                                     (remove-duplicates
                                      (loop repeat 200
                                            collect (if (evenp k)
                                                        (%s2r-bind k (* k 10) #'%s2r-read)
                                                        (%s2r-read)))
                                      :test #'equal))))))
         (results (mapcar #'dotcl:thread-join threads)))
    (list results (%s2r-read)))
  ((((0 0)) ((:a-global :b-global)) ((2 20)) ((:a-global :b-global))) (:a-global :b-global)))
