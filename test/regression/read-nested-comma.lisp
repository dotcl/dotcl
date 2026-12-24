;;; A comma is read one backquote level out (CLHS 2.4.6): `,,a has a comma with no backquote left
;;; around it and is a reader error, as is a comma inside a comma's expression at the outermost
;;; level. Nested backquotes keep their commas.

(defun %rnc-error-p (string)
  (handler-case (progn (read-from-string string) nil)
    (reader-error () t)))

(deftest read-nested-comma.too-deep
  (mapcar #'%rnc-error-p '("`,,a" "`(a ,,b)" "`(a ,@,b)" "`(a ,(b ,c))" "`,@a" ",a" ",@a" "`(a `(b ,a ,,b ,,,c))"))
  (t t t t t t t t))

(deftest read-nested-comma.valid
  (mapcar #'%rnc-error-p
          '("`,a" "`(a ,b)" "`(a . ,b)" "`(a ,@b)" "`(a `(b ,(c ,d)))" "`(a `(b ,,c))"
            "`(a ,`(b ,c))" "`(a `(b ,(c ,@d)))" "`(a `(b ,,@c))" "`#(a ,b)"
            "`(a `(b ,@,c))" "``(a ,,b)" "``(a ,@,@b)"))
  (nil nil nil nil nil nil nil nil nil nil nil nil nil))

;;; And the forms still evaluate to what they should.
(defvar *rnc-b* 2)
(defvar *rnc-c* '(3 4))
(defvar *rnc-x* 'y)
(deftest read-nested-comma.values
  (list (eval (read-from-string "`(a ,*rnc-b* ,@*rnc-c*)"))
        (eval (read-from-string "`(a ,`(b ,*rnc-x*))"))
        (eval (read-from-string "(let ((d 5)) `(a (inner ,d)))")))
  ((a 2 3 4) (a (b y)) (a (inner 5))))

(require "dotcl-thread")

;;; The backquote level belongs to the thread that is reading: one thread reading deeply nested
;;; backquoted text over and over must not make a comma outside any backquote readable in another
;;; (a server or an editor protocol reads from several threads).
(defun %rnc-hammer (strings n)
  "Read each of STRINGS N times; the results are, per string, how many reads signalled a reader error."
  (let ((errors (make-list (length strings) :initial-element 0)))
    (dotimes (i n)
      (loop for s in strings for cell on errors
            do (when (handler-case (progn (read-from-string s) nil) (reader-error () t))
                 (incf (car cell)))))
    errors))

(deftest read-nested-comma.threads-do-not-share-the-level
  (let* ((a (dotcl-thread:make-thread
             (lambda () (%rnc-hammer '("`(a `(b ,,c))" "``(a ,,b)" "`(a `(b ,(c ,d)))") 3000))))
         (b (dotcl-thread:make-thread
             (lambda () (%rnc-hammer '(",a" "`,,a" "`(,a)" ",@b") 3000))))
         (ra (dotcl-thread:thread-join a))
         (rb (dotcl-thread:thread-join b)))
    (list ra rb))
  ((0 0 0) (3000 3000 0 3000)))
