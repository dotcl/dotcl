;;; TERPRI and PRINC of a string to a string output stream write the same
;;; text and keep the stream's line state, whichever way the stream is reached.

(deftest string-stream-terpri-princ.basic
  (list (with-output-to-string (o) (princ "ab" o) (terpri o) (princ "cd" o))
        (with-output-to-string (o) (terpri o) (terpri o))
        (with-output-to-string (o) (princ "" o) (fresh-line o))
        (with-output-to-string (o) (princ "a" o) (fresh-line o) (fresh-line o) (princ "b" o))
        (with-output-to-string (o) (princ "a" o) (terpri o) (fresh-line o) (princ "b" o))
        (with-output-to-string (o) (princ (format nil "x~%") o) (fresh-line o) (princ "y" o)))
  ("ab
cd" "

" "" "a
b" "a
b" "x
y"))

(deftest string-stream-terpri-princ.values
  (let ((o (make-string-output-stream)))
    (list (princ "key" o) (terpri o) (get-output-stream-string o)))
  ("key" nil "key
"))

(deftest string-stream-terpri-princ.kinds-of-string
  (equal (with-output-to-string (o)
    (princ (coerce "base" 'simple-base-string) o)
    (princ (make-array 3 :element-type 'character :initial-contents "abc" :adjustable t :fill-pointer 2) o)
    (princ (string (code-char 955)) o)
    (princ "q\"r\\s" o))
         (concatenate 'string "baseab" (string (code-char 955)) "q\"r\\s"))
  t)

(deftest string-stream-terpri-princ.fill-pointer-target
  (let ((buf (make-array 0 :element-type 'character :adjustable t :fill-pointer 0)))
    (with-output-to-string (o buf) (princ "ab" o) (terpri o) (princ "c" o))
    (coerce buf 'simple-string))
  "ab
c")

(deftest string-stream-terpri-princ.standard-output
  (let ((o (make-string-output-stream)))
    (let ((*standard-output* o)) (princ "a") (terpri) (princ "b"))
    (get-output-stream-string o))
  "a
b")

(deftest string-stream-terpri-princ.synonym-and-broadcast
  (let ((a (make-string-output-stream)) (b (make-string-output-stream)))
    (defvar *%sstp-target* nil)
    (setq *%sstp-target* a)
    (let ((syn (make-synonym-stream '*%sstp-target*))
          (bc (make-broadcast-stream a b)))
      (princ "s" syn) (terpri syn) (princ "t" bc) (terpri bc))
    (list (get-output-stream-string a) (get-output-stream-string b)))
  ("s
t
" "t
"))

(deftest string-stream-terpri-princ.printer-variables
  (list (let ((*print-readably* t)) (with-output-to-string (o) (princ "p" o)))
        (let ((*print-pretty* t)) (with-output-to-string (o) (princ "p" o) (terpri o)))
        (let ((*print-pretty* nil)) (with-output-to-string (o) (princ "p" o) (terpri o)))
        (let ((*print-escape* t)) (with-output-to-string (o) (princ "p\"q" o)))
        (let ((*print-case* :downcase)) (with-output-to-string (o) (princ "ABC" o))))
  ("p" "p
" "p
" "p\"q" "ABC"))

(deftest string-stream-terpri-princ.logical-block
  (with-output-to-string (o)
    (let ((*print-pretty* t) (*print-right-margin* 20))
      (pprint-logical-block (o nil :prefix "(" :suffix ")")
        (princ "aaaa" o) (pprint-newline :mandatory o) (princ "bbbb" o))))
  "(aaaa
 bbbb)")

(deftest string-stream-terpri-princ.closed
  (let ((o (make-string-output-stream)))
    (close o)
    (list (handler-case (progn (terpri o) :no-error) (error () :error))
          (handler-case (progn (princ "x" o) :no-error) (error () :error))))
  (:error :error))

(deftest string-stream-terpri-princ.many
  (let ((s (with-output-to-string (o)
             (dotimes (i 3000) (princ "ab" o) (terpri o)))))
    (list (length s) (count #\Newline s) (subseq s 0 6)))
  (9000 3000 "ab
ab
"))

;; a user pprint-dispatch entry for strings is used by PRINC when *print-pretty* is true,
;; and not when it is false; TERPRI is not affected. (SBCL does not apply the entry to a
;; string that PRINC writes; dotcl does, and pprint-dispatch-print-escape.lisp pins that.)
(deftest string-stream-terpri-princ.string-dispatch-entry
  (let ((*print-pprint-dispatch* (copy-pprint-dispatch)))
    (set-pprint-dispatch 'string (lambda (s x) (declare (ignore x)) (write-string "<S>" s)))
    (list (let ((*print-pretty* t)) (with-output-to-string (o) (princ "p" o) (terpri o) (princ "q" o)))
          (let ((*print-pretty* nil)) (with-output-to-string (o) (princ "p" o) (terpri o) (princ "q" o)))))
  ("<S>
<S>" "p
q"))

(deftest string-stream-terpri-princ.plain-table-pretty
  (let ((*print-pretty* t))
    (with-output-to-string (o) (princ "p" o) (terpri o) (princ "q" o)))
  "p
q")
