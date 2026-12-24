;;; INSPECT prints what the object is and its numbered components and reads commands from
;;; *QUERY-IO* (a number descends, U goes back up, E evaluates, Q leaves), as SBCL's does. It used to
;;; print the object and return.

(defstruct insp-pt x y)
(defclass insp-kls () ((a :initarg :a)))

(defun %insp-run (object commands)
  (with-output-to-string (*standard-output*)
    (let ((*query-io* (make-string-input-stream commands)))
      (inspect object))))

(defun %insp-has (text &rest parts)
  (every (lambda (p) (search p text)) parts))

(deftest inspect-interactive.structure
  (let ((out (%insp-run (make-insp-pt :x 1 :y "two") (format nil "q~%"))))
    (%insp-has out "The object is a STRUCTURE-OBJECT of type INSP-PT." "0. X: 1" "1. Y: \"two\""))
  t)

(deftest inspect-interactive.instance-list-vector
  (list (%insp-has (%insp-run (make-instance 'insp-kls :a 5) (format nil "q~%")) "INSTANCE" "0. A: 5")
        (%insp-has (%insp-run (list 1 2 3) (format nil "q~%")) "proper list of length 3." "0. 1" "2. 3")
        (%insp-has (%insp-run (vector 7 8) (format nil "q~%")) "VECTOR of length 2." "1. 8"))
  (t t t))

(deftest inspect-interactive.descend-and-back
  (let ((out (%insp-run (list 1 (make-insp-pt :x 9 :y 8) 3) (format nil "1~%0~%u~%u~%q~%"))))
    ;; the list, the structure, the structure's X = 9, then back up twice: the structure, the list
    (list (%insp-has out "0. X: 9")
          (count #\> out)
          (let ((first (search "proper list of length 3." out)))
            (and first (search "proper list of length 3." out :start2 (1+ first)) t))))
  (t 5 t))

(deftest inspect-interactive.eval-and-bad-command
  (let ((out (%insp-run 42 (format nil "e (+ 1 2)~%bogus~%q~%"))))
    (%insp-has out "The object is a fixnum: 42" "3" "Unknown command: bogus"))
  t)

(deftest inspect-interactive.end-of-input-leaves
  (%insp-has (%insp-run "abc" "") "STRING of length 3.")
  t)

(deftest inspect-interactive.returns-no-values
  (let ((*query-io* (make-string-input-stream (format nil "q~%"))))
    (let ((*standard-output* (make-broadcast-stream)))
      (multiple-value-list (inspect 1))))
  nil)
