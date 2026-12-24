;;; A generic function called with a built-in stream argument (a string stream, a file stream,
;;; the standard streams) finds its class from a memo, as a call on an integer or a string
;;; does, instead of going through CLASS-OF's chain of type tests and name lookups.

(defgeneric %gds-kind (x))
(defmethod %gds-kind (x) :other)
(defmethod %gds-kind ((x stream)) :stream)
(defmethod %gds-kind ((x string-stream)) :string-stream)
(defmethod %gds-kind ((x file-stream)) :file-stream)
(defmethod %gds-kind ((x integer)) :integer)

(defgeneric %gds-two (a b))
(defmethod %gds-two (a b) :default)
(defmethod %gds-two ((a stream) (b integer)) :stream-integer)
(defmethod %gds-two ((a string-stream) (b integer)) :string-stream-integer)

(deftest gf-dispatch-on-stream.kinds
  (let ((tmp (merge-pathnames "gds-test.tmp" (or (ignore-errors (dotcl:getenv "TMPDIR")) "/tmp/"))))
    (unwind-protect
         (with-open-file (f tmp :direction :output :if-exists :supersede)
           (list (%gds-kind (make-string-output-stream))
                 (%gds-kind f)
                 (%gds-kind (make-string-input-stream "x"))
                 (%gds-kind 5)
                 (%gds-kind "s")
                 (%gds-kind (make-broadcast-stream))
                 (%gds-kind (make-string-output-stream))
                 (%gds-kind f)))
      (ignore-errors (delete-file tmp))))
  (:string-stream :file-stream :string-stream :integer :other :stream :string-stream :file-stream))

(deftest gf-dispatch-on-stream.alternating-types-keep-their-methods
  (let ((s (make-string-output-stream)) (b (make-broadcast-stream)) (r '()))
    (dotimes (i 6)
      (push (%gds-kind s) r) (push (%gds-kind b) r))
    (remove-duplicates r))
  (:stream :string-stream))

(deftest gf-dispatch-on-stream.two-arguments
  (list (%gds-two (make-string-output-stream) 1) (%gds-two (make-broadcast-stream) 1)
        (%gds-two (make-string-output-stream) "x") (%gds-two 1 1))
  (:string-stream-integer :stream-integer :default :default))

(deftest gf-dispatch-on-stream.standard-streams
  (list (%gds-kind *standard-output*) (%gds-kind *standard-input*) (%gds-kind *error-output*))
  (:stream :stream :stream))

(deftest gf-dispatch-on-stream.method-added-later-is-seen
  (let ((s (make-string-output-stream)))
    (defgeneric %gds-late (x))
    (defmethod %gds-late ((x stream)) :stream)
    (let ((a (%gds-late s)))
      (defmethod %gds-late ((x string-stream)) :string-stream)
      (list a (%gds-late s))))
  (:stream :string-stream))

