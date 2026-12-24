;;; DOTCL:STREAM-FD answers the operating system file descriptor behind a file stream, as ECL's
;;; EXT:FILE-STREAM-FD and SBCL's SB-SYS:FD-STREAM-FD do, and NIL for a stream with no file under it or a closed one.
(defvar *sfd-n* 0)

(defun sfd-path ()
  (format nil "~A/sfd-~D-~D.txt"
          (string-right-trim "/\\" (dotnet:static "System.IO.Path" "GetTempPath"))
          (incf *sfd-n*) (random 1000000)))

(deftest stream-fd.character-binary-and-output-streams
  (let ((p (sfd-path)))
    (unwind-protect
        (progn
          (with-open-file (o p :direction :output)
            (write-line "hello" o)
            (let ((fd (dotcl:stream-fd o)))
              (assert (integerp fd))
              (assert (> fd 2))))
          (with-open-file (a p) (with-open-file (b p)
            (let ((fa (dotcl:stream-fd a)) (fb (dotcl:stream-fd b)))
              (assert (and (integerp fa) (integerp fb) (/= fa fb))))))
          (with-open-file (bin p :element-type '(unsigned-byte 8))
            (assert (integerp (dotcl:stream-fd bin))))
          (with-open-file (io p :direction :io :if-exists :overwrite)
            (assert (integerp (dotcl:stream-fd io))))
          (let (closed)
            (with-open-file (s p) (setf closed s))
            (list (dotcl:stream-fd closed)
                  (dotcl:stream-fd (make-string-input-stream "x"))
                  (dotcl:stream-fd nil))))
      (delete-file p)))
  (nil nil nil))
