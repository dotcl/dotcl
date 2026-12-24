;;; FILE-POSITION with a position on a string input stream, called by a reader
;;; macro in the middle of a READ, must leave the running READ reading from the new
;;; position. The stream swapped in a new text reader but the READ in progress
;;; kept the old one, so characters the macro had already consumed were read a
;;; second time (scribble's column tracking seeks back and forth like this).

(defun %ssrm-read (string)
  (let ((*readtable* (copy-readtable)))
    (set-macro-character #\@
      (lambda (s c)
        (declare (ignore c))
        (let ((p (file-position s)))
          (file-position s 0)
          (file-position s p))
        (read-char s)
        'at))
    (values (read-from-string string))))

(deftest string-stream-seek-in-reader-macro.list
  (%ssrm-read "(1 @a 2)")
  (1 at 2))

(deftest string-stream-seek-in-reader-macro.nested
  (%ssrm-read "(@a (@b c) d)")
  (at (at c) d))

(deftest string-stream-seek-in-reader-macro.top-level
  (%ssrm-read "@a")
  at)

;;; Inputs that must keep reading right when a macro seeks around them: empty
;;; list, NIL, empty string, 0, and seeks to the very start and the very end.
(defvar *ssrm-len* 0)

(defun %ssrm-read2 (string seek)
  (let ((*readtable* (copy-readtable)) (*ssrm-len* (length string)))
    (set-macro-character #\@
      (lambda (s c)
        (declare (ignore c))
        (let ((p (file-position s)))
          (ecase seek
            (:start (file-position s 0))
            (:end (file-position s *ssrm-len*))
            (:none nil))
          (file-position s p))
        'at))
    (values (read-from-string string))))

(deftest string-stream-seek-in-reader-macro.empty-list
  (list (%ssrm-read2 "()" :start) (%ssrm-read2 "(@)" :start) (%ssrm-read2 "(@ ())" :end))
  (nil (at) (at nil)))

(deftest string-stream-seek-in-reader-macro.nil-and-zero
  (list (%ssrm-read2 "nil" :start) (%ssrm-read2 "0" :end) (%ssrm-read2 "(@ nil 0)" :start))
  (nil 0 (at nil 0)))

(deftest string-stream-seek-in-reader-macro.empty-string
  (list (%ssrm-read2 "\"\"" :start) (%ssrm-read2 "(@ \"\")" :end) (%ssrm-read2 "(\"\" @)" :start))
  ("" (at "") ("" at)))

(deftest string-stream-seek-in-reader-macro.ends
  (list (%ssrm-read2 "(1 @)" :end) (%ssrm-read2 "(1 @)" :start) (%ssrm-read2 "(@@)" :end))
  ((1 at) (1 at) (at at)))
