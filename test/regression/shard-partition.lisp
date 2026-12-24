;;; DOTCL_REGRESSION_SHARD splits the regression files over N jobs. Whatever table it uses, every
;;; file has to run in exactly one shard (a file in none is never tested, a file in two runs twice),
;;; the files of one group have to stay together, a file the table does not know has to land in
;;; some shard, and the shard counts of the workflows have to be complete sets i/N.
;;; The emit-free build has its own table (the tree walker makes different files slow), and the
;;; four-way split of it has to be level enough that no job is the tail of the whole run.

(unless (fboundp (quote shard-assignment))
  (load "test/regression-shard.lisp"))

(defun %sp-test-files ()
  "Names (no directory, no .lisp) of the files the shards deal out."
  (mapcar #'pathname-name (directory "test/regression/*.lisp")))

(defun %sp-tables ()
  (list "test/regression/shard-times.tsv" "test/regression/shard-times-emitfree.tsv"))

(deftest shard-partition.every-file-in-exactly-one-shard
  (loop for table in (%sp-tables)
        append (loop for n in '(2 4)
                     collect (let* ((assignment (shard-assignment n table))
                                    (names (%sp-test-files))
                                    (per-shard (loop for i from 1 to n
                                                     collect (count i names
                                                                    :key (lambda (f) (shard-of f n assignment))))))
                               (list (= (reduce #'+ per-shard) (length names))
                                     (every #'plusp per-shard)
                                     (every (lambda (f) (<= 1 (shard-of f n assignment) n)) names)))))
  ((t t t) (t t t) (t t t) (t t t)))

(deftest shard-partition.groups-stay-together
  (loop for table in (%sp-tables)
        collect (let ((assignment (shard-assignment 4 table)) (seen (make-hash-table :test 'equal)) (bad 0))
                  (dolist (row (%shard-table-rows table))
                    (let ((shard (gethash (first row) assignment)) (old (gethash (third row) seen)))
                      (if old (unless (eql old shard) (incf bad)) (setf (gethash (third row) seen) shard))))
                  bad))
  (0 0))

(deftest shard-partition.table-rows-name-existing-files
  (loop for table in (%sp-tables)
        collect (remove-if (lambda (row) (probe-file (format nil "test/regression/~A.lisp" (first row))))
                           (%shard-table-rows table)))
  (nil nil))

(deftest shard-partition.unlisted-file-lands-in-a-shard
  (loop for n in '(2 3 4 7)
        collect (let ((assignment (shard-assignment n (first (%sp-tables)))))
                  (list (<= 1 (shard-of "a-file-no-table-knows" n assignment) n)
                        (<= 1 (shard-of "another-new-regression-file" n assignment) n))))
  ((t t) (t t) (t t) (t t)))

(deftest shard-partition.table-follows-the-build
  (equal (shard-table-path)
         (if (find :dotcl-emit *features*)
             "test/regression/shard-times.tsv"
             "test/regression/shard-times-emitfree.tsv"))
  t)

;;; Each `shard: ['1/N', ..., 'N/N']` of a workflow lists every shard of its N once.
(deftest shard-partition.workflow-shard-lists-are-complete
  (loop for file in '(".github/workflows/ci.yml" ".github/workflows/gate.yml" ".github/workflows/lane.yml")
        when (probe-file file)
          append (with-open-file (in file)
                   (loop for line = (read-line in nil) while line
                         for at = (search "shard: [" line)
                         for items = (and at
                                          (let ((items '()) (pos at))
                                            (loop for q = (position #\' line :start pos)
                                                  while q
                                                  do (let ((q2 (position #\' line :start (1+ q))))
                                                       (push (subseq line (1+ q) q2) items)
                                                       (setq pos (1+ q2))))
                                            (nreverse items)))
                         for n = (and items (parse-integer (first items)
                                                           :start (1+ (position #\/ (first items)))
                                                           :junk-allowed t))
                         when (and items (not (equal items (loop for i from 1 to n
                                                                 collect (format nil "~D/~D" i n)))))
                           collect (list file items))))
  nil)

;;; The four emit-free shards, from the table alone (what each shard is dealt, in seconds): the
;;; longest is at most 1.3 times the mean. One file of the table takes about a quarter of the
;;; whole emit-free run, so that is about as level as the split can be made.
(deftest shard-partition.emit-free-table-is-level
  (let* ((table "test/regression/shard-times-emitfree.tsv")
         (assignment (shard-assignment 4 table))
         (loads (make-array 4 :initial-element 0)))
    (dolist (row (%shard-table-rows table))
      (incf (aref loads (1- (gethash (first row) assignment))) (second row)))
    (<= (/ (reduce #'max loads) (/ (reduce #'+ loads) 4)) 1.3))
  t)
