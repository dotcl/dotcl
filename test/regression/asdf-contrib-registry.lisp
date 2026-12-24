;;; After (require "asdf"), the bundled contrib systems are found by name through one search function put
;;; ahead of the registry search, not through about thirty directories pushed onto asdf:*central-registry*
;;; (the registry search probed every one of them for every system looked up). The order of resolution is
;;; what the pushed directories gave: a directory the program pushes onto the registry afterwards is searched
;;; before the bundled ones, a directory that was there when ASDF loaded (--asd-search-path) after them.

(require "asdf")

(defun %acr-write-asd (dir name description)
  (let ((path (concatenate 'string dir name ".asd")))
    (with-open-file (s path :direction :output :if-exists :supersede)
      (format s "(defsystem ~s :description ~s :components ())~%" name description))
    path))

(deftest asdf-contrib-registry.bundled-system-found
  (not (null (asdf:find-system "dotcl-gray" nil)))
  t)

(deftest asdf-contrib-registry.no-duplicates
  (let ((r asdf:*central-registry*))
    (= (length r) (length (remove-duplicates r :test #'equal))))
  t)

(deftest asdf-contrib-registry.contrib-dirs-not-on-the-registry
  (let* ((file (asdf:system-source-file (asdf:find-system "dotcl-gray")))
         (dir (pathname-directory file)))
    (list (null (member-if (lambda (p) (and (pathnamep p) (equal (pathname-directory p) dir)))
                           asdf:*central-registry*))
          (and (search "dotcl-gray" (namestring file)) t)
          (equal (pathname-name file) "dotcl-gray")))
  (t t t))

(deftest asdf-contrib-registry.names-and-hierarchy
  (let ((a (asdf:find-system "dotcl-thread" nil))
        (b (asdf:find-system "dotcl-nonexistent-system" nil))
        (c (asdf:find-system "asdf-nuget" nil)))
    (list (and a (equal (pathname-name (asdf:system-source-file a)) "dotcl-thread"))
          b
          (and c (equal (pathname-name (asdf:system-source-file c)) "asdf-nuget"))))
  (t nil t))

;;; A directory pushed onto the registry by the program is searched first, as the pushed contrib
;;; directories left it: it beats a bundled system of the same name, and the bundled one is back when it goes.
(deftest asdf-contrib-registry.later-pushed-directory-wins
  (let* ((dir (regression-temp-dir/))
         (file (%acr-write-asd dir "dotcl-float" "late-user"))
         (result nil))
    (asdf:clear-system "dotcl-float")
    (push (pathname dir) asdf:*central-registry*)
    (unwind-protect
         (progn
           (setf result (list (equal (asdf:system-description (asdf:find-system "dotcl-float" nil)) "late-user")))
           (setf asdf:*central-registry* (remove (pathname dir) asdf:*central-registry* :test #'equal))
           (asdf:clear-system "dotcl-float")
           (setf result (append result
                                (list (let ((s (asdf:find-system "dotcl-float" nil)))
                                        (and s (not (equal (asdf:system-description s) "late-user"))))))))
      (setf asdf:*central-registry* (remove (pathname dir) asdf:*central-registry* :test #'equal))
      (asdf:clear-system "dotcl-float")
      (ignore-errors (delete-file file)))
    result)
  (t t))

;;; A system that is not bundled is still found through a pushed directory.
(deftest asdf-contrib-registry.pushed-directory-still-searched
  (let* ((dir (regression-temp-dir/))
         (file (%acr-write-asd dir "acr-fixture-system" "fixture")))
    (push (pathname dir) asdf:*central-registry*)
    (unwind-protect
         (let ((s (asdf:find-system "acr-fixture-system" nil)))
           (list (and s t) (and s (equal (asdf:system-description s) "fixture"))))
      (setf asdf:*central-registry* (remove (pathname dir) asdf:*central-registry* :test #'equal))
      (asdf:clear-system "acr-fixture-system")
      (ignore-errors (delete-file file))))
  (t t))
