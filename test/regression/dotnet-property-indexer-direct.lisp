;;; A property called with arguments (match.Groups[1]) is its value indexed. The property is found once per type
;;; and name, so the call no longer starts with a failed method lookup (7.6 us -> about 1 us); the counter says
;;; how many calls indexed the property's value directly. The values are those of the earlier fallback.

(defun %dpi-hits () (dotcl::%dotnet-property-indexer-hits))

(defun %dpi-loop (m n)
  (let ((r nil))
    (dotimes (i n) (setq r (dotnet:invoke (dotnet:invoke m "Groups" 1) "Value")))
    r))

(defun %dpi-chain-loop (m n)
  (let ((r nil))
    (dotimes (i n) (setq r (dotnet:-> m ("Groups" 2) "Value")))
    r))

(deftest-compiled-only dotnet-property-indexer-direct.calls-index-the-value
  (let ((m (dotnet:static "System.Text.RegularExpressions.Regex" "Match" "2026-12" "(\\d+)-(\\d+)")))
    (let ((before (%dpi-hits)))
      (list (%dpi-chain-loop m 500) (%dpi-loop m 500) (<= 995 (- (%dpi-hits) before) 1000))))
  ("12" "2026" t))

(deftest-compiled-only dotnet-property-indexer-direct.method-of-the-same-name-wins
  ;; String has the method Substring and no property of that name: a call with arguments is the method
  (list (dotnet:invoke "abcdef" "Substring" 2 3) (dotnet:invoke "abcdef" "Length"))
  ("cde" 6))

;;; The property indexer is tried right after the plain fast path, before the general call path (whose first
;;; step is a failed method lookup): calls of a property with arguments no longer reach the general path, and a
;;; call that is a method or an extension method is not changed by the check.
(defun %dpi-general () (dotcl::%dotnet-general-invoke-calls))

(deftest-compiled-only dotnet-property-indexer-direct.property-calls-skip-the-general-path
  (let ((m (dotnet:static "System.Text.RegularExpressions.Regex" "Match" "2026-12" "(\\d+)-(\\d+)")))
    (%dpi-loop m 5)
    (let ((before (%dpi-general)))
      (%dpi-loop m 300)
      (list (= before (%dpi-general))
            (dotnet:invoke "abcdef" "Substring" 1 2)
            (coerce (dotnet:-> (dotnet:new-array "System.Int32" 1 2 3) ("Select" (lambda (x) (* x 3))) "ToArray") 'list))))
  (t "bc" (3 6 9)))
