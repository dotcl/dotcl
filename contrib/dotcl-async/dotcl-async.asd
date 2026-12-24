;;; require-system: loading is REQUIRE's job -- dotcl's module provider finds
;;; the fasl (or sil, or source) under contrib/. This file only makes the name resolve.
(defsystem "dotcl-async"
  :description "Promises and computations that can wait (clysm-compatible ASYNC-FUNCTION / AWAIT), host independent."
  :version "0.1"
  :class require-system)
