(import stdlib.comptime)
(import defs.xgetbv)
(import defs.choose as cpuid)

(defmacro (read-user) : Expr
  `(xgetbv "direct"))

(defmacro (get-user) : Expr
  `cpuid)

;; The purity check walks both selected declarations even without expansion.
(defmacro (pure-queries) : Expr
  (comptime.expr-int (+ (xgetbv "ctfe") (cpuid true))))