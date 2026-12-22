(defmacro (len [v : Expr]) : i64
  `(array-length ,v))

(defmacro (leaf) : i64
  `(cast (tuple-ref (cpuid 0 0) 0) : i64))

(defmacro (guarded) : i64
  `(begin
    (when true unit)
    20))