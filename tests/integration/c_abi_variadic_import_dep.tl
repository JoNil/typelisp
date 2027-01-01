;; The externs that c_abi_variadic_import.tl calls through its imports.
(module c_abi_variadic_import_dep)

(defstruct Big
  (:repr c)
  (a i64)
  (b f64)
  (c i64))

(unsafe
  (extern (fold [kind : i64] [unit : i64] ...) : i64 (:symbol "tl_cabi_variadic_shapes")))

(unsafe
  (extern (fold-big [kind : i64] ...) : Big (:symbol "tl_cabi_variadic_shapes_big")))

;; Expands to a call in the importing module.
(defmacro (fold-floats [x : Expr] [y : Expr]) : Expr
  `(unsafe
    (fold 3 1 ,x ,y 7)))

(define (local [last : i64])
  (:cold) : i64
  (unsafe
    (fold 1 1 (Big 1 2.0 last) 6)))