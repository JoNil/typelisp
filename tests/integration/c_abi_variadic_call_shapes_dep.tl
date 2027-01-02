;; Declares the C function of c_abi_variadic_call_shapes.tl again, with another
;; `Big`, its second fixed parameter in the tail and a narrower result.
(defstruct Big
  (:repr c)
  (a i64)
  (b i64)
  (c i64)
  (d i64)
  (e i64))

(unsafe
  (extern (fold [kind : i64] [unit : i64] ...) : i64 (:symbol "tl_cabi_variadic_shapes")))

(unsafe
  (extern (fold-narrow [kind : i64] ...) : i32 (:symbol "tl_cabi_variadic_shapes")))

(define (five-words [last : i64])
  (:cold) : i64
  (unsafe
    (fold 2 1 (Big 1 2 3 4 last) 6)))

(define (all-tail [one : i64] [x : f64] [y : f64])
  (:cold) : i64
  (cast
    (unsafe
      (fold-narrow 3 one x y 7))
    : i64))