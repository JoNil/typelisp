;; Each variadic call states the types it passes. Structs of one name from two
;; modules, two declarations of one C function and a tail that starts with a
;; float must not share what another call states.
;; C side: benchmarks/c_abi_variadic_call_shapes/baseline.c.
(import c_abi_variadic_call_shapes_dep as dep)

(defstruct Big
  (:repr c)
  (a i64)
  (b f64)
  (c i64))

(unsafe
  (extern (fold [kind : i64] [unit : i64] ...) : i64 (:symbol "tl_cabi_variadic_shapes")))

(unsafe
  (extern (fold-big [kind : i64] ...) : Big (:symbol "tl_cabi_variadic_shapes_big")))

(define (three-words [last : i64])
  (:cold) : i64
  (unsafe
    (fold 1 1 (Big 1 2.0 last) 6)))

(define (float-first [x : f64] [y : f32])
  (:cold) : i64
  (unsafe
    (fold 3 1 x y 7)))

;; The result's hidden pointer comes before the fixed parameter.
(define (struct-result [x : f64] [last : i64])
  (:cold) : Big
  (unsafe
    (fold-big 4 x (Big 1 2.0 last) (Big 4 5.0 6))))

(define (main) : i64
  (let
    [big : Big (struct-result 8.0 3)]
    (cond
      [(!= (three-words 3) 1236) 1]
      [(!= (dep.five-words 5) 123456) 2]
      [(!= (float-first 1.5 2.5) 407) 3]
      [(!= (dep.all-tail 1 1.5 2.5) 407) 4]
      [(or (!= big.a 14) (!= big.b 825.0) (!= big.c 36)) 5]
      [else 42])))