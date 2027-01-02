;; A variadic C function that another module declares takes extra arguments under
;; every name an import gives it, as it does in its own module (#13501).
;; C side: benchmarks/c_abi_variadic_call_shapes/baseline.c.
(import c_abi_variadic_import_dep)
(import c_abi_variadic_import_dep as dep)
(import c_abi_variadic_import_dep.fold)
(import c_abi_variadic_import_dep.fold as renamed)

(define (struct-in-memory [last : i64])
  (:cold) : i64
  (unsafe
    (c_abi_variadic_import_dep.fold 1 1 (dep.Big 1 2.0 last) 6)))

(define (alias [x : f64] [y : f32])
  (:cold) : i64
  (unsafe
    (dep.fold 3 1 x y 7)))

(define (selected [x : f64] [y : f32])
  (:cold) : i64
  (unsafe
    (fold 3 1 x y 8)))

(define (selected-as [last : i64])
  (:cold) : i64
  (unsafe
    (renamed 1 1 (dep.Big 1 2.0 last) 7)))

;; The result's hidden pointer comes before the fixed parameter.
(define (struct-result [x : f64] [last : i64])
  (:cold) : dep.Big
  (unsafe
    (dep.fold-big 4 x (dep.Big 1 2.0 last) (dep.Big 4 5.0 6))))

(define (from-macro [x : f64] [y : f64])
  (:cold) : i64
  (dep.fold-floats x y))

(define (main) : i64
  (let
    [big : dep.Big (struct-result 8.0 3)]
    (cond
      [(!= (dep.local 3) 1236) 1]
      [(!= (struct-in-memory 4) 1246) 2]
      [(!= (alias 1.5 2.5) 407) 3]
      [(!= (selected 1.5 2.5) 408) 4]
      [(!= (selected-as 5) 1257) 5]
      [(or (!= big.a 14) (!= big.b 825.0) (!= big.c 36)) 6]
      [(!= (from-macro 1.5 2.5) 407) 7]
      [else 42])))