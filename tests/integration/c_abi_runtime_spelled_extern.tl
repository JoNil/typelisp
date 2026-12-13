;; A C function declared under a `tl_` name, the spelling of the compiler's own
;; runtime helpers, still uses the target C ABI for its aggregate arguments and
;; results (#11646). The name may be a local alias for another symbol or the
;; symbol a C library exports.
(import c_abi_runtime_spelled_dep as dep)

;; 16 bytes: two registers on SysV, by reference and through sret on Win64.
(defstruct Pair
  (:repr c)
  (a u64)
  (b u64))

;; 16 bytes: RAX and XMM0 on SysV, through sret on Win64.
(defstruct IntDouble
  (:repr c)
  (a i64)
  (b f64))

;; 24 bytes: through sret on both; on the stack on SysV, by reference on Win64.
(defstruct Triple
  (:repr c)
  (a i64)
  (b i64)
  (c i64))

(extern (tl_pair_make [n : u64]) : Pair (:symbol "cabi_spelled_pair_make"))
(extern (tl_pair_score [p : Pair] [k : i64]) : i64 (:symbol "cabi_spelled_pair_score"))
(extern (tl_int_double_make [n : i64]) : IntDouble (:symbol "cabi_spelled_int_double_make"))
(extern (tl_int_double_score [p : IntDouble] [k : i64]) : i64 (:symbol "cabi_spelled_int_double_score"))
(extern (tl_cabi_spelled_triple_make [n : i64]) : Triple)
(extern (tl_cabi_spelled_triple_score [t : Triple] [k : i64]) : i64)
(extern tl_pair_maker (:symbol "cabi_spelled_pair_make_ptr") : (CFunc
  non-null
  (-> u64 Pair)))

(define (main) : i64
  (let
    [pair : Pair (tl_pair_make (cast 17 : u64))]
    [via-pointer : Pair (tl_pair_maker (cast 5 : u64))]
    [qualified : dep.Pair (dep.tl_pair_make (cast 7 : u64))]
    [local : dep.Pair (dep.local-pair (cast 9 : u64))]
    [mixed : IntDouble (tl_int_double_make 11)]
    [triple : Triple (tl_cabi_spelled_triple_make 4)]
    (cond
      [(or (!= pair.a (cast 18 : u64)) (!= pair.b (cast 34 : u64))) 1]
      [(!= (tl_pair_score pair 3) 217) 2]
      [(or (!= via-pointer.a (cast 6 : u64)) (!= via-pointer.b (cast 10 : u64)))
        3]
      [(or (!= qualified.a (cast 8 : u64)) (!= qualified.b (cast 14 : u64))) 4]
      [(or (!= local.a (cast 10 : u64)) (!= local.b (cast 18 : u64))) 5]
      [(or (!= mixed.a 14) (!= mixed.b 5.5)) 6]
      [(!= (tl_int_double_score mixed 2) 153) 7]
      [(or (!= triple.a 4) (!= triple.b 5) (!= triple.c 6)) 8]
      [(!= (tl_cabi_spelled_triple_score triple 1) 457) 9]
      [else 42])))