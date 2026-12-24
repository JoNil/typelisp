;; An unsafe C function whose value needs an internal wrapper: as an argument, and
;; as a static initializer that `early` reads before its declaration.
(defstruct Pair
  (:repr c)
  (a u64)
  (b u64))

(unsafe
  (extern (pair-make [n : i64]) : Pair (:symbol "cabi_value_pair_make")))

(unsafe
  (extern (pair-score [k : i64] [p : Pair] [m : i64]) : i64 (:symbol "cabi_value_pair_score")))

(define (call-late)
  (:cold) : i64
  (late 3 (Pair (cast 4 : u64) (cast 5 : u64)) 2))

(define early : i64
  (call-late))
(define late : (-> i64 Pair i64 i64)
  (unsafe
    pair-score))

(define (make [f : (-> i64 Pair)])
  (:cold) : Pair
  (f 7))

(define (main) : i64
  (let
    [made : Pair
      (make
        (unsafe
          pair-make))]
    (cond
      [(!= early 3047) 1]
      [(or (!= made.a (cast 8 : u64)) (!= made.b (cast 14 : u64))) 2]
      [(!=
          (unsafe
            (pair-score 3 (Pair (cast 4 : u64) (cast 5 : u64)) 2))
          3047)
        3]
      [else 42])))