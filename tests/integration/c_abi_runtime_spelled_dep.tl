;; A module whose C extern has a runtime-like `tl_` name, for callers that use
;; the qualified spelling and for calls inside the module.
(defstruct Pair
  (:repr c)
  (a u64)
  (b u64))

(unsafe
  (extern (tl_pair_make [n : u64]) : Pair (:symbol "cabi_spelled_pair_make")))

(define (local-pair [n : u64]) : Pair
  (unsafe
    (tl_pair_make n)))