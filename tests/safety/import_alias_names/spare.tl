;; The names of `pair`, for a global nobody borrows.
(defstruct Pair
  (a i64))

(define g : Pair
  (Pair 0))