;; A type argument names the caller's `Pair`, and layouts are known.
(import spec_checked_dep as d)

(defstruct Pair
  (a i64))

(define (main) : i64
  (if (and
    (= (d.count (type Pair)) 1)
    (=
      (d.g
        (let
          [T (type d.Pair)]
          (size-of T)))
      16))
    42
    1))