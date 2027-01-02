;; A use-after-move of a value moved into a temporary holding-struct
;; constructor must still be rejected.
(defstruct OwnedV
  (:lifetimes r)
  (cell (Box i64))
  (xs (& r (Slice i64))))

(define (bad [xs : (& (Slice i64))]) : i64
  (let
    [b : (Box i64) (box 1)]
    [b2 : (Box i64) (OwnedV b xs).cell]
    (+ (deref b) (deref b2))))

(define (main) : i64
  0)