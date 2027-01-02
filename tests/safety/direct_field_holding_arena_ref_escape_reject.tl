;; An unnamed arena-branded holding struct temporary must remain rejected when
;; taking a field out of it directly.
(import stdlib.arena)

(defstruct V
  (:lifetimes r)
  (n i64)
  (xs (& r (Slice i64))))

(define (bad [xs : (& (Slice i64))]) : i64
  (let
    [o (arena.make)]
    (in-arena o (V (length xs) xs)).n))

(define (main) : i64
  0)