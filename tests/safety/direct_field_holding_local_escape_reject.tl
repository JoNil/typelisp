;; Returning a reference field projected from a holding-struct temporary that
;; borrows a local must be rejected (E0205).
(defstruct V
  (:lifetimes r)
  (n i64)
  (xs (& r (Slice i64))))

(define (escape [_keep : (& r (Slice i64))]) : (& r (Slice i64))
  (let
    [arr : (Array i64 2) (array 1 2)]
    (V 2 (& arr)).xs))

(define (main) : i64
  0)