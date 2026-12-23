;; A `with` owner may not lose a field before a `break` that leaves its scope.
(define closed : i64
  0)

(define (close-fd [fd : i64]) : unit
  (set! closed (+ closed fd)))

(defstruct Handle
  (:cleanup close-handle)
  (fd i64 (:cleanup close-fd)))

(defstruct Pair
  (:cleanup close-pair)
  (a Handle (:owned))
  (b Handle (:owned)))

(define (pair) : Pair
  (Pair (Handle 1) (Handle 10)))

(define (main) : i64
  (begin
    (while true
      (with
        ([owner (pair) close-pair])
        (begin
          (close-handle owner.a)
          (when (> closed 0) (break))
          (set! owner.a (Handle 0)))))
    closed))