;; A loop inside the scope may not leave a field of the owner moved out.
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
    (with
      ([owner (pair) close-pair])
      (while (< closed 1)
        (begin
          (close-handle owner.a)
          (break))))
    closed))