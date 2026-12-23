;; The item of an owned `for` that a user macro emits is a `let` owner: moving
;; one part out leaves the other part to clean up.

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

(defmacro (first-item [items : Expr]) : Expr
  `(for
    [item ,items]
    (match item
      [(Pair a _) (close-handle a)])))

(define (main) : i64
  (let
    [items : (Array Pair 1) (array (Pair (Handle 1) (Handle 10)))]
    (first-item items)
    closed))
