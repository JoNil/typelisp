;; The items left over change another global than the one the view is of.
(import parts)

(define (read-after [view : (& r parts.Place)]) : i64
  (let
    [item (drain)]
    (close-quiet item)
    view.a))

(define (main) : i64
  (if (= (read-after (& parts.place)) 1)
    closed
    7))

(parts.far-apart)

(define closed : i64
  0)

(define (count [n : i64]) : unit
  (+= closed n))

(defstruct Quiet
  (:cleanup close-quiet)
  (n i64 (:cleanup count)))

(define (drain) : Quiet
  (for [item (array (Quiet 1) (Quiet 41))]
    (return item))
  (Quiet 0))