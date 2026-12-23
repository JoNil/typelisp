(define closed : i64
  0)

(define (record [digit : i64]) : unit
  (set! closed (+ (* closed 10) digit)))

(defstruct Handle
  (:cleanup close-h)
  (digit i64 (:cleanup record)))

(defenum Entry
  (:cleanup close-entry)
  (Open i64 (:cleanup record))
  (Empty))