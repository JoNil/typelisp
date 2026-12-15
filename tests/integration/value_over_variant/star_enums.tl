;; Enums that `star.tl` and `star_entry.tl` import with `.*` next to an import
;; alias of the same name.
(defenum Plain
  (C)
  (T i64))

(define owned-total : i64
  0)

(define (record [n : i64]) : unit
  (set! owned-total (+ owned-total n)))

(defenum Owned
  (:cleanup cleanup-owned)
  (D)
  (U i64 (:cleanup record)))

(define (plain-score [p : (& _ Plain)]) : i64
  (match p
    [(C) 100]
    [(T n) n]))

(define (owned-score [o : (& _ Owned)]) : i64
  (match o
    [(D) 200]
    [(U n) n]))

(define (finish [o : Owned]) : i64
  (let
    [before owned-total]
    (cleanup-owned o)
    (- owned-total before)))