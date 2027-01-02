;; #12937: `with` cleanup naming an unread same-file top-level function variable
;; must read the global cell and invoke it indirectly rather than emitting a
;; direct call to the `.data` symbol.
(define closed : i64
  0)

(define (record-close [n : i64]) : unit
  (set! closed (+ closed n)))

(define closer : (-> i64 unit)
  record-close)

(define (main) : i64
  (begin
    (with ([n 42 closer]) unit)
    closed))