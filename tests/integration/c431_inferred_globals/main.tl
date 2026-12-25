;; The type of an unannotated global comes from the scope an annotated one
;; checks in: this module's imports and all of its declarations (#12280).
(import selected)
(import star)
(import defs)
(import defs.count-down as get)
(import defs.Second as produce)
(import defs.Right as none)

(define from-function
  (get 1))
(define from-variant
  (produce 42))
(define from-nullary
  none)

;; The dependencies' own `count-down`, `called` and `again` stay theirs.
(define count-down
  (+ later 0))
(define called : i64
  7)
(define again
  (+ 0 called))
(define later : i64
  1)

(define (main) : i64
  (cond
    [(!= (selected.check) 0) (selected.check)]
    [(!= (star.check) 0) (star.check)]
    [(!= from-function 42) 31]
    [(match from-variant
        [(defs.Second n) (!= n 42)]
        [_ true])
      32]
    [(match from-nullary
        [defs.Right false]
        [_ true])
      33]
    [(!= count-down 1) 34]
    [(!= again 7) 35]
    [else 42]))