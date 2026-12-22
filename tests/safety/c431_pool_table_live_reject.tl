;; #12562: the liveness bitmap of the HTTP pool table.
(import stdlib.net.http_pool as pool)

(define (revive! [table : (&mut pool.PoolSlotTable)]) : unit
  (set! (array-ref table.live 0) true))

(define (main) : i64
  0)