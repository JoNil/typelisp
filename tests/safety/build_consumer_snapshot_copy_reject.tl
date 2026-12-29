;; Move-only ConsumerSnapshot cannot be copied into a second cleanup owner.
(import build_consumer_snapshot as snap)

(define (bad [s : snap.ConsumerSnapshot]) : i64
  (with
    ([a s snap.drop-consumer-snapshot] [b a snap.drop-consumer-snapshot])
    (let
      [_ : i64 (snap.snapshot-entry-count (& b))]
      0)))

(define (main) : i64
  0)