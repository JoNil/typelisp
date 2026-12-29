;; ConsumerSnapshot carries a mandatory cleanup obligation.
(import build_consumer_snapshot as snap)

(define (bad [snapshot : snap.ConsumerSnapshot]) : i64
  (snap.snapshot-entry-count (& snapshot)))

(define (main) : i64
  0)