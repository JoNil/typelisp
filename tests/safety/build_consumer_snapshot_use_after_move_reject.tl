;; Move-only ConsumerSnapshot cannot be used after close-snapshot! consumes it.
(import build_consumer_snapshot as snap)

(define (bad [snapshot : snap.ConsumerSnapshot]) : i64
  (let
    [_clean (snap.close-snapshot! snapshot)]
    (snap.snapshot-entry-count (& snapshot))))

(define (main) : i64
  0)