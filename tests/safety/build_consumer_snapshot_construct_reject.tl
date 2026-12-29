;; ConsumerSnapshot cannot be constructed directly outside build_consumer_snapshot.
(import build_consumer_snapshot as snap)

(define (bad [inner : snap.ConsumerSnapshotInner]) : snap.ConsumerSnapshot
  (snap.ConsumerSnapshot inner))

(define (main) : i64
  0)