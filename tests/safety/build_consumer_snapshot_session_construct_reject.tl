;; SnapshotSession cannot be constructed directly outside build_consumer_snapshot.
(import build_consumer_snapshot as snap)

(define (bad [inner : snap.SnapshotSessionInner]) : snap.SnapshotSession
  (snap.SnapshotSession inner))

(define (main) : i64
  0)