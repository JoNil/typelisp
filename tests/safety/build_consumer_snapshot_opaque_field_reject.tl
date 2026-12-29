;; ConsumerSnapshot internals are opaque outside build_consumer_snapshot.
(import build_consumer_snapshot as snap)

(define (bad [s : (& snap.ConsumerSnapshot)]) : i64
  (let
    [_ (& s.inner)]
    0))

(define (main) : i64
  0)