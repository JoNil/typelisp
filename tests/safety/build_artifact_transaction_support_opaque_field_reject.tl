;; PublishedSupport internals are opaque outside build_artifact_transaction.
(import build_artifact_transaction as txn)

(define (bad [pub : (& txn.PublishedSupport)]) : i64
  (let
    [_ (& pub.inner)]
    0))

(define (main) : i64
  0)