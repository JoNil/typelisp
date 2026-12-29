;; PublishedSupport carries a mandatory cleanup obligation.
(import build_artifact_transaction as txn)

(define (bad [pub : txn.PublishedSupport]) : i64
  (txn.published-support-component-count (& pub)))

(define (main) : i64
  0)