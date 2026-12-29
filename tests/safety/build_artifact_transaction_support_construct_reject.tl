;; PublishedSupport cannot be constructed directly outside build_artifact_transaction.
(import build_artifact_transaction as txn)

(define (bad [inner : txn.PublishedSupportInner]) : txn.PublishedSupport
  (txn.PublishedSupport inner))

(define (main) : i64
  0)