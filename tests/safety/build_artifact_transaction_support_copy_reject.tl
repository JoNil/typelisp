;; Move-only PublishedSupport cannot be copied into a second cleanup owner.
(import build_artifact_transaction as txn)

(define (bad [pub : txn.PublishedSupport]) : i64
  (with
    ([a pub txn.drop-published-support] [b a txn.drop-published-support])
    (let
      [_ : i64 (txn.published-support-component-count (& b))]
      0)))

(define (main) : i64
  0)