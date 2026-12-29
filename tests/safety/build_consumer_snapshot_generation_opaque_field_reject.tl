;; VerifiedSupportGeneration internals are opaque outside build_artifact_transaction.
(import build_artifact_transaction as txn)

(define (bad [gen : (& txn.VerifiedSupportGeneration)]) : i64
  (let
    [_ (& gen.inner)]
    0))

(define (main) : i64
  0)