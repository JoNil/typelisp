;; VerifiedStage internals are opaque outside build_artifact_transaction.
(import build_artifact_transaction as txn)

(define (bad [verified : (& txn.VerifiedStage)]) : unit
  verified.inner
  unit)

(define (main) : i64
  0)