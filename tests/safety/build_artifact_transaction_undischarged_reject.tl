;; VerifiedStage is cleanup-owning and cannot be dropped undischarged.
(import build_artifact_transaction as txn)

(define (bad [verified : txn.VerifiedStage]) : i64
  0)

(define (main) : i64
  0)