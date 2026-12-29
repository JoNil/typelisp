;; VerifiedSupportGeneration cannot be constructed outside build_artifact_transaction.
(import build_artifact_transaction as txn)

(define (bad [inner : txn.VerifiedSupportGenerationInner]) : txn.VerifiedSupportGeneration
  (txn.VerifiedSupportGeneration inner))

(define (main) : i64
  0)