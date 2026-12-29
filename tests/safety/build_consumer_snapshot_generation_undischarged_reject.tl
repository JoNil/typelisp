;; VerifiedSupportGeneration carries a mandatory cleanup obligation.
(import build_artifact_transaction as txn)

(define (bad [gen : txn.VerifiedSupportGeneration]) : i64
  (txn.generation-component-count (& gen)))

(define (main) : i64
  0)