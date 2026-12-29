;; Move-only VerifiedSupportGeneration cannot be used after close-verified-generation! consumes it.
(import build_artifact_transaction as txn)

(define (bad [gen : txn.VerifiedSupportGeneration]) : i64
  (let
    [_closed (txn.close-verified-generation! gen)]
    (txn.generation-component-count (& gen))))

(define (main) : i64
  0)