;; ComponentPlan cannot be constructed directly outside build_artifact_transaction.
(import build_artifact_transaction as txn)

(define (main) : i64
  (let
    [_forged : txn.ComponentPlan
      (txn.ComponentPlan (__tl_make-array txn.ComponentSpec 0))]
    0))