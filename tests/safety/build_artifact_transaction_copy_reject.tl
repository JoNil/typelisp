;; Move-only BegunStage cannot be copied into a second cleanup owner.
(import build_artifact_transaction as txn)

(define (bad [stage : txn.BegunStage]) : i64
  (with ([a stage txn.drop-begun-stage] [_b a txn.drop-begun-stage]) 0))

(define (main) : i64
  0)