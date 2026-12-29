;; Invalid phase transition: BegunStage cannot be passed to verify-stage.
(import build_artifact_transaction as txn)
(import stdlib.fs_rooted as rooted)

(define (bad [stage : txn.BegunStage]) : i64
  (with
    ([res
        (txn.verify-stage stage txn.accept-all-verifier rooted.never-cancelled)
        txn.drop-verify-stage-result])
    0))

(define (main) : i64
  0)