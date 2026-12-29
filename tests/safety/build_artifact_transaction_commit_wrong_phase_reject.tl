;; Invalid phase transition: SealedStage cannot be passed to commit-single-primary!.
(import build_artifact_transaction as txn)
(import stdlib.fs_rooted as rooted)

(define (bad [stage : txn.SealedStage]) : i64
  (let
    [req (txn.default-commit-request "bin" "app.bin" (txn.FileData))]
    [_res
      (txn.commit-single-primary!
        stage
        (& req)
        txn.accept-all-verifier
        rooted.never-cancelled)]
    0))

(define (main) : i64
  0)