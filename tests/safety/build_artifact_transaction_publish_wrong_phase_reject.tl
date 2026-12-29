;; Invalid phase transition: SealedStage cannot be passed to publish-support!.
(import build_artifact_transaction as txn)
(import stdlib.fs_rooted as rooted)

(define (bad [stage : txn.SealedStage]) : i64
  (let
    [req (txn.default-support-dir-request "gen-1" (txn.FileData))]
    (with
      ([_res
          (txn.publish-support!
            stage
            (& req)
            txn.accept-all-verifier
            txn.accept-all-cross-verifier
            rooted.never-cancelled)
          txn.drop-publish-support-result])
      0)))

(define (main) : i64
  0)