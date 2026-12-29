;; Consuming VerifiedStage in commit-single-primary! forbids reusing the moved owner.
(import build_artifact_transaction as txn)
(import stdlib.fs_rooted as rooted)

(define (bad [verified : txn.VerifiedStage]) : i64
  (let
    [req (txn.default-commit-request "bin" "app.bin" (txn.FileData))]
    [_res
      (txn.commit-single-primary!
        verified
        (& req)
        txn.accept-all-verifier
        rooted.never-cancelled)]
    [_again (txn.abort-verified! verified)]
    0))

(define (main) : i64
  0)