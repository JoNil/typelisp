;; Move-only VerifiedStage cannot be copied into a second cleanup owner before commit.
(import build_artifact_transaction as txn)
(import stdlib.fs_rooted as rooted)

(define (bad [verified : txn.VerifiedStage]) : i64
  (with
    ([a verified txn.drop-verified-stage] [b a txn.drop-verified-stage])
    (let
      [req (txn.default-commit-request "bin" "app.bin" (txn.FileData))]
      [_res
        (txn.commit-single-primary!
          b
          (& req)
          txn.accept-all-verifier
          rooted.never-cancelled)]
      0)))

(define (main) : i64
  0)