;; Consuming BegunStage in begin-populating forbids reusing the moved owner.
(import build_artifact_transaction as txn)
(import stdlib.fs_rooted as rooted)

(define (bad [stage : txn.BegunStage]) : i64
  (with
    ([next
        (txn.begin-populating stage rooted.never-cancelled)
        txn.drop-populating-result])
    (let
      [_again (txn.abort-begun! stage)]
      0)))

(define (main) : i64
  0)