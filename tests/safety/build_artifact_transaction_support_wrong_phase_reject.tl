;; Invalid phase transition: VerifiedStage cannot be passed to commit-support-record!.
(import build_artifact_transaction as txn)
(import stdlib.byte_buf)
(import stdlib.fs_rooted as rooted)

(define (bad [verified : txn.VerifiedStage]) : i64
  (let
    [refs : (__tl_dyn-array txn.RecordSupportRef)
      (__tl_make-array txn.RecordSupportRef 0)]
    [payload
      (txn.CommitRecordPayload
        "test.schema"
        1
        (txn.RecordUtf8Canonical)
        refs
        (byte_buf.from-string "v=1\n"))]
    [req (txn.default-record-commit-request "record.txt" (txn.FileData))]
    [_res
      (txn.commit-support-record!
        verified
        (& payload)
        (& req)
        txn.accept-all-verifier
        rooted.never-cancelled)]
    0))

(define (main) : i64
  0)