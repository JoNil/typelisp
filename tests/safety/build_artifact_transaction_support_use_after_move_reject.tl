;; Move-only PublishedSupport cannot be used after commit-support-record! consumes it.
(import build_artifact_transaction as txn)
(import stdlib.byte_buf)
(import stdlib.fs_rooted as rooted)

(define (bad [pub : txn.PublishedSupport]) : i64
  (let
    [refs (txn.build-record-support-refs (& pub))]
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
        pub
        (& payload)
        (& req)
        txn.accept-all-verifier
        rooted.never-cancelled)]
    (txn.published-support-component-count (& pub))))

(define (main) : i64
  0)