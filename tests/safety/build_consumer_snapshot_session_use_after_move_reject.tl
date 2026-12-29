;; Move-only SnapshotSession cannot be used after abort-snapshot-session! consumes it.
(import build_consumer_snapshot as snap)
(import stdlib.fs_rooted as rooted)

(define (bad [session : snap.SnapshotSession]) : i64
  (let
    [_clean (snap.abort-snapshot-session! session)]
    (match (snap.finalize-snapshot! session rooted.never-cancelled)
      [(SnapshotErr _) 0]
      [(SnapshotOkResult s)
        (let
          [_c (snap.close-snapshot! s)]
          1)])))

(define (main) : i64
  0)