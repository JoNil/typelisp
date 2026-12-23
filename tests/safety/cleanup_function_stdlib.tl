;; The generated stdlib cleanup must revoke just the issued share, leaving
;; the original authority live until we detach its registry row.
(import stdlib.concurrency_registry as registry)

(define (main) : i64
  (match (unsafe
    (registry.concurrency-register 3 1 17 0 0 0 0 0 0))
    [(ConcurrencyShareErr) 1]
    [(ConcurrencyShared owner)
      (let
        [share (registry.concurrency-share (& owner) 3)]
        [before (registry.concurrency-stats)]
        [release registry.cleanup-concurrency-share-result]
        (release share)
        (let
          [after (registry.concurrency-stats)]
          [claim
            (unsafe
              (registry.concurrency-close (& owner) 3 1))]
          (registry.cleanup-concurrency-authority owner)
          (if (and
            (= before.live-authorities 2)
            (= after.live-authorities 1)
            claim.ok)
            42
            2)))]))