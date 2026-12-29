;; Peak-read control for scripts/measure-git-checkout.ps1: with an argument,
;; writes one byte in every page of 64 MiB, then exits at once.
(import stdlib.io)

(unsafe
  (extern (alloc-zeroed [n : i64]) : (MutPtr u8) (:symbol "tl_alloc_zeroed")))

(define (main) : i64
  (when
    (> (io.arg-count) 1)
    (let
      [block : (MutPtr u8)
        (unsafe
          (alloc-zeroed 67108864))]
      [offset : i64 0]
      (while (< offset 67108864)
        (unsafe
          (ptr-write! (ptr-offset block offset) (cast 1 : u8)))
        (set! offset (+ offset 4096)))))
  0)