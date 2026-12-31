;; The operation after the block is outside it, also in a function without
;; parameters or locals between the two.
(define cell : i64
  42)

(define (read-both) : i64
  (begin
    (unsafe
      (ptr-read (ptr-addr-of cell)))
    (ptr-read (ptr-addr-of cell))))

(define (main) : i64
  (read-both))