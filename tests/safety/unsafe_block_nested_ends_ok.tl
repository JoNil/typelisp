;; Leaving an inner `unsafe` leaves the outer one open.
(define (read-both [p : (MutPtr i64)]) : i64
  (unsafe
    (begin
      (unsafe
        (ptr-read p))
      (ptr-read p))))

(define (main) : i64
  (let
    [x : i64 42]
    (read-both
      (unsafe
        (ptr-addr-of x)))))