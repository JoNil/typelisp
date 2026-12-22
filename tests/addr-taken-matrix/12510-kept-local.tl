;; x saves the local q on the first trip; the loop then changes q through its address.
;; The phi that keeps x must not become a new read of q on every trip.
;; Expected exit 111 at --opt-level 0, 1 and 2.
(import stdlib.io)

(define trips : i64
  0)
(define seen : i64
  0)

(define (run [n : i64]) : unit
  (let
    [q : i64 1]
    [x : i64 0]
    [later : bool false]
    [p : (MutPtr i64)
      (unsafe
        (ptr-addr-of q))]
    (while (< trips n)
      (set!
        x
        (if later
          x
          q))
      (set! later true)
      (set! seen (+ (* seen 10) x))
      (when (> seen 99999999) (set! seen 0))
      (unsafe
        (ptr-write! p (+ (ptr-read p) 1)))
      (set! trips (+ trips 1)))))

(define (main) : i64
  (run (+ (io.arg-count) 2))
  seen)