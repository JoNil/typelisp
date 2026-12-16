;; A tail call keeps the frame when a local's address was copied into another
;; address-taken local and read back through it (#11978 review): the callee
;; reads the local, so a frame-reusing jump would print a clobbered value.
(import stdlib.io)

(define seed : i64
  3)

(define (clob [k : i64]) : i64
  (let
    [a : (Array i64 32) (make-array i64 32)]
    [i : i64 0]
    [s : i64 0]
    (while (< i 32)
      (set! (array-ref a i) (+ k (* i 977)))
      (set! i (+ i 1)))
    (set! i 0)
    (while (< i 32)
      (set! s (+ s (array-ref a i)))
      (set! i (+ i 1)))
    (bit-and s 1)))

(define (peekp [p : (MutPtr i64)] [x : i64]) : i64
  (let
    [c : i64 (clob x)]
    (+
      c
      (+
        x
        (unsafe
          (ptr-read p))))))

(define (via-copy [x : i64]) : i64
  (let
    [l : i64 (+ x 1400)]
    [q : (MutPtr i64) (ptr-null : (MutPtr i64))]
    (when
      (ptr-null? q)
      (set!
        q
        (unsafe
          (ptr-addr-of l))))
    (let
      [qq : (MutPtr (MutPtr i64))
        (unsafe
          (ptr-addr-of q))]
      (peekp
        (unsafe
          (ptr-read qq))
        x))))

(define (main) : i64
  (let
    [t : i64 (via-copy seed)]
    (io.print "{}\n" t)
    (if (= t 1406)
      0
      1)))