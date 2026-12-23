;; A home's address is taken in the entry block. A tail call on a path that
;; never hands that address out still reuses the frame: ten million calls would
;; otherwise overflow the stack. The path that does hand it out returns the
;; value written through it.
;; Expected exit 42 at --opt-level 0, 1, 2 and s.
(import stdlib.io)
(import stdlib.string)

(define (store! [p : (MutPtr i64)] [value : i64] [n : i64]) : unit
  (if (> n 1000)
    (store! p value (- n 1))
    (unsafe
      (ptr-write! p value))))

(define (size [s : (& s str)] [n : i64]) : i64
  (if (> n 1000)
    (size s (- n 1))
    (string.string-length s)))

(define (local [n : i64] [k : i64]) : i64
  (if (> n 0)
    (local (- n 1) (+ k 1))
    (let
      [x : i64 k]
      (store!
        (unsafe
          (ptr-addr-of x))
        (+ x 2)
        n)
      x)))

(define (parameter [n : i64] [k : i64]) : i64
  (if (> n 0)
    (parameter (- n 1) (+ k 1))
    (begin
      (store!
        (unsafe
          (ptr-addr-of k))
        (+ k 3)
        n)
      k)))

(define (borrowed [s : String] [n : i64]) : i64
  (if (> n 0)
    (borrowed s (- n 1))
    (+ (size (& s) n) (string.string-length s))))

(define (main) : i64
  (let
    [a : i64 (io.arg-count)]
    [n : i64 (* a 10000000)]
    (cond
      [(!= (local n a) (+ n 3)) 1]
      [(!= (parameter n a) (+ n 4)) 2]
      [(!= (borrowed "three" n) 10) 3]
      [else 42])))