;; #12450: a divisor only the optimizer knows is zero makes the check of a
;; division an unconditional jump. Each mode has two copies of one division, so
;; their abort stubs are shared and the second copy's own stub is empty: the
;; jump has to reach the shared one, not the end of the function.
(import stdlib.io)
(import stdlib.string)

;; The unroller copies the division; a short run enters only the second copy.
;; Not `:cold`: cold loops are not unrolled.
(define (unrolled [n : i64]) : i64
  (let
    [i : i64 (- n 1)]
    [z : i64 6]
    (while (>= i 0)
      (let
        [_d : i64 (% n (% z 2))]
        unit)
      (-= i 1))
    i))

(define (quot [x : i64] [y : i64]) : i64
  (/ x y))

(define (rem32 [x : i32] [y : i32]) : i32
  (% x y))

(define (quot-u64 [x : u64] [y : u64]) : u64
  (/ x y))

;; The inliner copies the division, and the second copy is the one that runs.
(define (inlined [n : i64])
  (:cold) : i64
  (let
    [z : i64 6]
    [t : i64 0]
    (when (> n 50) (+= t (quot n (% z 2))))
    (when (> n 40) (io.println "mid {}" t))
    (when (< n 50) (+= t (quot n (% z 2))))
    t))

(define (inlined-i32 [n : i32])
  (:cold) : i64
  (let
    [z : i32 (cast 6 : i32)]
    [t : i32 (cast 0 : i32)]
    (when (> n (cast 50 : i32)) (+= t (rem32 n (% z (cast 2 : i32)))))
    (when (> n (cast 40 : i32)) (io.println "mid {}" (cast t : i64)))
    (when (< n (cast 50 : i32)) (+= t (rem32 n (% z (cast 2 : i32)))))
    (cast t : i64)))

(define (inlined-u64 [n : u64])
  (:cold) : i64
  (let
    [z : u64 (cast 6 : u64)]
    [t : u64 (cast 0 : u64)]
    (when (> n (cast 50 : u64)) (+= t (quot-u64 n (% z (cast 2 : u64)))))
    (when (> n (cast 40 : u64)) (io.println "mid {}" t))
    (when (< n (cast 50 : u64)) (+= t (quot-u64 n (% z (cast 2 : u64)))))
    (cast t : i64)))

(define (main) : i64
  (let
    [mode : i64 (string.>int (io.arg 1))]
    (cond
      [(= mode 1) (unrolled (+ mode 7))]
      [(= mode 2) (inlined (+ mode 10))]
      [(= mode 3) (inlined-i32 (cast (+ mode 10) : i32))]
      [(= mode 4) (inlined-u64 (cast (+ mode 10) : u64))]
      [else 0])))