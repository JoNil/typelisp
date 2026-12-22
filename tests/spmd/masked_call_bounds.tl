;; #12496: an array read in a call argument of a masked foreach is checked like
;; any other read. The check picks the path: a gang that reaches past the array
;; runs lane by lane, where only an active lane can trap. `short` is read out of
;; range by masked-off lanes only, and `long` keeps the full gangs.
(import stdlib.math)

;; `x + 1`, too large to inline, so the gang calls it out of line.
(define (next [x : i64]) : i64
  (let
    [a : i64 (+ (* x 3) 1)]
    [b : i64 (- (* x 5) 2)]
    [c : i64 (+ (* a 7) (* b 11))]
    [d : i64 (- (* c 13) (* a 5))]
    [e : i64 (- (+ d (* b 3)) (* c 13))]
    (+ 1 (- (- (+ x e) (* b 3)) (- 0 (* a 5))))))

(define (root
  [out : (&mut (Slice f64))]
  [xs : (& (Slice f64))]
  [limit : i64]
  [n : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (if (< i limit)
      (set! (array-ref out i) (math.f64-sqrt (array-ref xs i)))
      unit)))

(define (argument
  [out : (&mut (Slice i64))]
  [xs : (& (Slice i64))]
  [limit : i64]
  [n : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (if (< i limit)
      (set! (array-ref out i) (next (array-ref xs i)))
      unit)))

(define (offset
  [out : (&mut (Slice i64))]
  [xs : (& (Slice i64))]
  [limit : i64]
  [n : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (if (< i limit)
      (set! (array-ref out i) (next (array-ref xs (+ i 1))))
      unit)))

(define (nested
  [out : (&mut (Slice i64))]
  [xs : (& (Slice i64))]
  [limit : i64]
  [n : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (if (< i limit)
      (set! (array-ref out i) (next (next (array-ref xs i))))
      unit)))

(define (check
  [xs : (& (Slice i64))]
  [fs : (& (Slice f64))]
  [limit : i64]
  [n : i64]) : bool
  (let
    [a (make-array i64 40)]
    [b (make-array i64 40)]
    [c (make-array i64 40)]
    [r (make-array f64 40)]
    [k : i64 0]
    [ok : bool true]
    (argument (&mut a) xs limit n)
    (offset (&mut b) xs (- limit 1) n)
    (nested (&mut c) xs limit n)
    (root (&mut r) fs limit n)
    (while (< k 40)
      (let
        [on : bool (and (< k limit) (< k n))]
        [next-on : bool (and (< k (- limit 1)) (< k n))]
        (set!
          ok
          (and
            ok
            (=
              (array-ref a k)
              (if on
                (+ k 11)
                0))
            (=
              (array-ref b k)
              (if next-on
                (+ k 12)
                0))
            (=
              (array-ref c k)
              (if on
                (+ k 12)
                0))
            (=
              (array-ref r k)
              (if on
                (cast k : f64)
                0.0)))))
      (set! k (+ k 1)))
    ok))

(define (main) : i64
  (let
    [sizes : (Array i64 10) (array 0 1 3 4 7 8 9 16 17 33)]
    [short (make-array i64 9)]
    [short-f (make-array f64 9)]
    [long (make-array i64 48)]
    [long-f (make-array f64 48)]
    [k : i64 0]
    (while (< k 48)
      (set! (array-ref long k) (+ k 10))
      (set! (array-ref long-f k) (cast (* k k) : f64))
      (when
        (< k 9)
        (set! (array-ref short k) (+ k 10))
        (set! (array-ref short-f k) (cast (* k k) : f64)))
      (set! k (+ k 1)))
    (set! k 0)
    (while (< k 10)
      (let
        [n : i64 (array-ref sizes k)]
        (unless (check (& short) (& short-f) 9 n) (return (+ 60 k)))
        (unless (check (& long) (& long-f) 40 n) (return (+ 80 k))))
      (set! k (+ k 1)))
    42))