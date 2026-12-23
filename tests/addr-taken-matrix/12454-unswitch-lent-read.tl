;; #12454 for a value the loop reads while it is lent: a shared borrow of `o` is
;; handed out before the loop and again after it. Nothing can write `o`, so the
;; loop may unswitch, and both copies read the same value. In `total` the loop
;; stores what it reads, in `kept` a local keeps it from the first trip, and in
;; `last` only the way out uses it.
;; Expected exit 42 at --opt-level 0, 1, 2 and s.
(import stdlib.io)

(define (close-code [_code : i64]) : unit
  unit)

(defstruct Owner
  (:cleanup cleanup-owner)
  (code i64 (:cleanup close-code)))

(define (code-of [o : (& o Owner)] [n : i64]) : i64
  (if (> n 1000)
    (code-of o (- n 1))
    o.code))

(define (total
  [xs : (&mut (__tl_dyn-array i64))]
  [n : i64]
  [flag : bool]
  [q : i64]) : i64
  (let
    [o : Owner (Owner (+ q 3))]
    [before : i64 (code-of (& o) n)]
    [i : i64 0]
    [t : i64 0]
    (while (< i n)
      (when flag (set! (array-ref xs (bit-and i 7)) t))
      (set! t (+ t o.code))
      (when flag (set! (array-ref xs (bit-and i 3)) o.code))
      (set! i (+ i 1)))
    (let
      [sum : i64 (+ t (+ before (code-of (& o) n)))]
      (cleanup-owner o)
      sum)))

(define (kept
  [xs : (&mut (__tl_dyn-array i64))]
  [n : i64]
  [flag : bool]
  [q : i64]) : i64
  (let
    [o : Owner (Owner (+ q 3))]
    [before : i64 (code-of (& o) n)]
    [i : i64 0]
    [x : i64 0]
    [later : bool false]
    [seen : i64 0]
    (while (< i n)
      (when flag (set! (array-ref xs (bit-and i 7)) x))
      (set!
        x
        (if later
          x
          o.code))
      (set! later true)
      (set! seen (+ (* seen 10) x))
      (when flag (set! (array-ref xs (bit-and i 3)) x))
      (set! i (+ i 1)))
    (let
      [sum : i64 (+ seen (+ before (code-of (& o) n)))]
      (cleanup-owner o)
      sum)))

(define (last
  [xs : (&mut (__tl_dyn-array i64))]
  [n : i64]
  [flag : bool]
  [q : i64]) : i64
  (let
    [o : Owner (Owner (+ q 3))]
    [before : i64 (code-of (& o) n)]
    [i : i64 0]
    [v : i64 0]
    (while (< i n)
      (when flag (set! (array-ref xs (bit-and i 7)) i))
      (when flag (set! (array-ref xs (bit-and i 3)) n))
      (set! v o.code)
      (set! i (+ i 1)))
    (let
      [sum : i64 (+ (* 100 v) (+ before (code-of (& o) n)))]
      (cleanup-owner o)
      sum)))

(define (main) : i64
  (let
    [a : i64 (io.arg-count)]
    [xs : (__tl_dyn-array i64) (__tl_make-array i64 8)]
    (cond
      [(!= (total (&mut xs) (+ a 5) (> a 1) a) 32) 1]
      [(!= (total (&mut xs) (+ a 5) (> a 0) a) 32) 2]
      [(!= (kept (&mut xs) (+ a 3) (> a 1) a) 4452) 3]
      [(!= (kept (&mut xs) (+ a 3) (> a 0) a) 4452) 4]
      [(!= (last (&mut xs) (+ a 3) (> a 1) a) 408) 5]
      [(!= (last (&mut xs) (+ a 3) (> a 0) a) 408) 6]
      [(!= (last (&mut xs) (- a 1) (> a 0) a) 8) 7]
      [else 42])))