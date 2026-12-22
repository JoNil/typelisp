;; #12480: an SPMD helper that a `foreach` calls out of line checks the bounds of
;; the arrays passed to it. Without a cfg every active lane is in bounds and the
;; program returns 42; each `trap-*` cfg first runs one loop that must trap when
;; the scalar reference does.
(define (put [a : (&mut a (__tl_dyn-array i64))] [i : i64] [v : i64]) : unit
  (if (> v 0)
    (set! (array-ref a i) v)
    (set! (array-ref a i) (- 0 v))))

(define (put-all [a : (&mut a (__tl_dyn-array i64))] [start : i64] [n : i64]) : unit
  (foreach ([i : i64 start n]) (put a i (- i 5))))

(define (putf [a : (&mut a (__tl_dyn-array f64))] [i : i64] [v : f64]) : unit
  (if (> v 0.0)
    (set! (array-ref a i) v)
    (set! (array-ref a i) (- 0.0 v))))

(define (putf-all
  [a : (&mut a (__tl_dyn-array f64))]
  [b : (& b (__tl_dyn-array f64))]
  [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (let
      [v : f64 (array-ref b i)]
      (putf a i v))))

(define (put-ahead [a : (&mut a (__tl_dyn-array i64))] [i : i64] [v : i64]) : unit
  (if (> v 0)
    (set! (array-ref a (+ i 3)) v)
    (set! (array-ref a i) (- 0 v))))

(define (put-ahead-all [a : (&mut a (__tl_dyn-array i64))] [n : i64]) : unit
  (foreach ([i : i64 0 n]) (put-ahead a i (- i 5))))

(define (copy-next
  [a : (&mut a (__tl_dyn-array i64))]
  [b : (& b (__tl_dyn-array i64))]
  [i : i64]
  [v : i64]) : unit
  (if (> v 0)
    (set! (array-ref a i) (array-ref b (+ i 1)))
    (set! (array-ref a i) (+ (array-ref b i) v))))

(define (copy-next-all
  [a : (&mut a (__tl_dyn-array i64))]
  [b : (& b (__tl_dyn-array i64))]
  [n : i64]) : unit
  (foreach ([i : i64 0 n]) (copy-next a b i (- i 5))))

;; No branch, but too long to inline.
(define (blend
  [a : (&mut a (__tl_dyn-array i64))]
  [b : (& b (__tl_dyn-array i64))]
  [i : i64]
  [v : i64]) : unit
  (set!
    (array-ref a i)
    (+ (array-ref b i) (- (+ (- (+ (- (+ v 9) 2) 7) 4) 1) 3))))

(define (blend-all
  [a : (&mut a (__tl_dyn-array i64))]
  [b : (& b (__tl_dyn-array i64))]
  [n : i64]) : unit
  (foreach ([i : i64 0 n]) (blend a b i i)))

(define (put-nested
  [a : (&mut a (__tl_dyn-array i64))]
  [b : (&mut b (__tl_dyn-array i64))]
  [i : i64]
  [v : i64]) : unit
  (if (> v 2)
    (put a i v)
    (set! (array-ref b i) v)))

(define (put-nested-all
  [a : (&mut a (__tl_dyn-array i64))]
  [b : (&mut b (__tl_dyn-array i64))]
  [n : i64]) : unit
  (foreach ([i : i64 0 n]) (put-nested a b i (- i 5))))

(define (put-masked-all
  [a : (&mut a (__tl_dyn-array i64))]
  [b : (&mut b (__tl_dyn-array i64))]
  [n : i64]
  [limit : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (if (< i limit)
      (put a i (- i 5))
      (set! (array-ref b i) i))))

;; Two stores whose arrays end at different lanes of one gang.
(define (put-both
  [a : (&mut a (__tl_dyn-array i64))]
  [b : (&mut b (__tl_dyn-array i64))]
  [i : i64]
  [v : i64]) : unit
  (begin
    (set! (array-ref a i) v)
    (if (> v 0)
      (set! (array-ref b i) v)
      (set! (array-ref b i) (- 0 v)))))

(define (put-both-all
  [a : (&mut a (__tl_dyn-array i64))]
  [b : (&mut b (__tl_dyn-array i64))]
  [n : i64]) : unit
  (foreach ([i : i64 0 n]) (put-both a b i (- i 5))))

;; A store followed by a checked shift.
(define (put-shifted
  [a : (&mut a (__tl_dyn-array i64))]
  [b : (&mut b (__tl_dyn-array i64))]
  [i : i64]
  [v : i64]
  [count : i64]) : unit
  (begin
    (set! (array-ref a i) v)
    (if (> v 0)
      (set! (array-ref b i) (shl v count))
      (set! (array-ref b i) v))))

(define (put-shifted-all
  [a : (&mut a (__tl_dyn-array i64))]
  [b : (&mut b (__tl_dyn-array i64))]
  [counts : (& counts (__tl_dyn-array i64))]
  [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (let
      [count : i64 (array-ref counts i)]
      (put-shifted a b i (- i 5) count))))

;; The caller passes its lane slot, so its tail runs whole gangs too and only
;; the helper's own mask tells which lanes are active.
(define (pick-lane
  [a : (&mut a (__tl_dyn-array i64))]
  [b : (&mut b (__tl_dyn-array i64))]
  [i : i64]
  [v : i64]
  [lane : i64]) : unit
  (if (> v 0)
    (set! (array-ref a i) (+ v (- lane lane)))
    (set! (array-ref b i) (+ 1 (- 0 v)))))

(define (pick-lane-all
  [a : (&mut a (__tl_dyn-array i64))]
  [b : (&mut b (__tl_dyn-array i64))]
  [start : i64]
  [n : i64]
  [limit : i64]) : unit
  (foreach ([i : i64 start n]) (pick-lane a b i (- limit i) (program-index))))

;; The same under a mask that may leave the call no active lane.
(define (pick-lane-masked-all
  [a : (&mut a (__tl_dyn-array i64))]
  [b : (&mut b (__tl_dyn-array i64))]
  [n : i64]
  [limit : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (if (< i limit)
      (pick-lane a b i 1 (program-index))
      (set! (array-ref b i) i))))

;; Borrowed slices, whose length is part of the argument.
(define (copy-slice
  [out : (&mut out (Slice i64))]
  [in : (& in (Slice i64))]
  [i : i64]
  [v : i64]) : unit
  (if (> v 0)
    (set! (array-ref out i) (array-ref in i))
    (set! (array-ref out i) (+ (array-ref in i) (- v v)))))

(define (copy-slice-all
  [out : (&mut out (Slice i64))]
  [in : (& in (Slice i64))]
  [n : i64]) : unit
  (foreach ([i : i64 0 n]) (copy-slice out in i (- i 5))))

(define (ints [n : i64] [value : i64]) : (__tl_dyn-array i64)
  (let
    [out : (__tl_dyn-array i64) (__tl_make-array i64 n)]
    [i : i64 0]
    (while (< i n)
      (set! (array-ref out i) value)
      (set! i (+ i 1)))
    out))

(define (sum [xs : (& xs (__tl_dyn-array i64))]) : i64
  (let
    [total : i64 0]
    [i : i64 0]
    (while (< i (array-length xs))
      (set! total (+ total (* (+ i 1) (array-ref xs i))))
      (set! i (+ i 1)))
    total))

(define (abs-sum [n : i64]) : i64
  (let
    [total : i64 0]
    [i : i64 0]
    (while (< i n)
      (set!
        total
        (+
          total
          (*
            (+ i 1)
            (if (> i 5)
              (- i 5)
              (- 5 i)))))
      (set! i (+ i 1)))
    total))

;; Every loop with the longest array its active lanes need and no more.
(define (in-bounds [n : i64]) : bool
  (let
    [a (ints n 0)]
    [short (ints 9 0)]
    [b (ints n 0)]
    [c (ints (+ n 3) 7)]
    [nf : (__tl_dyn-array f64) (__tl_make-array f64 n)]
    [mf : (__tl_dyn-array f64) (__tl_make-array f64 n)]
    [low : i64
      (if (< n 9)
        n
        9)]
    [ok : bool true]
    (put-all (&mut a) 0 n)
    (set! ok (and ok (= (sum (& a)) (abs-sum n))))
    (putf-all (&mut nf) (& mf) n)
    (put-ahead-all (&mut c) n)
    (copy-next-all (&mut a) (& c) n)
    (blend-all (&mut a) (& b) n)
    (put-both-all (&mut a) (&mut b) n)
    (set! ok (and ok (= (sum (& b)) (abs-sum n))))
    ;; The lanes from 9 on are inactive where `short` is stored.
    (put-masked-all (&mut short) (&mut b) n 9)
    (set!
      ok
      (and
        ok
        (=
          (array-ref short (- low 1))
          (if (> low 6)
            (- low 6)
            (- 6 low)))))
    (pick-lane-all (&mut short) (&mut b) 0 n 9)
    (set! ok (and ok (= (array-ref short 0) 9)))
    (pick-lane-masked-all (&mut short) (&mut b) n 9)
    (set! ok (and ok (= (array-ref short (- low 1)) 1)))
    (let
      [out (slice-mut-view a 0 n)]
      [in (slice-view c 2 n)]
      (copy-slice-all out in n))
    (set! ok (and ok (= (array-ref a (- n 1)) (array-ref c (+ n 1)))))
    ;; No lane is active in these calls.
    (put-masked-all (&mut (ints 0 0)) (&mut b) n 0)
    (pick-lane-masked-all (&mut (ints 0 0)) (&mut b) n 0)
    ok))

(define (main) : i64
  (let
    [a (ints 21 0)]
    [b (ints 64 0)]
    [ok : bool true]
    [n : i64 1]
    (when (= (cfg trap-store-tail 1 0) 1) (put-all (&mut a) 0 23))
    (when (= (cfg trap-store-gang 1 0) 1) (put-all (&mut a) 0 64))
    (when (= (cfg trap-store-negative 1 0) 1) (put-all (&mut a) -3 9))
    (when
      (= (cfg trap-store-max 1 0) 1)
      (put-all (&mut a) 9223372036854775790 9223372036854775807))
    (when
      (= (cfg trap-store-min 1 0) 1)
      (put-all (&mut a) (- 0 9223372036854775807) 9))
    (when (= (cfg trap-ahead 1 0) 1) (put-ahead-all (&mut a) 21))
    (when (= (cfg trap-read 1 0) 1) (copy-next-all (&mut b) (& a) 21))
    (when (= (cfg trap-blend 1 0) 1) (blend-all (&mut b) (& a) 23))
    (when (= (cfg trap-nested 1 0) 1) (put-nested-all (&mut a) (&mut b) 40))
    (when (= (cfg trap-masked 1 0) 1) (put-masked-all (&mut a) (&mut b) 40 30))
    (when
      (= (cfg trap-both 1 0) 1)
      (put-both-all (&mut (ints 14 0)) (&mut (ints 11 0)) 40))
    (when
      (= (cfg trap-shift 1 0) 1)
      (let
        [counts (ints 64 1)]
        (set! (array-ref counts 10) 99)
        (put-shifted-all (&mut (ints 13 0)) (&mut b) (& counts) 40)))
    (when
      (= (cfg trap-store-before-shift 1 0) 1)
      (let
        [counts (ints 64 1)]
        (set! (array-ref counts 13) 99)
        (put-shifted-all (&mut (ints 10 0)) (&mut b) (& counts) 40)))
    (when (= (cfg trap-lane 1 0) 1) (pick-lane-all (&mut a) (&mut b) 0 40 30))
    (when
      (= (cfg trap-lane-negative 1 0) 1)
      (pick-lane-all (&mut a) (&mut b) -2 9 30))
    (when
      (= (cfg trap-lane-max 1 0) 1)
      (pick-lane-all
        (&mut a)
        (&mut b)
        9223372036854775790
        9223372036854775807
        9223372036854775807))
    (when
      (= (cfg trap-lane-masked 1 0) 1)
      (pick-lane-masked-all (&mut a) (&mut b) 40 30))
    (when
      (= (cfg trap-f64 1 0) 1)
      (putf-all (&mut (__tl_make-array f64 21)) (& (__tl_make-array f64 64)) 40))
    (when
      (= (cfg trap-slice-load 1 0) 1)
      (let
        [out (slice-mut-view b 0 64)]
        [in (slice-view a 0 21)]
        (copy-slice-all out in 40)))
    (when
      (= (cfg trap-slice-store 1 0) 1)
      (let
        [out (slice-mut-view a 0 21)]
        [in (slice-view b 0 64)]
        (copy-slice-all out in 40)))
    (while (<= n 40)
      (set! ok (and ok (in-bounds n)))
      (set! n (+ n 1)))
    (if ok
      42
      1)))