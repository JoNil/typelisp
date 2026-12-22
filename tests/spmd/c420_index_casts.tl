;; #12534: a cast of the foreach index to a narrower type may change it, so the
;; access is not at the index itself. Returns 7 when each loop reads the elements
;; that the cast index names, for the type and the one loop the cfgs select. The
;; loops stop before a signed cast turns negative, except with `negative`, where
;; the arrays are long enough for a zero-extended index to look in bounds.
(defmacro (narrow [index : Expr]) : Expr
  (cfg
    cast-u8
    `(cast ,index : u8)
    (cfg
      cast-i8
      `(cast ,index : i8)
      (cfg
        cast-u16
        `(cast ,index : u16)
        (cfg
          cast-i16
          `(cast ,index : i16)
          (cfg
            cast-u32
            `(cast ,index : u32)
            (cfg
              cast-i32
              `(cast ,index : i32)
              (cfg cast-u64 `(cast ,index : u64) `(cast ,index : i64)))))))))

(cfg
  loop-body
  (define (run
    [a : (&mut a (__tl_dyn-array i64))]
    [b : (& b (__tl_dyn-array i64))]
    [n : i64]) : unit
    (foreach
      ([i : i64 0 n])
      (if (> i 1)
        (set! (array-ref a i) (array-ref b (narrow i)))
        (set! (array-ref a i) (+ 1000 i))))))

;; Widening the cast index again keeps the change.
(cfg
  loop-widened
  (define (run
    [a : (&mut a (__tl_dyn-array i64))]
    [b : (& b (__tl_dyn-array i64))]
    [n : i64]) : unit
    (foreach
      ([i : i64 0 n])
      (if (> i 1)
        (set! (array-ref a i) (array-ref b (cast (narrow i) : i64)))
        (set! (array-ref a i) (+ 1000 i))))))

(cfg
  loop-helper
  (define (pick
    [a : (&mut a (__tl_dyn-array i64))]
    [b : (& b (__tl_dyn-array i64))]
    [i : i64]
    [v : i64]) : unit
    (if (> v 1)
      (set! (array-ref a i) (array-ref b (narrow i)))
      (set! (array-ref a i) (+ 1000 v)))))

(cfg
  loop-helper
  (define (run
    [a : (&mut a (__tl_dyn-array i64))]
    [b : (& b (__tl_dyn-array i64))]
    [n : i64]) : unit
    (foreach ([i : i64 0 n]) (pick a b i i))))

(cfg
  loop-body-store
  (define (run
    [a : (&mut a (__tl_dyn-array i64))]
    [_b : (& _b (__tl_dyn-array i64))]
    [n : i64]) : unit
    (foreach
      ([i : i64 0 n])
      (if (> i 1)
        (set! (array-ref a (narrow i)) (+ 1000 i))
        (set! (array-ref a i) (+ 1000 i))))))

;; A store at the cast index. Every element of `a` ends up holding its index.
(cfg
  loop-store
  (define (put [a : (&mut a (__tl_dyn-array i64))] [i : i64] [v : i64]) : unit
    (if (> v 1)
      (set! (array-ref a (narrow i)) (+ 1000 v))
      (set! (array-ref a i) (+ 1000 v)))))

(cfg
  loop-store
  (define (run
    [a : (&mut a (__tl_dyn-array i64))]
    [_b : (& _b (__tl_dyn-array i64))]
    [n : i64]) : unit
    (foreach ([i : i64 0 n]) (put a i i))))

;; `b` holds 1000 + k at k. It covers the cast indices only with `short`, so an
;; access at the plain index is out of bounds.
(define (main) : i64
  (let
    [n : i64
      (cfg
        cast-u8
        300
        (cfg cast-u16 65600 (cfg negative (cfg cast-i8 400 40000) 100)))]
    [m : i64 (cfg short (cfg cast-u8 256 (cfg cast-u16 65536 n)) n)]
    [a : (__tl_dyn-array i64) (__tl_make-array i64 n)]
    [b : (__tl_dyn-array i64) (__tl_make-array i64 m)]
    [k : i64 0]
    (while (< k m)
      (set! (array-ref b k) (+ 1000 k))
      (set! k (+ k 1)))
    (run (&mut a) (& b) n)
    (set! k 0)
    (while (< k n)
      (when (!= (array-ref a k) (+ 1000 (cast (narrow k) : i64))) (return 1))
      (set! k (+ k 1)))
    7))