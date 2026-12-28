(import stdlib.iterator)

;; `%r8` brings the fifth integer parameter on Linux and the third on Windows,
;; and that parameter may stay there. In each function below both of them are
;; read again after code that needs scratch registers or registers of its own.
;; Exits 42, or with the number of the first wrong function.
(defstruct Words
  (a i64)
  (b i64))

(define seen : i64
  0)

(define (opaque [x : i64])
  (:cold) : i64
  (set! seen (+ seen 1))
  (if (= seen -1)
    0
    x))

(defmacro (weigh [a : Expr] [b : Expr] [c : Expr] [d : Expr] [e : Expr]) : Expr
  `(+ ,a (* 10 ,b) (* 100 ,c) (* 1000 ,d) (* 10000 ,e)))

(define (shifts [a : i64] [b : i64] [c : i64] [d : i64] [e : i64])
  (:cold) : i64
  (let
    [x : i64 (shl a (bit-and b 7))]
    [y : i64 (shr d (bit-and a 7))]
    (+ (weigh a b c d e) x y)))

(define (divides [a : i64] [b : i64] [c : i64] [d : i64] [e : i64])
  (:cold) : i64
  (let
    [x : i64 (/ d a)]
    [y : i64 (% d b)]
    (+ (weigh a b c d e) x y)))

;; More values than registers, so a shift and a divide borrow one.
(define (crowded [a : i64] [b : i64] [c : i64] [d : i64] [e : i64])
  (:cold) : i64
  (let
    [t : i64 0]
    [s : i64 1]
    [u : i64 (+ a d)]
    [v : i64 (+ b e)]
    [w : i64 (* c d)]
    [x : i64 (* d e)]
    [y : i64 (* a e)]
    [z : i64 (* b d)]
    [k : i64 0]
    (while (< k 3)
      (+= t (shr w (bit-and s 7)))
      (+= s (/ x (+ y k)))
      (+= t (% (shl z (bit-and t 3)) (+ u s)))
      (+= u (+ v (shr x (bit-and k 1))))
      (+= v (/ (shl u (bit-and e 3)) (+ c k)))
      (+= w (+ z a))
      (+= k 1))
    (+ (weigh a b c d e) t s u v w x y z)))

;; An i8, u8, i16, u16 or u32 is extended in `%r8` when that is free.
(define (narrow [a : i64] [b : i64] [c : i64] [d : i64] [e : i64])
  (:cold) : i64
  (let
    [x : f64 (cast (cast a : i8) : f64)]
    [y : f64 (cast (cast b : u16) : f64)]
    [z : f64 (cast (cast d : u32) : f64)]
    (+ (weigh a b c d e) (cast (+ x y z) : i64))))

;; The prologue probes this frame page by page.
(define (probed [a : i64] [b : i64] [c : i64] [d : i64] [e : i64])
  (:cold) : i64
  (let
    [xs : (Array i64 1100) (make-array i64 1100)]
    (set! (array-ref xs (bit-and a 1023)) c)
    (set! (array-ref xs (bit-and b 1023)) e)
    (+
      (weigh a b c d e)
      (array-ref xs (bit-and a 1023))
      (array-ref xs (bit-and b 1023)))))

;; Every register argument changes its register.
(define (turned [a : i64] [b : i64] [c : i64] [d : i64] [e : i64])
  (:cold) : i64
  (weigh-cold e a b c d))

(define (weigh-cold [a : i64] [b : i64] [c : i64] [d : i64] [e : i64])
  (:cold) : i64
  (weigh a b c d e))

;; Both indirect calls destroy `%r8`.
(define (across
  [a : i64]
  [b : i64]
  [c : i64]
  [d : i64]
  [e : i64]
  [f : (-> i64 i64 i64 i64 i64 i64)]) : i64
  (if (> a 1000)
    (across (- a 1) b c d e f)
    (let
      [x : i64 (f e d c b a)]
      [y : i64 (f x e d c b)]
      (+ (weigh a b c d e) x y (weigh e d c b a)))))

;; The second word of a pair arrives in `%r8`: the first on Windows, the second
;; on Linux.
(define (pairs [a : i64] [p : Words] [b : i64] [q : Words])
  (:cold) : i64
  (let
    [x : i64 (/ b a)]
    [y : i64 (shl a (bit-and x 3))]
    (+ (weigh a p.a p.b b q.a) q.b x y)))

(define (lane [x : i64] [k : i64])
  (:cold) : i64
  (+ (* x k) 1))

;; The helper calls take their vectors from a block of the caller's frame.
(define (lanes
  [a : i64]
  [b : i64]
  [c : i64]
  [d : i64]
  [e : i64]
  [out : (&mut (Slice i64))]) : unit
  (foreach
    ([i : i64 0 9])
    (set! (array-ref out i) (+ (lane i c) (lane i e) (weigh a b c d e)))))

(define (main) : i64
  (let
    [a : i64 (opaque 3)]
    [b : i64 (opaque 5)]
    [c : i64 (opaque 7)]
    [d : i64 (opaque 90)]
    [e : i64 (opaque 11)]
    [xs : (Array i64 9) (make-array i64 9)]
    (when (!= (shifts a b c d e) 200860) (return 1))
    (when (!= (divides a b c d e) 200783) (return 2))
    (when (!= (crowded a b c d e) 225886) (return 9))
    (when (!= (narrow a b c d e) 200851) (return 3))
    (when (!= (probed a b c d e) 200771) (return 4))
    (when (!= (turned a b c d e) 907541) (return 5))
    (when (!= (across a b c d e weigh-cold) 376696) (return 6))
    (when (!= (pairs a (Words b c) d (Words e 2)) 200797) (return 7))
    (lanes a b c d e (&mut xs))
    (for [i (iterator.range 0 9)]
      (when (!= (array-ref xs i) (+ 200755 (* i 18))) (return 8)))
    42))