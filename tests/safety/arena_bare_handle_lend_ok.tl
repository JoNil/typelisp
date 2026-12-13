;; A lent arena handle may be used, held, forwarded, captured and returned, and a
;; callback may be stored while a handle is lent (#11558).
(import stdlib.arena)
(import stdlib.string)

(defstruct Holder
  (a arena.Arena)
  (n i64))

(define saved : arena.Arena
  (arena.make))

(define (use [a : arena.Arena]) : i64
  (in-arena a (string.string-length (string.append "ab" "cd"))))

(defstruct Hooks
  (f (-> i64))
  (n i64))

(define (seven) : i64
  7)

(define (call [f : (-> i64)]) : i64
  (f))

(define (held [h : Holder]) : i64
  (use h.a))

(define (held-ref [h : (& Holder)]) : i64
  (use h.a))

(define (captured [h : Holder]) : i64
  (call
    (lambda () : i64
      (use h.a))))

(define (bump [h : (&mut Holder)]) : unit
  (set! h.n (+ h.n 1)))

;; A handle moved out of a reference may go back into it.
(define (restore [h : (&mut Holder)]) : unit
  (let
    [old (replace! h.a (arena.current))]
    (set! h.a old)))

;; Storing a callback and reading a lent handle are unrelated.
(define (resume [dst : (&mut Hooks)] [next : Hooks] [a : arena.Arena]) : i64
  (set! (deref dst) next)
  (use a))

(define (id [a : arena.Arena]) : arena.Arena
  a)

(define (hold [a : arena.Arena]) : Holder
  (Holder (id a) 1))

;; An owner passed under a named brand is given, so it may be kept.
(define (keep [a : (arena.Arena r)]) : unit
  (set! saved a))

;; Every exit may return the handle, and so may a lambda.
(define (early [a : arena.Arena] [now? : bool]) : Holder
  (when now? (return (Holder a 1)))
  (Holder a 2))

(define (copied [h : (& Holder)]) : Holder
  (deref h))

(define (count [h : Holder]) : i64
  h.n)

;; A lent and an owned holder may share a lifetime.
(define (larger [x : (& r Holder)] [y : (& r Holder)]) : (& r Holder)
  (if (> x.n y.n)
    x
    y))

(define (returned [a : arena.Arena]) : i64
  (let
    [h (early a true)]
    [owned (Holder (arena.make) 0)]
    [same
      (lambda ([b : arena.Arena]) : arena.Arena
        b)]
    (+
      (count (copied (& h)))
      (larger (& h) (& owned)).n
      (- (use (same a)) 4)
      -2)))

(define (lend [a : arena.Arena]) : i64
  (let
    [h (Holder a 1)]
    [hooks (Hooks seven 0)]
    [n (resume (&mut hooks) (Hooks seven 1) h.a)]
    (bump (&mut h))
    (restore (&mut h))
    (+ n (held h) (held-ref (& h)) (captured h) h.n (call hooks.f))))

(define (main) : i64
  (let
    [o (arena.make)]
    [n (lend o)]
    [r (returned o)]
    [h (hold o)]
    [m (use h.a)]
    (arena.destroy-safe! o)
    (keep (arena.make))
    (+ n r m (use saved) 9)))