;; #12864: safe non-conflicting uses of nested-tagged arena handles (2-layer,
;; 3-layer, local `in-arena`, post-borrow mutation and calls) compile and run.
(import stdlib.arena)

(defstruct S
  (n (Box i64))
  (x i64))

(defenum V
  (A S)
  (B i64 i64))

(define (wrap [o : (& (arena.Arena p))] [h : (in p (&mut p V))]) : (in
    p
    (in p (&mut p V)))
  (in-arena o h))

(define (wrap3 [o : (& (arena.Arena p))] [h : (in p (in p (&mut p V)))]) : (in
    p
    (in p (in p (&mut p V))))
  (in-arena o h))

(define (eat-ref [v : (&mut p V)]) : unit
  (set! (deref v) (V.B 35 1)))

(define (eat-branded [_o : (& (arena.Arena p))] [v : (in p (&mut p V))]) : unit
  (set! (deref v) (V.B 100 1)))

(define (go2 [o : (& (arena.Arena p))] [a : (in p (in p (&mut p V)))]) : i64
  (let
    [first : i64
      (match (& (deref a))
        [(A s) (deref s.n)]
        [_ 90])]
    (eat-ref a)
    (let
      [second : i64
        (match (& (deref a))
          [(B x _) x]
          [_ 0])]
      (set! (deref a) (V.B (+ first second) 1))
      (let
        [third : i64
          (match (& (deref a))
            [(B x _) x]
            [_ 0])]
        (eat-branded o a)
        third))))

(define (go3 [_o : (& (arena.Arena p))] [a : (in p (in p (in p (&mut p V))))]) : i64
  (let
    [first : i64
      (match (& (deref a))
        [(A s) (deref s.n)]
        [_ 90])]
    (set! (deref a) (V.B (+ first 10) 1))
    (match (& (deref a))
      [(B x _) x]
      [_ 0])))

(define (go-local [o : (& (arena.Arena p))] [h : (in p (&mut p V))]) : i64
  (let
    [a : (in p (in p (&mut p V))) (in-arena o h)]
    [first : i64
      (match (& (deref a))
        [(A s) (deref s.n)]
        [_ 90])]
    (eat-ref a)
    (match (& (deref a))
      [(B x _) (+ first x)]
      [_ 0])))

(define (mk [o : (& (arena.Arena p))]) : (in p (&mut p V))
  (let
    [b (in-arena o (box (V.A (S (box 7) 1))))]
    (&mut (deref b))))

(define (main) : i64
  (let
    [o (arena.make)]
    [r2 : i64 (go2 (& o) (wrap (& o) (mk (& o))))]
    [r3 : i64 (go3 (& o) (wrap3 (& o) (wrap (& o) (mk (& o)))))]
    [rl : i64 (go-local (& o) (mk (& o)))]
    (if (and (= r2 42) (= r3 17) (= rl 42))
      42
      1)))