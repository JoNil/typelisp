;; A mutable view stays the viewed storage through every form that passes its
;; result on, also when the viewed owner was made in an arena: the view's type
;; then looks like that of an arena value (#12646).
(defstruct M
  (a i64)
  (b i64)
  (c i64)
  (p (Box i64)))

(defenum E
  (A M)
  (B i64 i64 i64 i64))

(defstruct G
  (m M)
  (bx (Box M))
  (e E))

(defmacro (same [x : Expr]) : Expr
  `(begin
    (end 2)
    ,x))

(define (end [_n : i64]) : unit
  unit)

(define (m-new) : M
  (M 1 2 3 (box 10)))

(define (g-new) : G
  (G (m-new) (box (m-new)) (E.A (m-new))))

(define (itself [g : (&mut src G)]) : (&mut src G)
  g)

(define (put [m : (&mut M)]) : unit
  (set! m.a (+ m.a 1)))

;; Every form adds 1 to `g.m.a` (`g.bx`'s for a box), 1 at first.
(define (forms [stop? : bool]) : i64
  (with-arena
    outer
    (let
      [g (g-new)]
      [k : i64 1]
      [count
        (unsafe
          (ptr-addr-of k))]
      (let
        [v (with ([n 1 end]) (&mut g).m)]
        (put (&mut v)))
      (let
        [v (with ([n 1 end]) (end 1) (&mut g).m)]
        (put (&mut v)))
      (let
        [v
          (with
            ([n 1 end])
            (begin
              (end 1)
              (&mut g).m))]
        (put (&mut v)))
      (let
        [v
          (with
            ([n 1 end])
            (when stop? (return 0))
            (unsafe
              (end (ptr-read count))
              (&mut g).m))]
        (put (&mut v)))
      (let
        [v
          (with
            ([n 1 end])
            (let
              [u (&mut g).m]
              u))]
        (put (&mut v)))
      (let
        [v
          (with
            ([n 1 end])
            (let
              [r (&mut g)]
              r.m))]
        (put (&mut v)))
      (let
        [v (with ([n 1 end]) (with ([k 2 end]) (end 1) (&mut g).m))]
        (put (&mut v)))
      (let
        [v (with ([n 1 end]) (with-arena inner (end 1) (&mut g).m))]
        (put (&mut v)))
      (let
        [v (with ([n 1 end]) (same (&mut g).m))]
        (put (&mut v)))
      (let
        [v (with ([n 1 end]) (itself (&mut g)).m)]
        (put (&mut v)))
      (let
        [u (&mut g).m]
        [v (with ([n 1 end]) u)]
        (put (&mut v)))
      (let
        [v (with-arena inner (end 1) (&mut g).m)]
        (put (&mut v)))
      (let
        [v
          (with-arena
            inner
            (with
              ([n 1 end])
              (let
                [u (&mut g).m]
                (begin
                  (end 1)
                  u))))]
        (put (&mut v)))
      (let
        [v
          (begin
            (end 1)
            (&mut g).m)]
        (put (&mut v)))
      (let
        [v
          (let
            [u (&mut g).m]
            u)]
        (put (&mut v)))
      (let
        [v (with ([n 1 end]) (deref (&mut g).bx))]
        (put (&mut v)))
      (+ (* 10 g.m.a) (deref g.bx).a))))

;; The box replaced through the view has one owner.
(define (owner) : i64
  (with-arena
    outer
    (let
      [g (g-new)]
      [old
        (let
          [v
            (with
              ([n 1 end])
              (begin
                (end 1)
                (&mut g).m))]
          (replace! v.p (box 31)))]
      (+ (deref old) (deref g.m.p)))))

(define (matched) : i64
  (with-arena
    outer
    (let
      [g (g-new)]
      (match (with
        ([n 1 end])
        (begin
          (end 1)
          (&mut g).e))
        [(E.A m) (set! m.a 20)]
        [(E.B _ _ _ _) unit])
      (match (begin
        (end 1)
        (&mut g).e)
        [(E.A m) (set! m.b 22)]
        [(E.B _ _ _ _) unit])
      (match (& g.e)
        [(E.A m) (+ m.a m.b)]
        [(E.B _ _ _ _) 1]))))

;; A reference into a shared view refers to the owner, not to a copy that ends
;; with this function.
(define (inside [g : (& src G)]) : (& src i64)
  (let
    [v
      (with
        ([n 1 end])
        (begin
          (end 1)
          g.m))]
    (& v.a)))

(define (overwrite-stack) : i64
  (let
    [g (g-new)]
    (+ g.m.a g.m.b)))

(define (referred) : i64
  (let
    [g (g-new)]
    (set! g.m.a 39)
    (let
      [r (inside (& g))]
      [n (overwrite-stack)]
      (+ (deref r) n))))

(define (main) : i64
  (cond
    [(!= (forms false) 162) 1]
    [(!= (owner) 41) 2]
    [(!= (matched) 42) 3]
    [(!= (referred) 42) 4]
    [else 42]))