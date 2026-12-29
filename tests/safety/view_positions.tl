;; The valid neighbours of view_positions_reject.tl: owned values in the same
;; positions, and mutable views in the positions that write. A rule for views
;; that is too strict rejects one of them. Each check adds its bit; 15 is right.
(import stdlib.arena)

(defstruct K
  (b (Box i64))
  (v i64))

(defstruct I
  (k K)
  (n i64))

(defenum E
  (Y K)
  (N))

(defstruct G
  (i I)
  (k K)
  (e E)
  (t (Tuple K i64))
  (p (Box K)))

(defenum Got
  (Ok K)
  (Err i64))

(defenum Out
  (Ok i64)
  (Err i64))

(define (mk [n : i64]) : K
  (K (box n) n))

(define (mi [n : i64]) : I
  (I (mk n) n))

(define (mg [n : i64]) : G
  (G (mi n) (mk n) (E.Y (mk n)) (tuple (mk n) n) (box (mk n))))

(define (take [b : (Box i64)]) : i64
  (deref b))

(define (eat [k : K]) : i64
  (+ k.v (take k.b)))

(define (sum [k : (& K)]) : i64
  (+ k.v (deref k.b)))

(define (close [_k : K]) : unit
  unit)

(define (put [k : (&mut K)] [n : i64]) : unit
  (begin
    (set! k.v n)
    (set! (deref k.b) n)))

(define (view [i : (& r I)]) : (in r K)
  i.k)

(define (got [n : i64]) : Got
  (Got.Ok (mk n)))

;; Owned temporaries and names, whole and in parts.
(define (owned [c : bool]) : Out
  (let
    [w (mi 1)]
    [y
      (if c
        (mk 2)
        (mk 3))]
    [t (tuple (mk 4) 1)]
    [g (mg 5)]
    [o (replace! g.i.k (mk 6))]
    [f
      (lambda ([n : i64]) : K
        (mk n))]
    [r (+ (eat w.k) (take y.b))]
    [s (+ r (+ (eat (tuple-ref t 0)) (take o.b)))]
    [u
      (+
        s
        (+
          (eat
            (deref
              (box
                (if c
                  (mk 7)
                  (mk 8)))))
          (eat
            (begin
              (close (mk 1))
              (mk 9)))))]
    [v
      (+
        u
        (+ (take (mi 10).k.b) (+ (eat (f 11)) (with ([k (mk 12) close]) k.v))))]
    [m
      (match (E.Y (mk 13))
        [(Y p)
          (let
            [q p]
            (take q.b))]
        [(N) 0])]
    (Out.Ok (+ v (+ m (eat (try (got 14))))))))

;; Mutable views are written through and lent, and the owner changes.
(define (written [g : (&mut q G)]) : i64
  (begin
    (let
      [p g.i.k]
      (set! p.v 20))
    (match g.e
      [(Y p) (put (&mut p) 21)]
      [(N) unit])
    (let
      [t g.t]
      (put (&mut (tuple-ref t 0)) 22))
    (put (&mut (deref g.p)) 23)
    (+
      g.i.k.v
      (+
        (match (& g.e)
          [(Y k) (sum k)]
          [(N) 0])
        (+ (sum (& (tuple-ref g.t 0))) (sum (& (deref g.p))))))))

;; Shared views are read and lent, also from a call, a join and a copy.
(define (read [_a : (& (arena.Arena x))] [g : (& x G)]) : i64
  (let
    [y (view (& g.i))]
    [z
      (if (> g.i.n 0)
        g.i.k
        g.k)]
    (match g.i
      [(I p _)
        (let
          [q p]
          (+ (sum (& y)) (+ (deref z.b) (sum (& q)))))])))

(define (in-place [a : (& (arena.Arena x))]) : (in x K)
  (in-arena a (mk 5)))

(define (bit [ok : bool] [n : i64]) : i64
  (if ok
    n
    0))

(define (main) : i64
  (let
    [a (arena.make)]
    [h (mg 1)]
    [s (in-arena (& a) (box (mg 3)))]
    [k (in-place (& a))]
    (+
      (bit
        (=
          (match (owned true)
            [(Ok n) n]
            [(Err _) 0])
          134)
        1)
      (+
        (bit (= (written (&mut h)) 152) 2)
        (+ (bit (= (read (& a) (& (deref s))) 15) 4) (bit (= (sum (& k)) 10) 8))))))