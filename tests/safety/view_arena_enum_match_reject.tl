;; #12863: an enum in an arena matched twice cannot be written or moved through
;; a second match while a borrow from the first match is live. Each function
;; from `arena-enum-double-match` on but `main` has one error.
(import stdlib.arena)

(defstruct S
  (n (Box i64))
  (x i64))

(defenum V
  (A S)
  (B i64 i64))

(defstruct K
  (:lifetimes p)
  (v V))

(defenum EK
  (:lifetimes p)
  (Y (K p))
  (N))

(defenum EBK
  (:lifetimes p)
  (Y (Box (K p)))
  (N))

(defstruct Outer
  (:lifetimes p)
  (inner (K p)))

(defenum EO
  (:lifetimes p)
  (Y (Outer p))
  (N))

(defstruct R
  (:lifetimes p)
  (r (& p i64))
  (v V))

(defenum ER
  (:lifetimes p)
  (Y (Box (R p)))
  (N))

(defstruct G
  (:lifetimes p)
  (e (ER p)))

(define (arena-enum-double-match [_o : (& (arena.Arena p))] [a : (in p (EK p))]) : i64
  (match a
    [(Y k)
      (match (& k.v)
        [(A s)
          (begin
            (match a
              [(Y m) (set! m.v (V.B 1234567 1))]
              [(N) unit])
            (deref s.n))]
        [_ 90])]
    [(N) 0]))

(define (arena-enum-box-double-match
  [_o : (& (arena.Arena p))]
  [a : (in p (EBK p))]) : i64
  (match a
    [(Y k)
      (match (& (deref k).v)
        [(A s)
          (begin
            (match a
              [(Y m) (set! (deref m).v (V.B 1234567 1))]
              [(N) unit])
            (deref s.n))]
        [_ 90])]
    [(N) 0]))

(define (arena-enum-nested-double-match
  [_o : (& (arena.Arena p))]
  [a : (in p (EO p))]) : i64
  (match a
    [(Y k)
      (match (& k.inner.v)
        [(A s)
          (begin
            (match a
              [(Y m) (set! m.inner.v (V.B 1234567 1))]
              [(N) unit])
            (deref s.n))]
        [_ 90])]
    [(N) 0]))

(define (arena-enum-box-ref-double-match
  [_o : (& (arena.Arena p))]
  [a : (in p (ER p))]) : i64
  (match a
    [(Y k0)
      (match (& (deref k0).v)
        [(A s)
          (begin
            (match a
              [(Y k) (set! (deref k).v (V.B 1234567 1))]
              [(N) unit])
            (deref s.n))]
        [_ 90])]
    [(N) 0]))

(define (arena-enum-box-ref-taken-begin
  [_o : (& (arena.Arena p))]
  [a : (in p (ER p))]) : i64
  (match a
    [(Y k)
      (match (& (deref k).v)
        [(A s)
          (begin
            (match (begin
              ;; lint-allow: no-effect -- tests moving `a` through a sequence.
              1
              a)
              [(Y m) (set! (deref m).v (V.B 1234567 1))]
              [(N) unit])
            (deref s.n))]
        [_ 90])]
    [(N) 0]))

(define (mut-arena-box-ref-double-match
  [_o : (& (arena.Arena x))]
  [g : (&mut x (G x))]) : i64
  (match g.e
    [(Y k)
      (match (& (deref k).v)
        [(A s)
          (begin
            (match g.e
              [(Y m) (set! (deref m).v (V.B 1234567 1))]
              [(N) unit])
            (deref s.n))]
        [_ 90])]
    [(N) 0]))

(define (mut-arena-box-ref-overwrite
  [_o : (& (arena.Arena x))]
  [g : (&mut x (G x))]) : i64
  (match g.e
    [(Y k)
      (match (& (deref k).v)
        [(A s)
          (begin
            (set! g.e (ER.N))
            (deref s.n))]
        [_ 90])]
    [(N) 0]))

(define (main) : i64
  0)