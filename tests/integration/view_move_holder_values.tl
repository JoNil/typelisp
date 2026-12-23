;; #12716: a pattern's view of a part that holds references can't move out
;; (tests/safety/view_move_*_reject). What stays legal through such a view:
;; reading, writing and replacing its parts, lending it, a second name for it,
;; the references inside it, and moving out of an owned match. `x` is an
;; arena: there a view's type is the type an arena value has.
(import stdlib.arena)
(import stdlib.io)

(defstruct K
  (:lifetimes p)
  (g (& p i64))
  (m (&mut p i64))
  (e (Box i64))
  (n i64))

(defenum E
  (:lifetimes p)
  (Y (K p))
  (N))

(defstruct S
  (:lifetimes p)
  (k (K p))
  (z i64))

(defstruct R
  (:lifetimes p)
  (g (& p i64))
  (n i64)
  (b (Box i64)))

(defenum ER
  (:lifetimes p)
  (A (Array (R p) 2))
  (B (R p)))

(defstruct H
  (:lifetimes p)
  (e (E p)))

(defenum ES
  (:lifetimes p)
  (Q (S p))
  (P))

(defstruct HS
  (:lifetimes p)
  (e (ES p)))

(defstruct HR
  (:lifetimes p)
  (e (ER p)))

(define (cell [a : (& (arena.Arena x))] [n : i64]) : (&mut x i64)
  (let
    [c (in-arena a (box n))]
    (&mut (deref c))))

(define (new-k [a : (& (arena.Arena x))]) : (K x)
  (let
    [g (cell a 5)]
    (K (& (deref g)) (cell a 10) (box 1) 2)))

(define (new-r [a : (& (arena.Arena x))] [n : i64]) : (R x)
  (let
    [g (cell a 5)]
    (R (& (deref g)) n (box n))))

(define (rows [a : (& (arena.Arena x))]) : (Array (R x) 2)
  (array (new-r a 1) (new-r a 8)))

(define (sum [k : (& q (K p))]) : i64
  (+ (deref k.g) (deref k.m) (deref k.e) k.n))

(define (bump [k : (&mut q (K p))]) : unit
  (set! (deref k.e) (+ (deref k.e) 1))
  (set! k.n (+ k.n 1))
  (set! (deref k.m) (+ (deref k.m) 1)))

(define (add-one [r : (&mut q i64)]) : unit
  (set! (deref r) (+ (deref r) 1)))

;; What is written through the view is read from the owner again.
(define (write-parts [_a : (& (arena.Arena x))] [b : (&mut x (H x))]) : i64
  (match b.e
    [(Y p)
      (set! (deref p.e) 20)
      (set! p.n 3)
      (set! (deref p.m) 9)]
    [(N) unit])
  (match b.e
    [(Y p) (sum (& p))]
    [(N) 0]))

(define (lend [_a : (& (arena.Arena x))] [b : (&mut x (H x))]) : i64
  (match b.e
    [(Y p) (bump (&mut p))]
    [(N) unit])
  (match b.e
    [(Y p) (add-one (&mut (deref p.m)))]
    [(N) unit])
  (match b.e
    [(Y p) (sum (& p))]
    [(N) 0]))

(define (replace-part [_a : (& (arena.Arena x))] [b : (&mut x (H x))]) : i64
  (match b.e
    [(Y p)
      (let
        [old (replace! p.e (box 30))]
        (+ (deref old) (deref p.e)))]
    [(N) 0]))

(define (nested [_a : (& (arena.Arena x))] [b : (&mut x (HS x))]) : i64
  (match b.e
    [(Q (S p z))
      (set! (deref p.m) 7)
      (+ z (sum (& p)))]
    [(P) 0]))

(define (rebind [_a : (& (arena.Arena x))] [b : (&mut x (HR x))]) : i64
  (match b.e
    [(A p)
      (let
        [t p]
        (+ (array-ref t 1).n (array-length t)))]
    [(B p)
      (let
        [t p]
        (set! (deref t.b) 40)
        (+ t.n (deref t.b)))]))

;; An owned match moves its payload out.
(define (owned [a : (& (arena.Arena x))]) : i64
  (let
    [e (E.Y (new-k a))]
    (match e
      [(Y p)
        (let
          [t (box p)]
          (sum (& (deref t))))]
      [(N) 0])))

;; Nothing owns a temporary but the match, also in an arena.
(define (owned-temporary [a : (& (arena.Arena x))]) : i64
  (match (in-arena a (E.Y (new-k a)))
    [(Y p)
      (let
        [t (box p)]
        (sum (& (deref t))))]
    [(N) 0]))

;; A call's result tagged with an arena it takes is a value of its own, bound or
;; matched: the function may not return a view as one.
(define (new-e [a : (& (arena.Arena x))]) : (in x (E x))
  (in-arena a (E.Y (new-k a))))

(define (called [a : (& (arena.Arena x))]) : i64
  (let
    [u (new-e a)]
    (set! u (new-e a))
    (+
      (match u
        [(Y p) (deref p.e)]
        [(N) 0])
      (match (new-e a)
        [(Y p)
          (let
            [t (box p)]
            (sum (& (deref t))))]
        [(N) 0]))))

(define (run [a : (& (arena.Arena x))]) : unit
  (let
    [h2 (in-arena a (box (H (E.Y (new-k a)))))]
    [h3 (in-arena a (box (H (E.Y (new-k a)))))]
    [h4 (in-arena a (box (H (E.Y (new-k a)))))]
    [s (in-arena a (box (HS (ES.Q (S (new-k a) 4)))))]
    [r (in-arena a (box (HR (ER.A (rows a)))))]
    [q (in-arena a (box (HR (ER.B (new-r a 1)))))]
    (io.println "{}" (write-parts a (&mut (deref h2))))
    (io.println "{}" (lend a (&mut (deref h3))))
    (io.println "{}" (replace-part a (&mut (deref h4))))
    (io.println "{}" (nested a (&mut (deref s))))
    (io.println "{}" (rebind a (&mut (deref r))))
    (io.println "{}" (rebind a (&mut (deref q))))
    (io.println "{}" (owned a))
    (io.println "{}" (owned-temporary a))
    (io.println "{}" (called a))))

(define (main) : i64
  (let
    [a (arena.make)]
    (run (& a))
    42))