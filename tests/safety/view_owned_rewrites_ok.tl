;; #12723, #12730: the ways out of view_binder_copy_reject.tl,
;; view_join_part_write_reject.tl and the `arena-box` functions of
;; view_opened_shapes_reject.tl. Each check adds its bit; 15 is right.
(import stdlib.arena)

(defstruct K
  (b (Box i64))
  (n i64))

(defenum E
  (Y K)
  (N))

(defstruct H
  (e E)
  (k K)
  (j K))

(define (binder [h : (&mut q H)]) : i64
  (match h.e
    [(Y p)
      (begin
        (set! p.n 5)
        (+ (deref p.b) p.n))]
    [(N) 0]))

(define (part-borrowed [h : (&mut q H)]) : i64
  (match h.e
    [(Y p)
      (let
        [t (& p.b)]
        (begin
          (set! p.n 6)
          (+ (deref (deref t)) p.n)))]
    [(N) 0]))

(define (joined [_a : (& (arena.Arena x))] [h : (&mut x H)] [c : bool]) : i64
  (let
    [p
      (if c
        (&mut h.k)
        (&mut h.j))]
    (begin
      (set! (deref p.b) 9)
      (deref h.k.b))))

;; The box moves out, is written and moves back; `s` is not Copy.
(defstruct R
  (:lifetimes p)
  (r (& p i64))
  (s (Box i64))
  (n i64))

(defenum F
  (:lifetimes p)
  (YF (Box (R p)))
  (NF))

(define (change [f : (F p)]) : (F p)
  (match f
    [(YF k)
      (begin
        (set! (deref k).n 42)
        (F.YF k))]
    [(NF) F.NF]))

(define (changed [a : (& (arena.Arena p))] [f : (in p (F p))]) : i64
  (begin
    (set! f (in-arena a (change f)))
    (match f
      [(YF k) (+ (deref k).n (+ (deref (deref k).s) (deref (deref k).r)))]
      [(NF) 0])))

(define (change-once [a : (& (arena.Arena p))]) : i64
  (let
    [i (in-arena a (box (cast 3 : i64)))]
    (changed a (in-arena a (F.YF (box (R (& (deref i)) (box 7) 1)))))))

(define (main) : i64
  (let
    [a (arena.make)]
    [h
      (in-arena (& a) (box (H (E.Y (K (box 7) 1)) (K (box 7) 1) (K (box 8) 1))))]
    [r (&mut (deref h))]
    (+
      (if (= (binder r) 12)
        1
        0)
      (if (= (part-borrowed r) 13)
        2
        0)
      (if (= (joined (& a) r true) 9)
        4
        0)
      (if (= (change-once (& a)) 52)
        8
        0))))