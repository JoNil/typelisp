;; #13323: a borrow of a named element (or of a part of it that holds the
;; reference) also covers what an unnamed element's `&mut` refers to.
(defstruct S
  (p (Box i64)))

(defenum V
  (Small i64)
  (Big S))

(defstruct Q
  (:lifetimes p)
  (b (&mut p V))
  (n i64))

(defstruct QQ
  (:lifetimes p)
  (q (Q p))
  (n i64))

(defstruct QA
  (:lifetimes p)
  (a (Array (Q p) 1))
  (n i64))

(defstruct I
  (:lifetimes p)
  (c (&mut p V)))

(defstruct J
  (:lifetimes p q)
  (b (&mut q (I p))))

(define (read [r : (& V)]) : i64
  (match r
    [(V.Big s) (deref s.p)]
    [(V.Small n) n]))

(define (spoil [w : (&mut V)]) : i64
  (set! (deref w) (V.Small 1))
  0)

(defstruct Held
  (:lifetimes t p)
  (e (& t (Q p))))

(define (referent [q : (& t (Q r))]) : (& t V)
  (& (deref (deref q).b)))

(define (read-element [q : (& (Q r))] [_n : i64]) : i64
  (read (referent q)))

(define (element-pattern [x : (&mut r V)] [y : (&mut r V)] [i : i64]) : i64
  (let
    [v : (Array (Q r) 2) (array (Q x 1) (Q y 2))]
    [z
      (match (& (array-ref v 0))
        [(Q b _) (& (deref (deref b)))])]
    (set! (deref (array-ref v i).b) (V.Small 1))
    (read z)))

(define (element-pattern-contents [x : (&mut r V)] [y : (&mut r V)] [i : i64]) : i64
  (let
    [v : (Array (Q r) 2) (array (Q x 1) (Q y 2))]
    (match (& (array-ref v 0))
      [(Q b _)
        (match (& (deref (deref b)))
          [(V.Big s)
            (begin
              (set! (deref (array-ref v i).b) (V.Small 1))
              (deref s.p))]
          [(V.Small n) n])])))

(define (element-nested-pattern [x : (&mut r V)] [y : (&mut r V)] [i : i64]) : i64
  (let
    [v : (Array (QQ r) 2) (array (QQ (Q x 1) 1) (QQ (Q y 2) 2))]
    [z
      (match (& (array-ref v 0))
        [(QQ (Q b _) _) (& (deref (deref b)))])]
    (set! (deref (array-ref v i).q.b) (V.Small 1))
    (read z)))

(define (element-held [x : (&mut r V)] [y : (&mut r V)] [i : i64]) : i64
  (let
    [v : (Array (Q r) 2) (array (Q x 1) (Q y 2))]
    [q (& (array-ref v 0))]
    (set! (deref (array-ref v i).b) (V.Small 1))
    (read (referent q))))

(define (element-held-mutably [x : (&mut r V)] [y : (&mut r V)] [i : i64]) : i64
  (let
    [v : (Array (Q r) 2) (array (Q x 1) (Q y 2))]
    [q (&mut (array-ref v 0))]
    [k (read (& (deref (array-ref v i).b)))]
    (set! (deref (deref q).b) (V.Small 1))
    k))

(define (element-held-mutably-written
  [x : (&mut r V)]
  [y : (&mut r V)]
  [i : i64]) : i64
  (let
    [v : (Array (Q r) 2) (array (Q x 1) (Q y 2))]
    [q (&mut (array-ref v 0))]
    (set! (deref (array-ref v i).b) (V.Small 1))
    (read (& (deref (deref q).b)))))

(define (element-held-then-literal [x : (&mut r V)] [y : (&mut r V)] [i : i64]) : i64
  (let
    [v : (Array (Q r) 2) (array (Q x 1) (Q y 2))]
    [q (& (array-ref v i))]
    (set! (deref (array-ref v 0).b) (V.Small 1))
    (read (referent q))))

(define (element-call [x : (&mut r V)] [y : (&mut r V)] [i : i64]) : i64
  (let
    [v : (Array (Q r) 2) (array (Q x 1) (Q y 2))]
    [z (referent (& (array-ref v 0)))]
    [_k (spoil (&mut (deref (array-ref v i).b)))]
    (read z)))

(define (element-call-replaced [x : (&mut r V)] [y : (&mut r V)] [i : i64]) : i64
  (let
    [v : (Array (Q r) 2) (array (Q x 1) (Q y 2))]
    [z (referent (& (array-ref v 0)))]
    [_k (replace! (deref (array-ref v i).b) (V.Small 1))]
    (read z)))

(define (element-argument [x : (&mut r V)] [y : (&mut r V)] [i : i64]) : i64
  (let
    [v : (Array (Q r) 2) (array (Q x 1) (Q y 2))]
    (read-element
      (& (array-ref v 0))
      (begin
        (set! (deref (array-ref v i).b) (V.Small 1))
        5))))

(define (element-boxed-array [x : (&mut r V)] [y : (&mut r V)] [i : i64]) : i64
  (let
    [v : (Box (Array (Q r) 2)) (box (array (Q x 1) (Q y 2)))]
    [z (referent (& (array-ref (deref v) 0)))]
    (set! (deref (array-ref (deref v) i).b) (V.Small 1))
    (read z)))

(define (element-nested-array [x : (&mut r V)] [y : (&mut r V)] [i : i64]) : i64
  (let
    [v : (Array (Array (Q r) 1) 2) (array (array (Q x 1)) (array (Q y 2)))]
    [q (& (array-ref v 0))]
    (set! (deref (array-ref (array-ref v i) 0).b) (V.Small 1))
    (read (& (deref (array-ref (deref q) 0).b)))))

(define (element-array-field [s : (&mut (QA r))] [i : i64]) : i64
  (let
    [q (& (array-ref (deref s).a 0))]
    (set! (deref (array-ref (deref s).a i).b) (V.Small 1))
    (read (referent q))))

(define (element-behind-two-references
  [x : (&mut q (I r))]
  [y : (&mut q (I r))]
  [i : i64]) : i64
  (let
    [v : (Array (J r q) 2) (array (J x) (J y))]
    [z (& (array-ref v 0))]
    (set! (deref (deref (array-ref v i).b).c) (V.Small 1))
    (read (& (deref (deref (deref z).b).c)))))

(define (element-captured [x : (&mut r V)] [y : (&mut r V)] [i : i64]) : i64
  (let
    [v : (Array (Q r) 2) (array (Q x 1) (Q y 2))]
    [q (& (array-ref v 0))]
    [g
      (lambda () : i64
        (read (referent q)))]
    (set! (deref (array-ref v i).b) (V.Small 1))
    (g)))

(define (element-stored [x : (&mut r V)] [y : (&mut r V)] [i : i64]) : i64
  (let
    [v : (Array (Q r) 2) (array (Q x 1) (Q y 2))]
    [h (Held (& (array-ref v 0)))]
    (set! (deref (array-ref v i).b) (V.Small 1))
    (read (referent h.e))))

(define (element-part [x : (&mut r V)] [y : (&mut r V)] [i : i64]) : i64
  (let
    [v : (Array (QQ r) 2) (array (QQ (Q x 1) 1) (QQ (Q y 2) 2))]
    [q (& (array-ref v 0).q)]
    (set! (deref (array-ref v i).q.b) (V.Small 1))
    (read (referent q))))

;; The first borrow of `v` comes after the write and reaches it round the loop.
(define (element-borrowed-by-a-loop [x : (&mut r V)] [y : (&mut r V)] [i : i64]) : i64
  (let
    [v : (Array (Q r) 1) (array (Q x 1))]
    [w : (Q r) (Q y 2)]
    [z (referent (& w))]
    [t : i64 0]
    [k : i64 0]
    (while (< k 2)
      (set! (deref (array-ref v i).b) (V.Small 1))
      (+= t (read z))
      (set! z (referent (& (array-ref v 0))))
      (+= k 1))
    t))

(define (main) : i64
  0)