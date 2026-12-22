;; #12628: a `set!` of a view must not replace an enum whose payload a match
;; still reads. These crashed: the payload's box became an integer, and a
;; one-word view held the new value where its address belongs.
(defstruct T
  (b (Box i64))
  (x i64)
  (y i64))

(defenum E
  (A T)
  (B i64 i64 i64))

(defstruct N
  (e E)
  (z i64))

(defstruct H
  (n N)
  (z i64))

(defstruct Token
  (:cleanup cleanup-token)
  (id i64))

(defstruct Pair
  (:cleanup cleanup-pair)
  (a i64)
  (b i64))

(defstruct Holder
  (:cleanup cleanup-holder)
  (token Token (:owned))
  (pair Pair (:owned)))

(defstruct Outer
  (:cleanup cleanup-outer)
  (holder Holder (:owned))
  (extra i64))

(defenum Choice
  (:cleanup cleanup-choice)
  (Left Token (:owned) i64)
  (Right i64 Token (:owned)))

(defstruct Chooser
  (:cleanup cleanup-chooser)
  (choice Choice (:owned))
  (extra i64))

(define (make-h) : H
  (H (N (A (T (box 7) 1 2)) 0) 0))

(define (boxed [t : (& T)]) : i64
  (deref t.b))

(define (token-id [t : (& Token)]) : i64
  t.id)

(define (pair-sum [p : (& Pair)]) : i64
  (+ p.a p.b))

(define (local-loop) : i64
  (let
    [g (make-h)]
    [k : i64 0]
    [u (& g).n]
    (match (& g.n.e)
      [(A q)
        (while (< k 1)
          (set! u (N (B 4096 4096 4096) 3))
          (set! k (+ k 1)))
        (+ (boxed q) (- u.z 3))]
      [(B _ _ _) 97])))

(define (param-loop [r : (& a H)]) : i64
  (let
    [k : i64 0]
    [u : (in a N) r.n]
    (match (& r.n.e)
      [(A q)
        (while (< k 1)
          (set! u (N (B 4096 4096 4096) 3))
          (set! k (+ k 1)))
        (+ (boxed q) (- u.z 3))]
      [(B _ _ _) 97])))

(define (local-line) : i64
  (let
    [g (make-h)]
    [u (& g).n]
    (match (& g.n.e)
      [(A q)
        (set! u (N (B 4096 4096 4096) 3))
        (+ (boxed q) (- u.z 3))]
      [(B _ _ _) 97])))

;; One and two word views.
(define (word-line [g : (&mut Outer)]) : i64
  (match g.holder
    [(Holder t p)
      (set! t (Token 3))
      (set! p (Pair 1 1))
      (+ (* 10 (token-id (& t))) (pair-sum (& p)))]))

(define (word-loop [g : (&mut Outer)]) : i64
  (let
    [k : i64 0]
    (match g.holder
      [(Holder t p)
        (while (< k 2)
          (set! t.id (+ t.id 1))
          (set! t (Token 3))
          (set! p (Pair k 1))
          (set! k (+ k 1)))
        (+ (* 10 (token-id (& t))) (pair-sum (& p)))])))

(define (word-one-arm [g : (&mut Outer)] [c : bool]) : i64
  (match g.holder
    [(Holder t _)
      (when c (set! t (Token 3)))
      (token-id (& t))]))

(define (word-whole [g : (&mut Holder)]) : i64
  (match g.token
    [t
      (set! t (Token 3))
      (token-id (& t))]))

(define (word-either [g : (&mut Chooser)]) : i64
  (match g.choice
    [(or (Left t 1) (Right 1 t))
      (set! t.id 8)
      (set! t (Token 3))
      (token-id (& t))]
    [_ 0]))

(define (choice-id [c : (& Choice)]) : i64
  (match c
    [(Left t _) t.id]
    [(Right _ t) t.id]))

(define (words) : bool
  (let
    [g (Outer (Holder (Token 5) (Pair 4 5)) 0)]
    [c (Chooser (Choice.Right 1 (Token 5)) 0)]
    [ok
      (and
        (= (word-line (&mut g)) 32)
        (= g.holder.token.id 5)
        (= (word-one-arm (&mut g) false) 5)
        (= (word-one-arm (&mut g) true) 3)
        (= (word-whole (&mut g.holder)) 3)
        (= g.holder.token.id 5)
        (= (word-loop (&mut g)) 32)
        (= g.holder.token.id 6)
        (= g.holder.pair.a 4)
        (= g.holder.pair.b 5)
        (= (word-either (&mut c)) 3)
        (= (choice-id (& c.choice)) 8))]
    (cleanup-outer g)
    (cleanup-chooser c)
    ok))

(define (main) : i64
  (let
    [g (make-h)]
    (if (and
      (= (local-loop) 7)
      (= (param-loop (& g)) 7)
      (= (local-line) 7)
      (words))
      42
      1)))