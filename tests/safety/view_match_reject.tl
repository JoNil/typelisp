;; #12730: a `match` on an enum's view binds views, whatever form it comes from.
;; One on another view that has no name is not supported, so nothing is taken out
;; of it or written either. Each function but `main` has one error.
(import stdlib.arena)

(defstruct K
  (b (Box i64))
  (n i64))

(defenum E
  (Y K)
  (N))

(defstruct I
  (k K)
  (e E)
  (t (Tuple K i64))
  (a (Array K 2))
  (o (Box K)))

(define (make) : K
  (K (box 1) 1))

(define (view-k [i : (& r I)]) : (in r K)
  i.k)

(define (view-e [i : (& r I)]) : (in r E)
  i.e)

(define (view-t [i : (& r I)]) : (in r (Tuple K i64))
  i.t)

(define (view-a [i : (& r I)]) : (in r (Array K 2))
  i.a)

(define (view-o [i : (& r I)]) : (in r (Box K))
  i.o)

(define (struct-taken [i : (& q I)]) : i64
  (match (view-k i)
    [(K b _)
      (let
        [_t (box b)]
        1)]))

(define (struct-written [i : (& q I)]) : unit
  (match (view-k i)
    [(K b _) (set! (deref b) 9)]))

(define (enum-taken [i : (& q I)]) : i64
  (match (view-e i)
    [(Y k)
      (let
        [_t (box k)]
        1)]
    [(N) 0]))

(define (tuple-taken [i : (& q I)]) : i64
  (match (view-t i)
    [(tuple k _)
      (let
        [_t (box k)]
        1)]))

(define (array-taken [i : (& q I)]) : i64
  (match (view-a i)
    [(array k _)
      (let
        [_t (box k)]
        1)]))

(define (box-taken [i : (& q I)]) : i64
  (match (view-o i)
    [(box k)
      (let
        [_t (box k)]
        1)]))

(define (join-taken [i : (& q I)]) : i64
  (match (if (> i.k.n 0)
    i.k
    (view-k i))
    [(K b _)
      (let
        [_t (box b)]
        1)]))

(define (mixed-arms [_a : (& (arena.Arena x))] [i : (& x I)]) : i64
  (let
    [k
      (match i.e
        [(Y _) i.k]
        [(N) (make)])]
    k.n))

(define (arena-written [_a : (& (arena.Arena x))] [i : (& x I)]) : unit
  (match (view-k i)
    [(K b _) (set! (deref b) 9)]))

(define (main) : i64
  0)