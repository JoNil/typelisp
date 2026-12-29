;; The valid neighbours of view_match_reject.tl and view_arena_brand_reject.tl:
;; an enum's view is read by a `match`, any other by its parts, an owned value is
;; taken apart, and a function lends a part with `(&mut ...)`. Each check adds its
;; bit; 127 is right.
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
  (t (Tuple K i64)))

(define (make-k [n : i64]) : K
  (K (box n) n))

(define (make) : I
  (I (make-k 7) (E.Y (make-k 8)) (tuple (make-k 9) 1)))

(define (view-k [i : (& r I)]) : (in r K)
  i.k)

(define (view-t [i : (& r I)]) : (in r (Tuple K i64))
  i.t)

(define (lent [i : (&mut r I)]) : (&mut r K)
  (&mut i.k))

(define (add [k : (&mut K)]) : unit
  (begin
    (set! k.n (+ k.n 1))
    (set! (deref k.b) (+ (deref k.b) 1))))

(define (read-struct [i : (& q I)]) : i64
  (let
    [k (view-k i)]
    (+ (deref k.b) k.n)))

(define (read-tuple [i : (& q I)]) : i64
  (let
    [t (view-t i)]
    (+ (deref (tuple-ref t 0).b) (tuple-ref t 1))))

(define (take-owned) : i64
  (let
    [o (arena.make)]
    (match (in-arena o (make-k 5))
      [(K b _)
        (let
          [kept (box b)]
          (deref (deref kept)))])))

(define (view-e [i : (& r I)]) : (in r E)
  i.e)

(define (read-enum [i : (& q I)]) : i64
  (match (view-e i)
    [(Y k) (+ (deref k.b) k.n)]
    [(N) 0]))

(defenum Res
  (Ok K)
  (Err i64))

(define (try-owned) : Res
  (let
    [o (arena.make)]
    [k (try (in-arena o (Res.Ok (make-k 4))))]
    [kept (box k)]
    (Res.Err (deref (deref kept).b))))

(define (main) : i64
  (let
    [i (make)]
    [bits : i64 0]
    (begin
      (when (= (read-struct (& i)) 14) (set! bits (+ bits 1)))
      (when (= (read-tuple (& i)) 10) (set! bits (+ bits 2)))
      (when (= (take-owned) 5) (set! bits (+ bits 4)))
      (when (= (read-enum (& i)) 16) (set! bits (+ bits 8)))
      (add (lent (&mut i)))
      (when (= (read-struct (& i)) 16) (set! bits (+ bits 16)))
      (add (&mut i.k))
      (when (= (read-struct (& i)) 18) (set! bits (+ bits 32)))
      (match (try-owned)
        [(Err n) (when (= n 4) (set! bits (+ bits 64)))]
        [(Ok _) unit])
      bits)))