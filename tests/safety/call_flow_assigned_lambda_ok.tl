;; #11653: a local that named a lambda and is assigned, or whose address is
;; taken, keeps no more than it is handed or holds.
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (twice [x : i64]) : i64
  (* x 2))

(define (assigned [m : (&mut HS)]) : i64
  (let
    [f : (-> i64 i64)
      (lambda ([x : i64]) : i64
        x)]
    (set!
      f
      (lambda ([x : i64]) : i64
        (+ x 1)))
    (+ m.n (f 1))))

(define (captures-scalar [m : (&mut HS)]) : i64
  (let
    [k m.n]
    [f : (-> i64 i64)
      (lambda ([x : i64]) : i64
        x)]
    (set!
      f
      (lambda ([x : i64]) : i64
        (+ x k)))
    (+ m.n (f 1))))

(define (assigned-under-if [m : (&mut HS)]) : i64
  (let
    [f : (-> i64 i64)
      (lambda ([x : i64]) : i64
        x)]
    [g f]
    (when (> m.n 0) (set! g twice))
    (+ (f m.n) (g 1))))

(define (addressed [m : (&mut HS)]) : i64
  (let
    [f : (-> i64 i64)
      (lambda ([x : i64]) : i64
        x)]
    (unsafe
      (if (= (ptr->int (ptr-addr-of f)) (cast 0 : u64))
        0
        (+ m.n (f 1))))))

(define (main) : i64
  (let
    [o (arena.make)]
    [h (in-arena o (HS (string.append "ab" "cd") 1))]
    [n
      (+
        (+ (assigned (&mut h)) (captures-scalar (&mut h)))
        (+ (assigned-under-if (&mut h)) (addressed (&mut h))))]
    (arena.destroy-safe! o)
    n))