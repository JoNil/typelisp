;; A type first seen behind a raw pointer is still a part where it is owned.
(import stdlib.arena)
(import stdlib.string)

(defstruct B
  (f (-> i64))
  (s String))

(defstruct A
  (p (Ptr B))
  (b B))

(defstruct FF
  (f (-> i64)))

(define gff : FF
  (FF
    (lambda () : i64
      1)))

(define (mkf [a : i64] [b : i64] [c : i64]) : (-> i64)
  (lambda () : i64
    (+ a (+ b c))))

(define (mka) : A
  (A (ptr-null : (Ptr B)) (B (mkf 1 2 3) "")))

(define (gb [a : (& B)]) : unit
  (set! gff.f a.f))

(define (gf [a : (&mut A)]) : unit
  (gb (& a.b)))

(define (main) : i64
  (let
    [o (arena.make)]
    [h (in-arena o (mka))]
    (gf (&mut h))
    (arena.destroy-safe! o)
    (gff.f)))