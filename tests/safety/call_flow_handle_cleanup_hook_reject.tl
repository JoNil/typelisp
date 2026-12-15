;; #11558: the declared cleanup of a temporary stores the handle in one of its fields.
(import stdlib.arena)
(import stdlib.string)

(defstruct Holder
  (a arena.Arena)
  (n i64))

(defstruct W
  (:lifetimes r)
  (h (&mut r Holder)))

(define saved : arena.Arena
  (arena.make))

(define (use [a : arena.Arena]) : i64
  (in-arena a (string.string-length (string.append "ab" "cd"))))

(define (id [a : arena.Arena]) : arena.Arena
  a)

(define (mk) : arena.Arena
  (arena.make))

(define (save-h [h : Holder]) : unit
  (set! saved h.a))

(defstruct C
  (:cleanup fin)
  (h Holder (:cleanup save-h)))

(define (n [c : (& C)]) : i64
  c.h.n)

(define (lend [a : arena.Arena]) : i64
  (n (& (C (Holder a 1)))))

(define (main) : i64
  (let
    [o (arena.make)]
    [k (lend o)]
    (arena.destroy-safe! o)
    (use saved)))