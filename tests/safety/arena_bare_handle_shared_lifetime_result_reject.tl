;; A handle read from a reference that two arguments share still ends with its
;; owner (#11558).
(import stdlib.arena)
(import stdlib.string)

(defstruct Holder
  (a arena.Arena)
  (n i64))

(define (use [a : arena.Arena]) : i64
  (in-arena a (string.string-length (string.append "ab" "cd"))))

(define (id [a : arena.Arena]) : arena.Arena
  a)

(define (first [x : (& r Holder)] [y : (& r Holder)]) : (& r Holder)
  x)

(define (main) : i64
  (let
    [o (arena.make)]
    [lent (Holder (id o) 1)]
    [other (Holder (arena.make) 1)]
    [b (id (first (& lent) (& other)).a)]
    (arena.destroy-safe! o)
    (use b)))