;; A call returning a handle read through a reference keeps the loan (#11558).
(import stdlib.arena)
(import stdlib.string)

(defstruct Holder
  (a arena.Arena)
  (n i64))

(define saved : arena.Arena
  (arena.make))

(define (use [a : arena.Arena]) : i64
  (in-arena a (string.string-length (string.append "ab" "cd"))))

(define (get [h : (& Holder)]) : arena.Arena
  h.a)

(define (stash [h : (& Holder)]) : unit
  (set! saved (get h)))

(define (lend [a : arena.Arena]) : unit
  (let
    [h (Holder a 1)]
    (stash (& h))))

(define (main) : i64
  (let
    [o (arena.make)]
    (lend o)
    (arena.destroy-safe! o)
    (use saved)))