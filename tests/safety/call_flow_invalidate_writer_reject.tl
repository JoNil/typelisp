;; #11653: `end` stores what it allocates in the arena it ends through another
;; argument.
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(defstruct H
  (a arena.Arena)
  (n i64))

(define (hold [a : arena.Arena]) : H
  (H a 1))

(define (make-held [h : (& H)]) : String
  (in-arena h.a (string.append "ab" "cd")))

(define (make [a : arena.Arena]) : String
  (make-held (& (hold a))))

(define (end [to : (&mut HS)] [gone : (arena.Arena r) (:invalidate r)]) : unit
  (begin
    (set! to.s (make gone))
    (arena.destroy-safe! gone)))

(define (main) : i64
  (let
    [o (arena.make)]
    [to (HS "" 1)]
    (end (&mut to) o)
    (string.string-length to.s)))