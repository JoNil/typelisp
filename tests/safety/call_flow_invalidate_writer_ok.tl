;; #11653: twin of `call_flow_invalidate_writer_reject`: the arena ends, the copy
;; does not.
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
    (set!
      to.s
      (let
        [s (make gone)]
        (string.copy s)))
    (arena.destroy-safe! gone)))

(define (main) : i64
  (let
    [o (arena.make)]
    [to (HS "" 1)]
    (end (&mut to) o)
    (string.string-length to.s)))