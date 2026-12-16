;; #11653: a function value may store what it allocates in the arena it ends
;; through its other argument. `arena_invalidate_function_value_defined` is the
;; accepted twin.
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

(define (end [gone : (arena.Arena r) (:invalidate r)] [to : (&mut HS)]) : unit
  (begin
    (set! to.s (make gone))
    (arena.destroy-safe! gone)))

(define (apply-end
  [f : (-> (:invalidate q (arena.Arena q)) (&mut HS) unit)]
  [o : (arena.Arena s) (:invalidate s)]
  [to : (&mut HS)]) : unit
  (f o to))

(define (main) : i64
  (let
    [o (arena.make)]
    [to (HS "" 1)]
    (apply-end end o (&mut to))
    (string.string-length to.s)))