;; #11653: twin of `call_flow_cleanup_writer_reject`: the cleanup stores a copy.
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(defstruct Slot
  (:lifetimes r)
  (to (&mut r HS))
  (s String))

(define (flush [x : (Slot r)]) : unit
  (set! (deref x.to) (HS (string.copy x.s) 1)))

(defstruct H
  (a arena.Arena)
  (n i64))

(define (hold [a : arena.Arena]) : H
  (H a 1))

(define (make-held [h : (& H)]) : String
  (in-arena h.a (string.append "ab" "cd")))

(define (make [a : arena.Arena]) : String
  (make-held (& (hold a))))

(define (main) : i64
  (let
    [out (HS "" 0)]
    [o (arena.make)]
    (with ([_x (Slot (&mut out) (make o)) flush]) unit)
    (arena.destroy-safe! o)
    (string.string-length out.s)))