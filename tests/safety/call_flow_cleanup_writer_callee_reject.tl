;; #11921: as `call_flow_cleanup_writer_reject`, with the `with` in a
;; callee that is lent the struct and the arena.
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
  (set! (deref x.to) (HS x.s 1)))

(defstruct H
  (a arena.Arena)
  (n i64))

(define (hold [a : arena.Arena]) : H
  (H a 1))

(define (make-held [h : (& H)]) : String
  (in-arena h.a (string.append "ab" "cd")))

(define (make [a : arena.Arena]) : String
  (make-held (& (hold a))))

(define (fill [to : (&mut HS)] [a : arena.Arena]) : unit
  (with ([_x (Slot (&mut (deref to)) (make a)) flush]) unit))

(define (main) : i64
  (let
    [out (HS "" 0)]
    [o (arena.make)]
    (fill (&mut out) o)
    (arena.destroy-safe! o)
    (string.string-length out.s)))