;; #11653: twin of `call_flow_branded_handle_reject`: the call keeps a copy.
(import stdlib.arena)
(import stdlib.string)

(define kept : String
  "")

(defstruct H
  (a arena.Arena)
  (n i64))

(define (hold [a : arena.Arena]) : H
  (H a 1))

(define (make [h : (& H)]) : String
  (in-arena h.a (string.append "ab" "cd")))

(define (end
  [gone : (arena.Arena q) (:invalidate q)]
  [_a : (& x (arena.Arena r))]
  [h : (in r H)]) : unit
  (begin
    (let
      [s (make (& h))]
      (set! kept (string.copy s)))
    (arena.destroy-safe! gone)))

(define (main) : i64
  (let
    [gone (arena.make)]
    [p (arena.make)]
    [o (arena.make)]
    [h (in-arena p (hold o))]
    (end gone (& p) h)
    (arena.destroy-safe! o)
    (string.string-length kept)))