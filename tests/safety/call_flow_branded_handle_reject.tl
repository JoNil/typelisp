;; #11653: the struct is allocated in `p` as its type says, but the handle in it
;; is of `o`, and the call keeps what it allocates through that.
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
    (set! kept (make (& h)))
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