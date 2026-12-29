;; #12870: `with-escape` over a struct field holding an arena handle rejects a
;; call that stores under a global's handle.
(import stdlib.arena)
(import stdlib.string)

(defstruct Holder
  (scratch arena.Arena))

(define saved : String
  "")
(define global-arena : arena.Arena
  (arena.make))

(define (keep) : unit
  (set! saved (string.append "aaaaaaaa" "bbbbbbbb")))

(define (hide) : unit
  (in-arena global-arena (keep)))

(define (run-in [h : (& Holder)]) : unit
  (with-escape h.scratch (hide)))

(define (main) : i64
  (let
    [h (Holder global-arena)]
    (run-in (& h))
    (string.string-length (& saved))))