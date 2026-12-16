;; #11690: the arena's own body stores a closure with its handle into a global,
;; which another function calls after the end.
(import stdlib.arena)
(import stdlib.string)

(defstruct Holder
  (a arena.Arena)
  (n i64))

(define hook : (-> i64)
  (lambda () : i64
    0))

(define (hold [a : arena.Arena]) : Holder
  (Holder a 1))

(define (counter [a : arena.Arena]) : (-> i64)
  (let
    [k (hold a)]
    (lambda () : i64
      (string.string-length (in-arena k.a (string.append "ab" "cd"))))))

(define (late) : i64
  (hook))

(define (main) : i64
  (let
    [o (arena.make)]
    (set! hook (counter o))
    (arena.destroy-safe! o)
    (late)))