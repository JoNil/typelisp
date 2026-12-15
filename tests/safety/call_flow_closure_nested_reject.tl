;; #11690: a lambda in a lambda holds what the outer one captured.
(import stdlib.arena)
(import stdlib.string)

(defstruct Holder
  (a arena.Arena)
  (n i64))

(define kept : arena.Arena
  (arena.make))
(define hook : (-> unit)
  (lambda () : unit
    unit))

(define (hold [a : arena.Arena]) : Holder
  (Holder a 1))

(define (run [f : (-> unit)]) : unit
  (f))

(define (lend [h : (& Holder)]) : unit
  (let
    [k (hold h.a)]
    (run
      (lambda () : unit
        (set!
          hook
          (lambda () : unit
            (set! kept k.a)))))))

(define (late) : i64
  (hook)
  (string.string-length (in-arena kept (string.append "ab" "cd"))))

(define (main) : i64
  (let
    [o (arena.make)]
    [h (hold o)]
    (lend (& h))
    (arena.destroy-safe! o)
    (late)))