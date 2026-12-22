;; Control of fake_reject.tl: only the type has the name.
(import stdlib.arena)

(defenum SpawnResult
  (Done i64))

(define (zero) : i64
  0)

(define stash : (-> i64)
  zero)

(define (launch [task : (-> i64)]) : SpawnResult
  (set! stash task)
  (Done 0))

(define (main) : i64
  (let
    [a : arena.Arena (arena.make-atomic)]
    [b : (Box i64) (in-arena a (box 77))]
    [n : i64
      (match (launch
        (lambda () : i64
          (deref b)))
        [(Done v) v])]
    (arena.destroy-safe! a)
    (with-arena
      s
      (let
        [m : (Box i64) (box 55)]
        (+ n (stash))))))