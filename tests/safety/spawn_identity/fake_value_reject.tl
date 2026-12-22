;; #12644: a fake spawn held in a local.
(import stdlib.arena)
(import fake_lib as fake)

(define (main) : i64
  (let
    [a : arena.Arena (arena.make-atomic)]
    [b : (Box i64) (in-arena a (box 77))]
    [held fake.spawn]
    [n : i64
      (match (held
        (lambda () : i64
          (deref b)))
        [(fake.Done v) v])]
    (arena.destroy-safe! a)
    (with-arena
      s
      (let
        [m : (Box i64) (box 55)]
        (+ n (fake.rerun))))))