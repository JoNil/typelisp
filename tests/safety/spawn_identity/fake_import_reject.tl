;; #12644: a fake spawn of an imported module, through its alias.
(import stdlib.arena)
(import fake_lib as fake)

(define (main) : i64
  (let
    [a : arena.Arena (arena.make-atomic)]
    [b : (Box i64) (in-arena a (box 77))]
    [n : i64
      (match (fake.spawn
        (lambda () : i64
          (deref b)))
        [(fake.Done v) v])]
    (arena.destroy-safe! a)
    (with-arena
      s
      (let
        [m : (Box i64) (box 55)]
        (+ n (fake.rerun))))))