;; #12644: a user function with the name and the result name of the box spawn.
(import stdlib.arena)
(import stdlib.string)

(defenum ThreadBoxI64SpawnResult
  (Done i64))

(define (zero) : (Box i64)
  (box 0))

(define stash : (-> (Box i64))
  zero)

(define (spawn-box-i64 [task : (-> (Box i64))]) : ThreadBoxI64SpawnResult
  (set! stash task)
  (Done 0))

(define (main) : i64
  (let
    [a : arena.Arena (arena.make-atomic)]
    [b : (Box i64) (in-arena a (box 77))]
    [n : i64
      (match (spawn-box-i64
        (lambda () : (Box i64)
          (box (deref b))))
        [(Done v) v])]
    (arena.destroy-safe! a)
    (with-arena
      s
      (let
        [m : (Box i64) (box 55)]
        (+ n (deref (stash)))))))