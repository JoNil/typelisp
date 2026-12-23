;; #12644: a user function with the name and the result name of the string spawn.
(import stdlib.arena)
(import stdlib.string)

(defenum ThreadStringSpawnResult
  (Done i64))

(define (zero) : String
  "")

(define stash : (-> String)
  zero)

(define (spawn-string [task : (-> String)]) : ThreadStringSpawnResult
  (set! stash task)
  (Done 0))

(define (main) : i64
  (let
    [a : arena.Arena (arena.make-atomic)]
    [b : (Box i64) (in-arena a (box 77))]
    [n : i64
      (match (spawn-string
        (lambda () : String
          (string.int->string (deref b))))
        [(Done v) v])]
    (arena.destroy-safe! a)
    (with-arena
      s
      (let
        [m : (Box i64) (box 55)]
        (+ n (string.string-length (stash)))))))