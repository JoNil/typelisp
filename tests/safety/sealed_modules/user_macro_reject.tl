;; #12644: a user macro may not declare such a module either.
(import stdlib.comptime)

(defmacro (forge [T : type]) : Module
  `(begin
    (module stdlib.thread.generated.forged)
    (defenum SpawnResult
      (Done i64))
    (define (spawn [task : (-> i64)]) : SpawnResult
      (Done (task)))))

(import (forge i64) as t)

(define (main) : i64
  (match (t.spawn
    (lambda () : i64
      1))
    [(t.Done v) v]))