(import stdlib.thread)
(import (thread.handle i64) as worker)
(import stdlib.io)
(import stdlib.string)

(extern (probe [n : i64]) : i64)

(define (main) : i64
  (when (or (!= (io.arg-count) 1) (string.eq (& (io.arg 0)) "")) (return 1))
  (let
    [main-result (probe 1234)]
    [other-result
      (match (worker.spawn
        (lambda () : i64
          (probe 1234)))
        [(I64SpawnErr _) -1]
        [(I64SpawnOk h) (worker.join-value-or (worker.join h) -2)])]
    (if (and (= main-result 14) (= other-result 14))
      42
      2)))