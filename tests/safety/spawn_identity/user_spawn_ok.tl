;; #12644: a user function named `spawn` is an ordinary function: its task may
;; be any function, may write a global, and it may be used as a value.
(defenum SpawnResult
  (Done i64))

(define total : i64
  0)

(define (seven) : i64
  7)

(define (spawn [task : (-> i64)]) : SpawnResult
  (Done (task)))

(define (value [result : SpawnResult]) : i64
  (match result
    [(Done v) v]))

(define (through [start : (-> (-> i64) SpawnResult)]) : i64
  (value
    (start
      (lambda () : i64
        9))))

(define (main) : i64
  (let
    [a : i64 (value (spawn seven))]
    [b : i64
      (value
        (spawn
          (lambda () : i64
            (begin
              (set! total 26)
              total))))]
    (+ (+ a b) (through spawn))))