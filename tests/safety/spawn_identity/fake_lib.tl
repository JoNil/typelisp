(module fake_lib)

(defenum SpawnResult
  (Done i64))

(define (zero) : i64
  0)

(define stash : (-> i64)
  zero)

(define (spawn [task : (-> i64)]) : SpawnResult
  (set! stash task)
  (Done 0))

(define (rerun) : i64
  (stash))