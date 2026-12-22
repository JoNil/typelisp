;; #12644: only stdlib.thread's `handle` may declare a module its spawn, join
;; and handles are known by.
(module stdlib.thread.generated.fake)

(define (spawn [task : (-> i64)]) : i64
  (task))

(define (main) : i64
  (spawn
    (lambda () : i64
      1)))