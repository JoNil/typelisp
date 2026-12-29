(import dep)

(define (main) : i64
  (match (dep.MyRight (+ (dep.g0 0) (dep.a0 0)))
    [(dep.MyRight n) (- n 86)]
    [(dep.MyLeft _) 1]))