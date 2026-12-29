(import function_assignment_dep as dep)

(define (main) : i64
  (begin
    (unsafe
      (set! dep.foreign dep.big))
    42))