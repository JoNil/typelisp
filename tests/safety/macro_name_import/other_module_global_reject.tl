;; The importer has no `and` of its own: global_lib's is judged in global_lib.
(import global_lib.use)

(test
  shown
  (when
    (!= (use) 42)
    (begin
      (array-ref (array 1 2) (- 0 1))
      unit)))

(define (main) : i64
  (use))