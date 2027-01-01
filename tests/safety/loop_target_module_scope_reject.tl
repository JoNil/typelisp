;; No loop surrounds a module's initializer.
(define limit : i64
  (begin
    (break)
    1))

(define (main) : i64
  limit)