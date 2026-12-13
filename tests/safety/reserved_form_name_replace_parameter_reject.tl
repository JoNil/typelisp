;; Only a module's own function can be called as `module.replace!`; a parameter
;; would lose `(replace! x 5)` to the built-in.
(define (apply [replace! : (-> i64 i64 i64)]) : i64
  (let
    [x : i64 1]
    (replace! x 5)))

(define (main) : i64
  (apply
    (lambda ([a : i64] [b : i64]) : i64
      (+ a b))))