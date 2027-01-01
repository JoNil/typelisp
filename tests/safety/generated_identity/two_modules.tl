(import two_modules_builtin as a)
(import two_modules_shadow as b)

(define (main) : i64
  (if (and (= (a.get) 4) (= (b.get) 77))
    42
    13))