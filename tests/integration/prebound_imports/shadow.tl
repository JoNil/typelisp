(import dep)
(import user)

(define (cpuid) : bool
  false)

(define (xgetbv) : bool
  true)

(define (main) : i64
  (let
    [f : (-> bool i64) (user.get-user)]
    (if (and (xgetbv) (not (cpuid)) (= (dep.answer) 42))
      (* 2 (+ (user.read-user) (f true)))
      0)))