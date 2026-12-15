(import gen)

(defstruct T
  (a i64)
  (b i64))

(define (main) : i64
  (let
    [local : i64
      (match (T 40 2)
        [(T a b) (+ a b)])]
    [imported : i64
      (match (gen.S 40 2)
        [(gen.S a b) (+ a b)])]
    [slash : i64
      (match (T 40 2)
        [(T a /) (+ a 2)])]
    (if (and (= local 42) (= imported 42) (= slash 42))
      42
      1)))