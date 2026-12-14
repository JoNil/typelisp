(defenum Op
  (C)
  (B)
  (A))

(defenum Wrap
  (K Op))

(import arms)

(define (nested [op : Op]) : i64
  (match (Wrap.K op)
    [(K (A)) 1]
    [(K (B)) 2]
    [(K (C)) 3]))

(define (main) : i64
  (if (and
    (arms.own)
    (= (arms.expand (arms.Op.A)) 1)
    (= (arms.expand (arms.Op.B)) 2)
    (= (arms.expand (arms.Op.C)) 3)
    (= (nested (Op.A)) 1)
    (= (nested (Op.B)) 2)
    (= (nested (Op.C)) 3))
    42
    1))