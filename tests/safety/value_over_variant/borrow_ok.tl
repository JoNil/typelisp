(import owned as Op)

(defenum Op
  (A i64)
  (B)
  (C))

(define (main) : i64
  (+
    (Op.peek (& Op.B))
    (match (& Op.B)
      [(Full n) (deref n)]
      [_ 0])))