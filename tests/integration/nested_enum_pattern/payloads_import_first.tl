(import payloads)

(defenum Op
  (C)
  (A)
  (B))

(defenum Val
  (S i64)
  (N)
  (I i64 i64))

(defstruct Pt
  (y i64)
  (x i64)
  (z i64))

(defenum ResultNum
  (Err)
  (Ok i64 i64))

(define (main) : i64
  (if (payloads.own)
    42
    1))