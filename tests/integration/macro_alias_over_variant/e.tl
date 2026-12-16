(defenum Tok
  (C)
  (T i64))

(define (val [t : Tok]) : i64
  (match t
    [(C) 100]
    [(T n) n]))