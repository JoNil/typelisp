(define (xgetbv [_s : String]) : i64
  13)

(define (choose [yes : bool]) : i64
  (if yes
    8
    0))