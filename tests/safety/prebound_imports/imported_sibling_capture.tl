(import defs.index as xgetbv)

(define (answer) : i64
  (let
    [query : (-> bool i64) xgetbv]
    (query true)))