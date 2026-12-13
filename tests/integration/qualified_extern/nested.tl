(import left as right)
(import right as b)

(define (check [p : (Ptr u8)]) : bool
  (and (= ((right.fetch) p) 42) (= ((b.fetch) p) 1)))