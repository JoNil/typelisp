(import stdlib.io)
(import stdlib.iterator)

(define slots : (__tl_dyn-array i64)
  (__tl_make-array i64 8))

(define (probe [key : i64] [walked : i64] [cursor : i64]) : i64
  (if (>= walked 100)
    -1
    (let
      [state : i64 (array-ref slots (* cursor 3))]
      (if (= state 0)
        (- 0 (+ 2 cursor))
        (if (= (array-ref slots walked) key)
          cursor
          (probe key (+ walked 1) (bit-and (+ cursor 1) 31)))))))

(define (main) : i64
  (let
    [a : i64 (io.arg-count)]
    (set! slots (__tl_make-array i64 (+ a 95)))
    (for [i (iterator.range 0 (+ a 95))]
      (set! (array-ref slots i) (+ i 11)))
    (for [k (iterator.range 0 40)]
      (io.println "{}" (probe (* k 5) 0 (bit-and (* k 13) 31))))
    0))