(import stdlib.io)
(import stdlib.iterator)

(define slots : (__tl_dyn-array i64)
  (__tl_make-array i64 8))

(define (probe [key : i64] [walked : i64] [cursor : i64]) : i64
  (if (>= walked 40)
    -1
    (if (< cursor 0)
      -2
      (if (>= cursor 400)
        -3
        (if (= (array-ref slots cursor) key)
          cursor
          (probe key (+ walked 1) (+ (* cursor 2) 1)))))))

(define (mix [n : i64] [x : i64]) : i64
  (if (<= n 0)
    x
    (+ (mix (- n 1) (+ (* x 3) n)) (mix (- n 2) (+ x 1000000)))))

(define (main) : i64
  (let
    [a : i64 (io.arg-count)]
    [p : i64 (* a 7000000)]
    [q : i64 (* a 8000000)]
    [t : i64 (* a 9000000)]
    [u : i64 (* a 6000000)]
    [r : i64 (* a 5000000)]
    (set! slots (__tl_make-array i64 (+ a 95)))
    (for [i (iterator.range 0 (+ a 95))]
      (set! (array-ref slots i) (+ i 11)))
    (while (< p 7000003)
      (set! r (+ r (+ (mix 6 p) (probe -1 0 1))))
      (set! q (+ q r))
      (set! t (+ (* t 3) q))
      (set! u (+ u (bit-and t 255)))
      (+= p 1))
    (io.println "{}" r)
    (io.println "{}" (+ q (+ t u)))
    0))