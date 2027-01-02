;; #12426: overlaps through an out-of-line helper. The helper bodies branch on a
;; varying value, which keeps the calls out of line.
(define cells : i64
  44)

;; The helper reads one lane's element and stores the next one's.
(define (copy-next [a : (&mut (__tl_dyn-array i64))] [i : i64]) : unit
  (if (> i 90)
    (set! (array-ref a (+ i 1)) 1)
    (set! (array-ref a (+ i 1)) (array-ref a i))))

;; The helper stores what the body read.
(define (store-next [a : (&mut (__tl_dyn-array i64))] [i : i64] [v : i64]) : unit
  (if (> i 90)
    (set! (array-ref a (+ i 1)) 1)
    (set! (array-ref a (+ i 1)) (+ v 0))))

;; A helper that reaches the store through a second helper.
(define (forward [a : (&mut (__tl_dyn-array i64))] [i : i64]) : unit
  (if (> i 91)
    (store-next a i 2)
    (store-next a i (array-ref a i))))

;; Only the element at the index.
(define (add-at [a : (&mut (__tl_dyn-array i64))] [i : i64] [v : i64]) : unit
  (if (> v 1000)
    (set! (array-ref a i) 1)
    (set! (array-ref a i) (+ v (array-ref a i)))))

(define (inside [a : (&mut (__tl_dyn-array i64))] [n : i64])
  (:cold) : unit
  (foreach ([i : i64 0 n]) (copy-next a i)))

(define (split [a : (&mut (__tl_dyn-array i64))] [n : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (let
      [v : i64 (array-ref a i)]
      (store-next a i v))))

(define (nested [a : (&mut (__tl_dyn-array i64))] [n : i64])
  (:cold) : unit
  (foreach ([i : i64 0 n]) (forward a i)))

;; With `--cfg call` a loop has a `while`, so that it calls its helper. Without it the loop
;; takes in the helper's code.
(define (add-here [a : (&mut (__tl_dyn-array i64))] [n : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (let
      [_
        (cfg
          call
          (begin
            (while (< (program-index) 0)
              unit)
            (program-index))
          0)]
      (add-at a i (array-ref a i)))))

(define (check [n : i64]) : bool
  (let
    [a : (__tl_dyn-array i64) (__tl_make-array i64 44)]
    [b : (__tl_dyn-array i64) (__tl_make-array i64 44)]
    [c : (__tl_dyn-array i64) (__tl_make-array i64 44)]
    [d : (__tl_dyn-array i64) (__tl_make-array i64 44)]
    [k : i64 0]
    [ok : bool true]
    (while (< k cells)
      (set! (array-ref a k) (+ k 100))
      (set! (array-ref b k) (+ k 100))
      (set! (array-ref c k) (+ k 100))
      (set! (array-ref d k) (+ k 100))
      (set! k (+ k 1)))
    (inside (&mut a) n)
    (split (&mut b) n)
    (nested (&mut c) n)
    (add-here (&mut d) n)
    (set! k 0)
    (while (< k cells)
      (let
        [copied : i64
          (if (<= k n)
            100
            (+ k 100))]
        [on : bool (< k n)]
        (set!
          ok
          (and
            ok
            (= (array-ref a k) copied)
            (= (array-ref b k) copied)
            (= (array-ref c k) copied)
            (=
              (array-ref d k)
              (if on
                (* 2 (+ k 100))
                (+ k 100))))))
      (set! k (+ k 1)))
    ok))

(define (main) : i64
  (let
    [sizes : (Array i64 14) (array 0 1 2 3 4 5 7 8 9 15 16 17 33 40)]
    [k : i64 0]
    (while (< k 14)
      (unless (check (array-ref sizes k)) (return (+ 60 k)))
      (set! k (+ k 1)))
    42))